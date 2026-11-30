###############################################################################
# Resilience loss and gain in frontier food systems
# Data extraction -  part 2:
#   * Food environment
#   * Consumer behavior
#   * Food system outcomes
# Countries: Mali (MLI), Mozambique (MOZ), Solomon Islands (SLB) - 2000 to 2025
#         
# outputs go to ../Data Collected 2000-2025/ 
# All raw sources are downloaded again into ../Data Collected 2000-2025/raw_food_env_outcomes/
# 
# Inputs needed: the admin2 boundaries
# (../admin2_boundaries)
#
#
# Structure of the script
#   0. settings and helpers
#   1. downloads 
#   2. processing
#   3. combined long table + data extraction log
#
#  by H.O. Minoarivelo (30/11/2026)
###############################################################################

library(httr2)
library(jsonlite)
library(data.table)
library(dplyr)
library(tidyr)
library(sf)
library(readxl)
library(writexl)

# same convention as Extract_data.R (works in RStudio, falls back to the current dir)
tryCatch(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), error = function(e) NULL)

###############################################################################
# 0. Settings and helpers
###############################################################################
isos      <- c("MLI", "MOZ", "SLB")
countries <- c(MLI = "Mali", MOZ = "Mozambique", SLB = "Solomon Islands")
years     <- 2000:2025
y0        <- min(years)

base_dir <- "../Data Collected 2000-2025"
raw_dir  <- file.path(base_dir, "raw_food_env_outcomes")
out_env  <- file.path(base_dir, "Food_environment_processed")
out_cons <- file.path(base_dir, "Consumer_behavior_processed")
out_outc <- file.path(base_dir, "Food_system_outcomes_processed")
for (d in c(raw_dir, out_env, out_cons, out_outc)) dir.create(d, recursive = TRUE, showWarnings = FALSE)


# admin2 boundaries: the UNHCR files used in Extract_data.R. If that folder is not
# found, the boundaries are downloaded (simplified) from the UNHCR geoservices.
bound_dir <- if (dir.exists("../admin2_boundaries")) "../admin2_boundaries" else
  file.path(base_dir, "admin2_boundaries_unhcr_simplified")
dir.create(bound_dir, recursive = TRUE, showWarnings = FALSE)
unhcr_adm2 <- "https://gis.unhcr.org/arcgis/rest/services/core_v2/wrl_polbnd_adm2_a_unhcr/FeatureServer/0/query"

get_bound <- function(iso) {
  f <- file.path(bound_dir, paste0(iso, "_polbnd_adm2_a_unhcr.geojson"))
  if (!file.exists(f)) {
    request(unhcr_adm2) |>
      req_url_query(where = sprintf("iso3='%s'", iso), outFields = "iso3,pcode,gis_name,adm1_pcode",
                    maxAllowableOffset = 0.001, geometryPrecision = 5, outSR = 4326,
                    f = "geojson", resultRecordCount = 2000) |>
      req_retry(max_tries = 3) |> req_perform(path = f)
  }
  st_make_valid(st_read(f, quiet = TRUE))
}
sf_use_s2(FALSE)
bounds <- lapply(setNames(isos, isos), get_bound)

# write one processed table (csv) and keep it for the combined long table
processed <- list()
save_table <- function(df, folder, name, meta) {
  df <- as.data.frame(df)
  write.csv(df, file.path(folder, paste0(name, ".csv")), row.names = FALSE)
  processed[[name]] <<- list(data = df, meta = meta, file = file.path(basename(folder), paste0(name, ".csv")))
  message("saved ", name, " (", nrow(df), " rows)")
}
# read a pipe separated cache file
read_pipe <- function(f) fread(f, sep = "|", quote = "", na.strings = c("", "NA", "null"))
# normalise names for joins between sources (accents, case, punctuation)
norm_name <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^A-Za-z]", "", x))
  x
}

###############################################################################
# 1. DOWNLOADS
###############################################################################

## 1.1 World Bank WDI (source 2) - from the WDI bulk download ------------------
wb_file <- file.path(raw_dir, "wb_api_raw.txt")
if (!file.exists(wb_file)) {
  zip <- file.path(raw_dir, "WDI_CSV.zip")
  if (!file.exists(zip)) {
    options(timeout = 3600)
    download.file("https://databank.worldbank.org/data/download/WDI_CSV.zip", zip, mode = "wb")
  }
  files <- unzip(zip, list = TRUE)$Name
  data_csv <- grep("^WDI(CSV|Data)\\.csv$", basename(files), value = TRUE)[1]   # main data table
  if (is.na(data_csv)) stop("No WDI data table found in the zip: ", paste(files, collapse = ", "))
  unzip(zip, files = files[basename(files) == data_csv], exdir = raw_dir, junkpaths = TRUE)
  
  wdi <- fread(file.path(raw_dir, data_csv), encoding = "UTF-8", header = TRUE)  # year headers look numeric
  setnames(wdi, c("Country Code", "Indicator Code"), c("iso3", "indicator"))
  wdi <- wdi[iso3 %in% isos & indicator %in% wb_codes]
  yr_cols <- intersect(as.character(years), names(wdi))
  wdi[, (yr_cols) := lapply(.SD, as.numeric), .SDcols = yr_cols]   # empty years are read as logical
  wdi <- melt(wdi, id.vars = c("indicator", "iso3"), measure.vars = yr_cols,
              variable.name = "year", value.name = "value", variable.factor = FALSE)
  wdi <- wdi[!is.na(value), .(indicator, iso3, year = as.integer(year), value)]
  
  missing <- setdiff(wb_codes, unique(wdi$indicator))
  if (length(missing)) message("Indicators with no data for these countries: ", paste(missing, collapse = ", "))
  fwrite(wdi, wb_file, sep = "|")
  file.remove(file.path(raw_dir, data_csv))        # keep only the zip
}

## Shared: retry on the errors the World Bank and WHO servers return when busy --
retry_busy <- function(req, tries = 6) {
  req |>
    req_timeout(180) |>
    req_retry(max_tries = tries,
              is_transient = function(resp) resp_status(resp) %in% c(429, 500, 502, 503, 504),
              backoff = function(i) 5 * i)                   # wait 5, 10, 15 ... seconds
}

## 1.2 World Bank Food Prices for Nutrition (source 88) -------------------------
# All 9 series and the 3 countries in ONE request (instead of 9), with paging.
fpn_codes <- c("CoHD_PPP", "CoHD_LCU", "CoHD_headcount", "CoHD_unafford_n", "CoHD_fexp",
               "CoCA_PPP", "CoCA_headcount", "CoNA_PPP", "CoNA_headcount")
fpn_file <- file.path(raw_dir, "wb_fpn_raw.txt")
if (!file.exists(fpn_file)) {
  fpn_url <- sprintf("https://api.worldbank.org/v2/sources/88/country/%s/series/%s/time/all",
                     paste(isos, collapse = ";"), paste(fpn_codes, collapse = ";"))
  fpn_page <- function(p) {
    request(fpn_url) |> req_url_query(format = "json", per_page = 1000, page = p) |>
      retry_busy() |> req_perform() |> resp_body_json(simplifyVector = FALSE)
  }
  parse_fpn <- function(j) rbindlist(lapply(j$source$data, function(x) {
    if (is.null(x$value)) return(NULL)
    v <- setNames(sapply(x$variable, `[[`, "id"), sapply(x$variable, `[[`, "concept"))
    data.table(indicator = v[["Series"]], iso3 = v[["Country"]],
               classification = if ("Classification" %in% names(v)) v[["Classification"]] else NA_character_,
               year = as.integer(sub("YR", "", v[["Time"]])), value = x$value)
  }))
  fpn_dt <- tryCatch({
    j <- fpn_page(1)
    out <- list(parse_fpn(j))
    n_pages <- as.integer(j$pages)
    if (length(n_pages) && n_pages > 1) for (p in 2:n_pages) out[[p]] <- parse_fpn(fpn_page(p))
    rbindlist(out)
  }, error = function(e) {
    # fallback: one request per series, sent in parallel
    message("Combined request failed (", conditionMessage(e), "); requesting each series in parallel")
    reqs <- lapply(fpn_codes, function(code)
      request(sprintf("https://api.worldbank.org/v2/sources/88/country/%s/series/%s/time/all",
                      paste(isos, collapse = ";"), code)) |>
        req_url_query(format = "json", per_page = 1000) |> retry_busy())
    resps <- req_perform_parallel(reqs, on_error = "continue")
    ok <- vapply(resps, inherits, logical(1), "httr2_response")
    if (!all(ok)) stop("Food Prices for Nutrition series that failed (re-run block 1.2 later): ",
                       paste(fpn_codes[!ok], collapse = ", "))
    rbindlist(lapply(resps, function(r) parse_fpn(resp_body_json(r, simplifyVector = FALSE))))
  })
  message("Food Prices for Nutrition: ", nrow(fpn_dt), " values, series: ",
          paste(sort(unique(fpn_dt$indicator)), collapse = ", "))
  fwrite(fpn_dt, fpn_file, sep = "|")
}

## 1.3 WHO Global Health Observatory (OData API) --------------------------------
who_codes <- c("IHRSPAR2_C13", "FOODSAFETY_IHR_PERCENT", "NCD_BMI_30A", "NCD_BMI_30C", "NCD_BMI_PLUS2C",
               "NCD_DIABETES_PREVALENCE_AGESTD", "NCD_HYP_PREVALENCE_A", "NCDMORT3070", "WHS2_131")
who_file <- file.path(raw_dir, "who_gho_raw.txt")
if (!file.exists(who_file)) {
  who_reqs <- lapply(who_codes, function(code) {
    request(paste0("https://ghoapi.azureedge.net/api/", code)) |>
      req_url_query(`$filter` = paste0("SpatialDim in ('MLI','MOZ','SLB') and TimeDim ge ", y0),
                    `$select` = "SpatialDim,TimeDim,Dim1,Dim2,NumericValue") |>
      retry_busy()
  })
  resps <- req_perform_parallel(who_reqs, on_error = "continue")
  failed <- who_codes[!vapply(resps, inherits, logical(1), "httr2_response")]
  if (length(failed)) stop("WHO indicators that failed (re-run block 1.3 later): ",
                           paste(failed, collapse = ", "))
  rows <- Map(function(code, resp) {
    d <- resp_body_json(resp, simplifyVector = TRUE)$value
    if (length(d) == 0 || NROW(d) == 0) return(NULL)
    data.table(indicator = code, iso3 = d$SpatialDim, year = d$TimeDim,
               sex = if ("Dim1" %in% names(d)) d$Dim1 else NA_character_,
               age = if ("Dim2" %in% names(d)) d$Dim2 else NA_character_,
               value = d$NumericValue)
  }, who_codes, resps)
  fwrite(rbindlist(rows, fill = TRUE), who_file, sep = "|")
}


## 1.4 DHS Program API (national + regional, admin1) ----------------------------
dhs_ids <- c("CN_IYCB_C_EXB", "CN_IYCF_C_MNA", "CN_IYCF_C_4FA", "CN_IYCF_C_4FB", "CN_IYCF_C_4FN",
             "CN_IYCF_C_BTB", "CN_IODZ_H_IOD", "CN_NUTS_C_HA2", "CN_NUTS_C_WH2", "CN_NUTS_C_WA2",
             "CN_NUTS_C_WHP", "CN_ANMC_C_ANY", "AN_ANEM_W_ANY", "AN_NUTS_W_OWT")
dhs_file <- file.path(raw_dir, "dhs_api_raw.txt")
if (!file.exists(dhs_file)) {
  get_dhs <- function(breakdown) {
    j <- request("https://api.dhsprogram.com/rest/dhs/data") |>
      req_url_query(countryIds = "ML,MZ,SB", indicatorIds = paste(dhs_ids, collapse = ","),
                    surveyYearStart = y0, breakdown = breakdown, f = "json", perpage = 20000) |>
      req_retry(max_tries = 3) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
    d <- j$Data
    data.table(country = d$CountryName, survey_id = d$SurveyId, year = d$SurveyYear,
               indicator_id = d$IndicatorId, indicator = d$Indicator, value = d$Value,
               level = d$CharacteristicCategory, region = d$CharacteristicLabel,
               by_variable = d$ByVariableLabel, is_preferred = d$IsPreferred)
  }
  fwrite(rbind(get_dhs("subnational"), get_dhs("national")), dhs_file, sep = "|")
}

## 1.5 FAOSTAT bulk downloads (FS, CP, FBS), filtered to the three countries -----
fao_bulk <- function(domain_zip, cache, elements = NULL) {
  if (file.exists(cache)) return(invisible(cache))
  zip <- file.path(raw_dir, domain_zip)
  options(timeout = 3600)
  if (!file.exists(zip))
    download.file(paste0("https://bulks-faostat.fao.org/production/", domain_zip), zip, mode = "wb")
  csv <- grep("All_Data_\\(Normalized\\)\\.csv$", unzip(zip, list = TRUE)$Name, value = TRUE)[1]
  unzip(zip, files = csv, exdir = raw_dir)
  d <- fread(file.path(raw_dir, csv), encoding = "Latin-1")
  d <- d[Area %in% countries]
  if (!is.null(elements)) d <- d[tolower(Element) %in% tolower(elements)]  # case differs between releases
  fwrite(d, cache)
  file.remove(file.path(raw_dir, csv))
  invisible(cache)
}
fs_file  <- fao_bulk("Food_Security_Data_E_All_Data_(Normalized).zip", file.path(raw_dir, "faostat_FS_3countries.csv"))
cp_file  <- fao_bulk("ConsumerPriceIndices_E_All_Data_(Normalized).zip", file.path(raw_dir, "faostat_CP_3countries.csv"))
fbs_elements <- c("Food supply (kcal/capita/day)", "Protein supply quantity (g/capita/day)",
                  "Import quantity", "Domestic supply quantity",
                  "Food supply quantity (kg/capita/yr)", "Production")
fbs_file <- fao_bulk("FoodBalanceSheets_E_All_Data_(Normalized).zip", file.path(raw_dir, "faostat_FBS_3countries.csv"),
                     elements = fbs_elements)
# Food Balances (historic, old methodology, 1961-2013): used for 2000-2009 only
fbsh_file <- tryCatch(
  fao_bulk("FoodBalanceSheetsHistoric_E_All_Data_(Normalized).zip",
           file.path(raw_dir, "faostat_FBSH_3countries.csv"), elements = fbs_elements),
  error = function(e) { message("Historic Food Balances not available: ", conditionMessage(e)); NULL })

## 1.6 HDX: WFP market prices (MLI, MOZ), IPC Mozambique, Cadre Harmonise (Mali) --
# HDX sits behind a bot check: if a download returns an empty file, open the
# dataset page once in a browser and download the csv/xlsx into raw_dir by hand.
hdx_get <- function(url, dest) {
  if (!file.exists(dest)) download.file(url, dest, mode = "wb")
  dest
}
hdx <- "https://data.humdata.org/dataset"
wfp_urls <- c(
  MLI = paste0(hdx, "/d73f8595-0b0b-4b64-91b3-986b1cad5ae6/resource/e7489e71-2c7b-48d4-8ae7-f378b735dcba/download/wfp_food_prices_mli.csv"),
  MOZ = paste0(hdx, "/477a46ed-4c31-42e4-b591-a598f7ab5fe6/resource/e673f685-0ea4-440d-afee-76c0f1293fc0/download/wfp_food_prices_moz.csv"))
wfp_mkt_urls <- c(
  MLI = paste0(hdx, "/d73f8595-0b0b-4b64-91b3-986b1cad5ae6/resource/746631e3-effe-413d-b996-5dccf6f3deb2/download/wfp_markets_mli.csv"),
  MOZ = paste0(hdx, "/477a46ed-4c31-42e4-b591-a598f7ab5fe6/resource/95a181b3-6060-4d54-a2bc-d82de8a99f1c/download/wfp_markets_moz.csv"))
# (no WFP price dataset exists on HDX for the Solomon Islands)
for (iso in names(wfp_urls)) {
  cache <- file.path(raw_dir, sprintf("wfp_food_prices_%s_%d.csv", tolower(iso), y0))
  if (!file.exists(cache)) {
    full <- fread(hdx_get(wfp_urls[[iso]], file.path(raw_dir, basename(wfp_urls[[iso]]))))
    full <- full[as.Date(date) >= as.Date(paste0(y0, "-01-01")),
                 .(date, admin1, admin2, market_id, category, commodity, unit, priceflag, pricetype, currency, price, usdprice)]
    fwrite(full, cache)
  }
  hdx_get(wfp_mkt_urls[[iso]], file.path(raw_dir, sprintf("wfp_markets_%s.csv", tolower(iso))))
}
ipc_file <- hdx_get(paste0(hdx, "/6ec3aca3-7aa0-49b4-83d8-3df88fa7ae0d/resource/6bad6f06-02bd-4ced-9a80-81ff95133fda/download/ipc_moz_area_long.csv"),
                    file.path(raw_dir, "ipc_moz_area_long.csv"))
ch_file <- file.path(raw_dir, "cadre_harmonise_mali.txt")
if (!file.exists(ch_file)) {
  x <- hdx_get(paste0(hdx, "/5123033a-2db1-496c-b381-df804ac30595/resource/c689cb9f-2475-4b7e-8beb-178ed9f6253d/download/cadre_harmonise_caf_ipc_mars26.xlsx"),
               file.path(raw_dir, "cadre_harmonise_caf_ipc.xlsx"))
  ch <- read_excel(x)
  fwrite(ch[ch$adm0_name == "Mali", ], ch_file, sep = "|")
}

## 1.7 OpenStreetMap food outlets per admin2 and per year (ohsome API) ----------
# one request per admin2 unit (as for the road network in Extract_data.R)
osm_file <- file.path(raw_dir, "osm_food_outlets_raw.txt")
shop_values <- c("supermarket", "department_store", "mall", "wholesale", "convenience", "general", "kiosk",
                 "greengrocer", "butcher", "bakery", "seafood", "dairy", "deli", "frozen_food", "beverages",
                 "farm", "pastry", "confectionery", "spices", "cheese", "health_food")
# ohsome history starts in late 2007 (earlier dates return HTTP 404), so the
# first snapshot is 1 January 2008
osm_first <- max(y0, 2008)
if (!file.exists(osm_file)) {
  osm_time  <- sprintf("%d-01-01/2025-01-01/P1Y", osm_first)
  message("OSM query period: ", osm_time)
  ohsome_post <- function(endpoint, body) {
    request(paste0("https://api.ohsome.org/v1/", endpoint)) |> req_body_form(!!!body) |>
      req_retry(max_tries = 3) |> req_timeout(600) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
  }
  out <- list()
  for (iso in isos) {
    b <- st_simplify(bounds[[iso]], dTolerance = 0.01, preserveTopology = TRUE)
    for (i in seq_len(nrow(b))) {
      message(iso, " ", i, "/", nrow(b))
      poly <- b[i, c("pcode")]; names(poly)[1] <- "id"
      tmp <- tempfile(fileext = ".geojson"); st_write(poly, tmp, quiet = TRUE)
      fc <- paste(readLines(tmp, warn = FALSE), collapse = "")
      res <- try({
        a <- ohsome_post("elements/count/groupBy/tag",
                         list(bpolys = fc, filter = "shop=* and (geometry:point or geometry:polygon)",
                              groupByKey = "shop", groupByValues = paste(shop_values, collapse = ","),
                              time = osm_time))
        m <- ohsome_post("elements/count",
                         list(bpolys = fc, filter = "amenity=marketplace and (geometry:point or geometry:polygon)",
                              time = osm_time))
        shops <- rbindlist(lapply(seq_len(nrow(a$groupByResult)), function(k) {
          data.table(outlet_type = sub("shop=", "", a$groupByResult$groupByObject[k]),
                     year = substr(a$groupByResult$result[[k]]$timestamp, 1, 4),
                     count = a$groupByResult$result[[k]]$value)
        }))
        rbind(shops[outlet_type != "remainder"],
              data.table(outlet_type = "marketplace", year = substr(m$result$timestamp, 1, 4), count = m$result$value))
      }, silent = TRUE)
      if (inherits(res, "try-error")) { message("failed ", poly$id); next }
      res[, `:=`(iso3 = iso, pcode = poly$id)]
      out[[length(out) + 1]] <- res
    }
  }
  fwrite(rbindlist(out)[, .(iso3, pcode, outlet_type, year, count)], osm_file, sep = "|")
}

###############################################################################
# 2. PROCESSING
###############################################################################
wb  <- read_pipe(wb_file)
fpn <- read_pipe(fpn_file)
who <- read_pipe(who_file)
dhs <- read_pipe(dhs_file)
fs  <- fread(fs_file, encoding = "Latin-1")
cp  <- fread(cp_file, encoding = "Latin-1")
fbs <- fread(fbs_file, encoding = "Latin-1")[, fbs_series := "FBS (2010-)"]
# 2000-2009 from the historic Food Balances (old methodology); element names are
# harmonised to the new release (they differ only in capitalisation)
if (!is.null(fbsh_file) && file.exists(fbsh_file)) {
  fbsh <- fread(fbsh_file, encoding = "Latin-1")[as.integer(Year) < 2010][, fbs_series := "FBS historic (-2013)"]
  fbsh[, Element := fbs_elements[match(tolower(Element), tolower(fbs_elements))]]
  fbs <- rbind(fbs[as.integer(Year) >= 2010], fbsh, fill = TRUE)
}
iso_of <- setNames(names(countries), countries)

# admin2 lookup (pcode -> gis_name) and areas
adm2 <- rbindlist(lapply(isos, function(iso) {
  b <- bounds[[iso]]
  data.table(country = iso, pcode = b$pcode, admin2 = b$gis_name,
             area_km2 = as.numeric(st_area(st_transform(b, 6933))) / 1e6)
}))

# helper: World Bank indicators -> wide table country/year
wb_wide <- function(codes, names_out) {
  d <- wb[indicator %in% codes & year %in% years]
  d[, var := names_out[match(indicator, codes)]]
  dcast(d, iso3 + year ~ var, value.var = "value") |>
    rename(country = iso3) |> arrange(country, year)
}
# helper: FAOSTAT FS item -> annual value (3-year averages are assigned to the middle year)
fs_year <- function(y) ifelse(nchar(y) == 9, as.integer(substr(y, 1, 4)) + 1L, as.integer(y))
fs_wide <- function(items, names_out) {
  d <- fs[Item %in% items, .(country = iso_of[Area], year = fs_year(Year), Item, Value = suppressWarnings(as.numeric(Value)))]
  d <- d[year %in% years]
  d[, var := names_out[match(Item, items)]]
  dcast(d, country + year ~ var, value.var = "Value", fun.aggregate = mean)
}
# helper: WHO indicator (both sexes)
who_wide <- function(codes, names_out, age_filter = NULL) {
  d <- who[indicator %in% codes & year %in% years & (is.na(sex) | sex %in% c("SEX_BTSX", "") | !grepl("^SEX_", sex))]
  if (!is.null(age_filter)) d <- d[is.na(age) | age == "" | age %in% age_filter]
  d[, var := names_out[match(indicator, codes)]]
  dcast(d, iso3 + year ~ var, value.var = "value", fun.aggregate = mean) |> rename(country = iso3)
}
# helper: DHS national, preferred estimate per survey
dhs_nat <- dhs[level == "Total" & (is.na(by_variable) | by_variable == "\"\"")]
dhs_nat[, country := iso_of[country]]
dhs_wide <- function(ids, names_out) {
  d <- dhs_nat[indicator_id %in% ids & year %in% years]
  d[, var := names_out[match(indicator_id, ids)]]
  dcast(d, country + year ~ var, value.var = "value", fun.aggregate = mean)
}
full_grid <- function(df) {  # make sure the three countries x 2000-2025 are present
  g <- CJ(country = isos, year = years)
  merge(g, as.data.table(df), by = c("country", "year"), all.x = TRUE)
}

pop_file <- file.path(base_dir, "Demographic_data_processed", "population_count_2000-2025.xlsx")
if (!file.exists(pop_file))
  stop("Missing ", pop_file, ": run worldpop_admin2_ratio_old_to_R2025A.R first")
pop <- as.data.table(read_excel(pop_file))
pop <- pop[, .(country, year = as.integer(year), admin2, population_count)]

#==============================================================================
# FOOD ENVIRONMENT
#==============================================================================

## Food availability: density of food outlets and markets (OSM, admin2) --------
osm <- read_pipe(osm_file)
osm[, year := as.integer(year)]
osm <- merge(osm, adm2[, .(pcode, admin2, area_km2)], by = "pcode")
formal   <- c("supermarket", "department_store", "mall", "wholesale", "convenience")
avail <- osm[, .(n_food_outlets_osm   = sum(count),
                 n_marketplaces_osm   = sum(count[outlet_type == "marketplace"]),
                 n_formal_outlets_osm = sum(count[outlet_type %in% formal]),
                 n_traditional_outlets_osm = sum(count[!outlet_type %in% formal])),
             by = .(country = iso3, year, admin2, area_km2)]
avail <- merge(avail, pop, by = c("country", "year", "admin2"), all.x = TRUE)
avail[, food_outlets_per_100km2 := n_food_outlets_osm / area_km2 * 100]
avail[, food_outlets_per_10000_pop := fifelse(population_count > 0, n_food_outlets_osm / population_count * 1e4, NA_real_)]
save_table(avail[, .(country, year, admin2, n_food_outlets_osm, n_marketplaces_osm,
                     food_outlets_per_100km2, food_outlets_per_10000_pop)][order(country, admin2, year)],
           out_env, "food_availability_osm_outlets_admin2",
           list(dimension = "Food environment", category = "Food availability", level = "admin2",
                source = "OpenStreetMap via ohsome API (HeiGIT); population from WorldPop (Extract_data.R)"))

## Market structure: formal vs traditional/informal outlets (OSM, admin2) ------
mstruct <- avail[, .(country, year, admin2, n_formal_outlets_osm, n_traditional_outlets_osm,
                     share_formal_outlets_pct = fifelse(n_food_outlets_osm > 0,
                                                        100 * n_formal_outlets_osm / n_food_outlets_osm, NA_real_))]
save_table(mstruct[order(country, admin2, year)], out_env, "market_structure_osm_admin2",
           list(dimension = "Food environment", category = "Market structure", level = "admin2",
                source = "OpenStreetMap via ohsome API (HeiGIT)"))

## Food prices: WFP retail prices of staples (admin2) + FAO food CPI (national) --
staples <- list(MLI = c("Millet", "Sorghum", "Maize", "Rice (local)", "Rice (imported)", "Beans (niebe)"),
                MOZ = c("Maize (white)", "Rice (imported)", "Beans (butter)", "Cowpeas", "Wheat flour (local)"))
wfp <- rbindlist(lapply(names(staples), function(iso) {
  p <- fread(file.path(raw_dir, sprintf("wfp_food_prices_%s_%d.csv", tolower(iso), y0)))
  m <- fread(file.path(raw_dir, sprintf("wfp_markets_%s.csv", tolower(iso))))
  p <- p[pricetype == "Retail" & unit == "KG" & commodity %in% staples[[iso]]]
  # markets -> UNHCR admin2 by coordinates (nearest unit for points falling just outside)
  m <- m[!is.na(latitude)]
  pts <- st_as_sf(m, coords = c("longitude", "latitude"), crs = 4326)
  b <- bounds[[iso]]
  idx <- as.integer(sapply(st_intersects(pts, b), function(x) if (length(x)) x[1] else NA))
  idx[is.na(idx)] <- st_nearest_feature(pts[is.na(idx), ], b)
  m[, admin2_unhcr := b$gis_name[idx]]
  p <- merge(p, m[, .(market_id, admin2_unhcr)], by = "market_id", all.x = TRUE)
  p[, `:=`(country = iso, year = as.integer(substr(date, 1, 4)))]
}))
wfp <- wfp[year %in% years]
wfp[, var := paste0("price_", tolower(gsub("[^A-Za-z]+", "_", gsub("[()]", "", commodity))), "_lcu_per_kg")]
wfp[, var := gsub("_+", "_", var)]
prices_adm2 <- dcast(wfp[, .(value = mean(price, na.rm = TRUE)), by = .(country, year, admin2 = admin2_unhcr, var)],
                     country + year + admin2 ~ var, value.var = "value")
nobs <- wfp[, .(n_price_obs = .N, n_markets = uniqueN(market_id), currency = first(currency)), by = .(country, year, admin2 = admin2_unhcr)]
prices_adm2 <- merge(prices_adm2, nobs, by = c("country", "year", "admin2"))
save_table(prices_adm2[order(country, admin2, year)], out_env, "food_prices_wfp_staples_admin2",
           list(dimension = "Food environment", category = "Food prices", level = "admin2",
                source = "WFP VAM market prices (HDX); annual mean of monthly retail prices"))

cpn <- cp[, .(country = iso_of[Area], year = as.integer(Year), Item, Months, Value = as.numeric(Value))]
cpn <- cpn[year %in% years]
food_cpi <- cpn[Item == "Consumer Prices, Food Indices (2015 = 100)", .(food_cpi_2015_100 = mean(Value, na.rm = TRUE)), by = .(country, year)]
gen_cpi  <- cpn[Item == "Consumer Prices, General Indices (2015 = 100)", .(general_cpi_2015_100 = mean(Value, na.rm = TRUE)), by = .(country, year)]
food_inf <- cpn[Item == "Food price inflation", .(food_price_inflation_pct = mean(Value, na.rm = TRUE),
                                                    food_price_inflation_sd_monthly = sd(Value, na.rm = TRUE)), by = .(country, year)]
prices_nat <- Reduce(function(a, b) merge(a, b, by = c("country", "year"), all = TRUE), list(food_cpi, gen_cpi, food_inf))
prices_nat[, relative_food_price_index := food_cpi_2015_100 / general_cpi_2015_100]
save_table(full_grid(prices_nat), out_env, "food_prices_national",
           list(dimension = "Food environment", category = "Food prices", level = "national",
                source = "FAOSTAT Consumer Price Indices (CP); annual mean of monthly values"))

## Food affordability: cost and affordability of a healthy diet (national) ----
aff <- fpn[year %in% years]
aff[, var := c(CoHD_PPP = "cost_healthy_diet_ppp_usd_day", CoHD_LCU = "cost_healthy_diet_lcu_day",
               CoHD_headcount = "pct_unable_afford_healthy_diet", CoHD_unafford_n = "million_unable_afford_healthy_diet",
               CoHD_fexp = "cost_healthy_diet_to_food_expenditure", CoCA_PPP = "cost_energy_sufficient_diet_ppp_usd_day",
               CoCA_headcount = "pct_unable_afford_energy_sufficient_diet", CoNA_PPP = "cost_nutrient_adequate_diet_ppp_usd_day",
               CoNA_headcount = "pct_unable_afford_nutrient_adequate_diet")[indicator]]
aff <- dcast(aff, iso3 + year ~ var, value.var = "value") |> rename(country = iso3)
save_table(full_grid(aff), out_env, "food_affordability_national",
           list(dimension = "Food environment", category = "Food affordability", level = "national",
                source = "World Bank Food Prices for Nutrition 5.0 (FAO/World Bank CoAHD)"))

## Food safety and quality (national; capacity + WASH proxies) ---------------
fsq_who <- who_wide(c("IHRSPAR2_C13"), c("ihr_spar_food_safety_capacity_pct"))
fsq_wb  <- wb_wide(c("SH.H2O.SMDW.ZS", "SH.H2O.BASW.ZS", "SH.STA.BASS.ZS", "SH.STA.SMSS.ZS"),
                   c("pct_pop_safely_managed_water", "pct_pop_basic_water", "pct_pop_basic_sanitation",
                     "pct_pop_safely_managed_sanitation"))
fsq <- merge(fsq_wb, fsq_who, by = c("country", "year"), all = TRUE)
save_table(full_grid(fsq), out_env, "food_safety_quality_national",
           list(dimension = "Food environment", category = "Food safety and quality", level = "national",
                source = "WHO GHO (IHR SPAR capacity C13 food safety); World Bank WDI / WHO-UNICEF JMP"))

#==============================================================================
# CONSUMER BEHAVIOR
#==============================================================================

## Food preferences and norms: staple dependence and imported diets (national) -
fbs[, `:=`(country = iso_of[Area], year = as.integer(Year), Value = as.numeric(Value))]
fbs <- fbs[year %in% years]
grand <- fbs[Item == "Grand Total" & Element == "Food supply (kcal/capita/day)", .(country, year, kcal_total = Value)]
animal <- fbs[Item == "Animal Products" & Element == "Food supply (kcal/capita/day)", .(country, year, kcal_animal = Value)]
imp <- dcast(fbs[Element %in% c("Import quantity", "Domestic supply quantity") & `Item Code` >= 2500 & `Item Code` < 2900 &
                   !Item %in% c("Grand Total", "Vegetal Products", "Animal Products")],
             country + year + Item ~ Element, value.var = "Value", fun.aggregate = sum)
setnames(imp, c("Import quantity", "Domestic supply quantity"), c("imp", "dom"))
imp <- imp[, .(import_share_of_food_supply_pct = 100 * sum(imp, na.rm = TRUE) / sum(dom, na.rm = TRUE)), by = .(country, year)]
pref <- fs_wide(c("Share of dietary energy supply derived from cereals, roots and tubers (percent) (3-year average)"),
                c("pct_energy_from_cereals_roots_tubers"))
pref <- Reduce(function(a, b) merge(a, b, by = c("country", "year"), all = TRUE),
               list(pref, merge(grand, animal, by = c("country", "year"))[, .(country, year, pct_energy_from_animal_products = 100 * kcal_animal / kcal_total)], imp))
save_table(full_grid(pref), out_cons, "food_preferences_norms_national",
           list(dimension = "Consumer behavior", category = "Food preferences and norms", level = "national",
                source = "FAOSTAT Suite of Food Security Indicators (FS) and Food Balances (FBS 2010-; FBS historic for 2000-2009)"))

## Nutrition knowledge and practices (national; DHS survey years + WDI) -------
nk_dhs <- dhs_wide(c("CN_IYCB_C_EXB", "CN_IYCF_C_4FA", "CN_IYCF_C_MNA", "CN_IODZ_H_IOD"),
                   c("pct_exclusive_breastfeeding_u6m_dhs", "pct_children_6_23m_min_dietary_diversity_dhs",
                     "pct_children_6_23m_min_meal_frequency_dhs", "pct_households_iodized_salt_dhs"))
nk_wb <- wb_wide("SH.STA.BFED.ZS", "pct_exclusive_breastfeeding_u6m_wdi")
nk <- merge(nk_wb, nk_dhs, by = c("country", "year"), all = TRUE)
save_table(full_grid(nk), out_cons, "nutrition_knowledge_practices_national",
           list(dimension = "Consumer behavior", category = "Nutrition knowledge and practices", level = "national",
                source = "DHS Program API (survey years); World Bank WDI"))

## Coping strategies, including purchasing power -------------------------------
# national purchasing power
pp <- wb_wide(c("NY.GDP.PCAP.PP.KD", "NE.CON.PRVT.PC.KD", "FP.CPI.TOTL.ZG"),
              c("gdp_per_capita_ppp_const2021", "household_consumption_per_capita_const2015usd", "cpi_inflation_pct"))
save_table(full_grid(pp), out_cons, "coping_purchasing_power_national",
           list(dimension = "Consumer behavior", category = "Coping strategies, including purchasing power", level = "national",
                source = "World Bank WDI"))
# Mali: household coping (rCSI, livelihood coping) from the Cadre Harmonise, cercle level
ch <- read_pipe(ch_file)
num <- function(x) suppressWarnings(as.numeric(x))
ch <- ch[chtype == "current", .(admin1 = adm1_name, admin2 = adm2_name, year = as.integer(reference_year),
                                period = reference_label, population = num(population), phase_class = num(phase_class),
                                phase35 = num(phase35),
                                rcsi_phase3 = num(rCSI_Phase3), lcs_crisis = num(LhHCSCat_CrisisStategies),
                                lcs_emergency = num(LhHCSCat_EmergencyStrategies), lcs_stress = num(LhHCSCat_StressStrategies),
                                hhs_finalphase = num(HHS_finalphase))]
ch <- ch[year %in% years & !is.na(admin2)]
# shares are reported in % (0-100). Rounds reported as fractions are detected from the
# sum of the categories (sum <= 1.05) and rescaled to %.
ch_raw <- read_pipe(ch_file)[chtype == "current"]
lcs_sum  <- rowSums(ch_raw[, .(num(LhHCSCat_NoStrategies), num(LhHCSCat_StressStrategies),
                               num(LhHCSCat_CrisisStategies), num(LhHCSCat_EmergencyStrategies))], na.rm = TRUE)
rcsi_sum <- rowSums(ch_raw[, .(num(rCSI_Phase1), num(rCSI_Phase2), num(rCSI_Phase3))], na.rm = TRUE)
ch_raw <- ch_raw[, .(admin2 = adm2_name, year = as.integer(reference_year),
                     lcs_fraction = lcs_sum > 0 & lcs_sum <= 1.05, rcsi_fraction = rcsi_sum > 0 & rcsi_sum <= 1.05)]
ch <- cbind(ch, ch_raw[year %in% years & !is.na(admin2), .(lcs_fraction, rcsi_fraction)])
ch[lcs_fraction == TRUE, `:=`(lcs_crisis = 100 * lcs_crisis, lcs_emergency = 100 * lcs_emergency, lcs_stress = 100 * lcs_stress)]
ch[rcsi_fraction == TRUE, rcsi_phase3 := 100 * rcsi_phase3]
coping_ml <- ch[, .(pct_hh_rcsi_phase3 = mean(rcsi_phase3, na.rm = TRUE),
                    pct_hh_livelihood_stress_strategies = mean(lcs_stress, na.rm = TRUE),
                    pct_hh_livelihood_crisis_emergency_strategies = mean(lcs_crisis + lcs_emergency, na.rm = TRUE)),
                by = .(year, admin2)][, country := "MLI"]
cols <- grep("^pct_", names(coping_ml), value = TRUE)
coping_ml[, (cols) := lapply(.SD, function(v) fifelse(is.nan(v), NA_real_, v)), .SDcols = cols]
setcolorder(coping_ml, c("country", "year", "admin2"))
save_table(coping_ml[order(admin2, year)], out_cons, "coping_strategies_mali_admin2_ch",
           list(dimension = "Consumer behavior", category = "Coping strategies, including purchasing power", level = "admin2 (CH cercle)",
                source = "Cadre Harmonise (CILSS/RPCA via HDX), current analyses; annual mean of rounds"))

## Dietary patterns (national) -------------------------------------------------
dp_fs <- fs_wide(c("Dietary energy supply used in the estimation of the prevalence of undernourishment (kcal/cap/day)",
                   "Average protein supply (g/cap/day) (3-year average)",
                   "Average supply of protein of animal origin (g/cap/day) (3-year average)",
                   "Average fat supply (g/cap/day) (3-year average)",
                   "Average dietary energy supply adequacy (percent) (3-year average)"),
                 c("dietary_energy_supply_kcal_cap_day", "protein_supply_g_cap_day", "animal_protein_supply_g_cap_day",
                   "fat_supply_g_cap_day", "dietary_energy_adequacy_pct"))
# supply-side dietary diversity: Shannon index and count of FBS food groups (aggregate items 2900+)
# food groups = FBS aggregate items 2905-2961, excluding the "Animal Products" total (2941)
grp <- fbs[Element == "Food supply (kcal/capita/day)" & `Item Code` >= 2905 & `Item Code` <= 2961 & `Item Code` != 2941 & Value > 0]
div <- grp[, { p <- Value / sum(Value); .(shannon_diversity_food_supply = -sum(p * log(p)),
                                           n_food_groups_supply_gt_10kcal = sum(Value > 10)) }, by = .(country, year)]
dp <- merge(dp_fs, div, by = c("country", "year"), all = TRUE)
save_table(full_grid(dp), out_cons, "dietary_patterns_national",
           list(dimension = "Consumer behavior", category = "Dietary patterns", level = "national",
                source = "FAOSTAT FS and Food Balances (FBS 2010-; FBS historic for 2000-2009)"))

#==============================================================================
# FOOD SYSTEM OUTCOMES
#==============================================================================

## Food security status --------------------------------------------------------
fss_nat <- merge(
  wb_wide(c("SN.ITK.DEFC.ZS", "SN.ITK.MSFI.ZS", "SN.ITK.SVFI.ZS"),
          c("prevalence_undernourishment_pct", "fies_moderate_severe_pct", "fies_severe_pct")),
  fs_wide("Per capita food supply variability (kcal/cap/day)", "food_supply_variability_kcal_cap"),
  by = c("country", "year"), all = TRUE)
save_table(full_grid(fss_nat), out_outc, "food_security_status_national",
           list(dimension = "Food system outcomes", category = "Food security status", level = "national",
                source = "FAO SOFI via World Bank WDI; FAOSTAT FS"))
# Mali: Cadre Harmonise phases (cercle level), current analyses, annual max and mean
fss_ml <- ch[, .(ch_phase_class_max = max(phase_class, na.rm = TRUE),
                 pct_pop_phase3plus_max = max(100 * phase35 / population, na.rm = TRUE),
                 pct_pop_phase3plus_mean = mean(100 * phase35 / population, na.rm = TRUE),
                 pop_phase3plus_max = max(phase35, na.rm = TRUE)), by = .(year, admin2)][, country := "MLI"]
# Mozambique: IPC (districts = admin2), current analyses, matched to UNHCR names
ipc <- fread(ipc_file)
setnames(ipc, make.names(names(ipc)))
ipc <- ipc[Validity.period == "current" & Phase %in% c("all", "3+")]
ipc[, year := as.integer(substr(From, 1, 4))]
ipcw <- dcast(ipc, Level.1 + Area + Date.of.analysis + year ~ Phase, value.var = "Number", fun.aggregate = sum)
setnames(ipcw, c("all", "3+"), c("pop_analysed", "pop_phase3plus"))
# district keys: drop "Cidade de", "Distrito (Municipal) de", " city"; fix spelling variants
moz_key <- function(x) {
  k <- norm_name(x)
  k <- sub("^(cidadede|cidadeda|distritomunicipal|distritomunicpal|distritode)", "", k)
  k <- sub("city$", "", k)
  alias <- c(zumbu = "zumbo", mandlakaze = "mandlakazi", kamaxaquene = "kamaxaqueni",
             kamubukuana = "kamubukwana", kamubukuane = "kamubukwana", kanlamankulo = "nhlamankulo",
             kamfumo = "kampfumo", magoe = "magoe")
  ifelse(k %in% names(alias), alias[k], k)
}
moz_names <- adm2[country == "MOZ", .(admin2, key = moz_key(admin2))]
ipcw[, key := moz_key(Area)]
ipcw <- merge(ipcw, moz_names, by = "key")           # IDP / host-community groups do not match and are dropped
fss_mz <- ipcw[year %in% years, .(ch_phase_class_max = NA_real_,
                                  pct_pop_phase3plus_max = max(100 * pop_phase3plus / pop_analysed, na.rm = TRUE),
                                  pct_pop_phase3plus_mean = mean(100 * pop_phase3plus / pop_analysed, na.rm = TRUE),
                                  pop_phase3plus_max = max(pop_phase3plus, na.rm = TRUE)), by = .(year, admin2)][, country := "MOZ"]

fss_mz$pct_pop_phase3plus_max[which(fss_mz$pct_pop_phase3plus_max==-Inf)]<-NaN
fss_mz$pct_pop_phase3plus_mean[which(fss_mz$pct_pop_phase3plus_mean==-Inf)]<-NaN
fss_sub <- rbind(fss_ml, fss_mz, use.names = TRUE)
fss_sub <- fss_sub[, lapply(.SD, function(v) fifelse(is.infinite(v) | is.nan(v), NA_real_, v)), by = .(country, year, admin2)]
setnames(fss_sub, "ch_phase_class_max", "ch_area_phase_max")
save_table(fss_sub[order(country, admin2, year)], out_outc, "food_security_status_admin2_ipc_ch",
           list(dimension = "Food system outcomes", category = "Food security status", level = "admin2 (MLI: CH cercle; MOZ: IPC district)",
                source = "Cadre Harmonise (Mali) and IPC (Mozambique) via HDX; current analyses"))

## Nutrition outcomes (national) ----------------------------------------------
nut <- merge(
  wb_wide(c("SH.STA.STNT.ZS", "SH.STA.WAST.ZS", "SH.STA.MALN.ZS", "SH.STA.OWGH.ZS", "SH.ANM.CHLD.ZS", "SH.ANM.ALLW.ZS"),
          c("stunting_u5_pct", "wasting_u5_pct", "underweight_u5_pct", "overweight_u5_pct",
            "anaemia_children_6_59m_pct", "anaemia_women_15_49_pct")),
  fs_wide("Prevalence of low birthweight (percent)", "low_birthweight_pct"), by = c("country", "year"), all = TRUE)
save_table(full_grid(nut), out_outc, "nutrition_outcomes_national",
           list(dimension = "Food system outcomes", category = "Nutrition outcomes", level = "national",
                source = "UNICEF/WHO/World Bank JME and WHO anaemia estimates via World Bank WDI; FAOSTAT FS"))

## Livelihoods and income (national) ------------------------------------------
liv <- wb_wide(c("SI.POV.DDAY", "SI.POV.LMIC", "SI.POV.NAHC", "SI.POV.GINI", "NY.GNP.PCAP.PP.CD",
                 "SL.UEM.TOTL.ZS", "SL.AGR.EMPL.ZS", "SL.EMP.VULN.ZS", "SL.EMP.SELF.ZS"),
               c("poverty_headcount_3usd_pct", "poverty_headcount_4_20usd_pct", "poverty_headcount_national_pct",
                 "gini_index", "gni_per_capita_ppp", "unemployment_pct", "employment_agriculture_pct",
                 "vulnerable_employment_pct", "self_employed_pct"))
save_table(full_grid(liv), out_outc, "livelihoods_income_national",
           list(dimension = "Food system outcomes", category = "Livelihoods and income", level = "national",
                source = "World Bank WDI (PIP poverty, ILO modelled estimates)"))

## Environmental outcomes (national) ------------------------------------------
env <- wb_wide(c("ER.H2O.FWAG.ZS", "ER.H2O.FWTL.K3", "ER.H2O.FWST.ZS", "ER.H2O.INTR.PC", "AG.LND.FRST.ZS",
                 "EN.GHG.ALL.MT.CE.AR5", "EN.GHG.ALL.LU.MT.CE.AR5", "EN.GHG.CH4.AG.MT.CE.AR5",
                 "EN.GHG.N2O.AG.MT.CE.AR5", "AG.CON.FERT.ZS", "AG.LND.AGRI.ZS", "EN.ATM.PM25.MC.M3"),
               c("agri_water_withdrawal_pct_total", "freshwater_withdrawal_bn_m3", "water_stress_pct",
                 "renewable_water_per_capita_m3", "forest_area_pct_land", "ghg_total_excl_lulucf_mtco2e",
                 "ghg_lulucf_mtco2e", "ch4_agriculture_mtco2e", "n2o_agriculture_mtco2e",
                 "fertilizer_kg_per_ha_arable", "agricultural_land_pct", "pm25_annual_mean_ugm3"))
save_table(full_grid(env), out_outc, "environmental_outcomes_national",
           list(dimension = "Food system outcomes", category = "Environmental outcomes", level = "national",
                source = "World Bank WDI (FAO AQUASTAT, FRA, EDGAR/UNFCCC, FAOSTAT)"))

## Health outcomes: diet-related NCDs (national) -------------------------------
hlth <- merge(
  who_wide(c("NCD_BMI_30A", "NCD_DIABETES_PREVALENCE_AGESTD", "NCD_HYP_PREVALENCE_A", "NCDMORT3070"),
           c("obesity_adults_agestd_pct", "diabetes_agestd_pct", "hypertension_30_79_agestd_pct", "ncd_mortality_prob_30_70_pct"),
           age_filter = c("AGEGROUP_YEARS18-PLUS", "AGEGROUP_YEARS30-69")),
  who_wide("NCD_BMI_PLUS2C", "obesity_5_19y_pct", age_filter = "AGEGROUP_YEARS05-19"),
  by = c("country", "year"), all = TRUE)
save_table(full_grid(hlth), out_outc, "health_outcomes_ncd_national",
           list(dimension = "Food system outcomes", category = "Health outcomes", level = "national",
                source = "WHO Global Health Observatory (NCD-RisC estimates, GHE)"))

## Supplement: DHS regional (admin1) values for practices and nutrition -------
dhs_reg <- dhs[level == "Region" & (is.na(by_variable) | by_variable == "\"\"") & year %in% years,
               .(country = iso_of[country], year, admin1 = gsub("^\\.+", "", region), indicator_id, indicator, value)]
fwrite(dhs_reg, file.path(out_outc, "supplement_dhs_admin1_nutrition_practices.csv"))

###############################################################################
# 3. COMBINED LONG TABLE
###############################################################################
long <- rbindlist(lapply(names(processed), function(nm) {
  p <- processed[[nm]]; d <- as.data.table(p$data)
  if (!"admin2" %in% names(d)) d[, admin2 := NA_character_]
  vars <- setdiff(names(d)[sapply(d, is.numeric)], c("year", "area_km2", "population_count"))
  m <- melt(d, id.vars = c("country", "year", "admin2"), measure.vars = vars, variable.name = "variable",
            value.name = "value", variable.factor = FALSE)
  m[, `:=`(dimension = p$meta$dimension, category = p$meta$category, level = p$meta$level,
           source = p$meta$source, table = p$file)]
  m[!is.na(value)]
}), fill = TRUE)
fwrite(long[, .(country, year, admin2, dimension, category, variable, value, level, source, table)],
       file.path(base_dir, "food_env_consumer_outcomes_long.csv"))
message("Done. ", nrow(long), " non-missing values in the combined table.")

###############################################################################
# 4. DATA EXTRACTION LOG
# Descriptions are written here; coverage (countries, years, number of admin2
# units) is computed from the processed tables so the log stays in sync.
###############################################################################
log_meta <- tribble(
  ~table, ~indicator, ~capacity, ~description, ~status, ~notes,
  "food_availability_osm_outlets_admin2", "Food availability", "Absorptive",
  "Number of mapped food outlets (shops selling food: supermarkets, convenience/general stores, kiosks, greengrocers, butchers, bakeries, etc.) and marketplaces per admin2 unit on 1 January of each year; density per 100 km2 and per 10,000 inhabitants.",
  "Processed (proxy)", "OSM history starts in 2008; very few outlets were mapped in these countries before the 2010s. Completeness varies strongly in space and time: increases partly reflect mapping effort, not only new outlets. Use for relative/within-unit comparison with care.",
  "market_structure_osm_admin2", "Market structure", "Transformative",
  "Formal outlets (supermarket, department store, mall, wholesale, convenience) vs traditional/informal outlets (marketplaces, kiosks, general stores, specialised food shops) mapped in OSM; share of formal outlets in %.",
  "Processed (proxy)", "No survey-based measure of formal/informal retail exists for the three countries; proxy from OSM tags with the same completeness caveat as food availability.",
  "food_prices_wfp_staples_admin2", "Food prices", "Absorptive",
  "Annual mean of monthly retail prices (local currency per kg) of the main staples, per admin2 unit (WFP markets located in UNHCR admin2 units by coordinates); number of observations and markets.",
  "Processed", "Mali: millet, sorghum, maize, local and imported rice, cowpea (niebe). Mozambique: white maize, imported rice, butter beans, cowpeas, local wheat flour. No WFP price series for the Solomon Islands. Only admin2 units with markets have values.",
  "food_prices_national", "Food prices", "Absorptive",
  "Food and general consumer price indices (2015 = 100), food price inflation (annual mean and intra-annual SD of monthly year-on-year inflation), and relative food price index (food CPI / general CPI).",
  "Processed", "National only. Solomon Islands price information is limited to these indices.",
  "food_affordability_national", "Food affordability", "Adaptive",
  "Cost of a healthy diet (PPP $ and local currency per person per day), share and number of people unable to afford it; cost of energy-sufficient and nutrient-adequate diets (2021 only).",
  "Processed (partial)", "Food Prices for Nutrition 5.0 publishes Mali and Mozambique only: no estimate for the Solomon Islands. No series before 2017 (Food Prices for Nutrition starts in 2017).",
  "food_safety_quality_national", "Food safety and quality", "Transformative",
  "IHR State Party self-assessment (SPAR) food-safety capacity score (%), and WASH conditions relevant to food safety (basic/safely-managed drinking water and sanitation, % of population).",
  "Processed (proxy, partial)", "No time series of contamination incidents exist for these countries. SPAR food-safety capacity is available for a few years only. Safely managed water is not estimated for Mali and the Solomon Islands.",
  "food_preferences_norms_national", "Food preferences and norms", "Transformative",
  "Share of dietary energy from cereals, roots and tubers; share of dietary energy from animal products; imports as % of domestic food supply quantity (FBS).",
  "Processed (proxy, partial)", "Cultural norms need household/ethnographic surveys; supply-based proxies used. Mali is not covered by FAOSTAT Food Balances (2010-) nor by the FS composition items. 2000-2009 values come from the historic Food Balances (old methodology): expect a level break at 2010.",
  "nutrition_knowledge_practices_national", "Nutrition knowledge and practices", "Adaptive",
  "Infant and young child feeding practices: exclusive breastfeeding <6 months, minimum dietary diversity and minimum meal frequency for children 6-23 months, households using iodized salt.",
  "Processed (sparse)", "Survey-year values only (DHS and WDI survey rounds since 2000). DHS Solomon Islands 2015 is not served by the DHS API. Regional (admin1) DHS values are in supplement_dhs_admin1_nutrition_practices.csv.",
  "coping_purchasing_power_national", "Coping strategies, including purchasing power", "Absorptive",
  "Purchasing power: GDP per capita (PPP, constant 2021 $), household final consumption per capita (constant 2015 US$), CPI inflation.",
  "Processed", "National only.",
  "coping_strategies_mali_admin2_ch", "Coping strategies, including purchasing power", "Absorptive",
  "Household coping from Cadre Harmonise analyses: % households in rCSI phase 3, % using livelihood stress strategies, % using crisis or emergency livelihood strategies (annual mean of current-period rounds).",
  "Processed (Mali only, partial years)", "Admin2 = CH 'cercle' (51 units), which differs from the UNHCR admin2 units (160) used elsewhere for Mali. Coping indicators (rCSI, livelihood coping) are only reported in the 2021 and 2023 rounds of the consolidated file; phases are available for all CH rounds in the file (see food security status). No equivalent public series at admin2 for Mozambique or the Solomon Islands.",
  "dietary_patterns_national", "Dietary patterns", "Absorptive, adaptive",
  "Dietary energy supply, energy adequacy, protein, animal protein and fat supply; supply-side dietary diversity (Shannon index of kcal across 21 FBS food groups, number of groups > 10 kcal/cap/day).",
  "Processed (partial)", "Mali only has energy supply and adequacy (no FBS 2010-). Supply-based, not intake-based, diversity. 2000-2009 from the historic Food Balances (old methodology).",
  "food_security_status_national", "Food security status", "Absorptive",
  "Prevalence of undernourishment, FIES moderate-or-severe and severe food insecurity (3-year averages), per capita food supply variability.",
  "Processed (partial)", "FIES is only published for Mali.",
  "food_security_status_admin2_ipc_ch", "Food security status", "Absorptive",
  "Share and number of people in IPC/CH phase 3+ (crisis or worse), annual maximum and mean of current-period analyses; maximum area phase (Mali).",
  "Processed (partial)", "Mali: Cadre Harmonise at cercle level (51 units), all rounds in the consolidated file. Mozambique: IPC district analyses (2021-2025) matched to UNHCR district names; IDP / host-community analysis groups dropped. No IPC/CH for the Solomon Islands.",
  "nutrition_outcomes_national", "Nutrition outcomes", "Adaptive",
  "Stunting, wasting, underweight and overweight in children under 5; anaemia in children 6-59 months and in women 15-49; low birthweight.",
  "Processed (partial)", "Survey-based child anthropometry: sparse years for Mozambique and the Solomon Islands. Regional DHS values in the supplement file.",
  "livelihoods_income_national", "Livelihoods and income (economic outcomes)", "Adaptive",
  "Poverty headcount (international lines and national), Gini, GNI per capita (PPP), unemployment, employment in agriculture, vulnerable and self-employment (% of employment).",
  "Processed (partial)", "Poverty and Gini only in survey years; few poverty estimates for the Solomon Islands. Employment shares are ILO modelled estimates.",
  "environmental_outcomes_national", "Environmental outcomes", "Transformative",
  "Agricultural water withdrawal, total withdrawal, water stress, renewable water per capita, forest cover, GHG emissions (total excl. LULUCF, LULUCF, agricultural CH4 and N2O), fertilizer use, agricultural land share, PM2.5.",
  "Processed", "National only. Admin2 forest loss already exists (GEE/hansen_forest_loss.csv) but on different admin2 units.",
  "health_outcomes_ncd_national", "Health outcomes", "Transformative",
  "Age-standardized prevalence of adult obesity, diabetes and hypertension; probability of dying aged 30-70 from NCDs; obesity in children and adolescents 5-19 years.",
  "Processed", "Modelled estimates (NCD-RisC / WHO GHE), from 2000 to 2022/2024 depending on the indicator.")

cover <- rbindlist(lapply(names(processed), function(nm) {
  d <- as.data.table(processed[[nm]]$data)
  vars <- setdiff(names(d)[sapply(d, is.numeric)], c("year", "area_km2", "population_count"))
  d[, has := rowSums(!is.na(.SD)) > 0, .SDcols = vars]
  cv <- d[has == TRUE, .(yrs = if (.N) paste0(min(year), "-", max(year)) else "",
                         n_adm2 = if ("admin2" %in% names(d)) uniqueN(admin2) else NA_integer_), by = country]
  cov_txt <- paste(sapply(isos, function(i) {
    r <- cv[country == i]
    if (!nrow(r)) return(paste0(i, ": no data"))
    paste0(i, ": ", r$yrs, if (!is.na(r$n_adm2)) paste0(" (", r$n_adm2, " admin2)") else "")
  }), collapse = "; ")
  data.table(table = nm, dimension = processed[[nm]]$meta$dimension, spatial_level = processed[[nm]]$meta$level,
             variables = paste(vars, collapse = ", "), source = processed[[nm]]$meta$source,
             coverage = cov_txt, output_file = processed[[nm]]$file)
}))
extraction_log <- merge(as.data.table(log_meta), cover, by = "table", sort = FALSE)
extraction_log[, extraction_date := as.character(Sys.Date())]
extraction_log[, script := "Data_extraction_processing/Extract_data_food_env_consumer_outcomes_try2.R"]
setcolorder(extraction_log, c("dimension", "indicator", "capacity", "description", "variables", "source",
                              "spatial_level", "coverage", "status", "notes", "output_file", "script", "extraction_date"))
extraction_log[, table := NULL]
write_xlsx(list(extraction_log = extraction_log), file.path(base_dir, "Data_extraction_log_food_env_consumer_outcomes_2000-2025.xlsx"))
message("Extraction log written.")
