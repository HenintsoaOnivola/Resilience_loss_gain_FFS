###############################################################################
# Resilience loss and gain in frontier food systems
# Data extraction -  part 1:
#   * External drivers
#   * Supply chain
# # Countries: Mali (MLI), Mozambique (MOZ), Solomon Islands (SLB) - 2000 to 2025
#         
# outputs go to ../Data Collected 2000-2025/ 
# 
# Inputs needed: the admin2 boundaries
# (../admin2_boundaries)
#
#
# Structure of the script follows extraction order according to Table 1 from Minoarivelo et al. 2025
#
#  by H.O. Minoarivelo (30/11/2026)
###############################################################################


library(httr2)
library(arrow)
library(dplyr)
library(openxlsx)
library(writexl)
library(scales)
library(sf)
library(terra)
library(raster)
library(stringr)
library(readxl)
library(pracma)
library(ggplot2)
library(tibble)
library(lubridate)
library (data.table)


library (exactextractr)
setwd(dirname(rstudioapi::getSourceEditorContext()$path))

###################################
###extract yearly climate hazards 
####################################

#extract cyclones
####################################################
all_codes <- c('MLI','MOZ','SLB')
all_country_names <- c('Mali','Mozambique','Solomon Islands')

source('./Cyclone_intensity_codes/calculate_weighted_cyclone_intensity.R')

# Create list to store results for each country
all_monthly_results <- list()

##Instead of just using the maximum wind speed, we now:
##Consider EVERY point of the cyclone track that comes within 111km
##Calculate a weighted intensity (wind_speed/distance) for each of these points
##Sum all these intensities to get the total impact
##This means:
##A cyclone that stays near an admin boundary longer will have more impact
##Both strong winds and proximity are considered for each point
##The total intensity reflects the cumulative impact of the entire cyclone passage
line_cyc_all <- st_read('./Cyclone_intensity_codes/IBTrACS.since1980.list.v04r01.lines/IBTrACS.since1980.list.v04r01.lines.shp')

big_df <- data.table(
  country=character(),
  admin2=character(),
  year=numeric(),
  quarter=numeric(),
  cyclone_intensity=numeric())


for (code in all_codes) {
  print(paste("\n=== Processing country:", code, "==="))
  
  # Read cyclone line data
  print("Reading cyclone data...")
  
  # Filter cyclones from 2000 onwards
  all_dates_line <- sapply(str_split(line_cyc_all$ISO_TIME," "),FUN=function(x) x[1])
  all_years_line <- as.numeric(sapply(str_split(all_dates_line,"-"),FUN=function(x) x[1]))
  line_cyc <- line_cyc_all[which(all_years_line>=1999),]
  
  # Read country boundary
  print("Reading country boundaries...")
  the_bound <- st_read(paste0('../admin2_boundaries/',code,'_polbnd_adm2_a_unhcr.geojson'))
  the_ext <- extent(the_bound)
  broad_ext <- c(the_ext[1]-2,the_ext[2]+2,the_ext[3]-2,the_ext[4]+2)
  
  # Filter cyclones within geographic space of the country
  country_cyc <- line_cyc[which(line_cyc$LON<=broad_ext[2] & line_cyc$LON>=broad_ext[1]
                                & line_cyc$LAT<=broad_ext[4] & line_cyc$LAT>=broad_ext[3]),]
  
  print(paste("Number of cyclones in country extent:", nrow(country_cyc)))
  
  if (nrow(country_cyc)==0){
    print("No cyclones found for this country")
    next
  }
  
  # Read admin2 boundaries
  the_bound2 <- the_bound
  
  # Prepare cyclone data
  country_cyc_close <- country_cyc[which(!country_cyc$NAME %in% c('UNNAMED','')),]
  country_cyc_close <- country_cyc_close[which(country_cyc_close$SID!='NA'),]
  
  # Process wind speed
  all_wind_index <- grep('WIND',names(country_cyc_close))
  speed_matrix <- (country_cyc_close[,all_wind_index] %>% as.data.frame)[,1:length(all_wind_index)]
  country_cyc_close$wind_speed <- apply(speed_matrix,1,FUN=function(x) max(x,na.rm=T))
  country_cyc_close$wind_speed[which(country_cyc_close$wind_speed==-Inf)]<-NA
  country_cyc_close <- country_cyc_close[which(country_cyc_close$wind_speed>=34),]
  
  print(paste("Number of cyclones after wind speed filtering for", code, ":", 
              length(unique(country_cyc_close$SID))))
  
  # Add month and year information
  country_cyc_close$month <- month(as.Date(country_cyc_close$ISO_TIME))
  country_cyc_close$year <- year(as.Date(country_cyc_close$ISO_TIME))
  
  # Transform to projected CRS
  the_bound2 <- st_transform(the_bound2, 3857)
  
  # Initialize monthly results dataframe for this country
  monthly_intensity_results <- data.frame(
    country = code,
    admin_level = rep(the_bound2$gis_name, times = length(unique(country_cyc_close$year)) * 12),
    year = rep(sort(unique(country_cyc_close$year)), each = nrow(the_bound2) * 12),
    month = rep(rep(1:12, each = nrow(the_bound2)), times = length(unique(country_cyc_close$year))),
    total_weighted_cyclone_intensity = 0
  )
  
  # Process each cyclone
  for (cyc in unique(country_cyc_close$SID)) {
    print(paste("\nProcessing cyclone:", cyc))
    the_data <- country_cyc_close[which(country_cyc_close$SID==cyc),]
    
    # Convert cyclone data to sf object and transform
    cyc_sf <- st_as_sf(the_data, coords = c("LON", "LAT"), crs = 4326)
    cyc_sf <- st_transform(cyc_sf, 3857)
    
    # Calculate intensities for each admin level and month
    for (i in 1:nrow(the_bound2)) {
      for (current_year in unique(the_data$year)) {
        for (current_month in unique(the_data$month)) {
          cyc_month_data <- cyc_sf[cyc_sf$year == current_year & cyc_sf$month == current_month, ]
          
          if (nrow(cyc_month_data) > 0) {
            weighted_intensity <- calculate_weighted_cyclone_intensity(
              cyclone_data = cyc_month_data, 
              admin_boundary = the_bound2[i, ]
            )
            
            # Update monthly results
            idx <- which(
              monthly_intensity_results$country == code &
                monthly_intensity_results$admin_level == the_bound2$gis_name[i] & 
                monthly_intensity_results$year == current_year & 
                monthly_intensity_results$month == current_month
            )
            
            if(length(idx) > 0) {
              monthly_intensity_results$total_weighted_cyclone_intensity[idx] <- 
                monthly_intensity_results$total_weighted_cyclone_intensity[idx] + weighted_intensity
            }
          }
        }
      }
    }
  }

  #compute the cyclone intensity as a sum of all intensity over the past 12 months at a quarterly level
  cyc<-data.table(monthly_intensity_results)
  setnames(cyc, c("admin_level", "total_weighted_cyclone_intensity"), c("admin2", "intensity"))
  cyc[, t := year * 12 + (month - 1)]
  grid <- CJ(country = unique(cyc$country), admin2 = unique(cyc$admin2),
             t = seq(min(cyc$t), max(cyc$t)))
  cyc <- merge(grid, cyc[, .(country, admin2, t, intensity)], by = c("country", "admin2", "t"), all.x = TRUE)
  cyc[is.na(intensity), intensity := 0]
  setorder(cyc, country, admin2, t)
  
  # rolling sum over the current month and the 11 previous months
  cyc[, intensity_12m := frollsum(intensity, n = 12, align = "right"), by = .(country, admin2)]
  
  # keep the last month of each quarter (Mar, Jun, Sep, Dec)
  cyc[, `:=`(year = t %/% 12, month = t %% 12 + 1)]
  quarterly <- cyc[month %in% c(3, 6, 9, 12),
                   .(country, admin2, year, quarter = month / 3, cyclone_intensity = intensity_12m)]
  quarterly <- quarterly[!is.na(cyclone_intensity)]  
  
  quarterly<-quarterly[quarterly$year>=2000,]
  big_df<-rbind(big_df,quarterly)
  
  
}
dir.create('../Data Collected 2000-2025/Climate_env_2_processed/', recursive = TRUE, showWarnings = FALSE)
write.csv(big_df, '../Data Collected 2000-2025/Climate_env_2_processed/cyclone.csv', row.names = FALSE)


#extract wildfire (the main code is from GEE, here we only format the output)
####################################################
library(data.table)
raw_dir <- "../Data Collected 2000-2025/Climate_env_2_raw"
out_dir <- "../Data Collected 2000-2025/Climate_env_2_processed"

wf <- rbindlist(lapply(c("MLI", "MOZ", "SLB"), function(iso)
  fread(file.path(raw_dir, sprintf("modis_burned_area_%s.csv", iso)), encoding = "UTF-8")))
wf[, `:=`(admin2 = sub("^[A-Z]{3}_", "", unit_id), date = as.IDate(date))]
wf[, `:=`(year = year(date), month = month(date))]

# one row per admin2 and month, one column per indicator.
# GAUL has two polygons named "Manhica" (MOZ): their burned km2 are added;
# their % are averaged (approximation, as the two polygons' areas are not in the export)
km2 <- dcast(wf[indicator == "MODIS_BURNED_AREA_KM2"], country_iso3 + admin2 + year + month ~ .,
             value.var = "value", fun.aggregate = sum)
pct <- dcast(wf[indicator == "MODIS_BURNED_AREA_PCT"], country_iso3 + admin2 + year + month ~ .,
             value.var = "value", fun.aggregate = mean)
setnames(km2, ".", "burned_area_km2"); setnames(pct, ".", "burned_area_pct")
wildfire <- merge(km2, pct, by = c("country_iso3", "admin2", "year", "month"))
setnames(wildfire, "country_iso3", "country")
setorder(wildfire,country,year,month,admin2,burned_area_km2,burned_area_pct)
fwrite(wildfire, file.path(out_dir, "wildfire.csv"))


all_codes <- c('MLI','MOZ','SLB')
big_df <- data.table(
  country=character(),
  admin2=character(),
  year=numeric(),
  month=numeric(),
  wildfire=numeric())
for (code in all_codes){
  the_data<- read.csv(paste0('../Data Collected/Climate_env_2_raw/modis_burned_area_',code,'.csv'))
  the_data<-the_data[,c('country_iso3','unit_id','date','value')]
  the_data$month<-as.numeric(format(as.Date(the_data$date), "%m"))
  the_data$year<-as.numeric(format(as.Date(the_data$date), "%Y"))
  the_data<-the_data[,c('country_iso3','unit_id','year','month','value')]
  names(the_data)<-c('country','admin2','year','month','wildfire')
  big_df<-rbind(big_df,as.data.table(the_data))
}
dir.create('../Data Collected 2000-2025/Climate_env_2_processed/', recursive = TRUE, showWarnings = FALSE)
write.csv(big_df, '../Data Collected 2000-2025/Climate_env_2_processed/wildfire.csv', row.names = FALSE)

##################################################
#drought##############################
##############################
library(ecmwfr)
library(terra)
library(sf)
library(data.table)

# ---- paths (project folder = first folder above this script containing "Data Collected")
invisible(tryCatch(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), error = function(e) NULL))
proj_dir <- normalizePath(".")
while (!dir.exists(file.path(proj_dir, "Data Collected 2000-2025")) && dirname(proj_dir) != proj_dir) proj_dir <- dirname(proj_dir)
dc        <- file.path(proj_dir, "Data Collected 2000-2025")
raw_dir   <- file.path(dc, "Climate_env_2_raw/raw_spei_era5_drought")
out_file  <- file.path(dc, "Climate_env_2_processed", "spei3_drought_monthly_admin2.csv")
bound_dir <- file.path(proj_dir, "admin2_boundaries")
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)

isos  <- c("MLI", "MOZ", "SLB")
years <- 2000:2025

# ---- 1. download, one file per year (skipped if already downloaded) -----------
# CDS personal access token: put it in .Renviron as CDS_KEY=... (or set it once with
# wf_set_key(key = "...")), and accept the dataset licence on the CDS website first.
if (nzchar(Sys.getenv("CDS_KEY"))) wf_set_key(key = Sys.getenv("CDS_KEY"))

year_files <- function(y) list.files(file.path(raw_dir, y), pattern = "\\.nc$", full.names = TRUE)
year_months <- function(y) sum(vapply(year_files(y), function(f) nlyr(rast(f)), numeric(1)))  # monthly layers

for (y in years) {
  if (year_months(y) >= 12) next                     # year complete: skip
  target <- sprintf("spei3_era5_%d.download", y)
  req <- list(
    dataset_short_name  = "derived-drought-historical-monthly",
    variable            = "standardised_precipitation_evapotranspiration_index",
    accumulation_period = "3",
    version             = "1_0",
    product_type        = "reanalysis",
    dataset_type        = "consolidated_dataset",
    year                = as.character(y),
    month               = sprintf("%02d", 1:12),
    target              = target
  )
  message("Requesting ", y)
  f <- wf_request(request = req, path = raw_dir, time_out = 3 * 3600)
  # keep ALL monthly netCDF files of the year in raw_dir/<year>/
  ydir <- file.path(raw_dir, y); dir.create(ydir, showWarnings = FALSE)
  is_zip <- isTRUE(tryCatch(length(unzip(f, list = TRUE)$Name) > 0, error = function(e) FALSE))
  if (is_zip) {
    unzip(f, exdir = ydir, junkpaths = TRUE)
    file.remove(f)
  } else {
    file.rename(f, file.path(ydir, sprintf("spei3_era5_%d.nc", y)))   # single netCDF with all months
  }
  message(y, ": ", year_months(y), " month(s)")
}

# ---- 2. admin2 boundaries ------------------------------------------------------
sf_use_s2(FALSE)
bounds <- do.call(rbind, lapply(isos, function(iso) {
  b <- st_make_valid(st_read(file.path(bound_dir, paste0(iso, "_polbnd_adm2_a_unhcr.geojson")), quiet = TRUE))
  # st_make_valid can return geometry collections: keep only their polygon parts
  b <- st_cast(st_collection_extract(b, "POLYGON"), "MULTIPOLYGON")
  b <- aggregate(b[, "gis_name"], by = list(gis_name = b$gis_name), FUN = function(x) x[1])[, "gis_name"]
  st_sf(country = iso, admin2 = b$gis_name, geometry = st_geometry(b))
}))
bounds$id <- seq_len(nrow(bounds))
v <- vect(bounds)


# ---- 4. drought intensity per admin2 and month --------------------------------
# spei3_neg_mean   : mean of the NEGATIVE SPEI-3 values in the unit (cells with SPEI >= 0
#                    are left out); 0 when no cell of the unit is below 0 (no drought)
# share_area_neg   : share of the unit's area (0-1) with SPEI-3 < 0, to read the mean with
#                    (e.g. -1.8 over 5% of the unit is not the same as -1.8 over 90%)
# Cells are weighted by the share of the unit they cover (exact = TRUE), so small units
# that only touch a few 0.25 deg cells are handled properly.

read_month_files <- function(fs) {
  rs <- lapply(fs, function(f) {
    r <- rast(f)
    d <- as.Date(time(r))
    if (all(is.na(d))) {                          # no time in the file: use YYYYMM from its name
      ym <- regmatches(basename(f), regexpr("(19|20)[0-9]{2}(0[1-9]|1[0-2])", basename(f)))
      if (!length(ym)) stop("No time information in ", basename(f))
      d <- as.Date(paste0(ym, "01"), "%Y%m%d")
    }
    time(r) <- d
    r
  })
  r <- rast(rs)
  r[[order(time(r))]]
}

extract_year <- function(fs) {
  r <- read_month_files(fs)
  if (is.na(crs(r)) || crs(r) == "") crs(r) <- "EPSG:4326"
  if (ext(r)$xmax > 180) r <- rotate(r)          # 0-360 -> -180-180 longitudes
  dates <- time(r)
  r <- crop(r, ext(v) + 1)
  
  r_neg  <- ifel(r < 0, r, NA)                   # negative values only
  r_dry  <- ifel(is.na(r), NA, r < 0)            # 1 = SPEI < 0, 0 = SPEI >= 0, NA = no data
  
  weighted_mean <- function(x, polys) as.matrix(terra::extract(x, polys, fun = mean, na.rm = TRUE,
                                                               exact = TRUE, ID = FALSE))
  neg   <- weighted_mean(r_neg, v)
  share <- weighted_mean(r_dry, v)
  n_cells <- terra::extract(r[[1]], v, fun = function(x, ...) sum(!is.na(x)), touches = TRUE, ID = FALSE)[, 1]
  
  # units without any land cell (tiny islands): use land cells within 0.5 deg of the unit
  miss <- which(rowSums(!is.na(share)) == 0)
  if (length(miss)) {
    vb <- buffer(v[miss], width = 0.5 * 111320)
    neg[miss, ]   <- weighted_mean(r_neg, vb)
    share[miss, ] <- weighted_mean(r_dry, vb)
    n_cells[miss] <- 0
  }
  # units with data but no negative cell in the month -> no drought -> 0
  neg[is.na(neg) & !is.na(share)] <- 0
  
  data.table(id = rep(bounds$id, ncol(neg)), date = rep(as.Date(dates), each = nrow(neg)),
             spei3_neg_mean = as.vector(neg), share_area_neg = as.vector(share),
             n_cells = rep(n_cells, ncol(neg)))
}

yrs_ok <- years[vapply(years, function(y) length(year_files(y)) > 0, logical(1))]
spei <- rbindlist(lapply(yrs_ok, function(y) {
  fs <- year_files(y)
  message("Extracting ", y, " (", length(fs), " file(s))")
  extract_year(fs)
}))
spei <- merge(spei, as.data.table(st_drop_geometry(bounds))[, .(id, country, admin2)], by = "id")
spei[, `:=`(year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m")))]
spei <- spei[year %in% years, .(country, admin2, year, month, spei3 = round(spei3_neg_mean, 4), n_cells)]
setorder(spei, country, admin2, year, month)

dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
fwrite(spei, out_file)
message("Saved ", nrow(spei), " rows: ", out_file)
print(spei[, .(units = uniqueN(admin2), first = min(year * 100 + month), last = max(year * 100 + month),
               months = uniqueN(year * 100 + month), missing = sum(is.na(spei3))), by = country])

#############################
#flooding: use the flooding index from ccvi (only available from 2015 to 2025)
################################

#download the parquet file from CCVI website 

url      <- "https://climate-conflict.org/data/download/2025-4/ccvi-full-2025-4.zip"
dest_dir <- "../Data Collected/CCVI_2025"
zip_path <- file.path(dest_dir, "ccvi-full-latest.zip")
dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(zip_path)) {
  request(url) |>
    req_user_agent("R-ccvi-download") |>
    req_timeout(1800) |>                       # large file: allow 30 min
    req_retry(max_tries = 3) |>
    req_progress() |>
    req_perform(path = zip_path)
}

# --- Unzip ---
unzip(zip_path, exdir = dest_dir)

df_index <- read_parquet(paste0(dest_dir,'/index-full.parquet'))

hazards<-c('floods')
hazards_names<-paste0('CLI_current_',hazards,'_raw')
hazards_table<-df_index[,c(hazards_names,'year','lat','lon','quarter','pgid','iso3')]
the_table<-hazards_table[which(hazards_table$iso3 %in% c('MLI','MOZ','SLB')),]
the_table<-as.data.table(the_table)
the_table<-the_table[,c('iso3','lat','lon','year','quarter','CLI_current_floods_raw')]
names(the_table)<-c('iso3','lat','lon','year','quarter','flood')
fwrite(the_table, '../Data Collected/Climate_env_2_processed/flood_2015-2025.csv')


#####################################################
##compute heavy precipitation as the total monthly precipitation from CHIRPS (mm) averaged across admin2 unit. 
#the doanload was made through GEE, here we only format the table
#######################################
library(data.table)

in_file  <- "../Data Collected 2000-2025/Climate_env_2_raw/chirps_precipitation.csv"   
out_csv  <- "../Data Collected2000-2025/Climate_env_2_processed/precipitation.csv"

ch <- fread(in_file,encoding='UTF-8')

# Keep only monthly CHIRPS precipitation rows
ch <- ch[indicator == "CHIRPS_PRECIP_MM" & frequency == "monthly"]

# admin2 name = unit_id without the "ISO3_" prefix
ch[, admin2 := sub("^[A-Z]{3}_", "", unit_id)]

# Year and month from the date (first day of the month)
ch[, date  := as.IDate(date)]
ch[, year  := year(date)]
ch[, month := month(date)]

# One value per admin2-month (guards against duplicates after appending
# new exports; values are already monthly totals, so take the mean of
# any duplicated rows rather than summing them)
rain <- ch[, .(rainfall_total_mm = mean(value, na.rm = TRUE)),
           by = .(country_iso3, admin2, year, month)]

# Tiny negative values can appear from floating-point noise
rain[rainfall_total_mm < 0, rainfall_total_mm := 0]

setorder(rain, country_iso3, admin2, year, month)

# ---- Checks ----------------------------------------------------------
cat("Units per country:\n");  print(rain[, uniqueN(admin2), by = country_iso3])
cat("Period:", format(min(as.IDate(paste(rain$year, rain$month, 1, sep = "-")))),
    "to",      format(max(as.IDate(paste(rain$year, rain$month, 1, sep = "-")))), "\n")

# Missing admin2-months (should be none)
full <- CJ(admin_key = unique(paste(rain$country_iso3, rain$admin2, sep = "|")),
           ym = unique(rain$year * 100 + rain$month))
have <- rain[, .(admin_key = paste(country_iso3, admin2, sep = "|"),
                 ym = year * 100 + month)]
cat("Missing admin2-months:", nrow(fsetdiff(full, have)), "\n")

# ---- Save -------------------------------------------------------------
fwrite(rain, out_csv)

###############################################################################

##hot days: the average accross each admin2 unit of the number of days per months above the 90th percentile 
#of a baseline daily tmax (1981-2010) for that calendar month 
# The metric is computed from a gee file directly. Here, we only format the output to be compatible with others
############################################################
library(data.table)

in_file  <- "../Data Collected 2000-2025/Climate_env_2_raw/era5_hot_days_2000-01_2025-12.csv"
out_file <- "../Data Collected 2000-2025/Climate_env_2_processed/hot_days.csv"

hd <- fread(in_file, encoding = "UTF-8")
hd <- hd[indicator == "ERA5_HOT_DAYS_TMAX_P90" & frequency == "monthly"]

hd[, admin2 := sub("^[A-Z]{3}_", "", unit_id)]   # drop the "ISO3_" prefix
hd[, date   := as.IDate(date)]
hd[, `:=`(year = year(date), month = month(date))]

# GAUL 2015 has two features named "Manhica" (Mozambique), giving two rows
# per month for that name; they are averaged into one value here
dup <- hd[, .N, by = .(country_iso3, admin2, date)][N > 1, unique(admin2)]
if (length(dup)) message("Averaging duplicated admin2 names: ", paste(dup, collapse = ", "))

hot <- hd[, .(number_hot_days = mean(value, na.rm = TRUE)),
          by = .(country_iso3, admin2, year, month)]
setorder(hot, country_iso3, admin2, year, month)

fwrite(hot, out_file)
cat("Saved", nrow(hot), "rows to", out_file, "\n")


####################################################
###extract yearly conflict data 
################################################################
library (scales)
# --- Credentials (set once in R environment, then restart R) ---
Sys.setenv(ACLED_EMAIL='your acled email address goes here')
Sys.setenv(ACLED_PASSWORD='Your acled password goes here')

email    <- Sys.getenv("ACLED_EMAIL")
password <- Sys.getenv("ACLED_PASSWORD")

token_url <- "https://acleddata.com/oauth/token"
api_url   <- "https://acleddata.com/api/acled/read"
client    <- oauth_client("acled", token_url)    


# --- Fetch function with pagination ---
get_acled <- function(params, limit = 5000, max_pages = 500) {
  tok <- oauth_flow_password(client, username = email, password = password,
                             scope = "authenticated")       # fresh token each run
  pages  <- vector("list", max_pages)
  cursor <- NULL
  
  for (p in seq_len(max_pages)) {
    req <- request(api_url) |>
      req_url_query(`_format` = "json", !!!params, limit = limit) |>
      req_auth_bearer_token(tok$access_token) |>
      req_error(body = function(resp) resp_body_string(resp)) |>
      req_retry(max_tries = 3)
    if (!is.null(cursor)) req <- req_url_query(req, cursor = cursor)  # omit on first request
    
    resp <- req_perform(req)
    body <- resp_body_json(resp, simplifyVector = TRUE)
    dat  <- body$data
    if (is.null(dat) || NROW(dat) == 0) break
    
    pages[[p]] <- dat
    message("Batch ", p, ": ", NROW(dat), " events")
    
    # next cursor: in the JSON body (or the X-Next-Cursor header as a fallback)
    cursor <- body$next_cursor
    if (is.null(cursor)) cursor <- resp_header(resp, "X-Next-Cursor")
    if (is.null(cursor) || identical(cursor, "") || NROW(dat) < limit) break
  }
  bind_rows(pages)
}

countries<-c('Mozambique','Solomon Islands','Mali')
country_codes<-c('MOZ','SLB','MLI')
df <- data.frame(
  year=numeric(),
  month=numeric(),
  admin2=character(),
  normalized_fatality=numeric(),
  country=character())

for (c in countries){
  print (c)
  params <- list(
    country          = c,
    event_date       = "2000-01-01|2025-12-31",
    event_date_where = "BETWEEN",
    fields           = paste(c("iso","country", "event_date", "year", "event_type",
                               "sub_event_type", "latitude",
                               "longitude", "fatalities"),
                             collapse = "|")
  )
  acled_data<- get_acled(params)
  acled_data<-acled_data[acled_data$event_type!='Strategic developments',]
  
  ##process acled data to build the conflict intensity indicator per admin2
  acled_data$normalized_fatality<-scales::rescale(acled_data$fatalities,to=c(1,10))
  acled_data$month<-as.numeric(format(as.Date(acled_data$event_date),'%m'))
  acled_data<-acled_data[,c('year','month','latitude','longitude','normalized_fatality')]
  
  bound<-st_read(paste0('../admin2_boundaries/',country_codes[countries==c],'_polbnd_adm2_a_unhcr.geojson'))
  conflict_spatial<-st_as_sf(data.frame(lon=acled_data$longitude,lat=acled_data$latitude),coords=c('lon','lat'),crs=4326)
  conflict_spatial$normalized_fatality<-acled_data$normalized_fatality
  conflict_spatial$year<-acled_data$year
  conflict_spatial$month<-acled_data$month
  sf_use_s2(FALSE)
  conflict_spatial$admin2<-bound$gis_name[as.numeric(st_intersects(conflict_spatial,bound))]
  aggregated_data<-aggregate(normalized_fatality~year+month+admin2,data=conflict_spatial,FUN=sum)
  aggregated_data$country<-rep(country_codes[countries==c],nrow(aggregated_data))
  df<-rbind(df,aggregated_data)
  
}
setorder(df,country,year, month, admin2,normalized_fatality)
dir.create("../Data Collected 2000-2025/Conflict_Intensity_processed", recursive = TRUE, showWarnings = FALSE)
write_xlsx(df, '../Data Collected 2000-2025/Conflict_Intensity_processed/conflict_intensity_2000-2025.xlsx')

####################################################
###extract population data from WorldPop
################################################################

#download the data (also downloading the 2015 to 2020 to be compared with the new release 2025A which is available only from 2015)
all_iso <- c("MLI", "MOZ", "SLB")
yrs     <- 2000:2020

out_dir <- "../Data Collected 2000-2025/World_pop_data"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

options(timeout = 600)

base <- "https://data.worldpop.org/GIS/Population/Global_2000_2020_1km_UNadj"

# ---- 1. Download the rasters --------------------------------------------
failed <- character()
for (iso in all_iso) {
  for (y in yrs) {
    url  <- sprintf("%s/%d/%s/%s_ppp_%d_1km_Aggregated_UNadj.tif",
                    base, y, iso, tolower(iso), y)
    dest <- file.path(out_dir, basename(url))
    if (file.exists(dest)) next
    ok <- tryCatch(download.file(url, dest, mode = "wb", quiet = TRUE) == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) {
      if (file.exists(dest)) file.remove(dest)      # remove partial file
      failed <- c(failed, url)
      message("Failed: ", url)
    } else {
      message("Downloaded: ", basename(url))
    }
  }
}
if (length(failed)) message(length(failed), " downloads failed; re-run to retry.")

#######

#process the data at the subnational level.
#To make to new and the old dataset (constrained) comparable, adjust the old dataset (up to 2014) with a ratio estimated from comparing
#the overlapped 2015-2020 layers. The ration is calculated as the 

#the first step is to aggregate the old one (2000 to 2020) at admin2
big_df <- data.frame(
  year=numeric(),
  admin2=character(),
  population_count=numeric(),
  country=character())
for (code in all_iso){
  bound<-st_read(paste0('../admin2_boundaries/',code,'_polbnd_adm2_a_unhcr.geojson'))
  
  for (y in yrs){
    print(c(code,y))
    the_rast<-rast(paste0("../Data Collected 2000-2025/World_pop_data/",tolower(code),'_ppp_',y,'_1km_Aggregated_UNadj.tif'))
    sums <- exact_extract(the_rast, bound, fun = "sum")
    the_df<-bound
    the_df$year<-y
    the_df$population_count<-sums
    the_df$country<-code
    the_df<-st_drop_geometry(the_df)
    the_df<-the_df[,c('year','gis_name','population_count','country')]
    names(the_df)[2]<-'admin2'
    big_df<-rbind(big_df,the_df)
    
  }
}
old_ones<-big_df[big_df$year<2015,]
old_ones_ref<-big_df[big_df$year>=2015,]

###then, download and process the new ones (2015-2025)
yrs=2015:2025

options(timeout = 600)
base <- "https://data.worldpop.org/GIS/Population/Global_2015_2030/R2025A"

for (iso in all_iso){
  files <- sapply(yrs, function(y) {
    url  <- sprintf("%s/%d/%s/v1/1km_ua/constrained/%s_pop_%d_CN_1km_R2025A_UA_v1.tif",
                    base, y, iso, tolower(iso), y)
    dest <- file.path("../Data Collected/World_pop_data/", basename(url))
    if (!file.exists(dest)) {
      ok <- tryCatch(download.file(url, dest, mode = "wb", quiet = TRUE) == 0,
                     error = function(e) FALSE, warning = function(w) FALSE)
      if (!ok) { message("Failed: ", url); return(NA_character_) }
    }
    dest
  })
}
#process the data
big_df2 <- data.frame(
  year=numeric(),
  admin2=character(),
  population_count=numeric(),
  country=character())
for (code in all_iso){
  bound<-st_read(paste0('../admin2_boundaries/',code,'_polbnd_adm2_a_unhcr.geojson'))
  
  for (y in yrs){
    print(c(code,y))
    the_rast<-rast(paste0("../Data Collected/World_pop_data/",tolower(code),'_pop_',y,'_CN_1km_R2025A_UA_v1.tif'))
    sums <- exact_extract(the_rast, bound, fun = "sum")
    the_df<-bound
    the_df$year<-y
    the_df$population_count<-sums
    the_df$country<-code
    the_df<-st_drop_geometry(the_df)
    the_df<-the_df[,c('year','gis_name','population_count','country')]
    names(the_df)[2]<-'admin2'
    big_df2<-rbind(big_df2,the_df)
    
  }
}
#big_df2<-as.data.frame(read_excel('../Data Collected/Demographic_data_processed/population_count_2015-2025.xlsx'))
new_ones_ref<-big_df2[big_df2$year>=2015 & big_df2$year<=2020, ]

joint_df<-merge(old_ones_ref,new_ones_ref,  by = c("country", "admin2", "year"), all = TRUE)   # keep all rows of both
joint_df$ratio<-joint_df$population_count.y/joint_df$population_count.x
out <- aggregate(ratio ~ country + admin2 , data = joint_df, FUN = mean, na.rm = TRUE)                     
setorder(out,country,admin2,ratio)  
new_old_set<-merge(big_df,out,by=c('country','admin2'),all=TRUE)
new_old_set$population_count<-new_old_set$population_count*new_old_set$ratio
new_old_set<-new_old_set[,c('year','admin2','population_count','country')]
setorder(new_old_set,country,year,admin2,population_count)
new_old_set<-new_old_set[new_old_set$year<2015,]

big_set<-rbind(new_old_set,big_df2)

dir.create('../Data Collected 2000-2025/Demographic_data_processed', recursive = TRUE, showWarnings = FALSE)
write_xlsx(big_set, '../Data Collected 2000-2025/Demographic_data_processed/population_count_2000-2025.xlsx')



####################################################
###Internally displaced population
################################################################
dtm_data<-read.csv('../Data Collected/IDPs/dtm.csv')
dtm_data<-dtm_data[dtm_data$admin0Pcode %in% c('MLI','MOZ','SLB'),]
dtm_data<-dtm_data[,c('admin0Pcode','numPresentIdpInd','yearReportingDate','monthReportingDate')]
dtm_data<-dtm_data[which(dtm_data$yearReportingDate>1999 & dtm_data$yearReportingDate<2026),]
names(dtm_data)<-c('iso3','IDP_number','year','month')
dir.create('../Data Collected 2000-2025/Demographic_data_processed', recursive = TRUE, showWarnings = FALSE)
write_xlsx(dtm_data, '../Data Collected 2000-2025/Demographic_data_processed/IDPs_2000-2025.xlsx')
###
##since IOM DTM data are very scarce for early years, complement with IDMC data which are annual and national
library(httr2)
library(jsonlite)
library(data.table)

iso3      <- c("MLI", "MOZ", "SLB")
hdx_slug  <- c(MLI = "mali", MOZ = "mozambique", SLB = "solomon-islands")
yr_start  <- 2000
yr_end    <- 2025

out_dir <- "../Data Collected 2000-2025/Demographic_data_processed"
raw_dir <- "../Data Collected 2000-2025/IDMC_raw"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

get_gidd_hdx <- function() {
  rbindlist(lapply(iso3, function(code) {
    # Search IDMC's datasets on HDX for this country (no need to know names)
    srch <- request("https://data.humdata.org/api/3/action/package_search") |>
      req_url_query(
        fq   = sprintf("organization:international-displacement-monitoring-centre-idmc AND groups:%s",
                       tolower(code)),
        rows = 50) |>
      req_perform() |> resp_body_json(simplifyVector = FALSE)
    ds <- srch$result$results
    if (!length(ds)) stop("No IDMC dataset found on HDX for ", code)
    titles <- vapply(ds, `[[`, "", "title")
    message(code, " - IDMC datasets on HDX: ", paste(titles, collapse = " | "))
    
    # Keep the annual GIDD dataset, not the event-level IDU one
    keep <- !grepl("IDU|Internal Displacement Updates|event", titles, ignore.case = TRUE)
    if (!any(keep)) stop("Only IDU (event) datasets found for ", code)
    res <- rbindlist(lapply(ds[keep][[1]]$resources, function(r)
      data.table(name = r$name, format = r$format, url = r$url)), fill = TRUE)
    
    pick <- res[grepl("csv", tolower(format)) &
                  !grepl("event|idu", tolower(name))]
    if (!nrow(pick)) stop("No GIDD CSV found on HDX for ", code,
                          ". Resources: ", paste(res$name, collapse = " | "))
    message(code, " - using resource: ", pick$name[1])
    f <- file.path(raw_dir, sprintf("idmc_hdx_%s.csv", code))
    request(pick$url[1]) |> req_perform(path = f)
    d <- fread(f, encoding = "UTF-8")
    d <- d[!grepl("^#", d[[1]])]                              # drop HXL tag row
    d[, iso3_source := code]
    d
  }), fill = TRUE)
}

raw<-get_gidd_hdx()
fwrite(raw, file.path(raw_dir, "idmc_gidd_raw.csv"))

idmc<-raw[,c('iso3','year','total_displacement_rounded')]
setorder(idmc, iso3,year, total_displacement_rounded)

out_file <- file.path(out_dir, sprintf("idmc_displacement_%d-%d.csv",
                                       min(idmc$year), max(idmc$year)))
fwrite(idmc, out_file)


##degree of urbanization
#############################################
years<-seq(2000,2025,5)
all_iso <- c('MLI','MOZ','SLB')

df<-data.frame(year=numeric(),
               admin2=character(),
               urbanization_level=numeric(),
               country=character())

for (y in years){
  
  r<-rast(paste0('../Data Collected 2000-2025/Urbanization_dynamics/unziped/GHS_SMOD_E',y,'_GLOBE_R2023A_54009_1000_V2_0.tif'))
  r_projected <- project(r, 'epsg:4326')
  
  for (code in all_iso){
    bound<-st_read(paste0('../admin2_boundaries/',code,'_polbnd_adm2_a_unhcr.geojson'))
    extracted_pol<-exact_extract(r_projected, bound,fun = "sum")
    the_data<-st_drop_geometry(bound)
    the_data<-the_data[,c('iso3','gis_name')]
    the_data$urbanization_level<-extracted_pol
    the_data$year<-y
    the_data<-the_data[,c('year','gis_name','urbanization_level','iso3')]
    names(the_data)<-names(df)
    
    df<-rbind(df,the_data)
  }
}
write_xlsx(df, '../Data Collected 2000-2025/Demographic_data_processed/urbanization_level.xlsx')

###############################################
#extract trade data to compute trade dependency##################
###############################################
library(data.table)
library(dplyr)
library(tidyr)

countries <- c("Solomon Islands", "Mali", "Mozambique")
dir.create("../Data Collected 2000-2025/faostat", recursive = TRUE, showWarnings = FALSE)
options(timeout = 1800)

url_qcl <- "https://bulks-faostat.fao.org/production/Production_Crops_Livestock_E_All_Data_(Normalized).zip"
url_tcl <- "https://bulks-faostat.fao.org/production/Trade_CropsLivestock_E_All_Data_(Normalized).zip"


# Download a bulk zip, unzip the main csv, read only the columns we need
read_bulk <- function(url, zipname) {
  zip <- file.path("../Data Collected 2000-2025/faostat", zipname)
  if (!file.exists(zip)) {download.file(url, zip, mode = "wb")}
  csv <- grep("All_Data_\\(Normalized\\)\\.csv$", unzip(zip, list = TRUE)$Name, value = TRUE)[1]
  unzip(zip, files = csv, exdir = "../Data Collected 2000-2025/faostat")
  fread(file.path("../Data Collected 2000-2025/faostat", csv), encoding = "Latin-1", showProgress = FALSE,
        select = c("Area", "Item", "Element", "Year", "Unit", "Value", "Flag"))
}

# Primary cereal items (FAOSTAT names)
cereals <- c("Wheat", "Rice", "Barley", "Maize (corn)", "Rye", "Oats", "Millet",
             "Sorghum", "Buckwheat", "Quinoa", "Fonio", "Triticale",
             "Canary seed", "Mixed grain", "Cereals n.e.c.")

qcl <- read_bulk(url_qcl, "qcl.zip")[Area %in% countries & Element == "Production" & Item %in% cereals]
tcl <- read_bulk(url_tcl, "tcl.zip")[Area %in% countries &
                                       Element %in% c("Import quantity", "Export quantity") & Item %in% cereals]
cer <- bind_rows(qcl, tcl) |> as_tibble() |> filter(Unit %in% c("t", "tonnes"))

# Check what was matched: items per element and country
cer |> distinct(Area, Element, Item) |> count(Area, Element)
setdiff(cereals, unique(cer$Item))                  # cereal names that did not match

# Annual totals per country 
wide <- cer |>
  group_by(Area, Year, Element) |>
  summarise(tonnes = sum(Value, na.rm = TRUE), .groups = "drop") |>
  mutate(Element = recode(Element, "Production" = "production",
                          "Import quantity" = "imports", "Export quantity" = "exports")) |>
  pivot_wider(names_from = Element, values_from = tonnes) |>
  complete(Area, Year = seq(min(Year), max(Year)))  # fill gaps so lags are correct

# Cereal import dependency ratio ---
# IDR = (imports - exports) / (production + imports - exports) * 100
roll3 <- \(x) (x + lag(x) + lag(x, 2)) / 3  #lag 3 funciton to get the import and export of the past 3 years

idr <- wide |>
  arrange(Area, Year) |>
  group_by(Area) |>
  mutate(
    supply = production + imports - exports,
    idr    = 100 * (imports - exports) / supply,          # annual
    idr_3y = 100 * (roll3(imports) - roll3(exports)) /    # 3-year average, as in FAO's indicator
      (roll3(production) + roll3(imports) - roll3(exports))
  ) |>
  ungroup()

dir.create("../Data Collected 2000-2025/faostat_processed", recursive = TRUE, showWarnings = FALSE)
write_xlsx(idr, '../Data Collected 2000-2025/faostat_processed/cereale_trade_production_dependency.xlsx')



###############################################
#extract production data (agricultural and livestock##################
###############################################
path <- "../Data Collected 2000-2025/faostat/Production_Crops_Livestock_E_All_Data_(Normalized).csv"
qcl <- fread(path, encoding = "Latin-1", showProgress = FALSE,
             select = c("Area", "Item Code", "Item", "Element", "Year", "Unit", "Value", "Flag"))
setnames(qcl, c("country", "item_code", "item", "element", "year", "unit", "value", "flag"))
# Crops are items that have an "Area harvested" element anywhere in the data.
crop_items <- unique(qcl[element == "Area harvested", item])
live_items <- unique(qcl[grepl("Producing Animals|Milk Animals|Laying|Carcass|Slaughtered",
                               element), item])
agg_items<-unique(qcl[grepl("Primary|Total",item),item])

prod <- qcl[country %in% countries & element == "Production"] |>
  as_tibble() |>
  mutate(type = case_when(
    item %in% agg_items  ~ "aggregate",
    item %in% crop_items ~ "crop",
    item %in% live_items ~ "livestock product",
    TRUE                 ~ "processed or other"      # excluded from the sums below
  ))


wide <- prod |>
  filter(type != "aggregate") |>   #the aggregate type is an aggregation, so removed it to avoid double counting
  select(country, type, item, unit, year, value) |>
  pivot_wider(names_from = year, values_from = value)

write.csv(wide, "../Data Collected 2000-2025/faostat_processed/production_crop_livestock_detailed.csv", row.names = FALSE)

#Sum over each type, per country and year (tonnes only) ---
totals <- prod |>
  filter(type %in% c("crop", "livestock product","processed or other"), unit == "t") |>
  group_by(country, year, type) |>
  summarise(tonnes = sum(value, na.rm = TRUE),
            n_items = n_distinct(item), .groups = "drop") |>
  mutate(type = gsub(" ", "_", type))

by_country_year <- totals |>
  select(-n_items) |>
  pivot_wider(names_from = type, values_from = tonnes, names_prefix = "tonnes_") |>
  arrange(country, year)

write.csv(by_country_year, "../Data Collected 2000-2025/faostat_processed/total_production.csv", row.names = FALSE)


#########################################
#get Fisheries and aquaculture from FAO FishStat (National level, and annual)
####################################
library (fishstat)
library(dplyr)
library(tidyr)

iso  <- c("SLB", "MLI", "MOZ")
ctry <- country[country$iso3 %in% iso, c("country", "country_name", "iso3")]#get FISHstat country codes

# Production in tonnes live weight, positive values only ---
# Q_tlw = tonnes live weight. 
prod<-filter(production,country %in% ctry$country, measure == "Q_tlw", value > 0) 
prod<-left_join(prod,ctry,by='country')
prod<-left_join(prod,fishstat::source, by = "source") 
prod<-left_join(prod,species[c("species", "species_name", "major")], by = "species")
prod<-left_join(prod,fishstat::area[c("area", "area_name", "inlandmarine")], by = "area")
prod<-left_join(prod,status[c("status", "status_name")], by = "status") 
prod<-mutate(prod,origin = ifelse(source == "CAPTURE", "capture", "aquaculture"))

prod |> count(country_name, origin)
prod |> count(source, source_name)
prod |> count(status_name) 
prod |> group_by(country_name) |> summarise(first = min(year), last = max(year))


totals <- prod |>
  group_by(country_name, year, origin) |>
  summarise(tonnes = sum(value), n_species = n_distinct(species), .groups = "drop")

by_country_year <- totals |>
  select(-n_species) |>
  pivot_wider(names_from = origin, values_from = tonnes,
              names_prefix = "tonnes_", values_fill = 0) |>
  mutate(tonnes_total = tonnes_capture + tonnes_aquaculture) |>
  arrange(country_name, year)

write.csv(by_country_year, "../Data Collected 2000-2025/faostat_processed/total_fisheries.csv", row.names = FALSE)

##################################
##get land cover time series data to estimate the percentage of cropland at the subnational level
############################################################
## 1- data extraction  
library(ecmwfr)
library(terra)
library(geodata)
library(dplyr)
library(tidyr)

iso   <- c(SLB = "Solomon Islands", MLI = "Mali", MOZ = "Mozambique")
years <- 2000:2015   # use 1992:2022 for the full annual series (large downloads)
keep_global <- FALSE                        # TRUE keeps the global files after cropping
delimitations<-list(c(-6,156,-13,170),
                    c(25,-13,11,5),
                    c(-11,31,-27,41)
)

for (d in c("../Data Collected 2000-2025/c3s_lc/raw", "../Data Collected 2000-2025/c3s_lc/cropped"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)


wf_set_key(key = "your access token goes here")

get_lc <- function(y,delim,the_iso) {
  country_path<-paste0("../Data Collected 2000-2025/c3s_lc/raw/", the_iso)
  out_dir <- file.path("../Data Collected 2000-2025/c3s_lc/raw", the_iso,y)
  nc <- list.files(out_dir, pattern = "\\.nc$", full.names = TRUE)

  req <- list(
    dataset_short_name = "satellite-land-cover",
    variable = "all",
    year     = as.character(y),
    area =  delim,
    version  = if (y <= 2015) "v2_0_7cds" else "v2_1_1",
    target   = paste0('lc_',the_iso,'_',y,'.zip')
  )
  f <- wf_request(request = req, path = "../Data Collected 2000-2025/c3s_lc/raw", time_out = 6 * 3600)
  
  dir.create(country_path, recursive = TRUE, showWarnings = FALSE)
  dir.create(out_dir, showWarnings = FALSE)
  if (grepl("\\.zip$", f, ignore.case = TRUE)) {
    unzip(f, exdir = out_dir)
    if (!keep_global) file.remove(f)
  } else file.copy(f, out_dir)
  list.files(out_dir, pattern = "\\.nc$", full.names = TRUE)[1]
}

for (y in years) {
  for (the_iso in (names(iso)[3])){
    print(c(y,the_iso))
    #if (all(file.exists(cropped_file(names(iso), y)))) next    # already done
    nc <- get_lc(y,delimitations[[which(names(iso)==the_iso)]],the_iso)
    if (!keep_global) unlink(file.path("data/c3s_lc/raw", y), recursive = TRUE)
    message("Done: ", y)
  }
}
## 2-Process the cropland data to account for the percentage of cropland per admin, per year and per country
library (ncdf4)
years<-2000:2025
isos<-c('MLI','MOZ','SLB')
delimitations<-list(
  c(25,-13,11,5),
  c(-11,31,-27,41),
  c(-6,156,-13,170)
)
resolutions<-c(100,100,30)

global_file<-'../Data Collected 2000-2025/c3s_lc/raw/global_2015.nc'
sds(global_file)                          # list of subdatasets (variables)
describe(global_file, sds = TRUE)

nc <- nc_open(global_file)
vals <- ncatt_get(nc, "lccs_class", "flag_values")$value  #shows the values of the land cover
mean <- ncatt_get(nc, "lccs_class", "flag_meanings")$value #shows the meaning of each category
legend <- data.frame(value = vals, meaning = strsplit(mean, " ")[[1]])
esa_croplands<-legend$value[which(grepl('cropland',legend$meaning))]

esri_croplands<-5

big_df <- data.frame(
  country=character(),
  year=numeric(),
  admin2=character(),
  crop_percentage_area=numeric()
)

for (iso in isos){
  delim<-delimitations[[which(isos==iso)]]
  for (y in years){
    print (c(iso,y))
    bound<-st_read(paste0('../admin2_boundaries/',iso,'_polbnd_adm2_a_unhcr.geojson'))
    if (y %in% 2000:2022){
      ##rename the downloaded netcdf file to be easily accessible
      raw_file_name<-paste0('ESACCI-LC-L4-LCCS-Map-300m-P1Y-',y,'-v2.0.7cds.area-subset.',delim[1],'.',delim[4],'.',delim[3],'.',delim[2],'.nc')
      raw_file<-paste0('../Data Collected 2000-2025/c3s_lc/raw/',iso,'/',y,'/',raw_file_name)
      file.copy(from = raw_file, to = paste0('../Data Collected 2000-2025/c3s_lc/raw/',iso,'_',y,'.nc'))
      the_file<-paste0('../Data Collected 2000-2025/c3s_lc/raw/',iso,'_',y,'.nc')
      the_lc<-rast(the_file, subds = "lccs_class")
      country_lc<-mask(crop(the_lc, bound, snap = "out"), bound)
      extracted_values<-exact_extract(country_lc, bound)
      perc_crop<-sapply(1:length(extracted_values),function(x){ sum(extracted_values[[x]]$coverage_fraction[which(extracted_values[[x]]$value %in% esa_croplands)]) /sum(extracted_values[[x]]$coverage_fraction) })
    }
    if (y %in% 2023:2025){
      the_file<-paste0('../Data Collected 2000-2025/c3s_lc/raw/2023-2025/esri_lulc_',iso,'_',y,'_',resolutions[isos==iso],'m.tif')
      country_lc<-rast(the_file)
      extracted_values<-exact_extract(country_lc, bound)
      perc_crop<-sapply(1:length(extracted_values),function(x){ sum(extracted_values[[x]]$coverage_fraction[which(extracted_values[[x]]$value %in% esri_croplands)]) /sum(extracted_values[[x]]$coverage_fraction) })
      
    }
    the_data<-bound
    the_data$perc_crop<-perc_crop*100

    the_data<-st_drop_geometry(the_data)
    the_data<-the_data[,c('iso3','gis_name','perc_crop')]
    the_data$year<-y
    the_data<-the_data[,c('iso3','year','gis_name','perc_crop')]
    names(the_data)<-c('country','year','admin2','crop_percentage_area')

    big_df<-rbind(big_df,the_data)
    
  }
  
}
dir.create("../Data Collected 2000-2025/cropland_processed",recursive=TRUE,showWarnings = FALSE)
write.csv(big_df, "../Data Collected 2000-2025/cropland_processed/crop_area_percentage.csv", row.names = FALSE)


###process livelihood diversification
################################
years<-2015:2024
countries<-c('Mali','Mozambique','Solomon Islands')

big_df <- data.frame(
  country=character(),
  year=numeric(),
  crop_diversity=numeric()
)
pd <- fread(file.path("../Data Collected 2000-2025/faostat_processed/production_crop_livestock_detailed.csv"), header = TRUE)
pd <- melt(pd, id.vars = c("country", "type", "item", "unit"), variable.name = "year", value.name = "q")
pd <- pd[unit == "t" & type != "processed or other" & !is.na(q) & q > 0, .(q = sum(q)), by = .(country, year = as.integer(as.character(year)), item)]
pd <- pd[, .(value = { p <- q / sum(q); -sum(p * log(p)) }), by = .(country, year)]
pd<-pd[pd$year>=2000 & pd$year<=2025,]
write.csv(pd, "../Data Collected 2000-2025/faostat_processed/livelihood_diversity.csv", row.names = FALSE)

##################################################################################################
##World development indicators
library(httr2)
library(dplyr)
library (WDI)

sdg_areas  <- c(90, 466, 508)        # M49: Solomon Islands, Mali, Mozambique
wdi_iso2   <- c("SB", "ML", "MZ")    # ISO2 codes for the WDI
year_from  <- 2000
year_to    <- 2025

WDIsearch("road")             # e.g. road network, paved share, density
WDIsearch("liner shipping")
WDIsearch("rural access")     # tells you if the RAI is in the WDI at all

wdi_codes <- c(
  "IS.ROD.TOTL.KM",   # Roads, total network (km)
  "IS.ROD.PAVE.ZS",   # Roads, paved (% of total roads)
  "IS.ROD.DNST.K2",   # Road density (km per 100 sq km of land area)
  "IS.SHP.GCNW.XQ",   # Liner shipping connectivity index
  "IS.SHP.GOOD.TU",   # Container port traffic (TEU)
  "LP.LPI.OVRL.XQ",   # Logistics Performance Index: overall
  "LP.LPI.INFR.XQ",   # Logistics Performance Index: infrastructure
  "SP.RUR.TOTL.ZS"    # Rural population (% of total population)
)
dir.create('../Data Collected 2000-2025/Access_data/',recursive=TRUE,showWarning=FALSE)
out_wdi<-'../Data Collected 2000-2025/Access_data/wdi_road.csv'

# B2. Fetch one indicator at a time so an invalid code does not stop the run
get_wdi <- function(code) {
  tryCatch({
    d <- WDI(country = wdi_iso2, indicator = code,
             start = year_from, end = year_to)
    names(d)[names(d) == code] <- "value"
    d |> mutate(indicator_code = code)
  }, error = function(e) {
    message("Skipped ", code, ": ", conditionMessage(e))
    NULL
  })
}

wdi_all <- bind_rows(lapply(wdi_codes, get_wdi))

wdi <- wdi_all |>
  filter(!is.na(value)) |>
  dplyr::select(country, indicator_code, year, value) |>
  arrange(indicator_code, country, year)

# Which indicators actually have data, by country and year range
print(wdi |> group_by(indicator_code, country) |>
        summarise(first_year = min(year), last_year = max(year), n = n(),
                  .groups = "drop"))

write.csv(wdi, out_wdi, row.names = FALSE)


###################################
library(ohsome)
library(sf)
library(dplyr)

# --- Settings ---------------------------------------------------------------
# ohsome's OSM history starts on 2007-10-08: earlier dates return HTTP 404
osm_time <- "2008-01-01/2025-01-01/P1Y"
roads    <- "highway in (motorway, trunk, primary, secondary, tertiary) and geometry:line"
isos     <- c("MLI", "MOZ", "SLB")
out_dir  <- "../Data Collected 2000-2025/Access_data"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

try_road <- function(shp) {
  ohsome_elements_length(shp, filter = roads, time = osm_time) |> ohsome_post()
}

for (iso in isos) {
  bound  <- st_read(paste0("../admin2_boundaries/", iso, "_polbnd_adm2_a_unhcr.geojson"), quiet = TRUE)
  big_df <- data.frame()                    # reset for each country
  failed <- character()
  
  for (i in seq_len(nrow(bound))) {
    message(iso, " ", i, "/", nrow(bound))
    the_shape <- bound[i, ]
    
    len <- try(try_road(the_shape), silent = TRUE)
    if (inherits(len, "try-error")) {
      message("Iteration ", i, " failed: ", attr(len, "condition")$message)
      failed <- c(failed, the_shape$gis_name)
      next
    }
    
    sf_use_s2(FALSE)
    area_km2 <- as.numeric(st_area(st_make_valid(the_shape))) / 1e6
    sf_use_s2(TRUE)
    
    big_df <- rbind(big_df, data.frame(
      country              = the_shape$country_name,
      year                 = as.numeric(format(as.Date(len$timestamp), "%Y")),
      admin2               = the_shape$gis_name,
      road_length          = len$value / 1000,              # km (API returns metres)
      road_length_per_area = len$value / 1000 / area_km2    # km per km2
    ))
  }
  write.csv(big_df, file.path(out_dir, paste0("subnational_road_", iso, ".csv")), row.names = FALSE)
  if (length(failed)) message(iso, ": ", length(failed), " units failed: ", paste(failed, collapse = ", "))
}


data_mal<-read.csv('../Data Collected 2000-2025/Access_data/subnational_road_MLI.csv')
data_moz<-read.csv('../Data Collected 2000-2025/Access_data/subnational_road_MOZ.csv')
data_sol<-read.csv('../Data Collected 2000-2025/Access_data/subnational_road_SLB.csv')
all_data<-rbind(data_mal,data_moz,data_sol)

dir.create('../Data Collected 2000-2025/Access_data_processed/',recursive=TRUE,showWarning=FALSE)
write.csv(all_data, '../Data Collected 2000-2025/Access_data_processed/subnational_road.csv', row.names = FALSE)










