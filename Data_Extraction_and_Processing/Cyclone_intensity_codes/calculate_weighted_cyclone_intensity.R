#########
# Calculate cyclone intensity depending on wind speed and wind duration at the admin2 level
# by A. Basel and H.O. Minoarivelo
# January 2025
#############################################

calculate_weighted_cyclone_intensity <- function(cyclone_data, admin_boundary, max_distance = 111000) {
  print("====== Starting comprehensive intensity calculation ======")
  
  # Calculate distances between cyclone points and admin boundary
  sf_use_s2(FALSE)
  distances <- st_distance(cyclone_data, admin_boundary)
  sf_use_s2(TRUE)

  # Convert distances to numeric (in meters)
  distances_numeric <- as.numeric(distances)
  
  # Find indices where distance is less than max_distance
  valid_indices <- which(distances_numeric <= max_distance)
  
  if (length(valid_indices) > 0) {
    # Get wind speeds and distances for all points within threshold
    local_wind_speeds <- cyclone_data$wind_speed[valid_indices]
    local_distances <- distances_numeric[valid_indices]
    
    # Calculate time steps between observations
    times <- as.POSIXct(cyclone_data$ISO_TIME[valid_indices])
    cyclone_ids <- cyclone_data$SID[valid_indices]
    
    # Initialize time_steps vector
    time_steps <- numeric(length(times))
    
    # Process each cyclone separately
    for (unique_sid in unique(cyclone_ids)) {
      # Get indices for this specific cyclone
      cyclone_mask <- cyclone_ids == unique_sid
      cyclone_times <- times[cyclone_mask]
      
      if (length(cyclone_times) > 1) {
        # Calculate time differences for this cyclone
        time_diffs <- as.numeric(diff(cyclone_times), units="hours")
        
        # Determine if this cyclone is recorded at 3 or 6 hour intervals
        # Use the mode of the time differences (excluding large gaps)
        valid_diffs <- time_diffs[time_diffs <= 6]
        if (length(valid_diffs) > 0) {
          typical_interval <- as.numeric(names(sort(table(valid_diffs), decreasing = TRUE)[1]))
        } else {
          typical_interval <- 3  # Default to 3 if we can't determine
        }
        
        # Assign the typical interval to all points of this cyclone
        time_steps[cyclone_mask] <- typical_interval
      } else {
        # If only one point, use the most common interval from all data
        time_steps[cyclone_mask] <- 3  # Default to 3 hours
      }
    }
    
    # Print debug information about time steps
    print(paste("Time steps summary for cyclone(s):"))
    print(table(time_steps))
    
    # Ensure no zero distances to prevent division by zero
    local_distances[local_distances < 1] <- 1
    
    # Calculate weighted intensity for each point, using the correct time step
    point_intensities <- (local_wind_speeds / local_distances) * time_steps
    
    # Sum all point intensities for total impact
    total_weighted_intensity <- sum(point_intensities, na.rm = TRUE)
    
    return(total_weighted_intensity)
  } else {
    print("No valid points found within max_distance")
    return(0)
  }
}

