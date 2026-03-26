# Function to convert decimal degrees to degrees, minutes, and hemisphere
decimal_to_deg_min <- function(decimal_degrees, type = "latitude") {
  # Determine the hemisphere
  if (type == "latitude") {
    hemisphere <- ifelse(decimal_degrees >= 0, "N", "S")
  } else if (type == "longitude") {
    hemisphere <- ifelse(decimal_degrees >= 0, "E", "W")
  } else {
    stop("Type must be either 'latitude' or 'longitude'")
  }
  
  # Convert to positive value for calculation
  abs_degrees <- abs(decimal_degrees)
  
  # Separate degrees and minutes
  degrees <- floor(abs_degrees)  # Integer part as degrees
  minutes <- (abs_degrees - degrees) * 60  # Decimal part converted to minutes
  
  # Format the output
  paste0(degrees, "°", formatC(minutes, digits =2,format='f',width=5,flag='0'), "'", hemisphere)
}

## Example usage
#decimal_degrees_lat <- 45.6789
#decimal_degrees_lon <- -123.4567
decimal_degrees_lon <- -123.0457

#latitude <- 
#  decimal_to_deg_min(decimal_degrees_lat, "latitude")
#longitude <- 
decimal_to_deg_min(decimal_degrees_lon, "longitude")

## Display the results
#cat("Latitude:", latitude, "\n")
#cat("Longitude:", longitude, "\n")
