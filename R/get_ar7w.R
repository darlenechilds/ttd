# ==========================================================
# Function: get_ar7w()
# Project: ttd
# ==========================================================

get_ar7w <- function(d) {
  # get stations on AR7W
  # Start and end station coordinates
  lon1 <- -56
  lat1 <- 53.4
  lon2 <- -48.2
  lat2 <- 60.8
  # Corridor half-width in degrees (initial example)
  width <- 0.15
  # Vector along the line
  dx <- lon2 - lon1
  dy <- lat2 - lat1
  # Position of each point relative to the start
  px <- d$LONGITUDE - lon1
  py <- d$LATITUDE - lat1
  # Project each point onto the line
  t <- (px * dx + py * dy) / (dx^2 + dy^2)
  # Perpendicular distance from the line
  d$perp <- abs(px * dy - py * dx) / sqrt(dx^2 + dy^2)
  # Keep points inside the corridor and between endpoints
  d <- d[t >= 0 & t <= 1 & d$perp <= width, ]
  
  return(d)
}