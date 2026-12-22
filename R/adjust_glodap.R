adjust_glodap <- function(data, adjustments, 
                          data_col, adj_col, 
                          operation = "+") {
  
  uex <- unique(data$EXPOCODE)
  
  for (i in uex) {
    
    g <- adjustments[adjustments$cruise_expocode == i, ]
    
    if (nrow(g) == 0) {
      message("No GLODAP adjustment found for: ", i)
      next
    }
    
    idx <- which(data$EXPOCODE == i)
    
    adj <- g[[adj_col]][1]
    
    if (is.na(adj)) {
      message("Missing adjustment for: ", i)
      
    } else if (adj == -888) {
      message("No secondary QC for: ", i)
      
    } else if (adj == -777) {
      message("GLODAP flags variable as poor quality: ", i)
      
    } else if (adj == -999) {
      message("No GLODAP data for: ", i)
      
    } else {
      
      if (operation == "+") {
        data[[data_col]][idx] <- data[[data_col]][idx] + adj
        
      } else if (operation == "*") {
        data[[data_col]][idx] <- data[[data_col]][idx] * adj
        
      } else {
        stop("Operation must be '+' or '*'")
      }
      
    }
    
  }
  
  return(data)
}