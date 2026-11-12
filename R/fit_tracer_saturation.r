# ==========================================================
# Function: fit_tracer_saturation()
# Purpose:  Fit MLR and predict historical tracer saturation
# ==========================================================

fit_tracer_saturation <- function(
    tracer,
    sat_obs,
    dc_dt,
    mld_fit,
    mld_pred,
    sat_col,
    mld_fit_col,
    mld_pred_col,
    output_file
) {
  
  # 1. Prepare data for fitting
  d <- merge(sat_obs, dc_dt, by = "yr", all.x = TRUE)
  d <- merge(d, mld_fit, by = "yr", all.x = TRUE)
  
  d <- d[c("yr", sat_col, "dc_dt", mld_fit_col)]
  
  names(d) <- c("yr", "sat", "dc_dt", "mld")
   
  # if (tracer == "f12") {
  #   # get % before f12atm starts to decrease, 2010
  #   d <- d[1:16, ]
  # }
  
  d_mlr <- d[complete.cases(d), ]
  
  # 2. Fit multiple linear regression
  model <- lm(sat ~ dc_dt + mld, data = d_mlr)
  print(summary(model))
  
  # 3. Prepare historical predictions
  pred <- merge(mld_pred, dc_dt, by = "yr")
  names(pred)[names(pred) == mld_pred_col] <- "mld"
  pred$sat_mod <- predict(model,newdata = data.frame(dc_dt = pred$dc_dt, mld = pred$mld))
  
  # 4. Plot
  plot(pred$yr, pred$sat_mod, xlab = "Year",ylab = paste(tracer, "saturation (%)"),
    main = paste("Estimated", tracer, "saturation"))
    points(sat_obs$yr, sat_obs[[sat_col]], col = "blue", pch = 16)
  
  # 5. Save predictions
  out <- pred[c("yr", "sat_mod")]
  names(out) <- c("yr", paste0(tracer, "_sat_mod"))
  
  # write.csv(out, output_file, row.names = FALSE)
  
  # Return model and data for further analysis
  invisible(list(model = model,fit_data = d_mlr,predictions = pred))
}
