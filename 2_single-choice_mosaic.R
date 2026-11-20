library(vcd)

# vars: a character vector of length 2, naming the variables we want to cross-tabulate
# var order: c(<rows>, <columns>)
# outputs: a contingency table
singles_contingency2 <- function(bfdata, vars){
  vformula <- paste0(vars, collapse = " + ")
  xformula <- as.formula(paste("~", vformula))
  return(xtabs(xformula, bfdata))
}

# outputs: an object, the output of a chi squared test
singles_x2_test <- function(bfdata, vars){
  xt <- singles_contingency2(bfdata, vars)
  return(chisq.test(xt))
}

bf_mosaic_labeling <- function() {
  labeling_values(
    value_type = "observed",
    digits = 0,
    rot_labels = c(90, 0, 90, 90),
    just_labels = c("left", "center", "right", "center"),
    tl_varnames = c(TRUE, TRUE),
    tl_labels = c(TRUE, FALSE)
  )
}

# outputs: a plot object, giving a mosaic test with the specifications given below
singles_mosaic <- function(bfdata, vars){
  xt <- singles_contingency2(bfdata, vars)
  xr <- chisq.test(xt)$stdres
  p <- mosaic(xt, gp = shading_Friendly, residuals = xr, 
              residuals_type = "Std\nresiduals", 
              labeling = labeling_values(value_type = "residuals", digits = 1,
                rot_labels = c(90, 0, 90, 90),
                just_labels = c("left", "center", "right", "center"),
                tl_varnames = c(TRUE, TRUE),
                tl_labels = c(TRUE, FALSE)
              ))
  return(p)
}
