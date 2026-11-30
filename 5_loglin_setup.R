library(MRCV)
library(tidyverse)
library(broom)
library(vcd)
library(car)

# Data wrangling

# convert TRUE/FALSE -> 0/1
bf.bin <- bf.choice |> mutate(across(starts_with(fields.multi), ~ as.numeric(.x)))


# add column recording max scale level. Note: requires scales to be in right order

bf.bin <- bf.bin |> mutate(scale.max = max.col(across(starts_with("scale")), 
                                               ties.method = "last"),
                           .after = scale.7.global) 

new.scale.cols <- c("scale.max")

bf.bin <- bf.bin |> select(!matches(c("id", "short.title"))) # cut out descriptive cols

# have to convert to count format

# Converts case format to count format
# bfdata = data in count format (binary or logical)
# vars = variables that we want to count across. Should be single-choice or mrcv
# returns data frame in count format with column "count"
cases_to_counts <- function(bfdata, vars){
  count.table <- bfdata |> select(starts_with(vars)) |> table() |> 
    as.data.frame() |> mutate(count = Freq, .keep = "unused")
  
  return(count.table)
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
# countdata = bf data in count form (selected for variables of interest)
# fit = loglinear regression model
# varformula = string vector containing column names in countdata we want to tabulate
loglin_mosaic <- function(countdata, fit, vars){
  varformula <- paste(vars, collapse = " + ")
  
  res <- rstandard(fit, type = "pearson")
  countdata <- cbind(countdata, res)

  countformula <- paste0("count ~ ", varformula)
  resformula <- paste0("res ~ ", varformula)
  
  xt <- xtabs(countformula, data = countdata)
  xr <- xtabs(resformula, data = countdata)
  p <- mosaic(xt, gp = shading_Friendly, residuals = xr, 
              residuals_type = "Std\nresiduals", 
              labeling = labeling_values(value_type = "residuals", digits = 1,
                                         rot_labels = c(90, 0, 90, 90),
                                         just_labels = c("left", "center", "right", "center"),
                                         tl_varnames = c(TRUE, TRUE),
                                         tl_labels = c(TRUE, FALSE),
                                         labbl_varnames = c(TRUE, FALSE)
              ),
              margins = c(left = 4, right = 2, top = 2, bottom = 3))
  return(p)
}


