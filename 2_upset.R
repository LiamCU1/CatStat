library(ComplexUpset)
library(dplyr)

# bfdata = data frame in observation format (0s and 1s)
# field = string specifying which MR variable to plot intersections of
# min.size, num.intersectinos, keep_empty_groups: parameters for ComplexUpset::upset
# Returns a ComplexUpset plot of the intersectinos for field
bf_mr_upset <- function(bfdata, field, min.size = 0, num.intersections = NULL, keep_empty_groups = FALSE){
  # Working on a subset of rows that are complete
  bf.up <- bfdata |> select(starts_with(field)) |> na.omit() |> 
    mutate(across(everything(), ~ .x == 1)) # converting 0s and 1s to binary
  items <- bf.up |> colnames()
  p <- upset(bf.up, items, name = field, min_size = min.size, 
             n_intersections = num.intersections, keep_empty_groups = keep_empty_groups)
  return(p)
}
