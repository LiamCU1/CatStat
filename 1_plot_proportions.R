library(tidyverse)
library(npsm)

# Assumes that bf.choice has been created as in CatStat.qmd Topic 1

# Expected format of bfdat: binary presence/absence data
find_multifield_proportions <- function(bfdat, field){
  field.pre <- paste0(field, ".")
  field.levels <- import_value_names(field, fields.filenames)
  bf.f <- bfdat |> select(starts_with(field.pre))
  # Exclude NAs in count. For any record, any option being NA means all must be
  f1 <- names(bf.f)[1]
  field.n <- bf.f |> filter(!is.na(.data[[f1]])) |> nrow()
  props <- bf.f |> summarise(across(everything(), 
                                     ~mean (.x, na.rm = TRUE)))
  
  props <- props |> pivot_longer(starts_with(field.pre), names_to = "option", 
                                   names_prefix = field.pre, values_to = "prop") |>
    mutate(field = field, .before = option) |> 
    mutate(n = field.n, .before = option) |>
    mutate(option = factor(option, 
                           levels = field.levels$short))
  
  return(props)
}

# Expected format of bfdat: columns in which the options are listed as strings
find_singles_proportions <- function(bfdat, field){
  # Don't exclude NA in count for single-choice fields
  sin.prop <- bfdat |> count(.data[[field]]) |>
    mutate(field = field, .before = all_of(field)) |> 
    mutate(ct = n, .keep = "unused") |>
    mutate(n = sum(ct), .before = all_of(field)) |> 
    mutate(prop = ct/n) |> mutate(ct = NULL) |> 
    rename(option = all_of(field)) # make sure column names are the same for rbind
  return(sin.prop)
}

find_all_multi_proportions <- function(bfdat, m.fields, s.fields){
  allprops <- data.frame()
  # Multi selection fields
  for(field in m.fields){
    allprops <- allprops |> 
      rbind(find_multifield_proportions(bfdat, field))
  }
  # Add handling of single choice fields
  for(field in s.fields){
    allprops <- allprops |>
      rbind(find_singles_proportions(bfdat, field))
  }
  return(allprops)
}

# Expected format of bfprops:
# field, option, n, prop (as set in functions above)
# Adds 2 columns, containing the upper and lower bounds of the CI
find_prop_CI <- function(bfprops, conf){
  bfprops <- bfprops |> mutate(ct = prop * n) |> 
    rowwise() |> mutate(ci = list(wilson.ci(ct, n, conf.level = conf)), 
                        ci.low = ci[[1]], ci.hi = ci[[2]]) |>
    mutate(ct = NULL, ci = NULL)
  return(bfprops)
}