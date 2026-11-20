library(tidyverse)
library(glue)

# This script prepares the multiple-response fields of the Biosphere Futures 
# data (in wide format). It assumes existence of some variables
# initialized in CatStat.qmd

fields <- fields.multi # defined in CatStat.qmd

bf_wk <- bf

# filenames must be in the same order as fields
fields.filenames <- paste0(
  c("SDGs", "Eco", "Scale", "Methods", "Outputs", "Participants", "IPBES"),
  "-Export.csv")
names(fields.filenames) <- fields


import_value_names <- function(field, filenames){
  flnm <- paste0("~/CatStat/Data/", filenames[field])
  flimp <- read.csv(flnm, header = TRUE)
  vals.og <- flimp[["Term.Name"]]
  vals.short <- flimp[["Short.Name"]]
  valnames <- list(orig = vals.og, short = vals.short)
  return(valnames)
}

# na.ids: a vector containing ids that have no data for a given field
# Valnames: a vector of strings holding the possible values for a given field
# returns a data frame, with NA filled in for all values in valnames
occ_nas <- function(na.ids, valnames){
  # We'll build off the id column
  na.df <- na.ids |> data.frame()
  colnames(na.df) <- "id"
  # Capture the dimensions of the matrix
  rowcount <- length(na.ids)
  valcount <- length(valnames)
  
  na.fill <- matrix(NA, rowcount, valcount) |> data.frame()
  colnames(na.fill) <- valnames
  na.df <- cbind(na.df, na.fill)
  return(na.df)
}

# field: a string which must be one of the column names defined above
# missing: binary, determines whether function will add a column of 0s for missing values
# shorten: binary, determines whether value names will be shortened in output df
# returns a data frame containing binary-presence data for each 
# value of field per record
occ <- function(bfdat, field, missing = FALSE, shorten = TRUE) {
  bf_f <- bfdat |>
    select(id, matches(field))
  names(bf_f)[2] <- "f"
  bf_f <- bf_f |>
    mutate(field_split = strsplit(f, split = "|", fixed = TRUE)) |> #mutate adds another column with the split values
    mutate(f = NULL) |>
    unnest(field_split, keep_empty = TRUE) |> # unnest creates a new row for 
                                              # each value in the field list
    mutate(value = 1) # this is preparation for the pivot - because I'm looking for 
    # simple binary-presence data, there's no "value" to feed into pivot_wider. 
    # I've appended a column of 1s so that it has at least that

  na.ids <- filter(bf_f, is.na(field_split))[["id"]] # Record NA rows for later
  bf_f <- bf_f |> filter_out(is.na(field_split)) |> 
    pivot_wider(names_from = field_split, values_fill = 0)
  
  # Now we'll bring in the value names
  valnm <- import_value_names(field, fields.filenames)
  valnm.og <- valnm[["orig"]]
  valnm.sht <- valnm[["short"]]
  
  bf_fnoid <- bf_f |> mutate(id = NULL)
  valnm.order <- match(valnm.og, names(bf_fnoid))
  
  # Check if there are any possible values not present in the data
  if(NA %in% valnm.order){
    missind <- which(valnm.order %in% NA) # indices of missing values
    missvals <- valnm.og[missind]
    if(missing){
      # add column of 0s
      for(val in missvals){
        bf_fnoid <- bf_fnoid |> mutate("{val}" := 0)
      }
    }else{
      # remove missing value from valnm
      valnm.og <- valnm.og[-missind]
      valnm.sht <- valnm.sht[-missind]
    }
  }
  
  bf_fnoid <- bf_fnoid[valnm.og] # reorder columns
  
  if(shorten){
    names(bf_fnoid) <- paste0(field, ".", valnm.sht)
  }
  
  bf_fnas <- occ_nas(na.ids, colnames(bf_fnoid))
  
  bf_f <- cbind(bf_f["id"], bf_fnoid)
  bf_f <- rbind(bf_f, bf_fnas) |> arrange(id)
  
  return(bf_f)
}

multi_occ <- function(bfdat, fields, missing = FALSE, shorten = TRUE){
  linkln <- nchar("https://biospherefutures.net/scenarios/") + 1 # for short title
  bf_bin <- bfdat[c("id","link")] |> 
    mutate(short.title = str_sub(link, linkln-1), .keep = "unused")
  # Construct the matrix field by field
  for(fn in fields){
    bf_f <- occ(bfdat, fn, missing, shorten)[,-1] # cut the id column
    bf_bin <- cbind(bf_bin, bf_f)
  }
  return(bf_bin)
}

# a more complicated version of the value names code that builds a list of lists

# fields: a vector of strings referring to multiple response fields
# filenames: a named vector of strings containing csv filenames. The csvs should
# contain value data exported from the BF database's taxonomies. I have manually
# added abbreviated values to these files. 
# returns a list of original and abbreviated names for all possible values of 
# each field
# valnames[[field]] -> a list of vectors:
#     orig = original (long) value names
#     short = abbreviated value names
# import_value_names <- function(flds, filenames){
#   valnames <- list()
#   for(field in flds){
#     flnm <- paste0("~/CatStat/Data/", filenames[field])
#     flimp <- read.csv(flnm, header = TRUE)
#     vals.og <- flimp["Term.Name"] |> unname()
#     vals.short <- flimp["Short.Name"] |> unname()
#     valnames[[field]] <- list(orig = vals.og, short = vals.short)
#   }
#   return(valnames)  
# }
