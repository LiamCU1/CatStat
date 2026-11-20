library(tidyverse)
library(here)

# This script will create 
# (1) a tibble of the bf data in its original format,
# (2) a tiblble of the bf data in occurence (TRUE/FALSE) format for mrcv vars
# (3) a tibble of proportions for variables of interest (fields.choice)

# Some general settings defined at top. Fields of interest defined below

# / DATA SETTINGS / #

export.date <- "261013" # Date of export file we want
shorten.items <- TRUE # Do we want to shorten the "options" for our cat vars?
item.chars <- 10 # If !shorten.items, how many characters will we show from option name on plots?
fill.in.missing.lvls <- TRUE # For multiple response vars, do we want non-appearing items to be noted in the data? 

# / SEMI-UNIVERSAL PLOT SETTINGS / #

nom.colors <- paletteer::paletteer_d("colorBlindness::paletteMartin")
div.colors <- paletteer::paletteer_d("colorBlindness::ModifiedSpectralScheme11Steps")
ord.colors <- paletteer::paletteer_d("colorBlindness::LightBlue2DarkBlue10Steps")
bf.green <- "#198038"
bf.theme <- ggthemes::theme_economist() # Consider adding vertical lines


# / IMPORT DATA FROM CSV / #

export.filename <- paste0(here(), "/Data/Scenarios-Export-", export.date, ".csv")
bf <- read.csv(export.filename, header=TRUE)
bf.wk <- bf |> tibble()

colnames.og <- c("ID", "Thematic page(s)", "Title", "Permalink", "Date Contributed", "Region", "Country", 
                 "Subnational Region", "Latitude", "Longitude", "Case Contributor", "Contributor Role", 
                 "Project Website", "Intro", "Description", "Impact", "Project Year", "Time Horizon", 
                 "Sustainable Development Goals (SDGs)", "Ecosystem(s)", "Scale", "Method(s)", "Output(s)", 
                 "Participants included", "Theme(s)", "IPBES Scenario Type(s)", "Resource 1 (Reference)", 
                 "Resource 1 (Link)", "Resource 2 (Reference)", "Resource 2 (Link)", "Resource 3 (Reference)", 
                 "Resource 3 (Link)")

# The import process converts the parentheses in the column names to periods. So I'll repeat that conversion for my column name vector

colnames.og <- gsub("[\\(\\) ]", ".", colnames.og) 

# We'll reorder the column names in case the file has a different order. 

colnames.order <- match(names(bf.wk), colnames.og)

colnames.short <- c("id", "thm.pg", "title", "link", "date", "region", "country", 
                    "subnat", "lat", "lon", "case.contributor", "contributor.role", 
                    "website", "intro", "desc", "impact", "year", "horizon", "sdgs", 
                    "eco", "scale", "methods", "outputs", "participants", "themes", 
                    "ipbes_type", "ref1", "ref1_link", "ref2", "ref2_link", "ref3", 
                    "ref3_link")

names(bf.wk) <- colnames.short[colnames.order]

# Add short title

bf.wk <- bf.wk |> mutate(short.title = sub("https://biospherefutures.net/scenarios/", "", link), short.title = gsub("//", "", short.title))



# / SINGLE-CHOICE VARIABLES AND LEVELS / #

# Single choice variables
fields.single <- c("region", "contributor.role")
# Multiple response variables
fields.multi <- c("sdgs", "eco", "scale", "methods", "outputs", "participants", "ipbes_type")
# Variables we're interested in
fields.other <- c("id", "short.title", "year")




# Single choice levels

region.levels <- c("Africa", "Asia-Pacific", 
                   "Europe-Central Asia", "International waters",
                   "Latin America + Caribbean", "North America", "")

reg.lvls.short <- c(Africa = "Africa", Asia.Pac = "Asia-Pacific", Euro.C.Asia = "Europe-Central Asia",
                    Int.Waters = "International waters", LAC = "Latin America + Caribbean",
                    N.Am = "North America", None = "")

cont.levels <- c("Project Leader", "Project Member", "Project Client", "Project Participant", "Other")
cont.lvls.short <- c(Leader = "Project Leader", Member = "Project Member", Client = "Project Client", 
                     Participant = "Project Participant", Other = "Other")

decade.levels <- c("2000s", "2010s", "2020s")
d.cuts <- c(2010, 2020)

# / TIDY SINGLE-CHOICE VARS / #

# ADDING DECADE

# Takes: a column of years (string or numeric)
# Returns: a column of decades (factors)
years_to_decades <- function(years){
  decade.levels <- c("2000s", "2010s", "2020s")
  d.breaks <- c(2000, 2010, 2020, 2030)
  
  decades <- years |> as.numeric() |> 
    cut(breaks = d.breaks, labels = decade.levels, right = FALSE)
  
  return(decades)
}

bf.wk <- bf.wk |> mutate(decade = years_to_decades(year), .after = year) |>
  mutate(year = as.numeric(year))
fields.single <- fields.single |> append("decade")

# FACTORIZE REGION AND CONTRIBUTOR



bf.wk <- bf.wk |> mutate(region = fct(region, levels = region.levels),
                         contributor.role = fct(contributor.role, levels = cont.levels))

if(shorten.items){
  bf.wk <- bf.wk |> mutate(region = fct_recode(region, !!!reg.lvls.short),
                           contributor.role = fct_recode(contributor.role, !!!cont.lvls.short))
}


# / MULTIPLE RESPONSE VARIABLES AND LEVELS / #

fields.choice <- c(fields.other, fields.single, fields.multi)
ord.multivars <- c("scale", "decade") # which of the above will we treat as ordinal?

# Must be in same order as fields.multi
lvl.import.filenames <- paste0(
  c("SDGs", "Eco", "Scale", "Methods", "Outputs", "Participants", "IPBES"),
  "-Export.csv")

names(lvl.import.filenames) <- fields.multi

# field = string denoting which field we want levels for
# filenames = vector of filenames to import from, as defined just above
# returns = a named vector of level names, in format needed for fct_recode()
#           Values = longer levels. names = shorter levels
# If something goes wrong, consider checking the files in /Data
import_multi_levels <- function(field, filenames = lvl.import.filenames){
  file.path <- paste0("~/CatStat/Data/", filenames[field])
  name.import <- read.csv(file.path, header = TRUE)
  lvls.og <- name.import[["Term.Name"]]
  lvls.short <- name.import[["Short.Name"]]
  lvls <- lvls.og
  names(lvls) <- lvls.short
  return(lvls)
}

# / TIDY MULTIPLE RESPONSE DATA (OCCURENCE FORMAT) # /


# Helper function for occ_widen_mrcv, handles missing items and column order
# bfdat format: occurence data (for field) after pivot_wider, but before handling NAs
# field: string denoting MRCV variable being handled
# field.lvls: levels of field in named vector format
# missing: boolean - do we want to insert a column of 0s for missing items?
#         Otherwise leave missing values out of the data
# shorten: boolean - should we expect column names in short format?
occ_reorder_cols <- function(bfdat, field, field.lvls, missing, shorten){
  
  place.after <- tail(fields.single, n = 1)
  cols.present <- bfdat |> select(starts_with(field)) |> names()
  cols.all <- c()
  
  # Modify list of expected column names
  if(shorten){
    cols.all <- paste0(field, ".", names(field.lvls))
  }else{
    cols.all <- paste0(field, ".", field.lvls)
  }
  
  cols.match <- match(cols.all, cols.present)
  
  # Check if there are possible values not present in the data
  if(NA %in% cols.match){
    index.missing <- which(cols.match %in% NA)
    items.missing <- cols.all[index.missing]
    if(missing){
      # add column of 0s for each missing item
      for(item in items.missing){
        bfdat <- bfdat |> mutate("{item}" := FALSE)
      }
    }else{
      # remove missing items from expected columns
      cols.all <- cols.all[-index.missing]
    }
  }

  # And reorder columns
  bfdat <- bfdat |> relocate(all_of(cols.all), .after = .data[[place.after]])
  
  return(bfdat)

}


# bfdat should be in untidy format *for field* (as it is in the database)
# field = string denoting which field to convert into occurence data
# missing = boolean: do we want to fill in a column of 0s for missing items?
#         Otherwise leave missing values out of the data
# shorten: boolean - do we want to use short format for this field's items?
occ_widen_mrcv <- function(bfdat, field, missing = fill.in.missing.lvls, 
                           shorten = shorten.items){
  
  field.lvls <- import_multi_levels(field)
  field.pre <- paste0(field, ".")
  
  # Get data into long format and factorize
  bf.occ <- bfdat |> mutate(across(all_of(field), ~ strsplit(.x, split = "|", fixed = TRUE))) |>
    unnest(all_of(field), keep_empty = TRUE) |> mutate(across(all_of(field), ~ fct(.x, levels = field.lvls))) |>
    mutate(value = TRUE, isna = is.na(.data[[field]])) # value is to note values that are present. isna is to note which records are actually missing  this field
  
  # Replace levels with short item names 
  if(shorten){
    bf.occ <- bf.occ |> mutate(across(all_of(field), ~ fct_recode(.x, !!!field.lvls)))
  }
  
  # Pivot data, filling in FALSE, and replace row with NA if data was actually missing
  bf.occ <- bf.occ |> pivot_wider(names_from = .data[[field]], names_prefix = field.pre,
                                  values_from = value, values_fill = FALSE) 
  
  
  # Handle missing columns and column order
  bf.occ <- bf.occ |> occ_reorder_cols(field, field.lvls, missing, shorten)
  
  # Replace values with NA if they're actually missing
  bf.occ <- bf.occ |> mutate(across(starts_with(field.pre), ~ if_else(isna, NA, .x))) |> 
    mutate(isna = NULL)

  # the NA handling process creates a column called field.NA. This cuts that out
  na.col <- paste0(field, ".NA")
  bf.occ <- bf.occ |> select(!matches(na.col))
  
  return(bf.occ)
}

# Applies occ_widen_mrcvs to all desired variables
# bfdat: bf data in untidy format (as from csv)
# m.fields: string vector denoting mrcv fields we should widen
# missing = boolean: do we want to fill in a column of 0s for missing items?
#         Otherwise leave missing values out of the data
# shorten: boolean - do we want to use short format for all items?
occ_widen_all_mrcvs <- function(bfdat, m.fields, missing = fill.in.missing.lvls, 
                                shorten = shorten.items){
  m.fields <- m.fields |> rev() # reversing because of how reordering the cols works
  for(field in m.fields){
    bfdat <- bfdat |> occ_widen_mrcv(field, missing, shorten)
  }
  return(bfdat)
}

bf.choice <- bf.wk |> select(all_of(fields.choice)) |> occ_widen_all_mrcvs(fields.multi)



# / FIND PROPORTIONS / #

# Makes a df of proportions for all multiple response fields
# bfdat should be in TRUE/FALSE occurence format
# m.fields = string vector naming mrcv fields
# Returns: a data frame with columns 
# "field", "item", "item.count", "total.count", "item.prop"
find_mrcv_props <- function(bfdat, m.fields){
  # item.count = count of TRUEs for given item
  # total.count = total observations for given item
  item.ct.fns <- list(item.count = ~ sum(.x == TRUE, na.rm = TRUE), 
                      total.count = ~ sum(!is.na(.x)))
  # The summarise puts the results of the fns in different cols, so the
  # names_pattern in pivot_longer is built to account for that
  bf.m.props <- bfdat |> summarise(across(starts_with(m.fields), item.ct.fns)) |> 
    pivot_longer(everything(), names_to = c("field", "item", ".value"), 
                 names_pattern = "(.*?)\\.(.*)_(.*)") |>
    filter_out(item == "NA") |>
    mutate(item.prop = item.count / total.count)
  return(bf.m.props)
}

# Makes a df of proportions for one single response field
# bfdat should be in TRUE/FALSE occurence format
# s.field = string naming one single choice field
# Returns: a data frame with columns 
# "field", "item", "item.count", "total.count", "item.prop"
find_singlechoice_props <- function(bfdat, s.field){
  # cols must match to be able to stitch rows together later
  propcols <- c("field", "item", "item.count", "total.count", "item.prop")
  # Group by values of {field} and summarize to get item counts
  bf.s.props <- bf.choice |> select(all_of(s.field)) |> group_by(across(all_of(s.field))) |>
    summarize(item.count = n()) |> # now we mutate so column names match 
    mutate(field = s.field, item = .data[[s.field]], 
           total.count = sum(item.count), item.prop = item.count / total.count) |> 
    select(all_of(propcols))
  return(bf.s.props)
}

# Makes a df of proportions for all categorical variables
# bfdat should be in TRUE/FALSE occurence format
# m.fields = string vector naming mrcv fields
# s.fields = string vector naming single choice fields
# Returns: a data frame with columns 
# "field", "item", "item.count", "total.count", "item.prop"
find_all_bfprops <- function(bfdat, m.fields, s.fields){
  m.props <- bfdat |> find_mrcv_props(m.fields)
  s.props <- data.frame()
  for(field in s.fields){
    field.props <- bfdat |> find_singlechoice_props(field)
    s.props <- s.props |> rbind(field.props)
  }
  return(rbind(m.props,s.props))
}

bf.props <- bf.choice |> find_all_bfprops(fields.multi, fields.single)