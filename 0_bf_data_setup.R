library(tidyverse)

export.date <- "261013"
export.filename <- paste0("~/CatStat/Data/Scenarios-Export-", export.date, ".csv")
bf <- read.csv(export.filename, header=TRUE)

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

colnames.order <- match(names(bf), colnames.og)

colnames.short <- c("id", "thm.pg", "title", "link", "date", "region", "country", "subnat", "lat", "lon", 
                    "case.contributor", "contributor.role", "website", "intro", "desc", "impact", "year", 
                    "horizon", "sdgs", "eco", "scale", "methods", "outputs", "participants", "themes", 
                    "ipbes.type", "ref1", "ref1.link", "ref2", "ref2.link", "ref3", "ref3.link")

names(bf) <- colnames.short[colnames.order]

fields.multi <- c("sdgs", "eco", "scale", "methods", "outputs", "participants", "ipbes.type")
source("1_multiselect_to_binary.R")
bf.multi <- multi_occ(bf, fields.multi, missing = TRUE, shorten = TRUE)

fields.single <- c("region", "contributor.role")
source("1_tidy_singlechoice.R")
bf.choice <- cbind(bf.multi, bf.single)