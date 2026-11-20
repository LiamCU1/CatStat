fields.single <- c("year", "contributor.role", "region")

region.levels <- c("Africa", "Asia-Pacific", 
                "Europe-Central Asia", "International waters",
                "Latin America + Caribbean", "North America", "")

reg.lvls.short <- c(Africa = "Africa", Asia.Pac = "Asia-Pacific", Euro.C.Asia = "Europe-Central Asia",
                  Int.Waters = "International waters", LAC = "Latin America + Caribbean",
                  N.Am = "North America", None = "")

cont.levels <- c("Project Leader", "Project Member", "Project Client", "Project Participant", "Other")

decade.levels <- c("2000s", "2010s", "2020s")
d.cuts <- c(2010, 2020)

# Takes: a column of years (string or numeric)
# Returns: a column of decades (factors)
years_to_decades <- function(years){
  decade.levels <- c("2000s", "2010s", "2020s")
  d.breaks <- c(2000, 2010, 2020, 2030)
  
  decades <- years |> as.numeric() |> 
    cut(breaks = d.breaks, labels = decade.levels, right = FALSE)
  
  return(decades)
}


bf.single <- bf |> select(all_of(fields.single)) |>
  mutate(region = fct_recode(fct(region, levels = region.levels), !!!reg.lvls.short)) |>
  mutate(contributor.role = fct(contributor.role, levels = cont.levels)) |> 
  mutate(decade = years_to_decades(year), .keep = "unused")

fields.single <- c("decade", "contributor.role", "region")