library(tidyverse)
library(car) # companion to applied regression, recommended by Agresti
library(MRCV)
library(broom)

# Data wrangling

# convert TRUE/FALSE -> 0/1
bf.bin <- bf.choice |> mutate(across(starts_with(fields.multi), ~ as.numeric(.x)))


# add columns recording whether cases are multiscale
bf.bin <- bf.bin |> mutate(n.scale = rowSums(across(starts_with(c("scale")))),
                           scale.multi = as.numeric(n.scale > 1), 
                           .after = scale.7.global)

new.scale.cols <- c("n.scale", "scale.multi")

# add column recording max scale level. Note: requires scales to be in right order

bf.bin <- bf.bin |> mutate(scale.max = max.col(across(starts_with("scale") & 
                                                        !matches(new.scale.cols)), 
                                               ties.method = "last"),
                           scale.5 = scale.max == 5,
                           .after = scale.7.global) 

new.scale.cols <- new.scale.cols |> append(c("scale.max", "scale.5"))

bf.bin <- bf.bin |> select(!matches(c("id", "short.title"))) # cut out descriptive cols

# I want to see 3-way contingency tables (2 x 2 x 2) for scale, eco, and ipbes type.
# Specifically, the explanatory variables will be whether a case is multiscale
# and whether it's urban. The dependent variables will be whether the case is
# exploratory / target seeking, respectively.

bf.bin |> select(scale.multi, eco.urban, ipbes_type.explore) |> ftable()

bf.bin |> select(scale.multi, eco.urban, ipbes_type.target) |> ftable()

# Right away, we see that there just aren't enough multiscalar cases to do anything
# with. So let's exclude consideration of multiscalarity (including interactions between scale items)
# from the analysis.


bf.bin |> select(ipbes_type.target, eco.urban, ipbes_type.explore) |> ftable()

# However, we do see that target-seeking urban cases are much less likely to be 
# exploratory than non-target-seeking cases. I'd want to chalk that up to simple
# exclusion between ipbes types, but the odds-ratio is not very similar between
# levels of ipbes_type.target. I don't know what to make of this.


# Now I'll try to do purposeful selection of variables. Scale.5 because it has the
# highest proportion of exploratory cases

# Creates a table to help select model terms, as in Agresti chapter 5. Contains
# various glm attributes of interest, including comparison to a nested model
# dat: data we want to model
# formulas: named vector of strings containing model formulas (for glm)
# compare.name: string, model deviance will be compared to. Must be one of the names
# of the formulas vector
# dist.family: string, see "family" argument of glm()
make_selection_table <- function(dat, formulas, compare.name, dist.family = "binomial"){
  varselect <- data.frame(formulas) |> 
    rownames_to_column(var = "Variables") |>
    mutate(formula = formulas, .keep = "unused") |> 
    as_tibble() |> rowwise() 
  
  varselect <- varselect |>
    mutate(model = list(glm(formula, family = dist.family, data = dat))) |>
    mutate(Deviance = model$deviance, df = model$df.residual, AIC = model$aic) |> ungroup()
  
  compare_dev <- varselect |> filter(Variables == compare.name) |> select(Deviance) |> 
    unlist()
  
  compare_df <- varselect |> filter(Variables == compare.name) |> select(df) |> 
    unlist()
  
  varselect <- varselect |> 
    mutate(compare.to = compare.name, dev.diff = compare_dev - Deviance,
           df.diff = compare_df - df,
           p.diff = pchisq(dev.diff, df.diff, lower.tail = FALSE))
  
  return(varselect)
}

main_effects_str <- c("1", 
                      "region",
                      "decade",
                      "scale.max",
                      "scale.5",
                      "eco.urban",
                      "methods.workshop",
                      "methods.art",
                      "participants.youth") 

main_effects_str <- paste("ipbes_type.explore ~", main_effects_str) |>
  set_names(c("None", "R", "D", "S.M", "S.5", "U", "Wk", "Art", "Yth"))


expl_varselect <- bf.bin |> make_selection_table(main_effects_str, "None")

# We find that Urban ecosystems are the most significant explanatory variable.
# Region, Decade, and scale 5 (medium country) are also reasonably good. But what
# if I add year?

main_effect_add <- c("1", "year")
main_effect_add <- paste("ipbes_type.explore ~", main_effect_add) |>
  set_names(c("None", "Yr"))

expl_varselect <- expl_varselect |> rbind(make_selection_table(bf.bin, main_effect_add, "None"))

# Doesn't have a very strong effect on its own.

formulas_2 <- c("1",
                "region",
                "year",
                "scale.max",
                "scale.5",
                "methods.workshop",
                "methods.art",
                "participants.youth")

formulas_2 <- paste("ipbes_type.explore ~ eco.urban +", formulas_2)

formulas_2.nm <- c("", "R", "Yr","S.M", "S.5", "Wk", "Art", "Yth")
formulas_2.nm <- paste0("U+", formulas_2.nm)

names(formulas_2) <- formulas_2.nm

expl_varselect_urb <- make_selection_table(bf.bin, formulas_2, "U+")

# Scale 5 has a moderate effect

formulas_3 <- c("1",
                "region",
                "year",
                "methods.art",
                "participants.youth",
                "eco.urban:scale.5")

formulas_3 <- paste("ipbes_type.explore ~ year + eco.urban +", formulas_3)

formulas_3.nm <- c("", "R", "Yr", "Art", "Yth", "U*S5")
formulas_3.nm <- paste0("U+S5+", formulas_3.nm)

names(formulas_3) <- formulas_3.nm

expl_varselect_urbscl <- bf.bin |> make_selection_table(formulas_3, "U+S5+")

# The interaction term has a somewhat significant effect, but it only resolves
# 3 deviance, and reduces the AIC. not worth the loss of interpretability
