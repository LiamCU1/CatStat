library(MRCV)
library(vcd)
library(vcdExtra)


# copied from 2_mrcv_test.R

# bfdata = data frame in observation format (0s and 1s for mrcvs)
# vars = character vector, giving the names of 2 variables to be compared
# returns item response table
bf_mrcv_irtable <- function(bfdata, vars){
  # have to drop any NA rows and any columns with count 0
  bfdata <- bfdata |> select(starts_with(vars)) |> 
    select_if(~ !is.logical(.x) || any(.x)) |> drop_na()
  Inum <- bfdata |> select(starts_with(vars[1])) |> ncol()
  Jnum <- bfdata |> select(starts_with(vars[2])) |> ncol()
  bf.ir <- bfdata |> select(starts_with(vars)) |> item.response.table(Inum, Jnum)
  return(bf.ir)
}

# bfdata = data frame in observation format (0s and 1s for mrcvs)
# vars = character vector, giving the names of 2 variables to be compared
# test.type = string specifying testing approach (see MRCV::MI.test)
# returns marginal independent test results for vars in vars
bf_mrcv_test <- function(bfdata, vars, test.type = "bon"){
  bfdata <- bfdata |> select(starts_with(vars)) |> 
    select_if(~ !is.logical(.x) || any(.x)) |> drop_na()
  Inum <- bfdata |> select(starts_with(vars[1])) |> ncol()
  Jnum <- bfdata |> select(starts_with(vars[2])) |> ncol()
  bf.test <- bfdata |> select(starts_with(vars)) |> 
    MI.test(Inum, Jnum, type = test.type)
  return(bf.test)
}

# copied from 2_single-choice_mosaic.R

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

# new code

# Pulls out a p-value for any pair of categorical variables
# bfdata: should be in occurence / ungrouped format (TRUE/FALSE or 0/1 for mrcvs)
# vars: vector of strings, length 2, naming bf cat variables
# mrcv.test.type: string naming one of the test types for MI.test().
# keep default value for big mrcv vars or we'll have memory issues
bf_gen_indtest_p <- function(bfdata, vars, vars.single, mrcv.test.type = "bon"){
  p <- 0
  var1 <- vars[1]
  var2 <- vars[2]
  if(var1 %in% vars.single && var2 %in% vars.single){
    test <- singles_x2_test(bfdata, vars)
    p <- test$p.value
  }else{
    test <- bf_mrcv_test(bfdata, vars, mrcv.test.type)
    p.index <- paste0("p.value.", mrcv.test.type)
    p <- test[[mrcv.test.type]][[p.index]]
  }
  return(p)
}

# Run across all variables
# something something combn to get combinations, map2 across 2 vectors, p.adjust, long format, geom_tile

bf_test_all_independence <- function(bfdata, fields, mrcv.test.type = "bon", adj.p = "holm"){
  field.pairs <- combn(fields, 2)
  var1 <- field.pairs[1,] # these are named var1 and var2 because they'll be the
  var2 <- field.pairs[2,] # columns in the output tibble
  results <- tibble(var1, var2) |>
    mutate(p.value = map2_dbl(var1, var2, 
                              \(x,y) bf_gen_indtest_p(bfdata, c(x,y), fields.single)))
  if(!is.null(adj.p)){
    results <- results |> mutate(p.adjusted = p.adjust(p.value, adj.p))
  }
  return(results)
}

# Creates data frame containing p-values for each pair of items for 2 mrcvs
# fields.pair = vector of 2 multiple choice fields
# s.fields = single-choice fields, to make sure we exclude them from this method
# mrcv.test.type = see mrcv::MI.test()
bf_mrcv_item_inds <- function(bfdata, fields.pair, s.fields, mrcv.test.type = "bon"){
  if(any(fields.pair %in% s.fields)){
    return()
  }
  test <- bfdata |> bf_mrcv_test(fields.pair, test.type = mrcv.test.type)
  pij.index <- paste0("X.sq.S.ij.p.", mrcv.test.type)
  pij.values <- test[[mrcv.test.type]][[pij.index]]
  pij.df <- pij.values |> data.frame() |> rownames_to_column("var1") |> as_tibble() |> 
    separate_wider_delim(var1, delim = ".", 
                         names = c("var1", "var1.item"), too_many = "merge") |> 
    pivot_longer(-starts_with("var1"), names_to = c("var2", "var2.item"), 
                 names_pattern = "(.*?)\\.(.*)", values_to = "p.value")
  return(pij.df)
}

# Creates data frame containing p-values for each pair of items for all mrcvs, pairwise
# bfdata: should be in binary/logical observation format
# m.fields: string vector, listing mrcv variables
# s.fields: string vector, listing single-choice variables (to make sure to exclude them)
# mrcv.test.type = see mrcv::MI.test()
find_all_mrcv_item_inds <- function(bfdata, m.fields, s.fields, mrcv.test.type = "bon"){
  allpij.df <- data.frame()
  field.pairs <-  combn(m.fields, 2)
  for(i in 1:dim(field.pairs)[2]){
    pair <- field.pairs[,i]
    pair.pij.df <- bf_mrcv_item_inds(bfdata, pair, s.fields, mrcv.test.type)
    allpij.df <- allpij.df |> rbind(pair.pij.df)
  }
  allpij.df <- allpij.df |> mutate(var1 = fct(var1, levels = fields.multi),
                                   var2 = fct(var2, levels = fields.multi))
  return(allpij.df)
}
