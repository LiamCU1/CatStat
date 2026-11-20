library(MRCV)
library(vcd)
library(vcdExtra)

# bfdata = data frame in observation format (0s and 1s for mrcvs)
# vars = character vector, giving the names of 2 variables to be compared
# returns item response table
bf_mrcv_irtable <- function(bfdata, vars){
  Inum <- bfdata |> select(starts_with(vars[1])) |> ncol()
  Jnum <- bfdata |> select(starts_with(vars[2])) |> ncol()
  bf.ir <- bfdata |> select(starts_with(vars)) |> item.response.table(Inum, Jnum)
  return(bf.ir)
}

# bfdata = data frame in observation format (0s and 1s for mrcvs)
# vars = character vector, giving the names of 2 variables to be compared
# test.type = string specifying testing approach (see MRCV::MI.test)
# returns marginal independent test results for vars in vars
bf_mrcv_test <- function(bfdata, vars, test.type = "rs2"){
  Inum <- bfdata |> select(starts_with(vars[1])) |> ncol()
  Jnum <- bfdata |> select(starts_with(vars[2])) |> ncol()
  bf.test <- bfdata |> select(starts_with(vars)) |> 
    MI.test(Inum, Jnum, type = test.type)
  return(bf.test)
}

# Below: the version of the mrcv test function that allows 
# the user to test a variable against itself

# bf_mrcv_test <- function(bfdata, vars, test.type = "rs2"){
#   # Doing it this way in case I want to test a variable against itself
#   bfv1 <- bfdata |> select(starts_with(vars[1]))
#   Inum <- bfv1 |> ncol()
#   bfv2 <- bfdata |> select(starts_with(vars[2]))
#   names(bfv2) <- names(bfv2) |> paste("1")
#   Jnum <- bfv2 |> ncol()
#   bf.test <- cbind(bfv1, bfv2) |> select(starts_with(vars)) |> 
#     MI.test(Inum, Jnum, type = test.type)
#   return(bf.test)
# }

# Setup matrix for naive test
x <- bf.choice |> select(starts_with(c("ipbes.type", "methods"))) |> data.matrix()
x[!rowSums(is.na(x)),] |> crossprod()