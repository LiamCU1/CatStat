library(gllvm)
library(tidyverse)

# Data wrangling

# convert TRUE/FALSE -> 0/1
bf.bin <- bf.choice |> mutate(across(starts_with(fields.multi), ~ as.numeric(.x)))
bf.bin.joint1 <- bf.bin |> select(starts_with(c("ipbes_type", "methods"))) |> 
  drop_na()


# set variable matrices

# explanatory variables are exploratory and target-seeking ipbes_type

x.1 <- bf.bin.joint1 |> select(matches(c("ipbes_type.explore", "ipbes_type.target")))


# Cutting out methods.game because it's low frequency
y.method <- bf.bin.joint1 |> select(starts_with("methods") & !matches("methods.game"))

# fit using the gllvm syntax for wide matrices

fit.joint.1 <- gllvm(y = y.method, x = x.1, family = "negative.binomial", num.lv = 2)

# I got negative variance estimates on some (6) parameters, indicating that the model 
# may not have converged. I'll try again with a different family. Now that I think
# about it, negative binomial is for counts, isn't it.

fit.joint.2.1 <- gllvm(y = y.method, X = x.1, family = "binomial", num.lv = 1)

fit.joint.2.0 <- gllvm(y = y.method, X = x.1, family = "binomial", num.lv = 0, 
                       control.start = list(n.init = 10, starting.val = "res"))

# Negative variance on only 3 parameters this time

fit.joint.3 <- gllvm(y = y.method, x = x.1, family = "binomial", num.lv = 2)
