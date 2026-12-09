library(IsingFit)
library(bootnet)
library(tidyverse)

# Flag for whether to load bootstraps from file

bootstraps.saved <- TRUE

# convert TRUE/FALSE -> 0/1
bf.bin <- bf.choice |> mutate(across(starts_with(fields.multi), ~ as.numeric(.x)))

drop.fields <- c("year", "region", "contributor.role", "decade", "id", "short.title")

# drop non-binary variables and low-occurence items
lowprop <- 0.05
low.items <- bf.props |> select(field, item, item.prop) |> filter(item.prop < lowprop) |> 
  filter(field %in% fields.multi) |> select(!matches("item.prop")) |>
  mutate(item = paste(field, item, sep = "."), .keep = "none")

bf.bin.net <- bf.bin |> select(!matches(drop.fields) & !matches(low.items$item)) |> drop_na()


network.fit <- estimateNetwork(bf.bin.net, default = "IsingFit")

# Subset of nodes with any non-zero edges

weights <- qgraph::getWmat(network.fit)
nodes.keep <- rowSums(weights != 0) > 0 # nodes with at least one non-zero edge
weights.nonzero <- weights[nodes.keep, nodes.keep]


if(!bootstraps.saved){
  # Bootstrap for edge parameter CIs
  boot.ci <- bootnet(network.fit, nBoots = 1000)
  
  # Bootstrap for centrality measure stability
  boot.stab <- bootnet(network.fit, nBoots = 1000, type = "case", 
                       statistics = c("strength", "closeness", "betweenness"))
  
  save(boot.ci, boot.stab, file = "6_network_bootstraps.RData")
  
}else{
  load(file = "6_network_bootstraps.RData")
}

