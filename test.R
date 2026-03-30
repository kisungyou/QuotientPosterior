# test LSM with Karate Club
#
# need to have some basic code to obtain MCMC samples from simple LSM


# prelim ------------------------------------------------------------------
# setup
rm(list=ls())
pacman::p_load(rstudioapi,
               network,
               igraph,
               sna,
               latentnet,
               igraphdata)
setwd(dirname(getActiveDocumentContext()$path))

# data
data("karate", package = "igraphdata")  # 'karate' is an igraph graph
karate <- igraph::upgrade_graph(karate)  # ensure it's the latest igraph version
karate_adj <- as.matrix(igraph::as_adjacency_matrix(karate, type="both"))
g <- network::network(karate_adj, directed=FALSE, matrix.type="adjacency")
rm(karate_adj, karate)

# sanity checks
network::is.directed(g)               # should be FALSE
network::network.size(g)              # N
network::network.edgecount(g)         # number of edges


# fit ---------------------------------------------------------------------
# we shall use "latentnet" package
LPM_fit <- latentnet::ergmm(g ~ euclidean(d=2))

# mcmc samples
LPM_mcmc <- LPM_fit$sample


# simple diagnostics ------------------------------------------------------
# get the deviation from zero
vec_dev_zero = rep(0, 4000)
for (i in 1:4000){
  mcmc_now_colmean = colMeans(LPM_mcmc$Z[i,,])
  vec_dev_zero[i] = sqrt(sum(mcmc_now_colmean^2))
}

# show distribution of deviations and intercept parameters
par(mfrow=c(1,2))
hist(vec_dev_zero, main="Deviation of centers")
hist(LPM_mcmc$beta, main="Intercepts")
