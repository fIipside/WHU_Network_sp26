######################################################################
# Utility functions for defining and initializing distribution objects
# from the poweRlaw package. 
######################################################################

library(igraph)
library(poweRlaw)

# Get degrees, indegrees, or outdegrees without isolate nodes. 

nonzero_degrees <- function(g) {
	d <- degree(g, mode="total")
	return(d[d != 0])
}

nonzero_indegrees <- function(g) {
	d <- degree(g, mode="in")
	return(d[d != 0])
}

nonzero_outdegrees <- function(g) {
	d <- degree(g, mode="out")
	return(d[d != 0])
}

# Modifies distribution object dis to have parameters set. 
# No returned value. (Why is this an exception to call-by-value?)
initialize_parameter_estimates <- function(dis) {
	xmin <- estimate_xmin(dis)
	dis$setXmin(xmin)
	pars <- estimate_pars(dis)
	dis$setPars(pars) 
}

# Helpers that given the degrees (use one of the above helpers), 
# will return the indicated distribution (save it in a variable). 

initialize_disexp <- function(degrees) {
	dis <- disexp$new(degrees)
    initialize_parameter_estimates(dis)
	return(dis)
}

initialize_dislnorm <- function(degrees) {
	dis <- dislnorm$new(degrees)
	initialize_parameter_estimates(dis)
	return(dis)
}

initialize_displ <- function(degrees) {
	dis <- displ$new(degrees)
    initialize_parameter_estimates(dis)
	return(dis)
}

initialize_dispois <- function(degrees) {
	dis <- dispois$new(degrees)
    initialize_parameter_estimates(dis)
	return(dis)
}

#######################################################################
# Pau