######################################################################
# Analyzing Degree Distributions
# Preferential Attachment and poweRlaw package
######################################################################
# Load utilities 

library(igraph)
library(poweRlaw)

# Set working directory to wherever you have the utilities and graphs.  
# setwd("/Users/suthers/Desktop/Network-Science-Demos")

# You need this for the initialize functions that make it easy 
# to initialize distributions. 
source("PoweRlaw-Utility.R")

######################################################################
# Define more utilities  
######################################################################

# Plotting the results of sample_pa (preferential attachment)
# Kept this simple; elaborate if you wish. 
plot_pa <- function(g, p, m) {
	plot(degree_distribution(g),
	     main=paste("power =", p, "m =", m),  
	     log="xy", xlab="k", ylab="p(k)")
} 

# Plotter for degree distributions and matching curves. 
# Requires that all four distributions be provided. 
# lwd controls width of lines for distributions. 
# lcex controls legend text size. 
# lpos lets you put the legend where you want. 

plot_discrete_distributions <- function(title, disexp, dislnorm, displ, dispois,
                                        lwd=3, lcex=1.0, lpos="topright") {
	# Does not matter which dis you use for the plot: they come out the same. 
    plot(disexp, main=title, xlab="k", ylab="p(k)")
    lines(disexp, col="green", lwd=lwd) 
    lines(dislnorm, col="red", lwd=lwd) 
    lines(displ, col="blue", lwd=lwd) 
    lines(dispois, col="orange", lwd=lwd) 
    legend(lpos, 
           c(paste("exp, xmin =", disexp$getXmin()),
             paste("lnorm, xmin =", dislnorm$getXmin()),
             paste("pl, xmin =", displ$getXmin()),
             paste("pois, xmin =", dispois$getXmin())),
           col=c("green", "red", "blue", "orange"), 
           lty=1, lwd=lwd, cex=lcex)
}

# Add your own utilities here if you wish. 

######################################################################
# 1. Preferential Attachment and Power Law 
# In this problem we generate distributions using sample_pa with
# different numbers of vertices and values of m, and see how well
# they match the power law with bootstrap_p 
######################################################################

# (a) Making and plotting samples (1 pt)
# Using sample_pa, create 9 distributions, with
#   |V|   = 100,000 for all of them 
#   m     = 1, 2, and 4 
#   power = 0.5, 1.0, and 1.2 (power of preferential attaachment)
# Notice that sample_pa makes directed graphs: we'll work with in-degree. 
??sample_pa


# Using methods from Analysis Assignment 4, make a 3x3 plot of these
# distributions arranged systematically so you can see how the 
# distributions change as a function of power and m.  
 

# (b) Estimating probability of fit to power law (1 pt)
# Use initialize_displ and nonzeroin_degrees from our PoweRlaw-Utilities
# to make a displ object for each of your graphs. 


# Then use bootstrap_p on each of the 9 distributions to get the 
# probability and GOF that these are powerlaws. Note: bootstrap_p 
# takes a long time! Use multiple threads if you have multiple cores.
?bootstrap_p
parallel::detectCores()


# (c) Interpretation (1 pt) 
# Put the results in your plot (e.g, in the titles or legends), and
# then interpret the results: where does the BA model depart from 
# power law results, and why? (When done, write your final plot to PNG)


######################################################################
# Matching and Interpreting Degree Distributions 
# 
# In the next two problems we analyze the degree distribution of 
# natural graphs and try to make sense of them. It's partly practice
# of the poweRlaw package, with optional extension to bootstrapping
# xmin and parameters. 
# 
# The pattern: 
# 1. Make the distribution objects with PoweRlaw-Utitity functions
# 2. Plot them with the utility function
# 3. Decide which of the distributions are close enough to test. 
# 4. Use compare_distributions to find the winner. 
# 5. Use bootstrapping to get a more precise estimate of xmin and
#    parameters for these distributions. 
# I am not sure whether we do 5 before 4 ... 
# Some students may elect not to do 5. It was not demonstrated in 
# class and requires that you read the poweRlaw documentation, 
# although I provide an example below. 
# 
######################################################################
# 2 Comic Heroes 
# |V| = 19286, |E| = 96519
# 
# Originally from the Marvel Social Network Networks of super heroes,
# constructed by Cesc Rosselló, Ricardo Alberich, and Joe Miro from
# the University of the Balearic Islands. Originally from 
# http://exposedata.com/marvel/ but this site is no longer available. 
# 
# This particular version is a directed bipartite graph of comic book 
# heroes --> the comic issues they appeared in. So, the out-degree is 
# the distribution of issues heroes have appeared in, and the in-degree
# is the distribution of how many heroes are in an issue. (You might
# enjoy graphing this in Gephi.)
# 
# I chose this network because in-degree and out-degree have different
# meanings and because the distribution matches are visually close, so
# you need to run the statistics to find the winner. 
# 
######################################################################

# Check your path. 
CH <- read_graph("comic-hero-network.net", format="pajek")

# (a) Making and plotting the distribution objects (1 pt)
# Call the initialize_... functions to initialize disexp, dislnorm, 
# displ, and dispois on both nonzero in-degrees and out-degrees. 
# Plot the two distributions with par(mfrow=c(1.2)) to compare side by
# side. When you are happy with it, write out to a png file. A utility
# plotting function is provided for plotting distributions. 

# (b) Comparing distributions for in-degree (1 pt) 
# Use compare_distributions to find the best distribution for in-degree.
# Write up an explanation of why you think the distribution takes the
# form it does. Refer to what you know or can find out about the 
#'natural' network. Turn in: Console of your final successful analysis,
# and a paragraph or more with the explanation.


# (b) Comparing distributions for out-degree (1 pt) 
# Use compare_distributions to find the best distribution for out-degree.
# Write up an explanation of why you think the distribution takes the
# form it does. Refer to what you know or can find out about the 
#'natural' network. Turn in: Console of your final successful analysis,
# and a paragraph or more with the explanation.


######################################################################
# 3. Gnutella peer-to-peer network, August 31 2002
# |V| = 62586, |E| = 147892, degrees [1..95], CC 0.004, mean dist 9.2
# From http://snap.stanford.edu/data/p2p-Gnutella31.html
# A sequence of snapshots of the Gnutella peer-to-peer file sharing network
# from August 2002. There are total of 9 snapshots of Gnutella network 
# collected in August 2002. Nodes represent hosts in the Gnutella network
# topology and edges represent connections between the Gnutella hosts.
# 
# I chose this network because, well, you'll see when you plot the
# in-degree and out-degree separately! The challenge is to figure out
# how to meaningfully match curves and interpret the results. Read the
# relevant parts of this paper 
#   Matei Ripeanu, Adriana Iamnitchi, and Ian Foster. 2002. Mapping the
#   Gnutella Network. IEEE Internet Computing 6, 1 (January 2002), 50-57.
#   DOI=http://dx.doi.org/10.1109/4236.978369
# to find an explanation for the odd distribution shape, and to comment
# on whether their conclusions were correct! (This was published BEFORE
# Clauset, Newman & Moore (2004).) 
######################################################################

# Check your path. 
GNU <- read_graph("p2p-Gnutella31.net", format="pajek")

# (a) Making and plotting the distribution objects (1 pt)
# Call the initialize_... functions to initialize disexp, dislnorm, 
# displ, and dispois on both nonzero in-degrees and out-degrees. 
# Plot the two distributions with par(mfrow=c(1.2)) to compare side by
# side. When you are happy with it, write out to a png file. A utility
# plotting function is provided for plotting distributions. 

# (b) Comparing distributions for in-degree (1 pt) 
# Use compare_distributions to find the best distribution for in-degree.
# Write up an explanation of why you think the distribution takes the
# form it does. Refer to what Ripeanu et al say in their paper, and
# evaluate their claim concerning the degree distribution. Turn in: 
# Console of your final successful analysis, and a paragraph or more
# with the explanation.


# (c) Comparing distributions for out-degree (1 pt)
# Use compare_distributions to find the best distribution for out-degree.
# Write up an explanation of why you think the distribution takes the 
# form it does. Refer to what Ripeanu et al say in their paper, and 
# evaluate their claim concerning the degree distribution. Turn in: 
# Console of your final successful analysis, and a paragraph or more
# with the explanation.


######################################################################
# Extra Credit: bootstrapping to estimate uncertainty in xmin 
# I'll give extra credit if you add an estimate of the uncertainty in 
# xmim, using bootstrap and following Gillespie's guide. Include the 
# histograms of xmin and alpha and the scatterplot of their correlation. 
# You may do this for any or all of the 4 distributions in questions 
# 3 and 4. 
######################################################################

Pau 

