######################################################################
# Degree Distribution Demo
# Applying poweRlaw to analyze degree distribution of networks.  
# 
# Run through this before doing assignment. 
######################################################################
library(igraph)
library(poweRlaw)

# Modify as needed or set at console or in IDE. 


source("PoweRlaw-Utility.R")

######################################################################
# Utility Plotter 
######################################################################

# Requires all four distributions. With some logic we could make any optional. 
# lwd controls width of lines for distributions. 
# lcex controls legend graphics size (mainly text)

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

######################################################################
# IN CLASS TUTORIAL 
######################################################################
# Internet Routers
# |V| = 22963, |E| = 48436, undirected
# In class 2016 we stopped before compare_distributions. I meant it to
# be class activity but we were out of time. 
######################################################################

IR <- read.graph("internet_routers-22july06.gml", format="gml")
summary(IR)

########################################
# Make the candidate distributions, using our utility function. 

# Exponential 
IR.disexp <- initialize_disexp(nonzero_degrees(IR))
# Log normal 
IR.dislnorm <- initialize_dislnorm(nonzero_degrees(IR))
# Power Law
IR.displ <- initialize_displ(nonzero_degrees(IR))
# Poisson
IR.dispois <- initialize_dispois(nonzero_degrees(IR))

########################################
# Plot the distributions for initial assessment

quartz("Internet Routers", 5, 5) # scale this as you see fit
plot_discrete_distributions("Internet Routers", IR.disexp, IR.dislnorm, IR.displ, IR.dispois)

# Poisson is clearly out. Main competitors are pl and lnorm. 

# This is how to save that plot to a file (optional). 
png("Internet-Routers-Distribution.png", 450, 450)
plot_discrete_distributions("Internet Routers", IR.disexp, IR.dislnorm, IR.displ, IR.dispois) 
dev.off()

########################################
# Comparisons: comparison of exp to pl 
# For tutorial purposes let's compare exp to pl, as we can see exp
# is a bad fit, so it will be obvious how to interpret the numbers. 

# Set both distributions to same xmin (required for comparison) and 
# recompute parameters for the one we had to change. We'll extend 
# pl to xmin = 1 because exp would clearly fail for xmin at 5.
# (Note use of parens to see the value that results.) 

(IR.displ$setXmin(IR.disexp$getXmin()))
IR.displ$setPars(estimate_pars(IR.displ))

# Do the comparison 
IR.displ.vs.disexp <- compare_distributions(IR.displ, IR.disexp)

# Test Statistic. Sign indicates which is prefered: the first
# if positive, the second if negative. 
#  Magnitude will be translated to significance below. 
IR.displ.vs.disexp$test_statistic

# Clearly pl is preferred over exp, as the sign is positive. 

# Probability that the first one (displ) matches the data. 
# (Higher values are better; 1.0 is maximum possible.) 
IR.displ.vs.disexp$p_one_sided

# Again, pl matches the data well, even when extended to full range. 

# Probability that the two are actually equally good. High values
# mean they are similar; low values mean they are quite different. 
IR.displ.vs.disexp$p_two_sided

# It's a low probability they come from the same distribution: 
# the distributions are different. 

########################################
# Comparisons: pl vs lnorm 
# Now let's compare two distributions that are harder to tell 
# apart from the visualization. The sequence of commands is the 
# sequence you will repeat for the other networks you study, except
# that you may need to double it for indegree and outdegree. 

# Since lnorm has a larger xmin, set pl to same xmin as dislnorm 
# and recompute parameters. When you study other distributions 
# you'll need to pick the xmin range. 
(IR.displ$setXmin(IR.dislnorm$getXmin()))
IR.displ$setPars(estimate_pars(IR.displ))

# Do the comparison 
IR.displ.vs.dislnorm <- compare_distributions(IR.displ, IR.dislnorm)
IR.displ.vs.dislnorm$test_statistic
IR.displ.vs.dislnorm$p_one_sided
IR.displ.vs.dislnorm$p_two_sided

# Although there is a slight preference for dislnorm, the one-sided
# test for this preference is not significant (too low), and the 
# two-sided test suggests it's likely they could be from the same
# distribution, though it is not conclusive. 

######################################################################
# PRE-HOMEWORK TUTORIAL 
# We now do the analysis on another graph, to get you ready for the 
# homework. This is a directed graph so we do both in- and out-degree. 
######################################################################
# Wikipedia vote network
# http://snap.stanford.edu/data/wiki-Vote.html
# |V| = 7115, |E| = 103689, Simple Directed 
# Nodes in the network represent wikipedia users, and a directed edge
# from node i to node j represents that user i voted on whether user j
# should become an administrator (signs are not included). 
######################################################################
# This demo shows how to do it for both in-degree and out-degree
# distribution. You can figure out the rest from the comments above. 

WV <- read_graph("Wiki-Vote.gml", format="gml")
summary(WV)

# Make the distributions in both directions. Takes a minute. 
WV.i.disexp   <- initialize_disexp(nonzero_indegrees(WV))
WV.o.disexp   <- initialize_disexp(nonzero_outdegrees(WV))
WV.i.dislnorm <- initialize_dislnorm(nonzero_indegrees(WV))
WV.o.dislnorm <- initialize_dislnorm(nonzero_outdegrees(WV))
WV.i.displ    <- initialize_displ(nonzero_indegrees(WV))
WV.o.displ    <- initialize_displ(nonzero_outdegrees(WV))
WV.i.dispois  <- initialize_dispois(nonzero_indegrees(WV))
WV.o.dispois  <- initialize_dispois(nonzero_outdegrees(WV))

# Plot both in- and out-degree. 
quartz("Wikipedia Votes", 10, 5)
par(mfrow=c(1,2))
plot_discrete_distributions("Wikipedia Votes In-degree", WV.i.disexp, WV.i.dislnorm, WV.i.displ, WV.i.dispois, lpos="bottomleft")
plot_discrete_distributions("Wikipedia Votes Out-degree", WV.o.disexp, WV.o.dislnorm, WV.o.displ, WV.o.dispois, lpos="bottomleft")

# To write it out to a file 
# (optional here, but do it for homework analyses) 
png("Wikipedia-Votes-Distribution.png", 900, 450)
par(mfrow=c(1,2))
# repeat the above two plot commands here 
dev.off()

# Clearly the in-degree and out-degree distributions differ. 
# Even without comparing distributions we can make observations. 
# * The maximum value for out-degree (voting) is higher than 
#   in-degree (being voted on). 
# In-Degree
# * How do you explain the cutoff for low k in the in-degree graph, 
#   given that in-degree is how many people vote (pro or con) on
#   a candidate? Most of the time if there is an election more than
#   a few people will participate. This is similar to initial 
#   attractiveness. 
# * The higher part of the curve appears to be fit well by lnorm 
#   or pl (exp has a high xmin): I'd run compare_distributions. 
# * Different explanations may be needed for low and high regions
#   of the degree distribution. 
# Out-degree 
# * There is a low degree power-law fit, but this does not count
#   as we are concerned with the trend in the tail. 
# * In the higher degrees lnorm and exp are close: We need a 
#*   compare_distributions run-off.
# * In either case, the high degree cutoff may be because a voter
#   has only so much time and can't vote in all elections. 

##########
# Indegree
# Let's test indegree with preference for lower xmin distributions. 
# So compare lnorm to pl, with our guess from the graph being 
# that lnorm is better. 
(WV.i.dislnorm$setXmin(WV.i.displ$getXmin()))
WV.i.dislnorm$setPars(estimate_pars(WV.i.dislnorm))
WV.i.dislnorm.vs.displ <- compare_distributions(WV.i.dislnorm, WV.i.displ)
WV.i.dislnorm.vs.displ$test_statistic
WV.i.dislnorm.vs.displ$p_one_sided
WV.i.dislnorm.vs.displ$p_two_sided

# I take that as evidence for lnorm. But we should ask whether exp
# is stronger on the higher range it matches. 
(WV.i.dislnorm$setXmin(WV.i.disexp$getXmin()))
WV.i.dislnorm$setPars(estimate_pars(WV.i.dislnorm))
WV.i.dislnorm.vs.disexp <- compare_distributions(WV.i.dislnorm, WV.i.disexp)
WV.i.dislnorm.vs.disexp$test_statistic
WV.i.dislnorm.vs.disexp$p_one_sided
WV.i.dislnorm.vs.disexp$p_two_sided

# So we can't tell these distributions apart for the higher range, 
# but clearly lnorm matches more of the curve. In fact, if we redo
# the above but forcing exp to try to match the lower degree 
# range (I have to recompute both for 57), we get 
WV.i.dislnorm$setXmin(57)
WV.i.dislnorm$setPars(estimate_pars(WV.i.dislnorm))
WV.i.disexp$setXmin(57)
WV.i.disexp$setPars(estimate_pars(WV.i.disexp))
WV.i.dislnorm.vs.disexp57 <- compare_distributions(WV.i.dislnorm, WV.i.disexp)
WV.i.dislnorm.vs.disexp57$test_statistic
WV.i.dislnorm.vs.disexp57$p_one_sided
WV.i.dislnorm.vs.disexp57$p_two_sided

# Now it is much clearer that Log Normal can handle more of the range. 
# Compared to power law, log normal indicates a high degree cutoff. 
# There is apparently a limit to how many people vote in an election:
# there are 7,066 participants (see documentation), so that in itself
# is a hard limit to hub size, but other factors cap it to around 500. 

###########
# Outdegree 
# Now onto out-degree. There is really no point in matching pl
# against the others: it was only fit to the low portion of the curve. 
# The candidates are again lnorm and exp, with lnorm potentially 
# matching more of the curve. Again I will match both the ranges:
# xmin=19 and xmin=147. 

WV.o.dislnorm$getXmin()
WV.o.disexp$getXmin()

# 19. First two lines are not needed first time but are included 
# to reset if you run this again. 
WV.o.dislnorm$setXmin(19)
WV.o.dislnorm$setPars(estimate_pars(WV.o.dislnorm))
WV.o.disexp$setXmin(19)
WV.o.disexp$setPars(estimate_pars(WV.o.disexp))
WV.o.dislnorm.vs.disexp19 <- compare_distributions(WV.o.dislnorm, WV.o.disexp)
WV.o.dislnorm.vs.disexp19$test_statistic
WV.o.dislnorm.vs.disexp19$p_one_sided
WV.o.dislnorm.vs.disexp19$p_two_sided
# That's good evidence for lnorm being the best match for the larger range. 

# Now for the higher range starting at 147. Need to recompute both. 
WV.o.dislnorm$setXmin(147)
WV.o.dislnorm$setPars(estimate_pars(WV.o.dislnorm))
WV.o.disexp$setXmin(147)
WV.o.disexp$setPars(estimate_pars(WV.o.disexp))
WV.o.dislnorm.vs.disexp147 <- compare_distributions(WV.o.dislnorm, WV.o.disexp)
WV.o.dislnorm.vs.disexp147$test_statistic
WV.o.dislnorm.vs.disexp147$p_one_sided
WV.o.dislnorm.vs.disexp147$p_two_sided
# Here there is a slight preference for lnorm (even though we are in
# exp's "territory"), but not totally clear evidence. 

# I'd prefer lnorm because it handles a broader degree range, but 
# in either case the message is that in Wikipedia voting, out-degree
# (voting for others) has a high degree cutoff. Why might this be
# the case? If this were a homework problem you would now answer
# that question. If you read the documentation, there were 2,794 
# elections, providing a hard upper limit, and we can also consider 
# that a person may only have time to vote in a subset of these. 

######################################################################
# Pau.
