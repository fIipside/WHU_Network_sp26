
setwd("~/nut/Teaching/network/R/random_network")
setwd("E:/nut/Teaching/network/R/random_network")
library(sand)
library(igraph)
library(poweRlaw)


# Read in the natural graphs to be modeled, and make random graphs 
# with the same |V| and |E| 

# Network Science 
ns <- read.graph("netscience.graphml", format="graphml")
ns 
r.ns <- sample_gnm(1589,2742)
r.ns

# EuroSis WebAtlas 
wa <- read.graph("WebAtlas_EuroSiS.graphml", format="graphml")
wa 
r.wa <- sample_gnm(1285,6462)
r.wa

# Predict regime (subcritical, critical, supercritical, connected)
# by comparing mean degree to natural log of |V| = N 
mean(degree(ns))
log(1589)
mean(degree(wa))
log(1285)

# Compare component distributions of natural to random model 
# and see whether this fits the above prediction 
table(sapply(decompose(ns), vcount))
table(sapply(decompose(r.ns), vcount))
table(sapply(decompose(wa), vcount))
table(sapply(decompose(r.wa), vcount))

# Distances are modeled well 
mean_distance(ns)
mean_distance(r.ns)
mean_distance(wa)
mean_distance(r.wa)

# Transitivity is too low in random graphs 
transitivity(ns, type="global")
transitivity(r.ns, type="global")
transitivity(wa, type="global")
transitivity(r.wa, type="global")

# Let's compare degree distributions 
w.rmodel <- quartz("Modeling Natural Graphs with Random Graphs", 10, 10)
par(mfrow=c(2,2))
plot(degree_distribution(ns), main="NetSCi", xlab="degree", ylab="proportion")
plot(degree_distribution(r.ns), main="G(1589,2742)", xlab="degree", ylab="proportion")
plot(degree_distribution(wa), main="WebAtlas", xlab="degree", ylab="proportion")
plot(degree_distribution(r.wa), main="G(1285,6462)", xlab="degree", ylab="proportion")

# Write out the random graphs to visualize in Gephi. 
write.graph(r.ns, "netscience-random.graphml", format="graphml")
write.graph(r.wa, "WebAtlas_EuroSiS-Random.graphml", format="graphml")
dir()

######################################################################
# Plotting the evolution of random networks with respect to "regimes"
# and phase transitions. See Barabasi section 3.6 and Figure 3.7.
######################################################################

# Subcritical Regime: 0 < <k> < 1, so 2|E| < |V| 
# Since V|V = 100, choose 25 < 50 = 1/2|V| edges 
gnm.100.25 <- sample_gnm(100, 25)
plot(gnm.100.25, vertex.label=NA, vertex.size=3, main="Subcritical G(100,25)")

# Critical point: <k> = 1 so |E| = 1/2|V| 
gnm.100.50 <- sample_gnm(100, 50)
plot(gnm.100.50, vertex.label=NA, vertex.size=3, main="Critical G(100,50)")

# Supercritical regime: 1 < <k> < lnN = 4.605
# Setting |E| = 100 gives us <k> = 2. 
gnm.100.100 <- sample_gnm(100, 100)
plot(gnm.100.100, vertex.label=NA, vertex.size=3, main="Supercritical G(100,100)")

# Connected Regime begins at <k> = ln N = 4.605 
# so with 100 edges (100*4.605)/2 = about 230. Set 250 to be clearly over boundary  
gnm.100.250 <- sample_gnm(100, 250)
plot(gnm.100.250, vertex.label=NA, vertex.size=3, main="Connected G(100,250)")

########## Component distributions 
# Verify that the giant component appears as predicted by Barabasi's analysis 
table(sapply(decompose.graph(gnm.100.25), vcount))
table(sapply(decompose.graph(gnm.100.50), vcount))
table(sapply(decompose.graph(gnm.100.100), vcount))
table(sapply(decompose.graph(gnm.100.250), vcount))

########## Mean distance 
# Show that random graphs model the small world phenomenon well 
mean_distance(gnm.100.25)
mean_distance(gnm.100.50)
mean_distance(gnm.100.100)
mean_distance(gnm.100.250)

########## Transitivity 
# However, random graphs have very low transitivity 
transitivity(gnm.100.25, type="global")
transitivity(gnm.100.50, type="global")
transitivity(gnm.100.100, type="global")
transitivity(gnm.100.250, type="global")


# Mac OS X only. Make a window manually in other OS 
###the code quartz works in Mac
########## Degree Distributions 
# Their degree distributions are Poisson-like 

w <- quartz("Degree Distributions", 10, 10)
par(mfrow=c(2,2))
plot(degree_distribution(gnm.100.25), main="G(100,25)", xlab="degree", ylab="proportion")
plot(degree_distribution(gnm.100.50), main="G(100,50)", xlab="degree", ylab="proportion")
plot(degree_distribution(gnm.100.100), main="G(100,100)", xlab="degree", ylab="proportion")
plot(degree_distribution(gnm.100.250), main="G(100,250)", xlab="degree", ylab="proportion")

w <- quartz("Degree Histograms", 10, 10)
par(mfrow=c(2,2))
hist(degree(gnm.100.25), col="lightblue", xlab="Degree", ylab="Frequency", main="G(100,25)")
hist(degree(gnm.100.50), col="lightblue", xlab="Degree", ylab="Frequency", main="G(100,50)")
hist(degree(gnm.100.100), col="lightblue", xlab="Degree", ylab="Frequency", main="G(100,100)")
hist(degree(gnm.100.250), col="lightblue", xlab="Degree", ylab="Frequency", main="G(100,250)")

######################################################################
# Examples of how the Configuration or Degree Sequence Model works 
# Modified from Statistical Analysis of Network Data with R
######################################################################
# Elaboration on the SAND example of the configuration model or "degree sequence game"
# using updated methods. 

?degree.sequence.game # has been replaced with ... 
?sample_degseq 

# Two configuration models for a given degree sequence ...
degs <- c(1,1,1,2,2,2,2,3,3,3,3,4,4,5)
g1 <- sample_degseq(degs, method="vl")
g2 <- sample_degseq(degs, method="vl")

# plotting them ... are they the same? 
quartz("Configuration Model", 10, 5)
par(mfrow=c(1,2))
plot(g1, vertex.label=NA, main="sample g1")
plot(g2, vertex.label=NA, main="sample g2")

# same number of vertices and same number of edges, but not isomorphic 
c(vcount(g1), vcount(g2))
c(ecount(g1), ecount(g2))
isomorphic(g1, g2)

##########################################################
# Simple example from SAND of matching to a real network, 
# the yeast protein-protein interaction network 

library(sand) # It's in this library, or we could read in the file 
data(yeast)
yeast

# Get the degree sequence so we can replicate it 
yeast.degrees <- degree(yeast)
fake.yeast <- sample_degseq(yeast.degrees, method="vl")
all(degree(yeast) == degree(fake.yeast))
# Not necessary for demo ... 
quartz("Yeast Degree Distribution")
plot(degree_distribution(yeast))

# So the degree sequence is the same, but what about other metrics? 
diameter(yeast)
diameter(fake.yeast)
mean_distance(yeast, directed=FALSE)
mean_distance(fake.yeast, directed=FALSE)
transitivity(yeast, type="global")
transitivity(fake.yeast, type="global")
transitivity(yeast, type="average")
transitivity(fake.yeast, type="average")

# Now let's try degree-preserving rewiring (this is not in SAND)
?rewire 
?keeping_degseq
vcount(yeast) 
# Want to iterate enough to be sure the result is random
# I would recommend a factor of 10 but for class time we do 1 
rewired.yeast <- rewire(yeast, with=keeping_degseq(niter=vcount(yeast)*1))
diameter(rewired.yeast)
mean_distance(rewired.yeast)
transitivity(rewired.yeast, type="average")
transitivity(rewired.yeast, type="global")


######################################################################
# Examples of the Small World model  
# Modified from Statistical Analysis of Network Data with R
######################################################################

# Basic idea of what it looks like: a lattice with random rewiring
g.ws <- sample_smallworld(1, 25, 5, 0.05)
quartz("Small World Example from SAND")
par(mfrow=c(1,1))
plot(g.ws, layout=layout.circle, vertex.label=NA, vertex.size=2)
transitivity(g.ws, type="global")
mean_distance(g.ws)
?sample_smallworld
###g.ws <- sample_smallworld(1, 25, 5, 0.1)

# Let's look at a larger unmodified lattice as a starting point. 
g.lat100 <- sample_smallworld(1, 100, 5, 0)
quartz("Circular Lattice of 100, Unmodified")
plot(g.lat100, layout=layout.circle, vertex.label=NA, vertex.size=2)
transitivity(g.lat100, type="global")
diameter(g.lat100)
mean_distance(g.lat100)
##1 means lattice, 100 nodes, 5 is average degree, 0.05 rewire
# Now lets rewire only 5% of the edges 
g.ws100 <- sample_smallworld(1, 100, 5, 0.05)
quartz("Circular Lattice of 100, Modified")
plot(g.ws100, layout=layout.circle, vertex.label=NA, vertex.size=2)
transitivity(g.ws100, type="global")
diameter(g.ws100)
mean_distance(g.ws100)

#############################################################
# It turns out that only a small amount of rewiring is needed
# to get shorter distances while retaining high transitivity. 
# Let's graph the tradeoff 

powers <- seq(-4, -0.5, 0.1) # These will be powers of 10
powers
len <- length(powers) # to control iteration
len 
cl <- numeric(len)   # to accumulate clustering results 
cl
pl <- numeric(len)   # to accumulate path length results 
ntrials <- 10 # controls iteration of inner loop: 100 would be better but class time precious 

# Here is the sampling simulation. I will explain this for non-programmers in class 
for (i in (1:len)) { 
  cat(i, " ") # Just so we know it is making progress towards len 
  cltemp <- numeric(ntrials)
  pltemp <- numeric(ntrials)
  for (j in (1:ntrials)) { 
    g <- sample_smallworld(1, 1000, 10, 10^powers[i]) # latter term is probability
    cltemp[j] <- transitivity(g, type="global")
    pltemp[j] <- mean_distance(g, directed=FALSE)
  }
  cl[i] <- mean(cltemp)
  pl[i] <- mean(pltemp)
}

# Plot the results. (Study of the plot command will be instructive)
quartz("Transitivity and Distance as Function of Rewiring Probability")
plot(powers, cl/max(cl), ylim=c(0,1), lwd=3, type="l", col="blue", xlab=expression(log[10](p)), ylab="Transitivity and Average Distance")
lines(powers, pl/max(pl), lwd=3, col="red")

######################################################################
# Examples of SIR model   
# Modified from Statistical Analysis of Network Data with R
######################################################################
gl <- list()
gl$ba <- barabasi.game(250, m=5, directed=FALSE)
gl$er <- erdos.renyi.game(250, 1250, type=c("gnm"))
gl$ws <- watts.strogatz.game(1, 100, 12, 0.01)
# Infection rate and recovery rate
beta <- 0.5
gamma <- 1
# Run ntrials trials 
ntrials <- 100
###C8
sim <- lapply(gl, sir, beta=beta, gamma=gamma, no.sim=ntrials)

# plot total number of infectives for each network 
plot(sim$er)
plot(sim$ba, color="palegoldenrod", median_color="gold", quantile_color="gold")
plot(sim$ws, color="pink", median_color="red", quantile_color="red")

# plot a comparison of the medians 
# find the max values across the three data sets for the plot
x.max <- max(sapply(sapply(sim, time_bins), max))
 y.max <- 1.05 * max(sapply(sapply(sim, function(x) median(x)[["NI"]]), max, na.rm=TRUE))
 # plot ER against the coordinates
plot(time_bins(sim$er), median(sim$er)[["NI"]],type="l", lwd=2, col="blue", xlim=c(0, x.max), ylim=c(0, y.max), xlab="Time",
 ylab=expression(N[I](t)))
# add lines for BA and WS 
lines(time_bins(sim$ba), median(sim$ba)[["NI"]],lwd=2, col="gold")
lines(time_bins(sim$ws), median(sim$ws)[["NI"]], lwd=2, col="red")
# Add the legend
legend("topright", c("ER", "BA", "WS"), col=c("blue", "gold", "red"), lty=1)









########need to revise 


################################################################################
# Activity 
# Let's try with our own rather large graph. How does information spread in 
# TI chat network as compared to random ER and BA? 
################################################################################

NS <- read.graph("ti-full.net", format="pajek")
NS

gl2 <- list()
gl2$ti <- NS 
gl2$ba <- barabasi.game(1589, out.dist=degree(NS))
gl2$er <- erdos.renyi.game(1589, 2742, type=c("gnm"))
gl2

sim2 <- lapply(gl2, sir, beta=beta, gamma=gamma, no.sim=ntrials)



TI <- read.graph("ti-full.net", format="pajek")
TI

gl2 <- list()
gl2$ti <- TI 
gl2$ba <- barabasi.game(38804, out.dist=degree(TI))
gl2$er <- erdos.renyi.game(38804, 197082, type=c("gnm"))
gl

