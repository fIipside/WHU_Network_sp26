######################################################################
# Preferential Attachment: Demonstration of sample_pa and comparison
# to powerlaw distribution. 
######################################################################

library(igraph)
library(poweRlaw)

# Set path or working directory for this. 
##setwd("/Users/Desktop/Network-Science-Demos")
source("PoweRlaw-Utility.R")

######################################################################
# Graph we will work with 

# setwd("/Users/Google Drive/Networks/")

IR <- read.graph("internet_routers-22july06.gml", format="gml")

######################################################################
# Preferential Attachment Generator 

?barabasi.game # That's what SAND calls it, but this is now sample_pa

# Try to make a sample_pa match IR 
IR
IR.pa1 <- sample_pa(22963)
IR.pa1   # not enough edges 
IR.pa1$m # let's increase this to get more edges 

IR.pa2 <- sample_pa(22963, m=2)
ecount(IR.pa2)
ecount(IR)

# So that will be a good model. Let's plot it. 

quartz("Preferential Attachment model for Internet Routers", 9, 5)
par(mfrow=c(1,2))
plot(degree_distribution(IR), main="Internet Routers", log="xy", xlab="k", ylab="p(k)")
plot(degree_distribution(IR.pa2), main="Preferential Attachment, |V| = 22963, m=2", log="xy", xlab="k", ylab="p(k)")

# Wow. Let's fit them to the discrete power law distribution. 

IR.displ <- initialize_displ(nonzero_degrees(IR))
IR.displ$pars
IR.pa2.displ <- initialize_displ(nonzero_degrees(IR.pa2))
IR.pa2.displ$pars
quartz("Internet Routers and Preferential Attachment displ", 9, 5)
par(mfrow=c(1,2))
plot(IR.displ, main="Internet Routers displ", xlab="k", ylab="p(k)")
lines(IR.displ, col="blue", lwd=3) 
plot(IR.pa2.displ, main="Preferential Attachment displ", xlab="k", ylab="p(k)")
lines(IR.pa2.displ, col="blue", lwd=3) 

# The alphas are not the same but it's pretty convincing that
# Internet Routers could be based on preferential attachment. 
# WHY WOULD THAT BE THE CASE? -- DISCUSS ... 

# Now that we have an alpha we can compare that to the power law sample
IR.pl <- sample_fitness_pl(22963, 48436, 2.087655)
IR.pa2.pl <- sample_fitness_pl(22963, 45923, 2.559842)
quartz("Internet Routers and Preferential Attchment PL Sample", 9, 5)
par(mfrow=c(1,2))
# This is a graph, so we need to get the dist. 
plot(degree_distribution(IR.pl), main="Internet Routers PL Sample", log="xy", xlab="k", ylab="p(k)")
plot(degree_distribution(IR.pa2.pl), main="Preferential Attachment PL Sample", log="xy", xlab="k", ylab="p(k)")

# Notice how it drops off for low degree. This is what Barabasi predicts
# for preferential attachment WITHOUT GROWTH, which is the case with 
# sample_fittness_pl. 

# So it appears that sample_pa provides a more faithful model for this data. 

# What else can we explore? 
?sample_pa

######################################################################
# Experiments with linearity. 
# We'll stop trying to match the natural distribution and experiment
# with the "power" parameter that controls linearity of preference. 
######################################################################

IR.pa2super <- sample_pa(22963, power=1.1, m=2)
ecount(IR.pa2super)
ecount(IR)
IR.pa2super$power
quartz("Super Preferential Attachment", 9, 4.5)
par(mfrow=c(1,2))
plot(degree_distribution(IR.pa2super), main="PA, |V| = 22963, m=2, p=1.1", log="xy", xlab="k", ylab="p(k)")

# Let's informally check fits to distributions 
IR.pa2super.displ    <- initialize_displ(nonzero_degrees(IR.pa2super))
IR.pa2super.disexp   <- initialize_disexp(nonzero_degrees(IR.pa2super))
IR.pa2super.dislnorm <- initialize_dislnorm(nonzero_degrees(IR.pa2super))
IR.pa2super.dispois  <- initialize_dispois(nonzero_degrees(IR.pa2super))
IR.pa2super.displ$pars # alpha 
plot(IR.pa2super.displ, main="Super PA Distributions", xlab="k", ylab="p(k)")
lines(IR.pa2super.disexp, col="green", lwd=3) 
lines(IR.pa2super.dislnorm, col="red", lwd=3) 
lines(IR.pa2super.displ, col="blue", lwd=3) 
lines(IR.pa2super.dispois, col="orange", lwd=3) 
legend("topright", c("exp", "lnorm", "pl", "pois"), col=c("green", "red", "blue", "orange"), lty=1, lwd=3)

#### Sub 

IR.pa2sub <- sample_pa(22963, power=0.9, m=2)
IR.pa2sub$power
quartz("Sub Preferential Attachment", 9, 4.5)
par(mfrow=c(1,2))
plot(degree_distribution(IR.pa2sub), main="PA, |V| = 22963, m=2, p=0.9", log="xy", xlab="k", ylab="p(k)")

# Let's informally check fits to distributions 
IR.pa2sub.displ    <- initialize_displ(nonzero_degrees(IR.pa2sub))
IR.pa2sub.disexp   <- initialize_disexp(nonzero_degrees(IR.pa2sub))
IR.pa2sub.dislnorm <- initialize_dislnorm(nonzero_degrees(IR.pa2sub))
IR.pa2sub.dispois  <- initialize_dispois(nonzero_degrees(IR.pa2sub))
IR.pa2sub.displ$pars # alpha 
plot(IR.pa2sub.displ, main="Sub PA Distributions", xlab="k", ylab="p(k)")
lines(IR.pa2sub.disexp, col="green", lwd=3) 
lines(IR.pa2sub.dislnorm, col="red", lwd=3) 
lines(IR.pa2sub.displ, col="blue", lwd=3) 
lines(IR.pa2sub.dispois, col="orange", lwd=3) 
legend("topright", c("exp", "lnorm", "pl", "pois"), col=c("green", "red", "blue", "orange"), lty=1, lwd=3)

######################################################################
# Pau. 