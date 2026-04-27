######################################################################
# Centralities based on Degree 
# A brief introduction to how to compute them in igraph. 
######################################################################

library(igraph)

######################################################################
# Graph we will work with (I'll explain the context)

setwd("/Users/Desktop/Network-Science-Demos") # Set to yours 

TI <- read.graph("TI-Chats-Week-of-060401.graphml", format="graphml")
summary(TI)

quartz("TI Centralities")

######################################################################
# Degree 

?degree 

# We can specify direction, and can normalize 
degree(TI, mode="in", normalized=FALSE) # Default
degree(TI, mode="in", normalized=TRUE)

# Since degree has a specific interpretation in my domain I'll leave
# it unnormalized. When would you want to normalize?? 

# How to associate with vertices 
V(TI)$indegree <- degree(TI, mode="in")
V(TI)$outdegree <- degree(TI, mode="out")
summary(TI)

# How do we inspect this data? 

hist(V(TI)$indegree, breaks=50)
hist(V(TI)$outdegree, breaks=50)
max(V(TI)$indegree)
max(V(TI)$outdegree)

# While R is good for operating on the whole graph, Gephi is better
# for diving in and looking at individual nodes. We'll do that later. 

######################################################################
# Weighted Degree 

?strength

# Again we could normalize, but in TI Chats the integer counts have
# specific domain interpretations (weighted uptakes). 

V(TI)$windegree <- strength(TI, mode="in")
V(TI)$woutdegree <- strength(TI, mode="out")
summary(TI)

hist(V(TI)$windegree, breaks=50)
hist(V(TI)$woutdegree, breaks=50)

######################################################################
# Eigenvector Centrality 

?eigen_centrality

# The gory details 
eigen_centrality(TI, directed=TRUE)

# But what was that error? The matrix is not symmetric. 
eigen_centrality(TI, directed=FALSE)

# We use the vector portion. Save it. 
V(TI)$eigen_centrality <- eigen_centrality(TI, directed=FALSE)$vector
summary(TI)

hist(V(TI)$eigen_centrality, breaks=50)

######################################################################
# Page Rank 

?page_rank 

V(TI)$page_rank <- page_rank(TI)$vector
hist(V(TI)$page_rank, breaks=50)
summary(TI)

######################################################################
# HITS (Hubs and Authorities)

?authority_score
?hub_score

V(TI)$authority <- authority_score(TI)$vector
V(TI)$hub       <- hub_score(TI)$vector
summary(TI)

######################################################################
# Viewing the results 

# Frankly the best way may be to write it out and view in Gephi. 

write_graph(TI, "TI-Chats-With-Metrics.graphml", format="graphml")

# We will explore a bit in Gephi, comparing to Gephi-computed versions. 

######################################################################
# Activity: 
# Compute the above on netscience.graphml
# Write out, load into Gephi, and visualize.
# Identify important actors and compare the metrics. 
######################################################################
# Pau 

