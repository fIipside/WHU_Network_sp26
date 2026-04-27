############################################################
# Homework 3 - Q3: Computing Centralities in igraph
# Input : netscience.graphml (weighted undirected)
# Output: netscience_annotated.graphml
#         NetworkScienceCentralities.png
############################################################

if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph", dependencies = TRUE)
}
library(igraph)

# -----------------------------
# 1) Load graph
# -----------------------------
NS <- read_graph("netscience.graphml", format = "graphml")
summary(NS)

# -----------------------------
# 2) Determine edge weight attribute name
# -----------------------------
# Common names are "weight" or "Weight". We'll try to detect.
w_name <- NULL
if ("weight" %in% edge_attr_names(NS)) w_name <- "weight"
if (is.null(w_name) && "Weight" %in% edge_attr_names(NS)) w_name <- "Weight"

if (is.null(w_name)) {
  message("No edge weight attribute found. Weighted degree & weighted algorithms will use unweighted edges.")
  w_vec <- NULL
} else {
  message(paste0("Using edge weight attribute: ", w_name))
  w_vec <- edge_attr(NS, w_name)
}

# -----------------------------
# 3) Centralities (store as vertex attributes)
# -----------------------------
# Degree
V(NS)$degree <- degree(NS, mode = "all")

# Weighted degree (strength)
# Attribute name required by HW: w_degree
V(NS)$w_degree <- strength(NS, mode = "all", weights = w_vec)

# Eigenvector centrality
# For weighted eigenvector, pass weights; if no weights, still works.
eig <- eigen_centrality(NS, weights = w_vec, directed = FALSE, scale = TRUE)
V(NS)$eigen_centrality <- eig$vector

# PageRank
pr <- page_rank(NS, weights = w_vec, directed = FALSE)
V(NS)$page_rank <- pr$vector

# Betweenness
# Note: HW uses spelling "betweeness" (one 'n'), keep it as requested.
# For weighted betweenness, igraph uses "weights" as edge lengths/costs.
# If your weights represent tie strength (bigger = stronger/closer),
# then a common transformation is 1/weight as distance. We'll do that
# ONLY if weights exist and are all > 0.
bw_weights <- NULL
if (!is.null(w_vec) && all(w_vec > 0, na.rm = TRUE)) {
  bw_weights <- 1 / w_vec
}
V(NS)$betweeness <- betweenness(NS, directed = FALSE, weights = bw_weights, normalized = TRUE)

# Closeness
# Similar issue: closeness uses shortest-path distances.
cl_weights <- NULL
if (!is.null(w_vec) && all(w_vec > 0, na.rm = TRUE)) {
  cl_weights <- 1 / w_vec
}
V(NS)$closeness <- closeness(NS, mode = "all", weights = cl_weights, normalized = TRUE)

# Show annotated summary (as required)
summary(NS)

# -----------------------------
# 4) Write out annotated graphml
# -----------------------------
write_graph(NS, "netscience_annotated.graphml", format = "graphml")
cat("\nSaved: netscience_annotated.graphml\n")

# -----------------------------
# 5) Histograms PNG (as required)
# -----------------------------
png("NetworkScienceCentralities.png", width = 600, height = 900)
par(mfrow = c(3, 2))

hist(V(NS)$degree, breaks = 50, main = "Degree", xlab = "degree")
hist(V(NS)$w_degree, breaks = 50, main = "Weighted Degree (strength)", xlab = "w_degree")
hist(V(NS)$eigen_centrality, breaks = 50, main = "Eigenvector Centrality", xlab = "eigen_centrality")
hist(V(NS)$page_rank, breaks = 50, main = "PageRank", xlab = "page_rank")
hist(V(NS)$betweeness, breaks = 50, main = "Betweenness", xlab = "betweeness")
hist(V(NS)$closeness, breaks = 50, main = "Closeness", xlab = "closeness")

dev.off()
cat("Saved: NetworkScienceCentralities.png\n")