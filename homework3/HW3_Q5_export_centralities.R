############################################################
# HW3 Q5 helper: Export centrality rankings for writing Q5
# Input : netscience.graphml  (or netscience_annotated.graphml)
# Output:
#   - centrality_topN.csv
#   - centrality_all_nodes.csv
#   - centrality_correlations.csv
############################################################

if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph", dependencies = TRUE)
}
library(igraph)

# -----------------------------
# Config
# -----------------------------
input_file <- if (file.exists("netscience_annotated.graphml")) {
  "netscience_annotated.graphml"
} else {
  "netscience.graphml"
}

TOP_N <- 10

# -----------------------------
# Load graph
# -----------------------------
NS <- read_graph(input_file, format = "graphml")
cat("Loaded:", input_file, "\n")
print(summary(NS))

# -----------------------------
# Get edge weights safely
# -----------------------------
w_name <- NULL
if ("weight" %in% edge_attr_names(NS)) w_name <- "weight"
if (is.null(w_name) && "Weight" %in% edge_attr_names(NS)) w_name <- "Weight"

if (is.null(w_name)) {
  cat("No edge weight attribute found. Using unweighted.\n")
  w_vec <- NULL
} else {
  cat("Using edge weight attribute:", w_name, "\n")
  w_vec <- edge_attr(NS, w_name)
}

# For shortest-path based metrics, if weights represent tie strength,
# use inverse weights as distances.
dist_w <- NULL
if (!is.null(w_vec)) {
  w2 <- w_vec
  w2[is.na(w2)] <- 1
  w2[w2 <= 0] <- 1
  dist_w <- 1 / w2
}

# -----------------------------
# Vertex names (label/id)
# -----------------------------
vname <- vertex_attr(NS, "label")
if (is.null(vname)) vname <- vertex_attr(NS, "name")
if (is.null(vname)) vname <- as.character(seq_len(vcount(NS)))

# -----------------------------
# Compute centralities
# -----------------------------
deg <- degree(NS, mode = "all")
wdeg <- strength(NS, mode = "all", weights = w_vec)

eig <- eigen_centrality(NS, weights = w_vec, directed = FALSE, scale = TRUE)$vector
pr  <- page_rank(NS, weights = w_vec, directed = FALSE)$vector

btw <- betweenness(NS, directed = FALSE, weights = dist_w, normalized = TRUE)
cls <- closeness(NS, mode = "all", weights = dist_w, normalized = TRUE)

# Build dataframe
df <- data.frame(
  node = vname,
  degree = deg,
  w_degree = wdeg,
  eigen_centrality = eig,
  page_rank = pr,
  betweenness = btw,
  closeness = cls,
  stringsAsFactors = FALSE
)

# -----------------------------
# Export all nodes
# -----------------------------
write.csv(df, "centrality_all_nodes.csv", row.names = FALSE)
cat("Saved: centrality_all_nodes.csv\n")

# -----------------------------
# Export Top-N per metric
# -----------------------------
topN <- function(metric_name) {
  d2 <- df[order(df[[metric_name]], decreasing = TRUE), c("node", metric_name)]
  head(d2, TOP_N)
}

top_degree <- topN("degree")
top_wdeg   <- topN("w_degree")
top_eig    <- topN("eigen_centrality")
top_pr     <- topN("page_rank")
top_btw    <- topN("betweenness")
top_cls    <- topN("closeness")

# Merge into one long table for export
stack_top <- function(tab, metric) {
  data.frame(metric = metric, rank = seq_len(nrow(tab)),
             node = tab$node, value = tab[[2]], stringsAsFactors = FALSE)
}

top_long <- rbind(
  stack_top(top_degree, "degree"),
  stack_top(top_wdeg,   "w_degree"),
  stack_top(top_eig,    "eigen_centrality"),
  stack_top(top_pr,     "page_rank"),
  stack_top(top_btw,    "betweenness"),
  stack_top(top_cls,    "closeness")
)

write.csv(top_long, "centrality_topN.csv", row.names = FALSE)
cat("Saved: centrality_topN.csv\n\n")

# Print to console 
cat("===== TOP ", TOP_N, " by metric =====\n", sep="")
print(top_degree); cat("\n")
print(top_wdeg);   cat("\n")
print(top_eig);    cat("\n")
print(top_pr);     cat("\n")
print(top_btw);    cat("\n")
print(top_cls);    cat("\n")

# -----------------------------
# Correlations (optional but helpful for Q5 writing)
# Spearman is robust for heavy-tailed centralities
# -----------------------------
num_cols <- df[, c("degree","w_degree","eigen_centrality","page_rank","betweenness","closeness")]
cor_spear <- cor(num_cols, method = "spearman", use = "pairwise.complete.obs")
write.csv(cor_spear, "centrality_correlations.csv")
cat("Saved: centrality_correlations.csv\n")