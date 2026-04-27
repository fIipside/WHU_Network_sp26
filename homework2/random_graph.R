
# Random Graph Homework: NetScience and EuroSis WebAtlas
# ------------------------------------------------------
# This script:
# 1) reads the two GraphML files
# 2) converts them to simple undirected graphs for comparison
# 3) builds four random-graph models for each network:
#    - G(n,m)
#    - configuration model (sample_degseq)
#    - degree-preserving randomization (rewire + keeping_degseq)
#    - Watts-Strogatz small-world model
# 4) computes:
#    - mean_distance
#    - global transitivity
#    - degree vector / degree summary
#    - component size distribution
# 5) writes result tables to CSV for later reporting

library(igraph)

set.seed(12345)

# ---- file paths (edit if needed) ----
netscience_path <- "netscience.graphml"
webatlas_path   <- "WebAtlas_EuroSiS.graphml"

# ---- helper: read GraphML safely ----
safe_read_graphml <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("File not found: %s", path))
  }
  g <- tryCatch(
    read_graph(path, format = "graphml"),
    error = function(e) {
      stop(
        sprintf(
          "Could not read %s. If this happens after an R upgrade, open the file in Gephi and re-save it, then try again.\nOriginal error: %s",
          path, e$message
        )
      )
    }
  )
  g
}

# ---- helper: standardize graph for comparison ----
# The assignment metrics are easiest to compare on simple undirected graphs.
# If a graph is directed, we collapse it to undirected and remove loops/multiple edges.
standardize_graph <- function(g) {
  if (is.directed(g)) {
    g <- as.undirected(g, mode = "collapse")
  }
  g <- simplify(g, remove.multiple = TRUE, remove.loops = TRUE)
  g
}

# ---- helper: metric summary for one graph ----
graph_metrics <- function(g) {
  deg <- degree(g)
  comp_sizes <- table(sapply(decompose(g, mode = "weak"), vcount))

  data.frame(
    n = vcount(g),
    m = ecount(g),
    avg_degree = mean(deg),
    degree_sd = sd(deg),
    degree_min = min(deg),
    degree_median = median(deg),
    degree_max = max(deg),
    mean_distance = mean_distance(g, directed = FALSE, unconnected = TRUE),
    global_transitivity = transitivity(g, type = "global"),
    num_components = length(comp_sizes),
    largest_component = max(comp_sizes),
    comp_distribution = paste(
      paste(names(comp_sizes), as.integer(comp_sizes), sep = ":"),
      collapse = ", "
    ),
    stringsAsFactors = FALSE
  )
}

# ---- helper: run one model many times and average metrics ----
simulate_model <- function(sim_fun, reps = 50) {
  sims <- vector("list", reps)
  for (i in seq_len(reps)) {
    sims[[i]] <- sim_fun()
  }
  do.call(rbind, sims)
}

# ---- model builders ----
build_gnm <- function(g) {
  sample_gnm(vcount(g), ecount(g), directed = FALSE, loops = FALSE)
}

build_config <- function(g) {
  deg <- degree(g)
  sample_degseq(deg, method = "configuration")
}

build_rewire <- function(g) {
  # More iterations usually means a better randomized degree-preserving network.
  rewire(g, with = keeping_degseq(niter = vcount(g) * 10))
}

build_smallworld <- function(g, p = 0.05) {
  n <- vcount(g)
  k <- round(mean(degree(g)))
  nei <- max(1, floor(k / 2))

  # sample_smallworld creates a lattice with n = size^dim.
  # Here dim = 1 gives exactly n vertices.
  # Limit nei so it is valid for the ring lattice.
  nei <- min(nei, floor((n - 1) / 2))
  sample_smallworld(dim = 1, size = n, nei = nei, p = p, loops = FALSE, multiple = FALSE)
}

# ---- evaluate one network and its 4 models ----
evaluate_network <- function(g_raw, network_name, reps = 50, smallworld_p = 0.05) {
  g <- standardize_graph(g_raw)

  # natural network metrics
  natural <- graph_metrics(g)
  natural$model <- "natural"
  natural$network <- network_name

  # G(n,m)
  gnm_res <- simulate_model(function() graph_metrics(standardize_graph(build_gnm(g))), reps = reps)
  gnm_res$model <- "G(n,m)"
  gnm_res$network <- network_name

  # configuration model
  config_res <- simulate_model(function() graph_metrics(standardize_graph(build_config(g))), reps = reps)
  config_res$model <- "configuration"
  config_res$network <- network_name

  # degree-preserving randomization
  rewire_res <- simulate_model(function() graph_metrics(standardize_graph(build_rewire(g))), reps = reps)
  rewire_res$model <- "degree_preserving_rewire"
  rewire_res$network <- network_name

  # Watts-Strogatz small-world
  smallworld_res <- simulate_model(function() graph_metrics(standardize_graph(build_smallworld(g, p = smallworld_p))), reps = reps)
  smallworld_res$model <- sprintf("smallworld_p=%.2f", smallworld_p)
  smallworld_res$network <- network_name

  list(
    natural = natural,
    gnm = gnm_res,
    config = config_res,
    rewire = rewire_res,
    smallworld = smallworld_res
  )
}

# ---- load graphs ----
g_netscience_raw <- safe_read_graphml(netscience_path)
g_webatlas_raw   <- safe_read_graphml(webatlas_path)

# ---- run experiments ----
# Increase reps if you want smoother averages; 50 is a reasonable start.
res_netscience <- evaluate_network(g_netscience_raw, "NetScience", reps = 50, smallworld_p = 0.05)
res_webatlas   <- evaluate_network(g_webatlas_raw,   "WebAtlas_EuroSiS", reps = 50, smallworld_p = 0.05)

# ---- combine outputs ----
natural_summary <- rbind(res_netscience$natural, res_webatlas$natural)

model_summary <- rbind(
  res_netscience$gnm,
  res_netscience$config,
  res_netscience$rewire,
  res_netscience$smallworld,
  res_webatlas$gnm,
  res_webatlas$config,
  res_webatlas$rewire,
  res_webatlas$smallworld
)

# average across simulations for each model/network
agg_fun <- function(x) c(mean = mean(x), sd = sd(x))

num_cols <- c(
  "n", "m", "avg_degree", "degree_sd", "degree_min", "degree_median", "degree_max",
  "mean_distance", "global_transitivity", "num_components", "largest_component"
)

summary_avg <- aggregate(
  model_summary[, num_cols],
  by = list(network = model_summary$network, model = model_summary$model),
  FUN = mean
)

summary_sd <- aggregate(
  model_summary[, num_cols],
  by = list(network = model_summary$network, model = model_summary$model),
  FUN = sd
)

# merge mean/sd with suffixes
names(summary_avg)[-(1:2)] <- paste0(names(summary_avg)[-(1:2)], "_mean")
names(summary_sd)[-(1:2)]  <- paste0(names(summary_sd)[-(1:2)], "_sd")
final_summary <- merge(summary_avg, summary_sd, by = c("network", "model"), all = TRUE)

# ---- print to console ----
cat("\n===== Natural network summaries =====\n")
print(natural_summary)

cat("\n===== Model summaries (mean over simulations) =====\n")
print(final_summary)

# ---- save files for report writing ----
write.csv(natural_summary, "natural_network_summaries.csv", row.names = FALSE)
write.csv(model_summary, "all_model_runs_raw.csv", row.names = FALSE)
write.csv(final_summary, "model_summaries_averaged.csv", row.names = FALSE)

# Degree distributions for the natural graphs (useful for plotting or checking heavy tails)
deg_netscience <- degree(standardize_graph(g_netscience_raw))
deg_webatlas   <- degree(standardize_graph(g_webatlas_raw))

write.csv(
  data.frame(vertex = seq_along(deg_netscience), degree = deg_netscience),
  "netscience_degree.csv",
  row.names = FALSE
)

write.csv(
  data.frame(vertex = seq_along(deg_webatlas), degree = deg_webatlas),
  "webatlas_degree.csv",
  row.names = FALSE
)

cat("\nDone. CSV files written to the current working directory.\n")
