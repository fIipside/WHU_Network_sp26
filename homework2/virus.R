library(igraph)

set.seed(12345)

# =========================
# 1. Read and standardize graph
# =========================

graph_path <- "netscience.graphml"
# graph_path <- "WebAtlas_EuroSiS.graphml"

safe_read_graphml <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("File not found: %s", path))
  }
  g <- tryCatch(
    read_graph(path, format = "graphml"),
    error = function(e) {
      stop(sprintf("Could not read %s\nOriginal error: %s", path, e$message))
    }
  )
  g
}

standardize_graph <- function(g) {
  if (is.directed(g)) {
    g <- as.undirected(g, mode = "collapse")
  }
  g <- simplify(g, remove.multiple = TRUE, remove.loops = TRUE)
  g
}

g_raw <- safe_read_graphml(graph_path)
g <- standardize_graph(g_raw)

cat("Graph loaded.\n")
cat("Vertices:", vcount(g), "\n")
cat("Edges:", ecount(g), "\n")

# =========================
# 2. Helper: choose initial infected node
# =========================

choose_initial_infected <- function(g, n_seeds = 1) {
  sample(V(g), n_seeds)
}

# =========================
# 3. One-step SIR simulation
# States:
# S = 0, I = 1, R = 2
# =========================

simulate_SIR <- function(g, beta, gamma, max_steps = 100, n_seeds = 1) {
  n <- vcount(g)
  state <- rep(0, n)   # all susceptible initially
  infected_now <- as.integer(choose_initial_infected(g, n_seeds))
  state[infected_now] <- 1
  
  S_counts <- integer()
  I_counts <- integer()
  R_counts <- integer()
  
  t <- 0
  S_counts[t + 1] <- sum(state == 0)
  I_counts[t + 1] <- sum(state == 1)
  R_counts[t + 1] <- sum(state == 2)
  
  while (sum(state == 1) > 0 && t < max_steps) {
    t <- t + 1
    new_state <- state
    
    infected_nodes <- which(state == 1)
    
    # Infection step: S -> I
    for (i in infected_nodes) {
      nbrs <- neighbors(g, i)
      nbrs <- as.integer(nbrs)
      susceptible_nbrs <- nbrs[state[nbrs] == 0]
      
      if (length(susceptible_nbrs) > 0) {
        infected_targets <- susceptible_nbrs[runif(length(susceptible_nbrs)) < beta]
        if (length(infected_targets) > 0) {
          new_state[infected_targets] <- 1
        }
      }
    }
    
    # Recovery step: I -> R
    for (i in infected_nodes) {
      if (runif(1) < gamma) {
        new_state[i] <- 2
      }
    }
    
    state <- new_state
    
    S_counts[t + 1] <- sum(state == 0)
    I_counts[t + 1] <- sum(state == 1)
    R_counts[t + 1] <- sum(state == 2)
  }
  
  list(
    S = S_counts,
    I = I_counts,
    R = R_counts,
    steps = t,
    final_state = state
  )
}

# =========================
# 4. One-step SIS simulation
# States:
# S = 0, I = 1
# Recovery goes back to S
# =========================

simulate_SIS <- function(g, beta, gamma, max_steps = 100, n_seeds = 1) {
  n <- vcount(g)
  state <- rep(0, n)
  infected_now <- as.integer(choose_initial_infected(g, n_seeds))
  state[infected_now] <- 1
  
  S_counts <- integer()
  I_counts <- integer()
  
  t <- 0
  S_counts[t + 1] <- sum(state == 0)
  I_counts[t + 1] <- sum(state == 1)
  
  while (sum(state == 1) > 0 && t < max_steps) {
    t <- t + 1
    new_state <- state
    
    infected_nodes <- which(state == 1)
    
    # Infection step: S -> I
    for (i in infected_nodes) {
      nbrs <- neighbors(g, i)
      nbrs <- as.integer(nbrs)
      susceptible_nbrs <- nbrs[state[nbrs] == 0]
      
      if (length(susceptible_nbrs) > 0) {
        infected_targets <- susceptible_nbrs[runif(length(susceptible_nbrs)) < beta]
        if (length(infected_targets) > 0) {
          new_state[infected_targets] <- 1
        }
      }
    }
    
    # Recovery step: I -> S
    for (i in infected_nodes) {
      if (runif(1) < gamma) {
        new_state[i] <- 0
      }
    }
    
    state <- new_state
    
    S_counts[t + 1] <- sum(state == 0)
    I_counts[t + 1] <- sum(state == 1)
  }
  
  list(
    S = S_counts,
    I = I_counts,
    steps = t,
    final_state = state
  )
}

# =========================
# 5. Run 10 trials for each parameter combination
# =========================

betas <- c(0.5, 1.0)
gammas <- c(0.0, 0.5, 1.0)
param_grid <- expand.grid(beta = betas, gamma = gammas)

run_trials_SIR <- function(g, betas, gammas, n_trials = 10, max_steps = 100, n_seeds = 1) {
  results <- list()
  idx <- 1
  
  for (b in betas) {
    for (gm in gammas) {
      trial_list <- vector("list", n_trials)
      for (tr in 1:n_trials) {
        trial_list[[tr]] <- simulate_SIR(
          g = g,
          beta = b,
          gamma = gm,
          max_steps = max_steps,
          n_seeds = n_seeds
        )
      }
      results[[idx]] <- list(beta = b, gamma = gm, trials = trial_list)
      idx <- idx + 1
    }
  }
  
  results
}

run_trials_SIS <- function(g, betas, gammas, n_trials = 10, max_steps = 100, n_seeds = 1) {
  results <- list()
  idx <- 1
  
  for (b in betas) {
    for (gm in gammas) {
      trial_list <- vector("list", n_trials)
      for (tr in 1:n_trials) {
        trial_list[[tr]] <- simulate_SIS(
          g = g,
          beta = b,
          gamma = gm,
          max_steps = max_steps,
          n_seeds = n_seeds
        )
      }
      results[[idx]] <- list(beta = b, gamma = gm, trials = trial_list)
      idx <- idx + 1
    }
  }
  
  results
}

sir_results <- run_trials_SIR(g, betas, gammas, n_trials = 10, max_steps = 100, n_seeds = 1)
sis_results <- run_trials_SIS(g, betas, gammas, n_trials = 10, max_steps = 100, n_seeds = 1)

# =========================
# 6. Common xlim for plotting
# =========================

get_max_steps <- function(results_list) {
  max(sapply(results_list, function(res) {
    max(sapply(res$trials, function(tr) length(tr$I) - 1))
  }))
}

max_steps_sir <- get_max_steps(sir_results)
max_steps_sis <- get_max_steps(sis_results)

# =========================
# 7. Plot SIR results
# Plot infected count over time for 10 trials
# =========================

plot_trials_SIR <- function(results_list, x_max, y_max = vcount(g)) {
  par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))
  
  for (res in results_list) {
    plot(
      NA, NA,
      xlim = c(0, x_max),
      ylim = c(0, y_max),
      xlab = "Time step",
      ylab = "Number infected",
      main = paste0("SIR: beta=", res$beta, ", gamma=", res$gamma)
    )
    
    for (tr in res$trials) {
      lines(0:(length(tr$I) - 1), tr$I, col = rgb(1, 0, 0, 0.35), lwd = 1.5)
    }
  }
}

plot_trials_SIR(sir_results, x_max = max_steps_sir)

# =========================
# 8. Plot SIS results
# =========================

plot_trials_SIS <- function(results_list, x_max, y_max = vcount(g)) {
  par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))
  
  for (res in results_list) {
    plot(
      NA, NA,
      xlim = c(0, x_max),
      ylim = c(0, y_max),
      xlab = "Time step",
      ylab = "Number infected",
      main = paste0("SIS: beta=", res$beta, ", gamma=", res$gamma)
    )
    
    for (tr in res$trials) {
      lines(0:(length(tr$I) - 1), tr$I, col = rgb(0, 0, 1, 0.35), lwd = 1.5)
    }
  }
}

plot_trials_SIS(sis_results, x_max = max_steps_sis)

# =========================
# 9. Optional summaries for interpretation
# =========================

summarize_SIR <- function(results_list, total_nodes = vcount(g)) {
  out <- data.frame(
    beta = numeric(),
    gamma = numeric(),
    trial = integer(),
    steps = integer(),
    peak_infected = integer(),
    final_removed = integer(),
    all_infected_ever = logical(),
    stringsAsFactors = FALSE
  )
  
  for (res in results_list) {
    for (i in seq_along(res$trials)) {
      tr <- res$trials[[i]]
      final_removed <- tail(tr$R, 1)
      all_infected_ever <- (final_removed == total_nodes)
      
      out <- rbind(out, data.frame(
        beta = res$beta,
        gamma = res$gamma,
        trial = i,
        steps = tr$steps,
        peak_infected = max(tr$I),
        final_removed = final_removed,
        all_infected_ever = all_infected_ever
      ))
    }
  }
  
  out
}

summarize_SIS <- function(results_list, total_nodes = vcount(g)) {
  out <- data.frame(
    beta = numeric(),
    gamma = numeric(),
    trial = integer(),
    steps = integer(),
    peak_infected = integer(),
    final_infected = integer(),
    stringsAsFactors = FALSE
  )
  
  for (res in results_list) {
    for (i in seq_along(res$trials)) {
      tr <- res$trials[[i]]
      
      out <- rbind(out, data.frame(
        beta = res$beta,
        gamma = res$gamma,
        trial = i,
        steps = tr$steps,
        peak_infected = max(tr$I),
        final_infected = tail(tr$I, 1)
      ))
    }
  }
  
  out
}

sir_summary <- summarize_SIR(sir_results)
sis_summary <- summarize_SIS(sis_results)

print(sir_summary)
print(sis_summary)

write.csv(sir_summary, "sir_summary.csv", row.names = FALSE)
write.csv(sis_summary, "sis_summary.csv", row.names = FALSE)

cat("\nDone. SIR and SIS simulations completed.\n")
