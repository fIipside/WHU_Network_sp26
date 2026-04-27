############################################################
# Homework 3 - Q1 Preferential Attachment and Power Law
# Windows-friendly version (no quartz()).
# Output: HW3_Q1_PA_3x3.png + console summary
############################################################

# 0) Packages ----------------------------------------------------------
# Install if missing
if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph", dependencies = TRUE)
}
if (!requireNamespace("poweRlaw", quietly = TRUE)) {
  install.packages("poweRlaw", dependencies = TRUE)
}

library(igraph)
library(poweRlaw)

# 1) Source utilities ---------------------------------------------------
source("PoweRlaw-Utility.R")  # provides nonzero_degrees(), initialize_displ()

# 2) Parameters ---------------------------------------------------------
n <- 100000
m_vals <- c(1, 2, 4)
power_vals <- c(0.5, 1.0, 1.5)

# bootstrap simulations
n_boot <- 50

# 3) Helper: fit PL + bootstrap p --------------------------------------
fit_powerlaw <- function(g, n_boot = 50, seed = 123) {
  deg <- nonzero_degrees(g)
  displ_obj <- initialize_displ(deg)   # estimates xmin + alpha
  
  set.seed(seed)
  bs <- bootstrap_p(displ_obj, no_of_sims = n_boot, threads = 1)
  
  list(
    xmin = displ_obj$getXmin(),
    alpha = as.numeric(displ_obj$getPars()),
    p = bs$p
  )
}

# 4) Helper: plot empirical degree distribution log-log -----------------
plot_empirical_degdist <- function(g, main_title) {
  dd <- degree_distribution(g, cumulative = FALSE)
  k <- 0:(length(dd) - 1)
  pk <- dd
  
  keep <- (k > 0) & (pk > 0)
  plot(k[keep], pk[keep],
       log = "xy",
       pch = 16, cex = 0.45,
       xlab = "k", ylab = "p(k)",
       main = main_title)
}

# 5) Run 9 experiments + 3x3 plot --------------------------------------
results <- list()

png("HW3_Q1_PA_3x3.png", width = 1400, height = 1400)
par(mfrow = c(3, 3), mar = c(4, 4, 3.5, 1), oma = c(0, 0, 2, 0))

for (i in seq_along(power_vals)) {
  power <- power_vals[i]
  for (j in seq_along(m_vals)) {
    m <- m_vals[j]
    
    # generate PA graph
    # (igraph::sample_pa supports power parameter exactly as your demo shows)
    g <- sample_pa(n, m = m, power = power, directed = FALSE)
    
    # fit PL + p-value
    fit <- fit_powerlaw(g, n_boot = n_boot, seed = 1000 + 10*i + j)
    
    ttl <- paste0(
      "m=", m, ", power=", power, "\n",
      "xmin=", fit$xmin,
      ", alpha=", round(fit$alpha, 3),
      ", p=", round(fit$p, 3)
    )
    
    plot_empirical_degdist(g, ttl)
    
    results[[paste0("power_", power, "_m_", m)]] <- data.frame(
      m = m, power = power, xmin = fit$xmin, alpha = fit$alpha, p = fit$p
    )
    
    rm(g); gc()
  }
}

mtext("HW3 Q1: Preferential Attachment degree distributions (log-log) + power-law fit", outer = TRUE, cex = 1.2)
dev.off()

# 6) Console summary (copy into report) --------------------------------
cat("===== HW3 Q1 Summary (power-law bootstrap p) =====\n")
summary_df <- do.call(rbind, results)
print(summary_df)
cat("\nSaved: HW3_Q1_PA_3x3.png\n")