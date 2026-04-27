############################################################
# Homework 3 - Q2 Comic Heroes (Directed Bipartite)
# Requires:
#   - comicheroes.graphml
#   - PoweRlaw-Utility.R
############################################################

# Packages
if (!requireNamespace("igraph", quietly = TRUE)) install.packages("igraph", dependencies=TRUE)
if (!requireNamespace("poweRlaw", quietly = TRUE)) install.packages("poweRlaw", dependencies=TRUE)
library(igraph)
library(poweRlaw)

source("PoweRlaw-Utility.R")

# If you want to reuse the class plotting function, either:
# (A) source your demo file that defines plot_discrete_distributions
# source("PoweRlaw-Package-Demo-3-for-HW.R")
# OR (B) define it here (copied from demo):
plot_discrete_distributions <- function(title, disexp, dislnorm, displ, dispois,
                                        lwd=3, lcex=1.0, lpos="topright") {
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

# -------------------------
# Load graph
# -------------------------
CH <- read_graph("comicheroes.graphml", format="graphml")
summary(CH)

# -------------------------
# Build distributions: in-degree and out-degree (nonzero only)
# -------------------------
deg_in  <- nonzero_indegrees(CH)
deg_out <- nonzero_outdegrees(CH)

# In-degree distributions
CH.i.disexp   <- initialize_disexp(deg_in)
CH.i.dislnorm <- initialize_dislnorm(deg_in)
CH.i.displ    <- initialize_displ(deg_in)
CH.i.dispois  <- initialize_dispois(deg_in)

# Out-degree distributions
CH.o.disexp   <- initialize_disexp(deg_out)
CH.o.dislnorm <- initialize_dislnorm(deg_out)
CH.o.displ    <- initialize_displ(deg_out)
CH.o.dispois  <- initialize_dispois(deg_out)

# -------------------------
# 2(a) Plot side-by-side + save
# -------------------------
png("HW3_Q2_ComicHeroes_InOut_Distributions.png", width=1200, height=600)
par(mfrow=c(1,2))
plot_discrete_distributions("Comic Heroes: In-degree (heroes per issue)",
                            CH.i.disexp, CH.i.dislnorm, CH.i.displ, CH.i.dispois,
                            lpos="bottomleft", lcex=0.9)
plot_discrete_distributions("Comic Heroes: Out-degree (issues per hero)",
                            CH.o.disexp, CH.o.dislnorm, CH.o.displ, CH.o.dispois,
                            lpos="bottomleft", lcex=0.9)
dev.off()

cat("\nSaved plot: HW3_Q2_ComicHeroes_InOut_Distributions.png\n")

# -------------------------
# Helper: compare two distributions safely (match xmin then compare)
# -------------------------
compare_with_matched_xmin <- function(d1, d2) {
  # match both to the larger xmin (common choice)
  common_xmin <- max(d1$getXmin(), d2$getXmin())
  
  d1$setXmin(common_xmin)
  d1$setPars(estimate_pars(d1))
  
  d2$setXmin(common_xmin)
  d2$setPars(estimate_pars(d2))
  
  compare_distributions(d1, d2)
}

# -------------------------
# 2(b) Compare distributions for in-degree
# Recommended: start with likely candidates (pl vs lnorm),
# then winner vs exp, winner vs pois.
# -------------------------
cat("\n===== Q2(b) In-degree comparisons =====\n")

CH.i.pl_vs_lnorm <- compare_with_matched_xmin(CH.i.displ, CH.i.dislnorm)
print(CH.i.pl_vs_lnorm)

# Decide a "winner" based on test_statistic sign (positive favors first)
in_winner <- if (CH.i.pl_vs_lnorm$test_statistic > 0) "pl" else "lnorm"
cat("Provisional in-degree winner between pl vs lnorm:", in_winner, "\n")

# Compare winner vs exp
if (in_winner == "pl") {
  CH.i.win_vs_exp <- compare_with_matched_xmin(CH.i.displ, CH.i.disexp)
  cat("\nIn-degree: pl vs exp\n"); print(CH.i.win_vs_exp)
  CH.i.win_vs_pois <- compare_with_matched_xmin(CH.i.displ, CH.i.dispois)
  cat("\nIn-degree: pl vs pois\n"); print(CH.i.win_vs_pois)
} else {
  CH.i.win_vs_exp <- compare_with_matched_xmin(CH.i.dislnorm, CH.i.disexp)
  cat("\nIn-degree: lnorm vs exp\n"); print(CH.i.win_vs_exp)
  CH.i.win_vs_pois <- compare_with_matched_xmin(CH.i.dislnorm, CH.i.dispois)
  cat("\nIn-degree: lnorm vs pois\n"); print(CH.i.win_vs_pois)
}

# -------------------------
# 2(c) Compare distributions for out-degree (same idea)
# -------------------------
cat("\n===== Q2(c) Out-degree comparisons =====\n")

CH.o.pl_vs_lnorm <- compare_with_matched_xmin(CH.o.displ, CH.o.dislnorm)
print(CH.o.pl_vs_lnorm)

out_winner <- if (CH.o.pl_vs_lnorm$test_statistic > 0) "pl" else "lnorm"
cat("Provisional out-degree winner between pl vs lnorm:", out_winner, "\n")

if (out_winner == "pl") {
  CH.o.win_vs_exp <- compare_with_matched_xmin(CH.o.displ, CH.o.disexp)
  cat("\nOut-degree: pl vs exp\n"); print(CH.o.win_vs_exp)
  CH.o.win_vs_pois <- compare_with_matched_xmin(CH.o.displ, CH.o.dispois)
  cat("\nOut-degree: pl vs pois\n"); print(CH.o.win_vs_pois)
} else {
  CH.o.win_vs_exp <- compare_with_matched_xmin(CH.o.dislnorm, CH.o.disexp)
  cat("\nOut-degree: lnorm vs exp\n"); print(CH.o.win_vs_exp)
  CH.o.win_vs_pois <- compare_with_matched_xmin(CH.o.dislnorm, CH.o.dispois)
  cat("\nOut-degree: lnorm vs pois\n"); print(CH.o.win_vs_pois)
}

cat("\nDone. Turn in: console outputs above + explanation paragraphs.\n")