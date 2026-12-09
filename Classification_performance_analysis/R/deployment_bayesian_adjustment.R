# ====================================================================
# Deployment corpus (n = 787): crude proportions and Bayesian
#        misclassification-adjusted proportions for the five strategies
#
#  * Crude proportion: share of videos classified positive by the model,
#    with creator-cluster percentile bootstrap 95% CI (5,000 resamples,
#    random seed 2026).
#  * Adjusted proportion: prevalence::truePrev() (JAGS), fitted separately for
#    each strategy.
#      apparent prevalence AP = pi * Se + (1 - pi) * (1 - Sp)
#      x ~ Binomial(787, AP)
#      pi ~ Beta(1, 1)
#      Se ~ Beta(TP + 1, FN + 1), Sp ~ Beta(TN + 1, FP + 1)
#    (TP, FN, TN, FP = validation counts of that strategy)
#    2 chains, 10,000 burn-in and 10,000 retained iterations per chain,
#    random seed 42. Posterior median and equal-tailed 95% credible interval.
#    Convergence: Gelman-Rubin R-hat and trace plots.
#  * Figure: crude (cluster-bootstrap CI) versus adjusted (credible interval).
#
# Usage:
#   Rscript deployment_bayesian_adjustment.R [deployment.csv] [validation.csv] [output_dir]
# Defaults: data/deployment_787.csv  data/validation_400.csv  output
#
# Input columns:
#   deployment.csv: creator_id (or creator = TikTok URL), and s_gemini for each
#                   strategy s, coded yes/no.
#   validation.csv: creator_id (or creator), s (human reference) and s_gemini.
# Requires: prevalence, rjags (and the JAGS program from
#   https://mcmc-jags.sourceforge.io/), coda, ggplot2
# ====================================================================

pkgs <- c("prevalence", "rjags", "coda", "ggplot2")
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(need) > 0) install.packages(need, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(prevalence)
  library(coda)
  library(ggplot2)
})

# --------------------------------------------------------------------
# 0. Settings
# --------------------------------------------------------------------
args     <- commandArgs(trailingOnly = TRUE)
dep_path <- if (length(args) >= 1) args[1] else file.path("data", "deployment_787.csv")
val_path <- if (length(args) >= 2) args[2] else file.path("data", "validation_400.csv")
out_dir  <- if (length(args) >= 3) args[3] else "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

BOOT_SEED <- 2026   # creator-cluster bootstrap
BOOT_B    <- 5000
MCMC_SEED <- 42     # MCMC (set before each model is fitted)

STRATEGIES <- c(
  "Product placement" = "product_placement",
  "Youth appeal"      = "youth_appeal",
  "Viral marketing"   = "viral_marketing",
  "Event sponsorship" = "event_sponsorship",
  "Localization"      = "localization"
)

# Confusion matrices reported in Table 6.2 (validation set)
expected <- data.frame(
  Strategy = names(STRATEGIES),
  TP = c(390, 307, 71, 43, 33),
  FP = c(2, 6, 12, 1, 6),
  FN = c(1, 55, 33, 4, 24),
  TN = c(7, 32, 284, 352, 337)
)

# --------------------------------------------------------------------
# 1. Helper functions
# --------------------------------------------------------------------
add_creator_id <- function(d) {
  if ("creator_id" %in% names(d)) {
    d$cid <- tolower(trimws(as.character(d$creator_id)))
  } else if ("creator" %in% names(d)) {
    d$cid <- tolower(sub(".*tiktok\\.com/@([^/?#]+).*", "\\1",
                         trimws(as.character(d$creator))))
  } else {
    stop("Input needs a 'creator' (URL) or 'creator_id' column.")
  }
  if (anyNA(d$cid) || any(d$cid == "")) stop("Missing creator identifiers.")
  d
}

to_bin <- function(x, label) {
  v <- tolower(trimws(as.character(x)))
  if (!all(v %in% c("yes", "no"))) {
    stop("Column '", label, "' has values other than yes/no: ",
         paste(unique(v[!v %in% c("yes", "no")]), collapse = ", "))
  }
  as.integer(v == "yes")
}

read_deployment <- function(path) {
  d <- add_creator_id(read.csv(path, fileEncoding = "UTF-8-BOM",
                               stringsAsFactors = FALSE, check.names = FALSE))
  for (s in STRATEGIES) {
    col <- paste0(s, "_gemini")
    if (!col %in% names(d)) stop("Missing column: ", col)
    d[[col]] <- to_bin(d[[col]], col)
  }
  d
}

validation_confusion <- function(path) {
  d <- add_creator_id(read.csv(path, fileEncoding = "UTF-8-BOM",
                               stringsAsFactors = FALSE, check.names = FALSE))
  do.call(rbind, lapply(names(STRATEGIES), function(nm) {
    s     <- STRATEGIES[[nm]]
    truth <- to_bin(d[[s]], s)
    pred  <- to_bin(d[[paste0(s, "_gemini")]], paste0(s, "_gemini"))
    data.frame(Strategy = nm,
               TP = sum(truth == 1 & pred == 1), FP = sum(truth == 0 & pred == 1),
               FN = sum(truth == 1 & pred == 0), TN = sum(truth == 0 & pred == 0),
               stringsAsFactors = FALSE)
  }))
}

crude_cluster_table <- function(dep, B, seed) {
  idx_by_creator <- split(seq_len(nrow(dep)), dep$cid)
  K <- length(idx_by_creator)
  do.call(rbind, lapply(names(STRATEGIES), function(nm) {
    y <- dep[[paste0(STRATEGIES[[nm]], "_gemini")]]
    set.seed(seed)   # same seed for every strategy
    boot <- replicate(B, {
      s <- sample.int(K, K, replace = TRUE)
      mean(y[unlist(idx_by_creator[s], use.names = FALSE)])
    })
    ci <- quantile(boot, c(0.025, 0.975), names = FALSE)
    data.frame(Strategy = nm, Positives = sum(y), N = length(y),
               Crude_pct = 100 * mean(y),
               Cluster_lo = 100 * ci[1], Cluster_hi = 100 * ci[2],
               stringsAsFactors = FALSE)
  }))
}

# Bayesian misclassification adjustment for one strategy
fit_true_prev <- function(x, n, tp, fn, tn, fp, seed) {
  set.seed(seed)
  fit <- truePrev(
    x = x, n = n,
    SE = list(dist = "beta", alpha = tp + 1, beta = fn + 1),
    SP = list(dist = "beta", alpha = tn + 1, beta = fp + 1),
    prior = c(1, 1), nchains = 2L, burnin = 10000L, update = 10000L
  )
  chains <- fit@mcmc
  mat    <- as.matrix(chains)
  if (!"TP" %in% colnames(mat)) {
    stop("True-prevalence node 'TP' not found. Columns: ",
         paste(colnames(mat), collapse = ", "))
  }
  tp_chains <- chains[, "TP"]
  gd <- gelman.diag(tp_chains, autoburnin = FALSE, multivariate = FALSE)
  list(draws = as.numeric(mat[, "TP"]), chains = tp_chains,
       rhat = gd$psrf[1, 1], rhat_upper = gd$psrf[1, 2],
       ess = as.numeric(effectiveSize(tp_chains)))
}

# --------------------------------------------------------------------
# 2. Data
# --------------------------------------------------------------------
dep <- read_deployment(dep_path)
vc  <- validation_confusion(val_path)
N   <- nrow(dep)
cat("Deployment videos:", N, " creators:", length(unique(dep$cid)), "\n")
if (N != 787) warning("Expected 787 deployment videos, found ", N)

chk <- merge(vc, expected, by = "Strategy", suffixes = c("", "_expected"))
if (any(chk$TP != chk$TP_expected | chk$FP != chk$FP_expected |
        chk$FN != chk$FN_expected | chk$TN != chk$TN_expected)) {
  stop("Validation confusion matrices differ from Table 6.2; check the input file.")
}

# --------------------------------------------------------------------
# 3. Crude proportions with creator-cluster bootstrap CIs
# --------------------------------------------------------------------
crude <- crude_cluster_table(dep, B = BOOT_B, seed = BOOT_SEED)
write.csv(crude, file.path(out_dir, "deployment_crude_cluster.csv"), row.names = FALSE)

# --------------------------------------------------------------------
# 4. Bayesian misclassification adjustment (one model per strategy)
# --------------------------------------------------------------------
chain_store <- list()
rows <- lapply(seq_len(nrow(crude)), function(i) {
  nm <- crude$Strategy[i]
  v  <- vc[vc$Strategy == nm, ]
  cat("Fitting:", nm, "\n")
  fit <- fit_true_prev(x = crude$Positives[i], n = N,
                       tp = v$TP, fn = v$FN, tn = v$TN, fp = v$FP,
                       seed = MCMC_SEED)
  chain_store[[nm]] <<- fit$chains
  cri <- quantile(fit$draws, c(0.025, 0.975), names = FALSE)
  data.frame(
    Strategy = nm, Positives = crude$Positives[i], N = N,
    Crude_pct = crude$Crude_pct[i],
    Crude_cluster_lo = crude$Cluster_lo[i], Crude_cluster_hi = crude$Cluster_hi[i],
    Adj_median_pct = 100 * median(fit$draws),
    CrI_lo = 100 * cri[1], CrI_hi = 100 * cri[2],
    Adj_minus_crude = 100 * median(fit$draws) - crude$Crude_pct[i],
    Validation_TP = v$TP, Validation_FN = v$FN, Validation_TN = v$TN, Validation_FP = v$FP,
    ESS = fit$ess, Rhat = fit$rhat, Rhat_upper = fit$rhat_upper,
    stringsAsFactors = FALSE)
})
res <- do.call(rbind, rows)
write.csv(res, file.path(out_dir, "deployment_bayesian_adjustment.csv"), row.names = FALSE)

shown <- res[, c("Strategy", "Crude_pct", "Crude_cluster_lo", "Crude_cluster_hi",
                 "Adj_median_pct", "CrI_lo", "CrI_hi", "ESS", "Rhat")]
print(format(shown, digits = 3), row.names = FALSE)
if (any(res$Rhat_upper > 1.05)) warning("R-hat above 1.05 for at least one strategy: check convergence.")

# Trace plots of the true-prevalence chains
pdf(file.path(out_dir, "trace_plots_true_prevalence.pdf"), width = 8, height = 4)
for (nm in names(chain_store)) traceplot(chain_store[[nm]], main = nm)
invisible(dev.off())

# --------------------------------------------------------------------
# 5. Figure: crude (cluster-bootstrap CI) versus adjusted (credible interval)
# --------------------------------------------------------------------
theme_thesis <- function() {
  theme_classic(base_size = 11) +
    theme(strip.background = element_blank(),
          strip.text = element_text(face = "bold"),
          legend.position = "bottom")
}

save_figure <- function(p, base, width, height) {
  ggsave(paste0(base, ".png"), p, width = width, height = height, dpi = 300, bg = "white")
  ggsave(paste0(base, ".pdf"), p, width = width, height = height)
}

lev <- c("Crude proportion (creator-cluster bootstrap 95% CI)",
         "Bayesian-adjusted proportion (95% credible interval)")
plot_df <- rbind(
  data.frame(Strategy = res$Strategy, Type = lev[1], Est = res$Crude_pct,
             Lo = res$Crude_cluster_lo, Hi = res$Crude_cluster_hi),
  data.frame(Strategy = res$Strategy, Type = lev[2], Est = res$Adj_median_pct,
             Lo = res$CrI_lo, Hi = res$CrI_hi))
plot_df$Strategy <- factor(plot_df$Strategy, levels = names(STRATEGIES))
plot_df$Type     <- factor(plot_df$Type, levels = rev(lev))
plot_df$Label    <- sprintf("%.1f%% (%.1f-%.1f)", plot_df$Est, plot_df$Lo, plot_df$Hi)

cols     <- setNames(c("#08519C", "#B2182B"), rev(lev))
crude_df <- plot_df[plot_df$Type == lev[1], ]
adj_df   <- plot_df[plot_df$Type == lev[2], ]

# Crude = horizontal bar (thin whisker = creator-cluster 95% CI);
# adjusted = point with 95% credible-interval line.
fig <- ggplot() +
  geom_col(data = crude_df, aes(y = Type, x = Est, fill = Type),
           width = 0.55, alpha = 0.55) +
  geom_errorbar(data = crude_df, aes(y = Type, xmin = Lo, xmax = Hi),
                width = 0.2, linewidth = 0.6, colour = "black", orientation = "y") +
  geom_pointrange(data = adj_df, aes(y = Type, x = Est, xmin = Lo, xmax = Hi, colour = Type),
                  linewidth = 0.9, size = 0.55) +
  geom_text(data = plot_df, aes(y = Type, x = Hi, label = Label),
            hjust = -0.08, size = 2.8, show.legend = FALSE) +
  facet_wrap(~Strategy, scales = "free_x", ncol = 2) +
  scale_fill_manual(values = cols, breaks = lev, name = NULL, drop = FALSE) +
  scale_colour_manual(values = cols, breaks = lev, name = NULL, drop = FALSE) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.35))) +
  labs(x = "Proportion of deployment videos (%)", y = NULL) +
  theme_thesis() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        legend.direction = "vertical")

save_figure(fig, file.path(out_dir, "figure_crude_vs_adjusted"), width = 9, height = 7)

writeLines(capture.output(sessionInfo()), file.path(out_dir, "session_info_adjustment.txt"))
cat("\nDone. Outputs in", normalizePath(out_dir), "\n")
