====================================================================
# Classification performance of Gemini 3.1 Pro against the human
#     reference standard (validation set, n = 400)
#
# Seven performance metrics per strategy: sensitivity, specificity, PPV,
# NPV, accuracy, F1-score and MCC. All 95% confidence intervals are
# creator-cluster percentile bootstrap intervals (5,000 resamples,
# random seed 2026): creators are resampled with replacement and all
# videos of each sampled creator are kept.
#
# Usage:
#   Rscript validation_metrics.R [validation_400.csv] [output_dir]
# Defaults: data/validation_400.csv  output
#
# Input columns (one row per video):
#   creator_id (or creator = TikTok URL), and for each strategy s in
#   {product_placement, youth_appeal, viral_marketing, event_sponsorship,
#   localization}: s (human reference) and s_gemini (model), coded yes/no.
# Requires: ggplot2, scales
# ====================================================================

pkgs <- c("ggplot2", "scales")
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(need) > 0) install.packages(need, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(ggplot2)
  library(scales)
})

# --------------------------------------------------------------------
# 0. Settings
# --------------------------------------------------------------------
args       <- commandArgs(trailingOnly = TRUE)
input_file <- if (length(args) >= 1) args[1] else file.path("data", "validation_400.csv")
out_dir    <- if (length(args) >= 2) args[2] else "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

SEED <- 2026   # random seed for the creator-cluster bootstrap
B    <- 5000   # bootstrap resamples

strategies <- c(
  "Product placement" = "product_placement",
  "Youth appeal"      = "youth_appeal",
  "Viral marketing"   = "viral_marketing",
  "Event sponsorship" = "event_sponsorship",
  "Localization"      = "localization"
)

metric_names <- c("Sensitivity", "Specificity", "PPV", "NPV", "Accuracy", "F1", "MCC")

# Confusion matrices reported in Table 6.2 (used as a consistency check)
expected <- data.frame(
  Strategy = names(strategies),
  TP = c(390, 307, 71, 43, 33),
  FP = c(2, 6, 12, 1, 6),
  FN = c(1, 55, 33, 4, 24),
  TN = c(7, 32, 284, 352, 337)
)

# --------------------------------------------------------------------
# 1. Read and validate data
# --------------------------------------------------------------------
dat <- read.csv(input_file, fileEncoding = "UTF-8-BOM",
                stringsAsFactors = FALSE, check.names = FALSE)

if ("creator_id" %in% names(dat)) {
  dat$cid <- tolower(trimws(as.character(dat$creator_id)))
} else if ("creator" %in% names(dat)) {
  # keep only the handle: drops "/video/..." suffixes, standardises case
  dat$cid <- tolower(sub(".*tiktok\\.com/@([^/?#]+).*", "\\1",
                         trimws(as.character(dat$creator))))
} else {
  stop("Input needs a 'creator' (URL) or 'creator_id' column.")
}
if (anyNA(dat$cid) || any(dat$cid == "")) stop("Missing creator identifiers.")

to_bin <- function(x, label) {
  v <- tolower(trimws(as.character(x)))
  if (!all(v %in% c("yes", "no"))) {
    stop("Column '", label, "' has values other than yes/no: ",
         paste(unique(v[!v %in% c("yes", "no")]), collapse = ", "))
  }
  as.integer(v == "yes")
}

for (s in strategies) {
  for (col in c(s, paste0(s, "_gemini"))) {
    if (!col %in% names(dat)) stop("Missing column: ", col)
    dat[[col]] <- to_bin(dat[[col]], col)
  }
}

n_videos       <- nrow(dat)
idx_by_creator <- split(seq_len(n_videos), dat$cid)
K              <- length(idx_by_creator)
cat("Videos:", n_videos, " Creators:", K,
    " Max videos per creator:", max(lengths(idx_by_creator)), "\n")

# --------------------------------------------------------------------
# 2. Metric functions
# --------------------------------------------------------------------
safe_div <- function(a, b) if (b == 0) NA_real_ else a / b

cell_counts <- function(truth, pred) {
  c(tp = sum(truth == 1 & pred == 1), fp = sum(truth == 0 & pred == 1),
    fn = sum(truth == 1 & pred == 0), tn = sum(truth == 0 & pred == 0))
}

calc_metrics <- function(truth, pred) {
  cc <- cell_counts(truth, pred)
  tp <- as.numeric(cc["tp"]); fp <- as.numeric(cc["fp"])
  fn <- as.numeric(cc["fn"]); tn <- as.numeric(cc["tn"])
  n  <- tp + fp + fn + tn
  mcc_den <- sqrt((tp + fp) * (tp + fn) * (tn + fp) * (tn + fn))
  c(
    "Sensitivity" = safe_div(tp, tp + fn),
    "Specificity" = safe_div(tn, tn + fp),
    "PPV"         = safe_div(tp, tp + fp),
    "NPV"         = safe_div(tn, tn + fn),
    "Accuracy"    = (tp + tn) / n,
    "F1"          = safe_div(2 * tp, 2 * tp + fp + fn),
    "MCC"         = if (mcc_den == 0) NA_real_ else (tp * tn - fp * fn) / mcc_den
  )
}

# Creator-cluster bootstrap: resample creators with replacement, keep all of
# each sampled creator's videos, recompute every metric.
cluster_bootstrap <- function(truth, pred, B) {
  boot <- t(vapply(seq_len(B), function(b) {
    s <- sample.int(K, K, replace = TRUE)
    i <- unlist(idx_by_creator[s], use.names = FALSE)
    calc_metrics(truth[i], pred[i])
  }, numeric(length(metric_names))))
  colnames(boot) <- metric_names
  boot
}

# --------------------------------------------------------------------
# 3. Run all strategies
# --------------------------------------------------------------------
res_list <- list(); tab_list <- list()

for (sname in names(strategies)) {
  col   <- strategies[[sname]]
  truth <- dat[[col]]
  pred  <- dat[[paste0(col, "_gemini")]]
  cat("Processing:", sname, "\n")

  cc  <- cell_counts(truth, pred)
  est <- calc_metrics(truth, pred)

  tab_list[[sname]] <- data.frame(
    Strategy = sname,
    TP = unname(cc["tp"]), FP = unname(cc["fp"]),
    FN = unname(cc["fn"]), TN = unname(cc["tn"]),
    Reference_positive   = unname(cc["tp"] + cc["fn"]),
    Reference_negative   = unname(cc["tn"] + cc["fp"]),
    Reference_prevalence = unname((cc["tp"] + cc["fn"]) / n_videos),
    stringsAsFactors = FALSE
  )

  set.seed(SEED)   # same seed for every strategy, so results do not depend on run order
  boot <- cluster_bootstrap(truth, pred, B)
  ci   <- apply(boot, 2, function(v) {
    if (all(is.na(v))) c(NA_real_, NA_real_)
    else quantile(v, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  })

  res_list[[sname]] <- data.frame(
    Strategy = sname,
    Metric   = metric_names,
    Estimate = unname(est[metric_names]),
    CI_lo    = unname(ci[1, metric_names]),
    CI_hi    = unname(ci[2, metric_names]),
    Undefined_replicates = vapply(metric_names, function(m) sum(is.na(boot[, m])), numeric(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

res <- do.call(rbind, res_list); rownames(res) <- NULL
tab <- do.call(rbind, tab_list); rownames(tab) <- NULL

# --------------------------------------------------------------------
# 4. Consistency check against Table 6.2 (and the Bayesian adjustment inputs)
# --------------------------------------------------------------------
chk <- merge(tab[, c("Strategy", "TP", "FP", "FN", "TN")], expected,
             by = "Strategy", suffixes = c("", "_expected"))
if (any(chk$TP != chk$TP_expected | chk$FP != chk$FP_expected |
        chk$FN != chk$FN_expected | chk$TN != chk$TN_expected)) {
  warning("Confusion matrices differ from Table 6.2 / the Bayesian adjustment inputs!")
} else {
  cat("Check passed: 2x2 tables match Table 6.2.\n")
}

# --------------------------------------------------------------------
# 5. Export tables
# --------------------------------------------------------------------
write.csv(tab, file.path(out_dir, "validation_2x2_tables.csv"), row.names = FALSE)
write.csv(res, file.path(out_dir, "validation_metrics_long.csv"), row.names = FALSE)

fmt <- function(e, lo, hi) ifelse(is.na(e), "NA", sprintf("%.3f (%.3f-%.3f)", e, lo, hi))
res$Primary <- fmt(res$Estimate, res$CI_lo, res$CI_hi)
wide <- reshape(res[, c("Strategy", "Metric", "Primary")],
                idvar = "Metric", timevar = "Strategy", direction = "wide")
names(wide) <- sub("^Primary\\.", "", names(wide))
wide <- wide[match(metric_names, wide$Metric), c("Metric", names(strategies))]
write.csv(wide, file.path(out_dir, "validation_metrics_primary_table.csv"), row.names = FALSE)

# --------------------------------------------------------------------
# 6. Heatmaps (estimates, with creator-cluster 95% CI in each cell)
# --------------------------------------------------------------------
make_heatmap <- function(show_ci) {
  h <- res
  h$Metric   <- factor(h$Metric, levels = metric_names)
  h$Strategy <- factor(h$Strategy, levels = rev(names(strategies)))
  h$label <- if (show_ci) {
    ifelse(is.na(h$Estimate), "NA",
           sprintf("%.2f\n(%.2f-%.2f)", h$Estimate, h$CI_lo, h$CI_hi))
  } else {
    ifelse(is.na(h$Estimate), "NA", sprintf("%.2f", h$Estimate))
  }
  h$txt_col <- ifelse(!is.na(h$Estimate) & h$Estimate >= 0.70, "white", "#17365D")

  ggplot(h, aes(x = Metric, y = Strategy, fill = Estimate)) +
    geom_tile(colour = "black", linewidth = 0.45) +
    geom_text(aes(label = label, colour = txt_col),
              size = if (show_ci) 2.7 else 3.8, fontface = "bold", lineheight = 0.9) +
    scale_colour_identity() +
    scale_fill_gradientn(
      colours = c("#F7FBFF", "#DEEBF7", "#9ECAE1", "#4292C6", "#08519C"),
      limits = c(0, 1), oob = scales::squish,
      breaks = seq(0, 1, by = 0.2), labels = scales::percent_format(accuracy = 1),
      name = "Value", na.value = "grey85"
    ) +
    labs(x = NULL, y = NULL) +
    theme_classic(base_size = 11) +
    theme(
      axis.line = element_blank(), axis.ticks = element_blank(),
      axis.text.x = element_text(angle = 30, hjust = 1, face = "bold", colour = "black"),
      axis.text.y = element_text(face = "bold", colour = "black"),
      legend.title = element_text(face = "bold"),
      plot.margin = margin(8, 12, 8, 8)
    )
}

ggsave(file.path(out_dir, "heatmap_all_metrics_with_CI.png"),
       make_heatmap(TRUE),  width = 10, height = 4.6, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "heatmap_all_metrics_with_CI.pdf"),
       make_heatmap(TRUE),  width = 10, height = 4.6)
ggsave(file.path(out_dir, "heatmap_all_metrics_estimates.png"),
       make_heatmap(FALSE), width = 8, height = 4, dpi = 300, bg = "white")

# --------------------------------------------------------------------
# 7. Console summary and session information
# --------------------------------------------------------------------
print(tab, row.names = FALSE)
print(wide, row.names = FALSE)
und <- res[res$Undefined_replicates > 0, c("Strategy", "Metric", "Undefined_replicates")]
if (nrow(und) > 0) {
  cat("\nUndefined bootstrap replicates (excluded):\n")
  print(und, row.names = FALSE)
}
writeLines(capture.output(sessionInfo()), file.path(out_dir, "session_info.txt"))
cat("\nDone. Outputs written to:", normalizePath(out_dir), "\n")
