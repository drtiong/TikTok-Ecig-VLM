# ====================================================================
# Targeted verification of model-flagged rare strategies (n = 187 videos)
#
# Positive predictive value (PPV) of the model's flags for viral marketing,
# event sponsorship and localization in the deployment corpus. Only
# model-positive videos were reviewed, so only PPV can be estimated.
# 95% CIs are creator-cluster percentile bootstrap intervals (5,000
# resamples, random seed 2026): creators are resampled with replacement.
#
# Usage:
#   Rscript targeted_verification.R [deployment.csv] [output_csv]
# Defaults: data/deployment_787.csv  output/deployment_ppv.csv
#
# Input columns (one row per deployment video):
#   creator_id (or creator = TikTok URL); for each rare strategy s:
#   s_gemini (model: yes/no) and s (reviewer label: yes/no, blank if the
#   video was not flagged for that strategy and therefore not reviewed).
# ====================================================================

args     <- commandArgs(trailingOnly = TRUE)
dep_path <- if (length(args) >= 1) args[1] else file.path("data", "deployment_787.csv")
out_csv  <- if (length(args) >= 2) args[2] else file.path("output", "deployment_ppv.csv")
dir.create(dirname(out_csv), showWarnings = FALSE, recursive = TRUE)

SEED <- 2026
B    <- 5000

RARE <- c(
  "Viral marketing"   = "viral_marketing",
  "Event sponsorship" = "event_sponsorship",
  "Localization"      = "localization"
)

# Normalise 1/0 or yes/no strings to integer (1, 0, NA)
to_bin <- function(x) {
  if (is.numeric(x) || is.integer(x)) return(as.integer(x == 1))
  x <- tolower(trimws(as.character(x)))
  ifelse(x %in% c("1", "yes", "true"), 1L,
         ifelse(x %in% c("0", "no", "false"), 0L, NA_integer_))
}

# Non-parametric creator-cluster bootstrap 95% CI for a proportion
# (resamples creators with replacement)
cluster_boot_ci <- function(confirmed, cid, B = 5000, seed = 2026) {
  keep      <- !is.na(confirmed)
  confirmed <- confirmed[keep]
  cid       <- cid[keep]
  if (length(confirmed) == 0) return(c(NA_real_, NA_real_))

  # Treat any missing creator ID as an independent singleton cluster
  cid <- ifelse(is.na(cid) | trimws(as.character(cid)) == "",
                paste0("singleton_", seq_along(cid)),
                as.character(cid))

  k_cl <- tapply(confirmed, cid, sum)
  n_cl <- tapply(confirmed, cid, length)
  m    <- length(k_cl)
  if (m < 2) return(c(NA_real_, NA_real_))

  set.seed(seed)
  bs <- replicate(B, {
    idx <- sample.int(m, m, replace = TRUE)
    sum(k_cl[idx]) / sum(n_cl[idx])
  })
  as.numeric(quantile(bs, probs = c(0.025, 0.975), na.rm = TRUE))
}

summarize_ppv <- function(label, confirmed, cid, B = 5000, seed = 2026) {
  n  <- length(confirmed)
  tp <- sum(confirmed == 1, na.rm = TRUE)
  cl <- cluster_boot_ci(confirmed, cid, B = B, seed = seed)
  data.frame(
    Strategy       = label,
    Flagged        = n,
    Confirmed_TP   = tp,
    Rejected_FP    = n - tp,
    PPV            = if (n > 0) tp / n else NA_real_,
    PPV_cluster_lo = cl[1],
    PPV_cluster_hi = cl[2],
    Creators       = length(unique(cid[!is.na(cid) & trimws(as.character(cid)) != ""])),
    stringsAsFactors = FALSE
  )
}

# --------------------------------------------------------------------
# Load and normalise deployment data
# --------------------------------------------------------------------
dep <- read.csv(dep_path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, check.names = FALSE)

if ("creator_id" %in% names(dep)) {
  dep$cid <- tolower(trimws(as.character(dep$creator_id)))
} else if ("creator" %in% names(dep)) {
  dep$cid <- tolower(sub(".*tiktok\\.com/@([^/?#]+).*", "\\1",
                         trimws(as.character(dep$creator))))
} else if (!"cid" %in% names(dep)) {
  stop("Input needs a 'creator' (URL), 'creator_id' or 'cid' column.")
}

for (s in RARE) {
  for (col in c(s, paste0(s, "_gemini"))) {
    if (!col %in% names(dep)) stop("Missing column: ", col)
    dep[[col]] <- to_bin(dep[[col]])
  }
}

# --------------------------------------------------------------------
# Strategy-level PPV with creator-cluster bootstrap 95% CIs
# --------------------------------------------------------------------
rows <- lapply(names(RARE), function(nm) {
  s  <- RARE[[nm]]
  fl <- !is.na(dep[[paste0(s, "_gemini")]]) & dep[[paste0(s, "_gemini")]] == 1 & !is.na(dep[[s]])
  d  <- dep[fl, , drop = FALSE]
  summarize_ppv(nm, d[[s]], d$cid, B = B, seed = SEED)
})

ppv <- do.call(rbind, rows)
write.csv(ppv, out_csv, row.names = FALSE)
print(format(ppv, digits = 3), row.names = FALSE)
