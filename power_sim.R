# Power by simulation of the preregistered analysis models (Azza, 2026-11-27: the power analysis must use the same model as
# the final analysis). Each run simulates a whole study (simulate_study.R) and fits the same GLMMs as analyze.R.
# Usage: Rscript power_sim.R P nsim h3 seed [ctrl_acc]   (h3 = dispersion|lrt|none)
# Writes runs/hits_<P>_<h3>_<ctrl>_s<seed>.csv: one row per simulated study (1 = rejected at .05), plus how many random
# effects were dropped; power_table.py pools the files. Written atomically at the end.
suppressMessages(library(lme4))
here <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))
source(file.path(here, "simulate_study.R")); source(file.path(here, "analyze.R"))
a <- commandArgs(TRUE); P <- as.integer(a[1]); nsim <- as.integer(a[2]); h3_kind <- a[3]; seed <- as.integer(a[4])
ctrl <- if (length(a) > 4) as.numeric(a[5]) else NA
set.seed(seed); rows <- list()
for (s in seq_len(nsim)) {
  d <- if (is.na(ctrl)) simulate_study(P = P) else simulate_study(P = P, acc_control = ctrl)
  r1 <- h1(d); r2 <- h2(d)
  p <- function(part, m) r2$p_holm[r2$part == part & grepl(m, r2$contrast)]
  h3p <- if (h3_kind == "dispersion") h3_dispersion(d, 200)$p else if (h3_kind == "lrt") h3_lrt(d, 100)$p else NA
  rows[[s]] <- data.frame(P = P, seed = seed, study = s, H1 = r1$p_one_sided < .05,
    H2a_llama = p(1, "Llama") < .05, H2a_gemma = p(1, "Gemma") < .05, H2a_both = p(1, "Llama") < .05 & p(1, "Gemma") < .05,
    H2b_llama = p(2, "Llama") < .05, H2b_gemma = p(2, "Gemma") < .05, H3 = h3p < .05,
    h1_dropped = 2 - length(r1$randoms), h2_dropped = sum(3 - lengths(strsplit(r2$randoms[r2$part == 1 | r2$part == 2][c(1, 3)], "+", fixed = TRUE))))
  if (s %% 10 == 0) message(s, "/", nsim)
}
out <- file.path(here, "runs", sprintf("hits_%d_%s_%s_s%d.csv", P, h3_kind, ifelse(is.na(ctrl), "default", ctrl), seed))
write.csv(do.call(rbind, rows), paste0(out, ".tmp"), row.names = FALSE); file.rename(paste0(out, ".tmp"), out)
cat("wrote", out, "\n")
