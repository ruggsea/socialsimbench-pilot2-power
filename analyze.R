# Confirmatory analysis of pilot 2, as preregistered (section 5). Input: a CSV with one row per scored round:
#   participant, part (1 = with the user's posts, 2 = without), kind (model / control), model, shown_user, post, correct (0/1)
# plus, for exclusions, a CSV of attention checks: participant, part, failed (0/1) per check.
# Usage: Rscript analyze.R answers.csv [attention.csv] [exclude = either (default, preregistered) | both | none (sensitivity)]
suppressMessages(library(lme4))
args <- commandArgs(TRUE)
if (sys.nframe() == 0 && length(args)) {   # run as a script; when sourced (tests, power_sim.R) only define the functions
  d <- read.csv(args[1]); attn <- if (length(args) > 1 && file.exists(args[2])) read.csv(args[2]) else NULL
  exclude <- if (length(args) > 2) args[3] else "either"   # S54: one failed check excludes (prereg section 5)
}
REF <- "gpt-5.5"

exclude_attention <- function(d, attn, rule = c("none", "both", "either")) {
  rule <- match.arg(rule); if (rule == "none" || is.null(attn)) return(d)
  fails <- tapply(attn$failed, attn$participant, sum)
  bad <- names(fails)[if (rule == "both") fails >= 2 else fails >= 1]
  d[!(d$participant %in% bad), ]
}

# fit with the preregistered fallback: on a convergence warning (bobyqa optimizer), drop the random intercept with the
# smallest estimated variance and refit, and report what was dropped. The post intercept is never dropped (H3 tests it,
# the LLM contrasts depend on it); fits with a variance estimated at zero are kept as they are.
fit_glmm <- function(fixed, randoms, data, keep = "post") {
  repeat {
    f <- as.formula(paste(fixed, paste0("(1 | ", randoms, ")", collapse = " + "), sep = " + "))
    m <- suppressMessages(suppressWarnings(glmer(f, data, family = binomial, control = glmerControl(optimizer = "bobyqa"))))
    msgs <- m@optinfo$conv$lme4$messages   # a singular fit (a variance estimated at zero) is not a convergence failure
    ok <- all(grepl("singular", msgs))
    droppable <- if (length(randoms) > 1) setdiff(randoms, keep) else character(0)
    if (ok || !length(droppable)) return(list(model = m, randoms = randoms, converged = ok))
    vc <- sapply(VarCorr(m), function(x) x[1])[droppable]
    drop <- names(which.min(vc)); message("dropping (1 | ", drop, ")"); randoms <- setdiff(randoms, drop)
  }
}

h1 <- function(d) {
  ctl <- d[d$part == 1 & d$kind == "control", ]
  f <- fit_glmm("correct ~ 1", c("participant", "shown_user"), ctl)
  z <- coef(summary(f$model))[1, "z value"]
  list(test = "H1", estimate = plogis(fixef(f$model)[1]), p_one_sided = pnorm(z, lower.tail = FALSE), randoms = f$randoms)
}

h2 <- function(d) {
  res <- list()
  for (part in 1:2) {
    x <- d[d$part == part & d$kind == "model", ]; x$model <- relevel(factor(x$model), REF)
    f <- fit_glmm("correct ~ model", c("participant", "shown_user", "post"), x)
    cf <- coef(summary(f$model))
    for (m in c("Llama-3.1-8B-Instruct", "Gemma-3-1B")) {
      z <- cf[paste0("model", m), "z value"]
      res[[length(res) + 1]] <- data.frame(part = part, contrast = paste(m, "vs", REF), log_odds = cf[paste0("model", m), "Estimate"],
                                           p_one_sided = pnorm(z, lower.tail = FALSE), randoms = paste(f$randoms, collapse = "+"))
    }
  }
  r <- do.call(rbind, res); r$p_holm <- p.adjust(r$p_one_sided, "holm"); r
}

# H3 (Ruggero chose this test on 3 Dec 2026, replacing the dispersion test): likelihood-ratio test of the post random effect in the H2 model, with a parametric bootstrap
# (the variance cannot be negative, so the plain chi-square is conservative); effect size = SD of post effects and its ICC
h3_lrt <- function(d, nboot = 1000) {
  x <- d[d$part == 1 & d$kind == "model", ]; x$model <- relevel(factor(x$model), REF)
  m1 <- glmer(correct ~ model + (1 | participant) + (1 | shown_user) + (1 | post), x, family = binomial)
  m0 <- glmer(correct ~ model + (1 | participant) + (1 | shown_user), x, family = binomial)
  lr <- as.numeric(2 * (logLik(m1) - logLik(m0)))
  boot <- sapply(simulate(m0, nboot), function(y) tryCatch({   # a refit that fails is counted and left out
    x$y <- y
    as.numeric(2 * (logLik(suppressWarnings(glmer(y ~ model + (1 | participant) + (1 | shown_user) + (1 | post), x, family = binomial))) -
                    logLik(suppressWarnings(glmer(y ~ model + (1 | participant) + (1 | shown_user), x, family = binomial)))))
  }, error = function(e) NA))
  failed <- sum(is.na(boot)); boot <- boot[!is.na(boot)]
  sd_post <- attr(VarCorr(m1)$post, "stddev"); vc <- sapply(VarCorr(m1), function(v) v[1])
  list(test = "H3 (LRT, parametric bootstrap, preregistered)", LR = lr, p = (1 + sum(boot >= lr)) / (1 + length(boot)), failed_refits = failed, sd_post = sd_post,
       icc_post = vc["post"] / (sum(vc) + pi^2 / 3))
}

report_attention <- function(attn, d) {   # counts the prereg asks for: failures per part, both, analysed N
  f <- tapply(attn$failed, list(attn$participant, attn$part), sum); f[is.na(f)] <- 0
  cat(sprintf("Attention: failed Part 1 %d, failed Part 2 %d, failed both %d, of %d participants\n",
              sum(f[, "1"] > 0), sum(f[, "2"] > 0), sum(f[, "1"] > 0 & f[, "2"] > 0), nrow(f)))
}

if (exists("d")) {
  if (!is.null(attn)) report_attention(attn, d)
  d <- exclude_attention(d, attn, exclude)
  cat(sprintf("Exclusion rule: %s; analysed participants: %d\n", exclude, length(unique(d$participant))))
  print(h1(d)); print(h2(d)); print(h3_lrt(d))
}
