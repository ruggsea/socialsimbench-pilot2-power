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
# smallest estimated variance and refit, and report what was dropped (S55: every intercept may be dropped, as the prereg
# says; fits with a variance estimated at zero are kept as they are). If the last intercept still fails, the fit is
# returned with converged = FALSE and the results print "did not converge".
glmer_fit <- function(f, data) suppressMessages(suppressWarnings(glmer(f, data, family = binomial, control = glmerControl(optimizer = "bobyqa"))))
converged <- function(m) all(grepl("singular", m@optinfo$conv$lme4$messages))   # a singular fit is not a convergence failure
re_formula <- function(fixed, randoms) as.formula(paste(fixed, paste0("(1 | ", randoms, ")", collapse = " + "), sep = " + "))
fit_glmm <- function(fixed, randoms, data, keep = character(0)) {
  repeat {
    m <- glmer_fit(re_formula(fixed, randoms), data); ok <- converged(m)
    droppable <- if (length(randoms) > 1) setdiff(randoms, keep) else character(0)
    if (ok || !length(droppable)) {
      if (!ok) message("did not converge with only (1 | ", paste(randoms, collapse = ") + (1 | "), ") left")
      return(list(model = m, randoms = randoms, converged = ok))
    }
    vc <- sapply(VarCorr(m), function(x) x[1])[droppable]
    drop <- names(which.min(vc)); message("dropping (1 | ", drop, ")"); randoms <- setdiff(randoms, drop)
  }
}

h1 <- function(d) {
  ctl <- d[d$part == 1 & d$kind == "control", ]
  f <- fit_glmm("correct ~ 1", c("participant", "shown_user"), ctl)
  z <- coef(summary(f$model))[1, "z value"]
  list(test = "H1", estimate = plogis(fixef(f$model)[1]), p_one_sided = pnorm(z, lower.tail = FALSE), randoms = f$randoms,
       converged = f$converged)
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
                                           p_one_sided = pnorm(z, lower.tail = FALSE), randoms = paste(f$randoms, collapse = "+"),
                                           converged = f$converged)
    }
  }
  r <- do.call(rbind, res); r$p_holm <- p.adjust(r$p_one_sided, "holm"); r
}

# H3 (Ruggero chose this test on 3 Dec 2026, replacing the dispersion test): likelihood-ratio test of the post random effect in the H2 model, with a parametric bootstrap
# (the variance cannot be negative, so the plain chi-square is conservative); effect size = SD of post effects and its ICC
h3_lrt <- function(d, nboot = 1000) {
  x <- d[d$part == 1 & d$kind == "model", ]; x$model <- relevel(factor(x$model), REF)
  # S55: bobyqa and the prereg fallback, applied to both models alike; post is the tested term, so only participant and
  # shown_user may be dropped (our reading of the fallback sentence, reported as such). The structure chosen on the real
  # data is reused in every bootstrap refit.
  randoms <- c("participant", "shown_user")
  repeat {
    m1 <- glmer_fit(re_formula("correct ~ model", c(randoms, "post")), x)
    m0 <- if (length(randoms)) glmer_fit(re_formula("correct ~ model", randoms), x) else glm(correct ~ model, x, family = binomial)
    if (converged(m1) && (!length(randoms) || converged(m0))) break
    if (length(randoms) == 0) return(list(test = "H3 (LRT, parametric bootstrap, preregistered)", p = NA,
                                          note = "not computable: no convergence with only (1 | post) left"))
    bad <- if (!converged(m1)) m1 else m0
    vc <- sapply(VarCorr(bad), function(v) v[1])[randoms]
    drop <- names(which.min(vc)); message("H3: dropping (1 | ", drop, ") from both models"); randoms <- setdiff(randoms, drop)
  }
  lr <- as.numeric(2 * (logLik(m1) - logLik(m0)))
  f1 <- re_formula("y ~ model", c(randoms, "post")); f0 <- if (length(randoms)) re_formula("y ~ model", randoms) else y ~ model
  boot <- t(sapply(simulate(m0, nboot), function(y) tryCatch({   # a refit that errors is left out; non-converged refits are counted
    x$y <- y; b1 <- glmer_fit(f1, x); b0 <- if (length(randoms)) glmer_fit(f0, x) else glm(f0, x, family = binomial)
    c(as.numeric(2 * (logLik(b1) - logLik(b0))), !converged(b1) || (length(randoms) && !converged(b0)))
  }, error = function(e) c(NA, NA))))
  failed <- sum(is.na(boot[, 1])); nonconv <- sum(boot[, 2] == 1, na.rm = TRUE); boot <- boot[!is.na(boot[, 1]), 1]
  sd_post <- attr(VarCorr(m1)$post, "stddev"); vc <- sapply(VarCorr(m1), function(v) v[1])
  list(test = "H3 (LRT, parametric bootstrap, preregistered)", LR = lr, p = (1 + sum(boot >= lr)) / (1 + length(boot)), failed_refits = failed,
       nonconverged_refits = nonconv, randoms = c(randoms, "post"), sd_post = sd_post, icc_post = vc["post"] / (sum(vc) + pi^2 / 3))
}

# descriptive accuracy per LLM and part, and for controls, with 95% Wilson intervals (prereg section 5, reporting; the
# intervals treat rounds as independent, the mixed models above are the confirmatory tests)
accuracy_table <- function(d) {
  g <- ifelse(d$kind == "control", "control", d$model)
  do.call(rbind, lapply(split(d$correct, list(d$part, g), drop = TRUE), function(y) {
    ci <- prop.test(sum(y), length(y), correct = FALSE)$conf.int
    data.frame(n = length(y), accuracy = mean(y), ci95_low = ci[1], ci95_high = ci[2])
  }))
}

report_attention <- function(attn, d) {   # counts the prereg asks for: failures per part, both, analysed N
  f <- tapply(attn$failed, list(attn$participant, factor(attn$part, levels = 1:2)), sum); f[is.na(f)] <- 0
  cat(sprintf("Attention: failed Part 1 %d, failed Part 2 %d, failed both %d, of %d participants\n",
              sum(f[, "1"] > 0), sum(f[, "2"] > 0), sum(f[, "1"] > 0 & f[, "2"] > 0), nrow(f)))
}

if (exists("d")) {
  if (!is.null(attn)) report_attention(attn, d)
  d <- exclude_attention(d, attn, exclude)
  cat(sprintf("Exclusion rule: %s; analysed participants: %d\n", exclude, length(unique(d$participant))))
  print(accuracy_table(d)); print(h1(d)); print(h2(d)); print(h3_lrt(d))
}
