# Simulate one pilot-2 study in the format of the answer export (one row per scored round), from the design and the
# assumed effects of the preregistration. Used by power_sim.R, and to test analyze.R end to end before real data exist.
#   rows: participant, part (1/2), kind (model/control), model, shown_user, post, correct
simulate_study <- function(P = 260, n_users = 40, n_control_users = 103,
                           acc = c("Gemma-3-1B" = .85, "Llama-3.1-8B-Instruct" = .70, "Qwen3.5-27B" = .62, "gpt-5.5" = .55),
                           acc_control = .60, sd_participant = .4, sd_post = .5, sd_user = .3, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  models <- names(acc); qlogis_ <- qlogis
  u_eff  <- rnorm(n_users, 0, sd_user)                                   # how easy each shown user's real post is
  p_eff  <- matrix(rnorm(n_users * length(models), 0, sd_post), n_users)  # each generated post's own effect
  pa_eff <- rnorm(P, 0, sd_participant)
  cu_eff <- rnorm(n_control_users, 0, sd_user)
  rows <- vector("list", P)
  for (i in seq_len(P)) {
    users <- sample(n_users, 2 * length(models))                          # a participant meets each user at most once
    out <- list()
    for (part in 1:2) {
      us <- users[(part - 1) * length(models) + seq_along(models)]
      for (m in seq_along(models)) {
        eta <- qlogis_(acc[m]) + pa_eff[i] + u_eff[us[m]] + p_eff[us[m], m]
        out[[length(out) + 1]] <- data.frame(participant = i, part = part, kind = "model", model = models[m],
          shown_user = paste0("u", us[m]), post = paste0("u", us[m], "_", models[m]), correct = rbinom(1, 1, plogis(eta)))
      }
    }
    for (cu in sample(n_control_users, 2)) {                              # 2 control rounds in Part 1
      eta <- qlogis_(acc_control) + pa_eff[i] + cu_eff[cu]
      out[[length(out) + 1]] <- data.frame(participant = i, part = 1, kind = "control", model = NA,
        shown_user = paste0("c", cu), post = NA, correct = rbinom(1, 1, plogis(eta)))
    }
    rows[[i]] <- do.call(rbind, out)
  }
  d <- do.call(rbind, rows); d$participant <- factor(d$participant); d
}
