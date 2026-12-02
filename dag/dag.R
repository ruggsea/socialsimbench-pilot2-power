# Formal causal DAG for socialsimbench pilot 2 (dagitty). Run: Rscript dag.R
library(dagitty)
g <- dagitty('dag {
  Context [exposure,pos="1.5,-0.5"]
  LLM [exposure,pos="0,2"]
  Foil [pos="0,1"]
  User [pos="0,3"]
  Period [pos="0,4"]
  Side [pos="3.5,2.1"]
  Bonus [pos="0,5.5"]
  MinTime [pos="0,6.3"]
  Practice [pos="0,7.1"]
  Order [pos="0,7.9"]
  Distinct [latent,pos="1,0.3"]
  Typical [latent,pos="1,1.1"]
  Fit [latent,pos="1,1.9"]
  AIsigns [latent,pos="1,2.8"]
  Difficulty [latent,pos="2,1.6"]
  Effort [latent,pos="1,5.8"]
  Skill [latent,pos="1,6.7"]
  Strategy [latent,pos="1,7.6"]
  Time [pos="2,5.6"]
  Attention [pos="2,7.2"]
  Choice [pos="3,3.2"]
  Correct [outcome,pos="4,3.2"]
  User -> {Distinct Typical Fit}
  Period -> {Typical Fit}
  Distinct -> Fit
  Foil -> {Fit AIsigns}
  LLM -> {Fit AIsigns}
  {Distinct Typical Fit AIsigns Context} -> Difficulty
  Difficulty -> {Choice Time}
  Context -> Time
  Bonus -> Effort
  MinTime -> {Effort Time}
  Practice -> Strategy
  Order -> {Strategy Effort}
  Effort -> {Time Attention Choice}
  Skill -> {Time Choice}
  {Strategy Time Side} -> Choice
  {Choice Side} -> Correct
}')
stopifnot(isAcyclic(g))
say <- function(...) cat(..., "\n", sep = "")
for (x in c("Context", "LLM")) {
  say("\n== Total effect of ", x, " on Correct ==")
  s <- adjustmentSets(g, exposure = x, outcome = "Correct", type = "minimal")
  print(s)
  say("Is {} a valid adjustment set: ", isAdjustmentSet(g, c(), exposure = x, outcome = "Correct"))
  say("Is {Time} a valid adjustment set: ", isAdjustmentSet(g, "Time", exposure = x, outcome = "Correct"))
  say("Is {Attention} a valid adjustment set: ", isAdjustmentSet(g, "Attention", exposure = x, outcome = "Correct"))
  say("Is {Side, Order} a valid adjustment set: ", isAdjustmentSet(g, c("Side", "Order"), exposure = x, outcome = "Correct"))
}
say("\n== Why not adjust for Time: paths from Context to Correct through Time ==")
p <- paths(g, "Context", "Correct", Z = "Time"); print(p$paths[p$open])
say("\n== Testable implications among observed variables (first 15) ==")
ici <- impliedConditionalIndependencies(g); print(head(ici, 15)); say("total: ", length(ici))
writeLines(as.character(g), "dag.dagitty")
