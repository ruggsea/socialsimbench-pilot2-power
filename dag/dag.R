# Formal causal DAG for socialsimbench pilot 2 (dagitty). Run: Rscript dag.R
# v2 (3 Dec 2026), after two independent reviews against the code: the part is one bundle (posts shown, always first,
# 30 vs 10 s wait, different question); the opponent post (stranger or one of 4 LLMs) is one variable; control users come
# from a larger pool (103) than model-round users (40); post length is a mediator.
library(dagitty)
g <- dagitty('dag {
  Part [exposure,pos="0,5.0"]
  Context [pos="2.85,4.55"]
  Position [pos="0.95,4.6"]
  MinTime [pos="0.95,5.3"]
  Question [pos="0.95,5.95"]
  Opponent [exposure,pos="0,1.0"]
  Pool [pos="0,2.6"]
  User [pos="0.95,2.6"]
  Period [pos="0.95,3.6"]
  Side [pos="3.9,1.6"]
  Bonus [pos="0,7.0"]
  PracticeItem [pos="0,8.0"]
  RoundPos [pos="0,9.0"]
  Distinct [latent,pos="1.9,2.0"]
  Typical [latent,pos="1.9,2.9"]
  Fit [latent,pos="1.9,1.1"]
  AIsigns [latent,pos="1.9,0.2"]
  Length [pos="1.9,3.8"]
  Difficulty [latent,pos="2.85,1.6"]
  Effort [latent,pos="1.9,6.95"]
  Skill [latent,pos="1.9,9.0"]
  Strategy [latent,pos="1.9,8.0"]
  Time [pos="3.6,5.9"]
  Attention [pos="3.0,8.45"]
  Choice [pos="3.9,3.8"]
  Correct [outcome,pos="4.8,3.8"]
  Part -> {Context Position MinTime Question}
  Pool -> {User Opponent}
  User -> {Distinct Typical Fit Period Length}
  Period -> {Typical Fit}
  Distinct -> Fit
  Opponent -> {Fit AIsigns Length}
  Length -> {AIsigns Choice Time}
  {Distinct Typical Fit AIsigns Context} -> Difficulty
  Difficulty -> {Choice Time}
  Context -> Time
  Question -> Strategy
  Bonus -> Effort
  MinTime -> {Effort Time}
  PracticeItem -> Strategy
  {Position RoundPos} -> {Strategy Effort}
  Effort -> {Time Attention Choice}
  Skill -> {Time Choice Attention}
  {Strategy Time Side} -> Choice
  {Choice Side} -> Correct
}')
stopifnot(isAcyclic(g))
say <- function(...) cat(..., "\n", sep = "")
chk <- function(x, z) say("  ", x, " adjusting for {", paste(z, collapse = ", "), "}: ", isAdjustmentSet(g, z, exposure = x, outcome = "Correct"))
for (x in c("Part", "Context", "Opponent", "Side", "Time", "Length")) {
  say("\n== ", x, " -> Correct: minimal adjustment sets"); print(adjustmentSets(g, x, "Correct", type = "minimal"))
}
say("\n== Checks")
chk("Opponent", character(0)); chk("Opponent", "User"); chk("Opponent", "Pool"); chk("Opponent", "Time"); chk("Opponent", "Attention")
chk("Part", character(0)); chk("Part", "Time"); chk("Context", character(0)); chk("Context", c("RoundPos", "Side"))
say("\nWithin model rounds the pool is the same for every LLM (40 users x 4 LLMs), so Pool is constant and the LLM contrasts need {}.")
ici <- impliedConditionalIndependencies(g); say("\nTestable implications: ", length(ici))
writeLines(as.character(g), "dag.dagitty")
