# Formal causal DAG for socialsimbench pilot 2 (dagitty). Run: Rscript dag.R
# v2 (3 Dec 2026), after two independent reviews against the code: the part is one bundle (posts shown, always first,
# 30 vs 10 s wait, different question); the opponent post (stranger or one of 4 LLMs) is one variable; control users come
# from a larger pool (103) than model-round users (40); post length is a mediator.
library(dagitty)
g <- dagitty('dag {
  Part [exposure,pos="0,-0.75"]
  Context [pos="1,-1.8"]
  Position [pos="1,-1.1"]
  MinTime [pos="1,-0.4"]
  Question [pos="1,0.3"]
  Opponent [exposure,pos="0,1.8"]
  Pool [pos="0,3.4"]
  User [pos="0.8,3.4"]
  Period [pos="0.8,4.5"]
  Side [pos="3.9,2.0"]
  Bonus [pos="0,5.8"]
  PracticeItem [pos="0,6.8"]
  RoundPos [pos="0,7.8"]
  Distinct [latent,pos="1.7,2.8"]
  Typical [latent,pos="1.7,3.7"]
  Fit [latent,pos="1.7,1.9"]
  AIsigns [latent,pos="1.7,1.0"]
  Length [pos="1.7,4.6"]
  Difficulty [latent,pos="2.6,2.3"]
  Effort [latent,pos="1.7,6.0"]
  Skill [latent,pos="1.7,7.0"]
  Strategy [latent,pos="1.7,8.0"]
  Time [pos="2.7,5.6"]
  Attention [pos="2.7,7.2"]
  Choice [pos="3.3,3.3"]
  Correct [outcome,pos="4.3,3.3"]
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
