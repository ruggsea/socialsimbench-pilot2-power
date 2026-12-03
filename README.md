# socialsimbench pilot 2: analysis and power simulation

Code for the preregistered analysis of the socialsimbench pilot-2 study and for its power analysis.

In the study, Prolific participants see a Bluesky user's five earlier posts and pick which of two posts is the user's real
next post. The other post is written by an LLM (Gemma-3-1B, Llama-3.1-8B-Instruct, Qwen3.5-27B or gpt-5.5) or, in control
rounds, is another user's real post. Part 2 shows the same kind of pairs without the earlier posts.

## Files

- `simulate_study.R`: generates one whole study (participants, rounds, answers) from assumed accuracies and random-effect SDs.
- `analyze.R`: the preregistered models. H1: control accuracy above 50% (logistic mixed model, random intercepts for
  participant and shown user). H2: Llama-3.1-8B and Gemma-3-1B against gpt-5.5 in each part, Holm over the four tests. H3:
  variance between posts, as a likelihood-ratio test of the post random intercept with a parametric bootstrap
  (chosen on 3 December 2026 over a dispersion test of the per-post fooled counts, which had about half the power). If a model does not converge, the random intercept with the smallest variance is dropped and the model
  refitted; a variance estimated at zero (singular fit) is not a convergence failure. The post intercept is never dropped.
- `power_sim.R`: power by simulation. Each simulated study is analysed with the same models as the real data.
  `Rscript power_sim.R P nsim h3 seed [control_accuracy]`, with `h3` one of `none`, `lrt`. Writes
  `runs/hits_<P>_<h3>_<controls>_s<seed>.csv`, one row per simulated study.
- `power_table.py`: pools the `hits_*.csv` files into the power table, with Monte Carlo standard errors.
- `runs/launch_2026-12-02.sh`: the runs behind the reported table.
- `export_answers.py`: turns the study app's answer database into the table `analyze.R` reads.

## Running

Needs R with `lme4`, and Python 3 (standard library only).

    bash runs/launch_2026-12-02.sh     # several hours on 10 cores
    python3 power_table.py

The accuracies assumed in `simulate_study.R` are assumptions, not estimates.

## Causal diagram (dag/)

`dag/dag.R` defines the causal diagram of the study in [dagitty](https://www.dagitty.net) (also saved as `dag/dag.dagitty`, which can be pasted into dagitty.net) and lists the valid adjustment sets for each comparison; output in `dag/dag_output.txt`. Version 2 (3 December 2026) was corrected after two independent reviews against the study code:

- Showing the five posts is not a separate randomised factor: it comes with the part, and Part 1 is always first, has a 30 s instead of 10 s wait and asks a different question. Part 1 vs Part 2 is identified only as the effect of all of these together; the effect of the posts alone is not identified, so the difference is descriptive.
- The other post (a stranger's real post, or one of four LLMs) is one variable. The LLMs compared with each other (H2) need no adjustment, because all four wrote for the same 40 users. An LLM compared with the control rounds does need it: control rounds use 103 users, model rounds 40, so that comparison is made on the 40 shared users only.
- Response time and post length are consequences of the round, not causes to adjust for; time has no valid adjustment set, and adjusting for it biases the comparisons.

`dag/plot.R` draws `dag/dag.png` with ggdag (node roles, the two routes to a right answer coloured); `dag/plot_base.R` is a plain dagitty plot with no extra packages (it reads the same `dag.dagitty`).

## Results (3 December 2026)

`runs/power_table_2026-12-03.md`: output of `power_table.py` over all simulated studies. H1 and H2 at 60% control accuracy: 500 studies per sample size; at 55%: 300; H3 (likelihood-ratio test, 100 bootstrap draws): 200 studies at 260 participants. The 260-participant row with n=200 comes from the H3 runs, which also record H1 and H2.
