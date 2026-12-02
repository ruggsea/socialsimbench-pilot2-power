# socialsimbench pilot 2: analysis and power simulation

Code for the preregistered analysis of the socialsimbench pilot-2 study and for its power analysis.

In the study, Prolific participants see a Bluesky user's five earlier posts and pick which of two posts is the user's real
next post. The other post is written by an LLM (Gemma-3-1B, Llama-3.1-8B-Instruct, Qwen3.5-27B or gpt-5.5) or, in control
rounds, is another user's real post. Part 2 shows the same kind of pairs without the earlier posts.

## Files

- `simulate_study.R`: generates one whole study (participants, rounds, answers) from assumed accuracies and random-effect SDs.
- `analyze.R`: the preregistered models. H1: control accuracy above 50% (logistic mixed model, random intercepts for
  participant and shown user). H2: Llama-3.1-8B and Gemma-3-1B against gpt-5.5 in each part, Holm over the four tests. H3:
  variance between posts, as a likelihood-ratio test of the post random intercept with a parametric bootstrap (and the
  dispersion test). If a model does not converge, the random intercept with the smallest variance is dropped and the model
  refitted; a variance estimated at zero (singular fit) is not a convergence failure. The post intercept is never dropped.
- `power_sim.R`: power by simulation. Each simulated study is analysed with the same models as the real data.
  `Rscript power_sim.R P nsim h3 seed [control_accuracy]`, with `h3` one of `none`, `lrt`, `dispersion`. Writes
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

`dag/dag.R` defines the causal diagram of the study in [dagitty](https://www.dagitty.net) (also saved as `dag/dag.dagitty`, which can be pasted into dagitty.net) and checks, for the effects of showing the persona context and of the LLM on a correct answer, which adjustment sets are valid. Output in `dag/dag_output.txt`: no adjustment is needed (both are randomised), and adjusting for time spent is not valid, because time is caused by both round difficulty and participant effort and skill, so conditioning on it opens 11 non-causal paths. `dag/plot.R` draws `dag/dag.png` with ggdag (node roles, the two routes coloured); `dag/plot_base.R` is a plain dagitty plot with no extra packages.
