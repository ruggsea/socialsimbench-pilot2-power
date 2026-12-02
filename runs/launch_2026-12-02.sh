#!/bin/bash
# Power reruns after the singular-fit fix (2 Dec 2026). Each line: one process, its log, exit code appended.
cd "$(dirname "$0")/.."
run() { (Rscript power_sim.R "$@" > "runs/log_$(echo "$@" | tr ' ' '_').log" 2>&1; echo "EXIT $?" >> "runs/log_$(echo "$@" | tr ' ' '_').log") & }
for P in 240 260 280; do run $P 250 none 11; run $P 250 none 12; done   # H1/H2: 500 studies per size
run 260 100 lrt 21; run 260 100 lrt 22                                   # H3 likelihood-ratio test: 200 studies at 260
wait
for P in 240 260 280; do run $P 300 none 31 0.55; done                    # H1 if controls are only 55% correct
wait
