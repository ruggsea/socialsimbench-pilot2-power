"""Export the app's answer database to the two CSVs analyze.R reads.
answers.csv: participant, part, kind, model, shown_user, post, correct, resp_seconds, real_side (scored rounds only:
  Part 1 model and control rounds, Part 2 model rounds; practice and attention rounds are left out)
attention.csv: participant, part, failed (one row per attention check)
Only completed sessions (every round of the stored session answered) are exported; that is the preregistered rule.
Usage: python3 export_answers.py guesses.db STUDY_ID outdir"""
import csv, json, sqlite3, sys, os
db, study, out = sys.argv[1:4]
c = sqlite3.connect(db)
sessions = {sid: len(json.loads(data).get("rounds", [])) for sid, data in c.execute("select session_id, data from sessions where study_id=?", (study,))}
rows = c.execute("select session_id, prolific_pid, item_id, content_user, model, correct, resp_seconds, real_side, round_kind, round_idx "
                 "from guesses where study_id=?", (study,)).fetchall()
answered = {}
for r in rows: answered.setdefault(r[0], set()).add(r[9])
done = {s for s, n in sessions.items() if n and len(answered.get(s, ())) >= n}
os.makedirs(out, exist_ok=True)
with open(f"{out}/answers.csv", "w", newline="") as fa, open(f"{out}/attention.csv", "w", newline="") as ft:
    wa, wt = csv.writer(fa), csv.writer(ft)
    wa.writerow(["participant", "part", "kind", "model", "shown_user", "post", "correct", "resp_seconds", "real_side"])
    wt.writerow(["participant", "part", "failed"])
    n = 0
    for sid, pid, item, user, model, correct, rs, side, kind, _ in rows:
        if sid not in done: continue
        if kind == "attention": wt.writerow([pid, 2 if "nocontext" in item else 1, 1 - correct]); continue
        if kind in ("model", "sanity", "nocontext"):
            part = 2 if kind == "nocontext" else 1
            ctl = kind == "sanity"
            wa.writerow([pid, part, "control" if ctl else "model", "" if ctl else model, user,
                         "" if ctl else item.replace("__nocontext", ""), correct, rs, side]); n += 1
print(f"{len(done)} completed sessions of {len(sessions)}; {n} scored answers exported to {out}")
