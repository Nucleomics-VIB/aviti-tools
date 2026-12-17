# MEMORY — aviti-tools

## Now / Next

- Issue Pilot Work session runs on Nucleomics-VIB/aviti-tools#6: another session does not continue it.
  Status: done when PR #8 is merged (SC2045 and SC2157 fixed, `.botthom/verdicts.yaml`
  with 7 lines, `tests/shell_fixes.sh`). Steps after the merge: Nucleomics-VIB/ai-skills#778
  (check the next Bot'Thom Repo scan of the 4 repos of the Batch plan).
  Test: `bash tests/shell_fixes.sh` gives `RESULT PASS`.
- Issue Pilot Work session runs on Nucleomics-VIB/aviti-tools#7: another session does not continue it.
  Status: done when PR #9 is merged. `aviti2fastp.sh` 1.3 stops with exit 1 when conda.sh
  (`CONDA_SH`, default `/etc/profile.d/conda.sh`) or the `fastp` env is missing.
  `tests/shell_fixes.sh` 1.1 has 8 new checks. No steps after the merge (no issue).
  Test: `bash tests/shell_fixes.sh` gives `RESULT PASS`. The repo has no CI workflow.
