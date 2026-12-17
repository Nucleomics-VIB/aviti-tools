#!/usr/bin/env bash
# ---------------------------------------------------------------------------
# tests/shell_fixes.sh — regression test for the shell fixes of #6 and #7
#
# Created by Stephane Plaisance — VIB Nucleomics Core
# Date: 2026-12-17
# Version: 1.1
#
# What it checks:
#   - aviti2fastp.sh (SC2045, #6): the glob loop runs fastp once per R1/R2
#     pair, and it runs nothing in a folder with no matching file.
#   - aviti2fastp.sh (#7): when conda.sh is missing, or when conda cannot
#     activate the env, the script exits 1, makes no filtered_reads folder
#     and runs no fastp.
#   - bases2fastq_docker.sh (SC2157, #6): a run folder with no RunUploaded.json
#     stops the script before docker runs; with the file, docker runs.
#   - shellcheck no longer reports SC2045 or SC2157 on the 2 scripts.
#
# Fake docker, conda and fastp programs go first on PATH, and CONDA_SH names
# an empty fake conda.sh, so the test needs no Docker image, no conda env and
# no data. A real conda.sh or a real "fastp" env on the host is not used.
#
# Usage: bash tests/shell_fixes.sh      (prints "RESULT PASS" or "RESULT FAIL")
# ---------------------------------------------------------------------------
set -u

REPO=$(cd "$(dirname "$0")/.." && pwd)
WORK=$(mktemp -d)
trap 'rm -rf "${WORK}"' EXIT

FAKE="${WORK}/bin"
LOG="${WORK}/calls.log"
mkdir -p "${FAKE}"
: > "${LOG}"

cat > "${FAKE}/fastp" <<EOF
#!/usr/bin/env bash
echo "fastp \$*" >> "${LOG}"
EOF
cat > "${FAKE}/conda" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
cat > "${FAKE}/docker" <<EOF
#!/usr/bin/env bash
case "\$1" in
  images) echo "abc123def456" ;;
  run)    echo "docker \$*" >> "${LOG}" ;;
esac
EOF
cat > "${FAKE}/conda_fails" <<'EOF'
#!/usr/bin/env bash
echo "EnvironmentNameNotFound: Could not find conda environment: $2" >&2
exit 1
EOF
chmod 755 "${FAKE}"/*
export PATH="${FAKE}:${PATH}"

# An empty conda.sh: it defines no conda function, so the fake conda runs
FAKE_CONDA_SH="${WORK}/conda.sh"
: > "${FAKE_CONDA_SH}"
export CONDA_SH="${FAKE_CONDA_SH}"

fails=0
check() {  # check <description> <command...>: the check passes when the command succeeds
    local desc=$1
    shift
    if "$@"; then
        echo "PASS  ${desc}"
    else
        echo "FAIL  ${desc}"
        fails=$((fails + 1))
    fi
}

# --- aviti2fastp.sh: two pairs -> two fastp calls --------------------------
D="${WORK}/pairs"
mkdir -p "${D}"
for s in S1 S2; do
    for r in R1 R2; do : > "${D}/P42_${s}_${r}_001.fastq.gz"; done
done
: > "${LOG}"
(cd "${D}" && bash "${REPO}/aviti2fastp.sh" _R1_001.fastq.gz exp) > /dev/null 2>&1
n=$(grep -c '^fastp ' "${LOG}")
check "aviti2fastp.sh: 2 pairs give 2 fastp calls (got ${n})" [ "${n}" -eq 2 ]
check "aviti2fastp.sh: S1 pair goes to fastp as R1 and R2" \
    grep -q -- '-i P42_S1_R1_001.fastq.gz .*-I P42_S1_R2_001.fastq.gz' "${LOG}"
check "aviti2fastp.sh: S2 pair goes to fastp as R1 and R2" \
    grep -q -- '-i P42_S2_R1_001.fastq.gz .*-I P42_S2_R2_001.fastq.gz' "${LOG}"

# --- aviti2fastp.sh: no matching file -> no fastp call ---------------------
D="${WORK}/empty"
mkdir -p "${D}"
: > "${LOG}"
(cd "${D}" && bash "${REPO}/aviti2fastp.sh" _R1_001.fastq.gz exp) > /dev/null 2>&1
n=$(grep -c '^fastp ' "${LOG}")
check "aviti2fastp.sh: no matching file gives no fastp call (got ${n})" [ "${n}" -eq 0 ]

# --- aviti2fastp.sh: conda env missing -> stop (#7) ------------------------
# A second fake bin folder holds a conda that fails; it goes first on PATH.
FAIL_BIN="${WORK}/failbin"
mkdir -p "${FAIL_BIN}"
cp "${FAKE}/conda_fails" "${FAIL_BIN}/conda"
D="${WORK}/noenv"
mkdir -p "${D}"
for r in R1 R2; do : > "${D}/P42_S1_${r}_001.fastq.gz"; done
: > "${LOG}"
out=$(cd "${D}" && PATH="${FAIL_BIN}:${PATH}" bash "${REPO}/aviti2fastp.sh" _R1_001.fastq.gz exp 2>&1)
rc=$?
n=$(grep -c '^fastp ' "${LOG}")
check "aviti2fastp.sh: failing conda exits 1 (got ${rc})" [ "${rc}" -eq 1 ]
check "aviti2fastp.sh: failing conda prints the env message" \
    grep -q "conda environment fastp was not found" <<< "${out}"
check "aviti2fastp.sh: failing conda makes no filtered_reads folder" [ ! -e "${D}/filtered_reads" ]
check "aviti2fastp.sh: failing conda runs no fastp (got ${n})" [ "${n}" -eq 0 ]

# --- aviti2fastp.sh: conda.sh missing -> stop (#7) -------------------------
D="${WORK}/noconda"
mkdir -p "${D}"
for r in R1 R2; do : > "${D}/P42_S1_${r}_001.fastq.gz"; done
: > "${LOG}"
out=$(cd "${D}" && CONDA_SH="${WORK}/does_not_exist/conda.sh" \
    bash "${REPO}/aviti2fastp.sh" _R1_001.fastq.gz exp 2>&1)
rc=$?
n=$(grep -c '^fastp ' "${LOG}")
check "aviti2fastp.sh: missing conda.sh exits 1 (got ${rc})" [ "${rc}" -eq 1 ]
check "aviti2fastp.sh: missing conda.sh prints the setup message" \
    grep -q "conda setup file .* was not found" <<< "${out}"
check "aviti2fastp.sh: missing conda.sh makes no filtered_reads folder" [ ! -e "${D}/filtered_reads" ]
check "aviti2fastp.sh: missing conda.sh runs no fastp (got ${n})" [ "${n}" -eq 0 ]

# --- bases2fastq_docker.sh: RunUploaded.json missing -> stop ---------------
D="${WORK}/b2f"
mkdir -p "${D}/run1"
: > "${LOG}"
out=$(cd "${D}" && bash "${REPO}/bases2fastq_docker.sh" -i run1 -o out1 2>&1)
rc=$?
check "bases2fastq_docker.sh: missing RunUploaded.json exits 1 (got ${rc})" [ "${rc}" -eq 1 ]
check "bases2fastq_docker.sh: missing RunUploaded.json prints the message" \
    grep -q "does not contain 'RunUploaded.json'" <<< "${out}"
n=$(grep -c '^docker run' "${LOG}")
check "bases2fastq_docker.sh: missing RunUploaded.json runs no docker (got ${n})" [ "${n}" -eq 0 ]

# --- bases2fastq_docker.sh: RunUploaded.json present -> docker runs --------
: > "${D}/run1/RunUploaded.json"
: > "${LOG}"
(cd "${D}" && bash "${REPO}/bases2fastq_docker.sh" -i run1 -o out1) > /dev/null 2>&1
rc=$?
n=$(grep -c '^docker run' "${LOG}")
check "bases2fastq_docker.sh: complete run folder runs docker once (rc ${rc}, got ${n})" \
    [ "rc=${rc} calls=${n}" = "rc=0 calls=1" ]

# --- shellcheck: the 2 rules are gone --------------------------------------
if command -v shellcheck > /dev/null 2>&1; then
    hits=$(shellcheck -f gcc "${REPO}/aviti2fastp.sh" "${REPO}/bases2fastq_docker.sh" \
        | grep -c -E 'SC2045|SC2157')
    check "shellcheck: no SC2045 or SC2157 (got ${hits})" [ "${hits}" -eq 0 ]
else
    echo "SKIP  shellcheck: not installed"
fi

if [ "${fails}" -eq 0 ]; then
    echo "RESULT PASS"
else
    echo "RESULT FAIL (${fails} checks)"
    exit 1
fi
