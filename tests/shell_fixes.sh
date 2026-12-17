#!/usr/bin/env bash
# ---------------------------------------------------------------------------
# tests/shell_fixes.sh — regression test for the 2 shellcheck fixes of #6
#
# Created by Stephane Plaisance — VIB Nucleomics Core
# Date: 2026-12-17
# Version: 1.0
#
# What it checks:
#   - aviti2fastp.sh (SC2045): the glob loop runs fastp once per R1/R2 pair,
#     and it runs nothing in a folder with no matching file.
#   - bases2fastq_docker.sh (SC2157): a run folder with no RunUploaded.json
#     stops the script before docker runs; with the file, docker runs.
#   - shellcheck no longer reports SC2045 or SC2157 on the 2 scripts.
#
# Fake docker, conda and fastp programs go first on PATH, so the test needs
# no Docker image, no conda env and no data. Limit: on a host where
# /etc/profile.d/conda.sh exists AND a conda env named "fastp" exists, the
# script activates the real fastp, and the pair test fails.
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
chmod 755 "${FAKE}"/*
export PATH="${FAKE}:${PATH}"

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
