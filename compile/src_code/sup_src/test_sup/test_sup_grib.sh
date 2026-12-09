#!/usr/bin/env bash
#************************************************
#* Tests for tave.x and vint.x on the real GRIB2 fixture
#* (trkr_src/test_tracker/test_data/single_trimmed_test_grib.grib2,
#* Philippe/Rina 2023-09-29 12Z, which carries TMP at 250-500 mb and
#* HGT at 250-925 mb, every 50 mb).
#*
#* Each case wires up the same fort.* units the run scripts use
#* (run/subscripts/grib_onebig_fileseq.sh), runs the real executable,
#* then hands the output to check_sup_grib.x, which recomputes the
#* expected answer independently from the fixture (see its header).
#*
#* Usage (normally invoked by ctest):
#*   test_sup_grib.sh tave <tave.x> <checker> <grib2> <grib2 index> <work dir>
#*   test_sup_grib.sh vint <vint.x> <checker> <grib2> <grib2 index> <work dir> <levels file> <iparm>
#*   test_sup_grib.sh vint_must_fail <vint.x> - <grib2> <grib2 index> <work dir> <levels file> <iparm>
#*     (vint must exit non-zero, e.g. STOP 91 when it cannot find input
#*      levels bracketing a required output level)
#*
#* Created by: Caitlyn McAllister
#* Email: caitlyn.mcallister@noaa.gov
#************************************************
set -euo pipefail

MODE=$1
EXE=$2
CHECKER=$3
GRIB=$4
INDEX=$5
WORK=$6
LEVELS=${7:-}
IPARM=${8:-11}

rm -rf "${WORK}"
mkdir -p "${WORK}"
cd "${WORK}"

if head -c 100 "${GRIB}" | grep -q "git-lfs.github.com/spec"; then
  echo "ERROR: ${GRIB} is a Git LFS pointer. Run 'git lfs pull'."
  exit 1
fi

ln -sf "${GRIB}"  fort.11
ln -sf "${INDEX}" fort.31
[ -n "${LEVELS}" ] && ln -sf "${LEVELS}" fort.16

cat > namelist <<EOF
&timein ifcsthour=0,
        iparm=${IPARM},
        gribver=2,
        g2_jpdtn=0/
EOF

set +e
"${EXE}" < namelist > run.log 2>&1
rc=$?
set -e

if [ "${MODE}" = "vint_must_fail" ]; then
  if [ ${rc} -eq 0 ]; then
    echo "FAIL: vint.x should have stopped with an error but exited 0"
    exit 1
  fi
  echo "OK: vint.x stopped with status ${rc} as expected:"
  grep -a "ERROR" run.log | head -3
  exit 0
fi

if [ ${rc} -ne 0 ]; then
  echo "ERROR: ${MODE}.x exited with status ${rc}. Last 30 lines of log:"
  tail -30 run.log
  exit 1
fi
if [ ! -s fort.51 ]; then
  echo "FAIL: ${MODE}.x produced no output (fort.51)"
  exit 1
fi

if [ "${MODE}" = "tave" ]; then
  "${CHECKER}" tave "${GRIB}" fort.51
else
  "${CHECKER}" vint "${GRIB}" fort.51 "${LEVELS}" "${IPARM}"
fi
