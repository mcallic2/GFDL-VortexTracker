#!/usr/bin/env bash
#************************************************
#* Test for supvit.x (sort_and_update_vitals).
#*
#* supvit reads a TC vitals file (unit 31) holding records for the
#* current time, the time 3 or 6 h earlier ("old") and 3 or 6 h later
#* ("future"), and writes one record per storm valid at the current
#* time (unit 51). This test runs the real executable on a SYNTHETIC
#* vitals file built so that every code path is exercised, and diffs
#* the result against an expected file that was worked out
#* independently of the Fortran code (see test_data/README.md).
#*
#* Dates (test_data/supvit/supvit_namelist): now = 2023-09-29 12Z,
#* old = 06Z, future = 18Z, vit_hr_incr = 6.
#*
#* Input records (test_data/supvit/vitals.2023092912.in) and what
#* supvit must do with each:
#*   17L 06Z PHILIPPE  -> dropped (delete_old: 17L has a 12Z record)
#*   17L 12Z SEVENTEEN -> dropped (delete_dups: a later 12Z 17L exists;
#*                        storms are matched by ID, not by name)
#*   18L 06Z RINA #1   -> dropped (delete_old_dups: later 06Z 18L)
#*   17L 12Z PHILIPPE  -> KEPT as-is (motion fields zero-padded)
#*   18L 06Z RINA #2   -> KEPT, extrapolated 6 h forward along
#*                        340 deg at 2.6 m/s (update_old_vits)
#*   05S 06Z SHTEST    -> KEPT, southern hemisphere, moving due south:
#*                        latitude must INCREASE in the 'S' frame
#*   20W 06Z DATELINE  -> KEPT, moving east from 179.8E: crosses the
#*                        dateline and must come out as 178.1W
#*   90L 12Z INVEST    -> KEPT, motion -99/-99 (missing), written with
#*                        the alternate format so -99 isn't zero-padded
#*   19L 18Z FUTUREW   -> KEPT, extrapolated 6 h BACKWARD (heading
#*                        270 reversed to 090) by update_future_vits
#*   21L 18Z FUTUREE   -> KEPT, same, but heading 045 -- covers the
#*                        other branch of the heading reversal (->225)
#*   17L 18Z PHILIPPE  -> dropped (delete_future: 17L has a 12Z record)
#*   16L 00Z OTHERDAY  -> ignored (not now/old/future)
#* Output order is: current-time storms, then updated old storms, then
#* updated future storms, each in input-file order.
#*
#* supvit writes the 85-character remainder of each record verbatim,
#* padded with trailing blanks; those are stripped before comparing.
#*
#* Usage (normally invoked by ctest):
#*   test_supvit.sh <supvit.x> <test_data/supvit dir> <work dir>
#*
#* Created by: Caitlyn McAllister
#* Email: caitlyn.mcallister@noaa.gov
#************************************************
set -euo pipefail

SUPVIT=$1
DATA=$2
WORK=$3

rm -rf "${WORK}"
mkdir -p "${WORK}"
cd "${WORK}"

ln -sf "${DATA}/vitals.2023092912.in" fort.31

set +e
"${SUPVIT}" < "${DATA}/supvit_namelist" > supvit.log 2>&1
rc=$?
set -e
if [ ${rc} -ne 0 ]; then
  echo "ERROR: supvit.x exited with status ${rc}. Last 30 lines of log:"
  tail -30 supvit.log
  exit 1
fi

if [ ! -s fort.51 ]; then
  echo "FAIL: supvit.x produced no output (fort.51)"
  exit 1
fi

sed 's/ *$//' fort.51 > supvit.out
if diff -u "${DATA}/expected_vitals.2023092912" supvit.out; then
  echo "OK: supvit output matches expected_vitals.2023092912"
else
  echo "FAIL: supvit output differs from expected (diff above)"
  exit 1
fi
