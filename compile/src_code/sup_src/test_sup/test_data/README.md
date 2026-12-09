# Support-program (sup_src) tests

All three support programs are standalone executables whose
subroutines live in the same file as their `program` unit, so instead
of linking individual subroutines into test programs (as the tracker
tests do via `access_subroutines`), these tests run the **real
executables** the way the run scripts do and check what they write.

| ctest name | What it checks |
|---|---|
| `test_supvit` | supvit.x sorts/de-duplicates/updates a synthetic vitals file correctly |
| `test_tave` | tave.x output = arithmetic mean of 300-500 mb temperature |
| `test_vint_height` | vint.x height output = copy or ln(p) interpolation of the listed input levels |
| `test_vint_temperature` | same, for temperature |
| `test_vint_rejects_unbracketed_levels` | vint.x stops with an error if input levels don't bracket 300-500 mb |
| `test_vint_rejects_empty_levels` | vint.x stops with an error on an empty levels file |

## supvit (`supvit/`)
- `vitals.2023092912.in` — **synthetic** vitals for 2023-09-29 at 06Z
  ("old"), 12Z ("now") and 18Z ("future"), plus one record at 00Z that
  must be ignored. Each record targets one code path; the list is in
  the header of `../test_supvit.sh`.
- `supvit_namelist` — the four namelists supvit reads on stdin
  (`datenowin`, `dateoldin`, `datefuturein`, `hourinfo`). Note the
  years are **2-digit** (`yy=23`): supvit compares them against the
  vitals' 6-digit yymmdd field, with the century read separately.
- `expected_vitals.2023092912` — expected output, worked out
  independently of the Fortran code. Old/future storms are moved
  along (future: against) their heading at their speed for 6 h with
  the same flat-earth formula supvit documents:
  `dlat = v*3600*6/111194.9`, `dlon = u*3600*6/(111194.9*cos(mean lat))`,
  then rounded with `int((x+0.05)*10)`. Results:
  - 18L RINA 18.8N 46.4W, 340 deg @ 2.6 m/s → **19.3N 46.6W**
  - 05S SHTEST 15.0S 120.0E, 180 deg @ 5 m/s → **16.0S 120.0E**
  - 20W DATELINE 20.0N 179.8E, 090 deg @ 10 m/s → 181.9E → **178.1W**
  - 19L FUTUREW 15.0N 40.0W, 270 deg @ 5 m/s, 6 h back → **15.0N 39.0W**
  - 21L FUTUREE 16.0N 50.0W, 045 deg @ 4 m/s, 6 h back → **15.5N 50.6W**

## tave / vint (`vint/`)
These use the tracker's GRIB2 fixture,
`trkr_src/test_tracker/test_data/single_trimmed_test_grib.grib2`
(and its index, single_trimmed_test_grib.grib2.idx, in the same folder), which
carries temperature at 250-500 mb and height at 250-925 mb, every 50
mb. tave needs exactly 300/350/400/450/500 mb temperature, so it runs
on the fixture directly.

vint is given a deliberately **coarse** subset of levels so that most
output levels must be interpolated:
- `hgt_levs_coarse.txt` — 250, 400, 500, 700, 850, 925 mb
- `tmp_levs_coarse.txt` — 250, 400, 500 mb
- `tmp_levs_no_upper.txt` — 400, 500 mb only (nothing above 300 mb, so
  vint must refuse to extrapolate)
- `empty_levs.txt` — empty, mirroring the placeholder
  `run/init_data/hgt_levs.txt` and `tmp_levs.txt` in the repo

Levels files use vint's fixed format `(i4,1x,i4)`: index, level (mb).

`../check_sup_grib.F90` recomputes every expected value straight from
the fixture with NCEPLIBS-g2 (no shared code with tave/vint) — see its
header for the tolerances and the physical sanity check.
