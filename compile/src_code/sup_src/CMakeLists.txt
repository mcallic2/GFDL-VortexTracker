#----------------------------------------------------------
# Last edited by: Caitlyn Mcallister
# Originated by: Biju Thomas
# Email: caitlyn.mcallister@noaa.gov
#        timothy.marchok@noaa.gov
#----------------------------------------------------------

# set flags for different compilers in prod mode
if (CMAKE_Fortran_COMPILER_ID STREQUAL "IntelLLVM")
  # ifx fortran compiler flags
  set (CMAKE_Fortran_FLAGS "-fp-model=precise -i4 -r8")
elseif (CMAKE_Fortran_COMPILER_ID STREQUAL "Intel")
  # older Intel compiler (ifort), used through the ftn wrapper on Gaea
  # keep the flags Gaea's modules already set
  set (CMAKE_Fortran_FLAGS "${CMAKE_Fortran_FLAGS} -fp-model precise -i4 -r8")
elseif (CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  # gcc fortran compiler flags
  # -fdefault-real-8 -fdefault-double-8 is the gfortran equivalent of ifx's -r8 above
  set (CMAKE_Fortran_FLAGS "-fdefault-real-8 -fdefault-double-8 -ffp-contract=off -fno-unsafe-math-optimizations -fno-finite-math-only -fno-rounding-math -fno-signed-zeros")
endif()

# set flags for different compilers in debug mode
if (CMAKE_Fortran_COMPILER_ID MATCHES "^(Intel|IntelLLVM)$")
  # ifx debugging fortran compiler flags
  set (CMAKE_Fortran_FLAGS_DEBUG "${CMAKE_Fortran_FLAGS_DEBUG} -O0")
elseif (CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  # gfortran debugging compiler flags
  set (CMAKE_Fortran_FLAGS_DEBUG "${CMAKE_Fortran_FLAGS_DEBUG} -Wall -Wextra")
endif()


# set up build for supvit support code
set(supvit_srcs
  supvit/supvit_main.f
  supvit/supvit_modules.f
  CACHE INTERNAL "")

add_executable(supvit.x ${supvit_srcs})

target_link_libraries(
  supvit.x
  g2::g2_d)

install(TARGETS supvit.x DESTINATION ${CMAKE_SOURCE_DIR}/exec)

# set up build for tave support code
set(tave_srcs
	tave/tave.f
	CACHE INTERNAL "")

add_executable(tave.x ${tave_srcs})

target_link_libraries(
  tave.x
  g2::g2_d)

install(TARGETS tave.x DESTINATION ${CMAKE_SOURCE_DIR}/exec)

# set up build for vint support code
set(vint_srcs
        vint/vint.f
        CACHE INTERNAL "")

add_executable(vint.x ${vint_srcs})

target_link_libraries(
  vint.x
  g2::g2_d)

install(TARGETS vint.x DESTINATION ${CMAKE_SOURCE_DIR}/exec)

#------------------------------------------------
# Everything below this is set up for testing the support programs.
# See test_sup/test_data/README.md for what each test checks and
# where its fixtures came from.

# supvit: runs the real executable on a synthetic vitals file covering
# every duplicate / late / missing / future-storm path.
add_test(NAME test_supvit
  COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/test_sup/test_supvit.sh
          $<TARGET_FILE:supvit.x>
          ${CMAKE_CURRENT_SOURCE_DIR}/test_sup/test_data/supvit
          ${CMAKE_BINARY_DIR}/test_supvit_work)

# Independent GRIB2 checker used by the tave/vint tests below.
add_executable(check_sup_grib.x test_sup/check_sup_grib.F90)
target_link_libraries(check_sup_grib.x g2::g2_d)
if (CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  set_source_files_properties(test_sup/check_sup_grib.F90
    PROPERTIES COMPILE_OPTIONS "-ffree-line-length-none")
endif()

# tave/vint run on the tracker's GRIB2 fixture (and its GRIB2 index)
set(SUP_GRIB  ${CMAKE_SOURCE_DIR}/trkr_src/test_tracker/test_data/single_trimmed_test_grib.grib2)
set(SUP_INDEX ${CMAKE_SOURCE_DIR}/trkr_src/test_tracker/test_data/single_trimmed_test_grib.grib2.idx)
set(SUP_TEST  ${CMAKE_CURRENT_SOURCE_DIR}/test_sup/test_sup_grib.sh)
set(SUP_LEVS  ${CMAKE_CURRENT_SOURCE_DIR}/test_sup/test_data/vint)

add_test(NAME test_tave
  COMMAND bash ${SUP_TEST} tave $<TARGET_FILE:tave.x> $<TARGET_FILE:check_sup_grib.x>
          ${SUP_GRIB} ${SUP_INDEX} ${CMAKE_BINARY_DIR}/test_tave_work)

add_test(NAME test_vint_height
  COMMAND bash ${SUP_TEST} vint $<TARGET_FILE:vint.x> $<TARGET_FILE:check_sup_grib.x>
          ${SUP_GRIB} ${SUP_INDEX} ${CMAKE_BINARY_DIR}/test_vint_height_work
          ${SUP_LEVS}/hgt_levs_coarse.txt 7)

add_test(NAME test_vint_temperature
  COMMAND bash ${SUP_TEST} vint $<TARGET_FILE:vint.x> $<TARGET_FILE:check_sup_grib.x>
          ${SUP_GRIB} ${SUP_INDEX} ${CMAKE_BINARY_DIR}/test_vint_temperature_work
          ${SUP_LEVS}/tmp_levs_coarse.txt 11)

# vint must stop with an error (not write garbage) when its input
# levels don't bracket every required output level...
add_test(NAME test_vint_rejects_unbracketed_levels
  COMMAND bash ${SUP_TEST} vint_must_fail $<TARGET_FILE:vint.x> -
          ${SUP_GRIB} ${SUP_INDEX} ${CMAKE_BINARY_DIR}/test_vint_unbracketed_work
          ${SUP_LEVS}/tmp_levs_no_upper.txt 11)

# ...including when the levels file is empty, as the placeholder
# run/init_data/hgt_levs.txt and tmp_levs.txt currently are.
add_test(NAME test_vint_rejects_empty_levels
  COMMAND bash ${SUP_TEST} vint_must_fail $<TARGET_FILE:vint.x> -
          ${SUP_GRIB} ${SUP_INDEX} ${CMAKE_BINARY_DIR}/test_vint_empty_work
          ${SUP_LEVS}/empty_levs.txt 7)