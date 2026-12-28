#!/bin/bash

# This script sets up an environment configured to load the necessary modules
# for compiling and running the Vortex Tracker on PPAN with Intel.
# Last modified on: 12/28/2026
# -------------------------------------------------------------------

# reset to default module env before loading tracker module env
module purge

module use /app/spack/2026.02/lmod/linux-rhel8-x86_64/Core

module load intel-oneapi-compilers/2025.2.0

module load cmake/3.31.11

module load hdf5/1.14.6
module load netcdf-c/4.9.2
module load netcdf-fortran/4.6.2

module load libpng/1.6.58
module load jasper/4.2.8
module load zlib/1.3.2
module load zlib-ng/2.3.3
module load g2c/2.3.0
module load g2/4.0.0
module load g2tmpl/1.17.0
module load bacio/2.6.0
module load w3emc/2.13.0

# netcdf specific libs
module load nco/5.3.9
module load cdo/2.6.2

# grib specific libs
module load wgrib2/3.8.0
module load grib-util/1.5.0

# set flags for compilations
export FC=ifx
export CC=icx