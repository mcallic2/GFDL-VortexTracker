#!/bin/bash

# This script sets up the environment for compiling and running the
# Vortex Tracker inside the GFDL Vortex Tracker container images (GCC 14 and 15).
# Last modified on: 12/29/2026
# -------------------------------------------------------------------

# The compiler and libraries are already installed in the images, so there are
# no modules to load. This stand-in keeps the "module" commands in
# compiletrkr.sh and runtrkr.sh from failing.
module() { :; }

# where the images keep all of the libraries
export CMAKE_PREFIX_PATH=${CMAKE_PREFIX_PATH:-/opt/views/view}
