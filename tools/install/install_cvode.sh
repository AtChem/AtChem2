#!/bin/sh
# -----------------------------------------------------------------------------
#
# Copyright (c) 2017-2026 Sam Cox, Roberto Sommariva
#
# This file is part of the AtChem2 software package.
#
# This file is licensed under the MIT license, which can be found in the file
# `LICENSE` at the top level of the AtChem2 distribution.
#
# Acknowledgements: Killian Murphy [2021]
#
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# This script downloads and installs CVODE (part of SUNDIALS) into the
# Dependencies Directory, specified by input argument `$1`.
#
# The default Fortran compiler is GNU gfortran. A different compiler
# can be specified by optional input argument `$2`.
#
# Website: https://computing.llnl.gov/projects/sundials/

# Requirements: wget, make, cmake, C compiler (gcc, clang), Fortran compiler
#               openlibm must be installed in the Dependencies Directory (`install_openlibm.sh`)
#
# Usage:
#   ./install_cvode.sh ~/path/to/dependencies/directory
#     OR
#   ./install_cvode.sh ~/path/to/dependencies/directory /path/to/fortran/compiler
# -----------------------------------------------------------------------------

SUNDIALS_VERSION="2.7.0"

# set path to the dependencies directory
if [ -z "$1" ] ; then
    printf "\n[sundials] missing argument: path to dependencies directory\n"
    exit 1
else # convert to absolute path and check that directory exists
    DEP_DIR=$(cd "$1" 2>/dev/null && pwd)
    if [ -z "$DEP_DIR" ] ; then
        printf "\n[sundials] %s does not exist\n" "$1"
        exit 1
    fi
    cd "$DEP_DIR" || exit 1
fi

# set fortran compiler (default: /usr/bin/gfortran)
if [ -z "$2" ] ; then
    FORT_COMP=$(command -v gfortran)
    if [ -z "$FORT_COMP" ] ; then
        printf "\n[fortran] default compiler (gfortran) not found\n"
        exit 1
    fi
else
    FORT_COMP=$2
    if [ ! -f "$FORT_COMP" ] ; then
        printf "\n[fortran] selected compiler (%s) does not exist\n" "$2"
        exit 1
    fi
fi

# check that openlibm is installed
OPENLIBM_DIR="$DEP_DIR/openlibm"
if [ ! -d "$OPENLIBM_DIR" ] ; then
    printf "\n[cvode] openlibm not found in %s (install it first)\n" "$OPENLIBM_DIR"
    exit 1
fi

# download archive
SUNDIALS_RELEASE="sundials-${SUNDIALS_VERSION}"
SUNDIALS_ARCHIVE="v${SUNDIALS_VERSION}.tar.gz"
if ! wget "https://github.com/LLNL/sundials/archive/${SUNDIALS_ARCHIVE}" ; then
    printf "\n[sundials] wget --> FAIL\n"
    exit 1
fi

# unpack archive
if ! tar -zxf "$SUNDIALS_ARCHIVE" ; then
    printf "\n[sundials] untar --> FAIL\n"
    exit 1
fi
rm -f "$SUNDIALS_ARCHIVE"

# compile and install CVODE
cd "$SUNDIALS_RELEASE" || exit 1
CVODE_VERSION=$(grep cvodelib_VERSION CMakeLists.txt | cut -d '"' -f2)
mkdir build/ && cd build/ || exit 1
export CMAKE_POLICY_VERSION_MINIMUM=3.5 # needed with CMake 4.x (SUNDIALS v2.7.0 only)
if ! cmake -DCMAKE_INSTALL_PREFIX="$DEP_DIR/cvode" \
           -DCMAKE_C_COMPILER:FILEPATH=gcc \
           -DCMAKE_C_FLAGS="-ffp-contract=off" \
           -DCMAKE_Fortran_COMPILER="$FORT_COMP" \
#           -DUSE_GENERIC_MATH:BOOL=OFF \
           -DCMAKE_SHARED_LINKER_FLAGS="-L$OPENLIBM_DIR -lopenlibm" \
           -DBUILD_ARKODE:BOOL=OFF \
           -DBUILD_CVODE:BOOL=ON \
           -DBUILD_CVODES:BOOL=OFF \
           -DBUILD_IDA:BOOL=OFF \
           -DBUILD_IDAS:BOOL=OFF \
           -DBUILD_KINSOL:BOOL=OFF \
           -DLAPACK_ENABLE:BOOL=OFF \
           -DFCMIX_ENABLE:BOOL=ON \
           -DEXAMPLES_ENABLE:BOOL=OFF \
           -DCMAKE_MACOSX_RPATH:BOOL=ON \
           .. ; then
    printf "\n[cvode] cmake --> FAIL\n"
    exit 1
fi

if ! make -j4 ; then
    printf "\n[cvode] make --> FAIL\n"
    exit 1
fi

if ! make install ; then
    printf "\n[cvode] make install --> FAIL\n"
    exit 1
fi

printf "\n[cvode] version %s installed in %s\n\n" "$CVODE_VERSION" "$DEP_DIR"
exit 0
