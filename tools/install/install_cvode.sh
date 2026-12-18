#!/bin/sh
# -----------------------------------------------------------------------------
#
# Copyright (c) 2017-2026 Sam Cox, Roberto Sommariva
#
# Copyright (c) 2025-2026 Neil Butcher
#
# This file is part of the AtChem2 software package.
#
# This file is licensed under the MIT license, which can be found in the file
# `LICENSE` at the top level of the AtChem2 distribution.
#
# Acknowledgements: Killian Murphy [2021]
#
# -----------------------------------------------------------------------------

# -------------------------------------------------------------------- #
# This script downloads and installs CVODE (part of SUNDIALS) into the
# Dependencies Directory, specified by input argument `$1`.
#
# The default Fortran compiler is GNU gfortran. A different compiler
# can be specified by optional input argument `$2`.
#
# The script uses the system default C compiler. To use a specific
# compiler or compiler version, set the `$CC` variable before running
# the script. For example:
#   CC=clang ./install_cvode.sh ~/path/to/dependencies/directory
#
# BEFORE running this script, ensure that the openlibm library is
# installed in the Dependencies Directory. If it is not, run the
# script `install_openlibm.sh` to install it.
#
# Website: https://computing.llnl.gov/projects/sundials/
# Requirements: wget, make, C compiler (gcc/clang), cmake,
#               Fortran compiler, openlibm
#
# Usage:
#   ./install_cvode.sh ~/path/to/dependencies/directory
#     OR
#   ./install_cvode.sh ~/path/to/dependencies/directory /path/to/fortran/compiler
# -------------------------------------------------------------------- #

SUNDIALS_VERSION="7.5.0"

# ==================================================================== #

# set path to the dependencies directory
if [ -z "$1" ] ; then
    printf "\n[cvode] missing argument: path to dependencies directory\n"
    exit 1
else # convert to absolute path and check that directory exists
    DEP_DIR=$(cd "$1" 2>/dev/null && pwd)
    if [ -z "$DEP_DIR" ] ; then
        printf "\n[cvode] %s does not exist\n" "$1"
        exit 1
    fi
    cd "$DEP_DIR" || exit 1
fi

# set fortran compiler
if [ -z "$2" ] ; then
    FORT_COMP=$(command -v gfortran)
    if [ -z "$FORT_COMP" ] ; then
        printf "\n[cvode] default compiler (GNU gfortran) not found\n"
        exit 1
    fi
else
    FORT_COMP=$(command -v "$2")
    if [ ! -f "$FORT_COMP" ] ; then
        printf "\n[cvode] selected compiler (%s) does not exist\n" "$2"
        exit 1
    fi
fi

# set C compiler
C_COMP=${CC:-cc}

# check that openlibm is installed and find path to openlibm library
OPENLIBM_DIR="$DEP_DIR/openlibm"
if [ -f "$OPENLIBM_DIR/libopenlibm.so" ] ; then
    OPENLIBM_LIB="$OPENLIBM_DIR/libopenlibm.so"
elif [ -f "$OPENLIBM_DIR/libopenlibm.dylib" ] ; then
    OPENLIBM_LIB="$OPENLIBM_DIR/libopenlibm.dylib"
else
    printf "\n[cvode] openlibm not found in %s" "$OPENLIBM_DIR"
    printf "\n        --> to install openlibm, run the script \`install_openlibm.sh\`\n"
    exit 1
fi

# ==================================================================== #

# installation directory
INSTALL_DIR="cvode"
if [ -d "$INSTALL_DIR" ] ; then
    printf "\n[cvode] %s already exists in %s" "$INSTALL_DIR" "$DEP_DIR"
    printf "\n        --> check if CVODE is already installed, or delete directory and reinstall\n"
    exit 1
fi

# download archive
SUNDIALS_RELEASE="sundials-${SUNDIALS_VERSION}"
SUNDIALS_ARCHIVE="v${SUNDIALS_VERSION}.tar.gz"
rm -f "$SUNDIALS_ARCHIVE"
if ! wget "https://github.com/LLNL/sundials/archive/${SUNDIALS_ARCHIVE}" ; then
    printf "\n[cvode] wget --> FAIL\n"
    exit 1
fi

# unpack archive
rm -rf "$SUNDIALS_RELEASE"
if ! tar -zxf "$SUNDIALS_ARCHIVE" ; then
    printf "\n[cvode] untar --> FAIL\n"
    exit 1
fi
rm -f "$SUNDIALS_ARCHIVE"

# compile and install CVODE
cd "$SUNDIALS_RELEASE" || exit 1
CVODE_VERSION=$(grep cvodelib_VERSION CMakeLists.txt | cut -d '"' -f2)
mkdir build/ && cd build/ || exit 1
if ! cmake -DCMAKE_INSTALL_PREFIX="$DEP_DIR/$INSTALL_DIR" \
           -DCMAKE_BUILD_TYPE=Release \
           -DCMAKE_C_COMPILER:FILEPATH="$C_COMP" \
           -DCMAKE_C_FLAGS="-ffp-contract=off" \
           -DCMAKE_Fortran_COMPILER="$FORT_COMP" \
           -DSUNDIALS_MATH_LIBRARY="$OPENLIBM_LIB" \
           -DCMAKE_SHARED_LINKER_FLAGS="-L$OPENLIBM_DIR -lopenlibm" \
           -DBUILD_ARKODE:BOOL=OFF \
           -DBUILD_CVODE:BOOL=ON \
           -DBUILD_CVODES:BOOL=OFF \
           -DBUILD_IDA:BOOL=OFF \
           -DBUILD_IDAS:BOOL=OFF \
           -DBUILD_KINSOL:BOOL=OFF \
           -DENABLE_LAPACK:BOOL=OFF \
           -DSUNDIALS_PRECISION=double \
           -DSUNDIALS_INDEX_SIZE=64 \
           -DEXAMPLES_ENABLE_C:BOOL=OFF \
           -DEXAMPLES_ENABLE_CXX:BOOL=OFF \
           -DEXAMPLES_ENABLE_F2003:BOOL=OFF \
           -DCMAKE_MACOSX_RPATH:BOOL=ON \
           -DBUILD_FORTRAN_MODULE_INTERFACE:BOOL=ON \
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
cd "$DEP_DIR" || exit 1
rm -rf "$SUNDIALS_RELEASE"

# ==================================================================== #

printf "\n[cvode] version %s installed in %s\n\n" "$CVODE_VERSION" "$DEP_DIR/$INSTALL_DIR"
exit 0
