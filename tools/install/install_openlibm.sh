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
# -----------------------------------------------------------------------------

# -------------------------------------------------------------------- #
# This script downloads and installs openlibm into the Dependencies
# Directory, specified by input argument `$1`.
#
# The script uses the system default C compiler. To use a specific
# compiler or compiler version, set the `$CC` variable before running
# the script. For example:
#   CC=clang ./install_openlibm.sh ~/path/to/dependencies/directory
#
# Website: https://openlibm.org/
# Requirements: wget, make, C compiler (gcc/clang)
#
# Usage:
#   ./install_openlibm.sh ~/path/to/dependencies/directory
# -------------------------------------------------------------------- #

OPENLIBM_VERSION="0.8.8"

# ==================================================================== #

# set path to the dependencies directory
if [ -z "$1" ] ; then
    printf "\n[openlibm] missing argument: path to dependencies directory\n"
    exit 1
else # convert to absolute path and check that directory exists
    DEP_DIR=$(cd "$1" 2>/dev/null && pwd)
    if [ -z "$DEP_DIR" ] ; then
        printf "\n[openlibm] %s does not exist\n" "$1"
        exit 1
    fi
    cd "$DEP_DIR" || exit 1
fi

# set C compiler
C_COMP=${CC:-cc}

# ==================================================================== #

# installation directory
INSTALL_DIR="openlibm"
if [ -d "$INSTALL_DIR" ] ; then
    printf "\n[openlibm] %s already exists in %s" "$INSTALL_DIR" "$DEP_DIR"
    printf "\n           --> check if openlibm is already installed, or delete directory and reinstall\n"
    exit 1
fi

# download archive
OPENLIBM_RELEASE="openlibm-${OPENLIBM_VERSION}"
OPENLIBM_ARCHIVE="v${OPENLIBM_VERSION}.tar.gz"
rm -f "$OPENLIBM_ARCHIVE"
if ! wget "https://github.com/JuliaMath/openlibm/archive/${OPENLIBM_ARCHIVE}" ; then
    printf "\n[openlibm] wget --> FAIL\n"
    exit 1
fi

# unpack archive
rm -rf "$OPENLIBM_RELEASE"
if ! tar -zxf "$OPENLIBM_ARCHIVE" ; then
    printf "\n[openlibm] untar --> FAIL\n"
    exit 1
fi
rm -f "$OPENLIBM_ARCHIVE"

# compile and install openlibm
cd "${OPENLIBM_RELEASE}" || exit 1
if ! make -j4 CC="$C_COMP -ffp-contract=off" ; then
    printf "\n[openlibm] make --> FAIL\n"
    exit 1
fi
cd "${DEP_DIR}" || exit 1
mv "${OPENLIBM_RELEASE}" "$INSTALL_DIR" || exit 1

# ==================================================================== #

printf "\n[openlibm] version %s installed in %s\n" "$OPENLIBM_VERSION" "$DEP_DIR/$INSTALL_DIR"
exit 0
