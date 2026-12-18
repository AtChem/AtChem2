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
# This script downloads and installs numdiff into the Dependencies
# Directory, specified by input argument `$1`.
#
# AFTER running this script, ensure that the path to the numdiff
# binary is set by adding the following line to `~/.bash_profile`
# (or `~/.profile`):
#   export PATH=$PATH:$HOME/path/to/dependencies/directory/numdiff/bin
#
# Website: https://www.nongnu.org/numdiff/
# Requirements: wget, make, C compiler (gcc/clang)
#
# Usage:
#   ./install_numdiff.sh ~/path/to/dependencies/directory
# -------------------------------------------------------------------- #

NUMDIFF_VERSION="5.9.0"

# ==================================================================== #

# set path to the dependencies directory
if [ -z "$1" ] ; then
    printf "\n[numdiff] missing argument: path to dependencies directory\n"
    exit 1
else # convert to absolute path and check that directory exists
    DEP_DIR=$(cd "$1" 2>/dev/null && pwd)
    if [ -z "$DEP_DIR" ] ; then
        printf "\n[numdiff] %s does not exist\n" "$1"
        exit 1
    fi
    cd "$DEP_DIR" || exit 1
fi

# ==================================================================== #

# installation directory
INSTALL_DIR="numdiff"
if [ -d "$INSTALL_DIR" ] ; then
    printf "\n[numdiff] %s already exists in %s" "$INSTALL_DIR" "$DEP_DIR"
    printf "\n          --> check if numdiff is already installed, or delete directory and reinstall\n"
    exit 1
fi

# download archive
NUMDIFF_RELEASE="numdiff-${NUMDIFF_VERSION}"
NUMDIFF_ARCHIVE="${NUMDIFF_RELEASE}.tar.gz"
rm -f "$NUMDIFF_ARCHIVE"
if ! wget "https://download.savannah.gnu.org/releases/numdiff/${NUMDIFF_ARCHIVE}" ; then
    printf "\n[numdiff] wget --> FAIL\n"
    exit 1
fi

# unpack archive
rm -rf "$NUMDIFF_RELEASE"
if ! tar -zxf "$NUMDIFF_ARCHIVE" ; then
    printf "\n[numdiff] untar --> FAIL\n"
    exit 1
fi
rm -f "$NUMDIFF_ARCHIVE"

# compile and install numdiff
cd "$NUMDIFF_RELEASE" || exit 1
C_STD="-g -O2 -std=gnu11" # C11 standard, for newer compilers
if ! ./configure --prefix="$DEP_DIR/$INSTALL_DIR" CFLAGS="$C_STD" --disable-nls ; then
    printf "\n[numdiff] configure --> FAIL\n"
    exit 1
fi

if ! make -j4 ; then
    printf "\n[numdiff] make --> FAIL\n"
    exit 1
fi

if ! make install ; then
    printf "\n[numdiff] make install --> FAIL\n"
    exit 1
fi
cd "$DEP_DIR" || exit 1
rm -rf "$NUMDIFF_RELEASE"

# ==================================================================== #

printf "\n[numdiff] version %s installed in %s" "$NUMDIFF_VERSION" "$DEP_DIR/$INSTALL_DIR"
printf "\n          1. add path to the numdiff binary to ~/.bash_profile or ~/.profile"
printf "\n          2. restart terminal, then type \`which numdiff\` to check the installation\n\n"
exit 0
