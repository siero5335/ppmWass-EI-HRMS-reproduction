# Settings for run_primary.sh and run_secondary.sh. Edit the paths, then
# source this file from the folder that contains it.

# ppmWass 0.0.3 checkout (https://github.com/siero5335/ppmWass, tag v0.0.3,
# commit 5ff9bb01fe9267e3ca55b66503cb9406f291e86b).
export PW_PACKAGE="${PW_PACKAGE:-$PWD/ppmWass}"
# Folder with RECETOX_merged.msp and HREI-MSDB.msp (see README.md).
export PW_INPUTS="${PW_INPUTS:-$PWD/inputs}"
# Original analysis bundle, required only with --with-licensed.
export PW_BUNDLE="${PW_BUNDLE:-}"
export PW_CORES="${PW_CORES:-5}"
export R_LIBS="$PWD/lib"

# One thread per R process.
export OPENBLAS_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1 OMP_NUM_THREADS=1 \
  OMP_THREAD_LIMIT=1 MKL_NUM_THREADS=1 BLIS_NUM_THREADS=1
