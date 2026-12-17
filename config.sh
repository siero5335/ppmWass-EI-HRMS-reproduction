# Settings for run_primary.sh and run_secondary.sh. Edit the paths, then
# source this file from the folder that contains it.

# Public checkout for validation
# (https://github.com/siero5335/ppmWass, commit e00a901ffc57a2c5a2ca7210b57b2153af17f2c4).
export PW_PACKAGE="${PW_PACKAGE:-$PWD/ppmWass}"
# Folder with RECETOX_merged.msp and HREI-MSDB.msp (see README.md).
export PW_INPUTS="${PW_INPUTS:-$PWD/inputs}"
# Original analysis bundle, required only with --with-licensed.
export PW_BUNDLE="${PW_BUNDLE:-}"
export PW_CORES="${PW_CORES:-6}"
export R_LIBS="$PWD/lib"

# One thread per R process.
export OPENBLAS_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1 OMP_NUM_THREADS=1 \
  OMP_THREAD_LIMIT=1 MKL_NUM_THREADS=1 BLIS_NUM_THREADS=1
