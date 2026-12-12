#pragma once

#include <stddef.h>

#include <zstd.h>
#include <zstd_errors.h>

// ZSTD_cParam_getBounds returns a struct by value, which the GHC FFI cannot import.
// Writes bounds through output args and returns any errors.
size_t hs_zstandard_cParam_getBounds(int param, int *lower, int *upper);

// The upper bound of ZSTD_c_nbWorkers: 0 if libzstd was built without ZSTD_MULTITHREAD.
int hs_zstandard_maxWorkers(void);
