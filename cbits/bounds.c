#include "hs_zstandard.h"

size_t hs_zstandard_cParam_getBounds(int param, int *lower, int *upper)
{
    ZSTD_bounds const b = ZSTD_cParam_getBounds((ZSTD_cParameter)param);
    *lower = b.lowerBound;
    *upper = b.upperBound;
    return b.error;
}

int hs_zstandard_maxWorkers(void)
{
    return ZSTD_cParam_getBounds(ZSTD_c_nbWorkers).upperBound;
}
