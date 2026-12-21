#include <Rinternals.h>
#include <math.h>

/* BPCells passes one double vector of stored entries per column. Match
 * nonnegative_integer_v1 without allocating four more vectors per column.
 * Nonnegative values are integral above 2^53 and the rounding tie rule
 * cannot affect a distance test whose threshold is smaller than 0.5. */
SEXP scwb_matrix_counts_valid(SEXP values) {
    if (TYPEOF(values) != REALSXP) Rf_error("Expected a double count vector.");
    const double *x = REAL(values);
    R_xlen_t n = XLENGTH(values);
    for (R_xlen_t i = 0; i < n; ++i) {
        const double v = x[i];
        if (!R_FINITE(v) || v < 0 || fabs(v - round(v)) > 1e-8)
            return Rf_ScalarLogical(0);
    }
    return Rf_ScalarLogical(1);
}
