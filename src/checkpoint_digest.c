#include "matrix_digest.h"

/* Match saveRDS(version=3, compress=FALSE) without constructing a raw
 * vector the size of the session or materializing a temporary file. */
static void checkpoint_char(R_outpstream_t out, int c) {
    unsigned char byte = (unsigned char)c;
    scwb_matrix_digest_write((SEXP)out->data, &byte, 1);
}

static void checkpoint_bytes(R_outpstream_t out, void *data, int n) {
    if (n < 0) Rf_error("Invalid checkpoint serialization size.");
    if (n) scwb_matrix_digest_write((SEXP)out->data, data, (size_t)n);
}

SEXP scwb_checkpoint_digest_update(SEXP sink, SEXP state) {
    struct R_outpstream_st stream;
    R_InitOutPStream(&stream, (R_pstream_data_t)sink, R_pstream_xdr_format,
                     3, checkpoint_char, checkpoint_bytes, NULL, R_NilValue);
    R_Serialize(state, &stream);
    return R_NilValue;
}
