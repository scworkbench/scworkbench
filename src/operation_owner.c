#define _GNU_SOURCE
#include <Rinternals.h>
#include <R_ext/Utils.h>
#include <R_ext/RS.h>
#ifdef __linux__
#include <fcntl.h>
#include <unistd.h>
#endif

/* A read lock on the unique writer directory lives exactly as long as
 * this open file description. GETLK needs no write access or PID mapping.
 * The directory/token protocol remains the sole writer exclusion mechanism. */
#if defined(F_OFD_SETLK) && defined(F_OFD_GETLK)
static void release_owner(SEXP ptr) {
    int *fd = R_ExternalPtrAddr(ptr);
    if (fd) {
        close(*fd);
        R_Free(fd);
        R_ClearExternalPtr(ptr);
    }
}
#endif

static SEXP directory_guard(SEXP path, SEXP hold, int offset) {
#if defined(F_OFD_SETLK) && defined(F_OFD_GETLK)
    if (TYPEOF(path) == EXTPTRSXP) {
        release_owner(path);
        return R_NilValue;
    }
    int fd = open(R_ExpandFileName(CHAR(STRING_ELT(path, 0))),
                  O_DIRECTORY | O_RDONLY | O_CLOEXEC | O_NOFOLLOW);
    if (fd < 0) return R_NilValue;
    struct flock lock = {0};
    lock.l_whence = SEEK_SET;
    lock.l_len = 1;
    lock.l_start = offset;
    if (!asLogical(hold)) {
        lock.l_type = F_WRLCK;
        int ok = fcntl(fd, F_OFD_GETLK, &lock);
        close(fd);
        if (ok < 0) return R_NilValue;
        return ScalarLogical(lock.l_type != F_UNLCK);
    }
    lock.l_type = F_RDLCK;
    if (fcntl(fd, F_OFD_SETLK, &lock) < 0) {
        close(fd);
        return R_NilValue;
    }
    SEXP ptr = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
    int *saved = R_Calloc(1, int);
    *saved = fd;
    R_SetExternalPtrAddr(ptr, saved);
    R_RegisterCFinalizerEx(ptr, release_owner, TRUE);
    UNPROTECT(1);
    return ptr;
#else
    return R_NilValue;
#endif
}

SEXP scwb_operation_owner(SEXP path, SEXP hold) {
    return directory_guard(path, hold, 0);
}

/* Byte 1 is independent of the local reader guard. The existing bundle
 * writer protocol serializes probe and acquisition of a reservation. */
SEXP scwb_session_guard(SEXP path, SEXP hold) {
    return directory_guard(path, hold, 1);
}
