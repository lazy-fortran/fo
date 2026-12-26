#ifdef __APPLE__
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE 1
#endif
#else
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#endif
#include <errno.h>
#include <fcntl.h>
#include <sys/file.h>
#include <unistd.h>

#if defined(_WIN32) && !defined(__CYGWIN__)
#include "fx_win_store.h"
#endif
#include "fo_sys.h"
#ifdef __GLIBC__
#include <malloc.h>

/* fo allocates and frees fixed-size manifest records of several hundred KiB
   many times per command. glibc maps blocks of that size afresh on each
   allocation, so every one faults its pages in again; keeping them on the
   heap reuses those pages. The trim bound limits what a resident lane keeps. */
__attribute__((constructor))
static void fo_malloc_reuse_large_blocks(void) {
    (void)mallopt(M_MMAP_THRESHOLD, 32 * 1024 * 1024);
    (void)mallopt(M_TRIM_THRESHOLD, 64 * 1024 * 1024);
}
#endif

int fo_sys_lock_file(const char *path, int extra_flags, int mode, int operation) {
    int fd = open(path, O_CREAT | O_RDWR | extra_flags, mode), result;
    if (fd < 0) return -errno;
    do { result = flock(fd, operation); } while (result != 0 && errno == EINTR);
    if (result != 0) {
        result = errno;
        close(fd);
        return -result;
    }
    return fd;
}

/* The Fortran versions return the number of the system error, callers here read
   errno. */
static int with_errno(int number) {
    if (number == 0) return 0;
#if defined(_WIN32) && !defined(__CYGWIN__)
    (void)fx_win32_errno((DWORD)number);
#else
    errno = number;
#endif
    return -1;
}
int fo_c_rm_rf(const char *path) {
    extern int fo_f_remove_tree(const char *);
    return path == NULL || path[0] == '\0' ? 0 : with_errno(fo_f_remove_tree(path));
}
int fo_c_mkdir_p(const char *path) {
    extern int fo_f_make_dir(const char *);
    if (path == NULL || path[0] == '\0') { errno = EINVAL; return -1; }
    return with_errno(fo_f_make_dir(path));
}
