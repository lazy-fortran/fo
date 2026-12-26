/* What the generation store still needs in C. */
#ifndef FO_SYS_H
#define FO_SYS_H

/* Open (creating) and flock a file: returns the descriptor or -errno. */
int fo_sys_lock_file(const char *path, int extra_flags, int mode, int operation);
int fo_c_rm_rf(const char *path);
int fo_c_mkdir_p(const char *path);
#endif
