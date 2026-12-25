#ifdef _WIN32
#include "fo_process_windows.inc"
#else
#ifdef __APPLE__
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE 1
#endif
#else
#define _GNU_SOURCE
#endif

#include <errno.h>
#include <dirent.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/socket.h>
#ifdef __linux__
#include <stddef.h>
#include <linux/audit.h>
#include <linux/filter.h>
#include <linux/seccomp.h>
#include <sys/syscall.h>
#include <sys/prctl.h>
#include <sched.h>
#endif
#ifdef __APPLE__
#include <libproc.h>
#include <sys/sysctl.h>
#include <mach-o/dyld.h>
#include <mach/mach_time.h>
#include <sys/proc.h>
#endif
#include <sys/resource.h>
#include <sys/time.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#include "../util/fo_sys.h"

#if defined(__linux__) || defined(__APPLE__)
#define FO_MONITOR_FD 9
#define FO_MONITOR_ARG "\037fo-process-monitor-v1"
#endif

struct owned_process_identity {
    pid_t pid;
    uint64_t start;
    struct owned_process_identity *next;
};

struct async_process {
    pid_t pid;
    pid_t session;
    int owns_session;
    int owns_group;
    uint64_t start_identity;
    int leader_done;
    int exitcode;
    char *registry_path;
    char registry_dir[PATH_MAX];
    char scope_owner_start[64];
    char start_identity_text[64];
    struct timespec last_tree_scan;
    struct owned_process_identity *members;
    struct async_process *next;
};

static struct async_process *async_processes = NULL;

int fo_gremlin_process_matches(int pid, const char *start);
int fo_c_process_containment_required(void);

static int heartbeats_suppressed = 0;

static int has_text(const char *text) { return text != NULL && text[0] != '\0'; }

static int timespec_at_or_after(const struct timespec *lhs,
                                const struct timespec *rhs) {
    return lhs->tv_sec > rhs->tv_sec ||
           (lhs->tv_sec == rhs->tv_sec && lhs->tv_nsec >= rhs->tv_nsec);
}

static void emit_heartbeat_text(const char *log_file, const char *message,
                                size_t length) {
    int fd;

    write(STDERR_FILENO, message, length);
    if (!has_text(log_file) || strcmp(log_file, "/dev/null") == 0) return;
    fd = open(log_file, O_WRONLY | O_CREAT | O_APPEND, 0666);
    if (fd < 0) return;
    write(fd, message, length);
    close(fd);
}

static void emit_heartbeat(const char *log_file) {
    static const char message[] =
        "fo: command still running; output is captured\n";

    emit_heartbeat_text(log_file, message, sizeof(message) - 1);
}

static void emit_spawn_error(const char *log_file, const char *operation,
                             int error_number) {
    char message[256];
    int fd, n;

    n = snprintf(message, sizeof(message), "fo: %s failed: %s\n", operation,
                 strerror(error_number));
    if (n <= 0) return;
    if (n >= (int)sizeof(message)) n = (int)sizeof(message) - 1;
    if (has_text(log_file) && strcmp(log_file, "/dev/null") != 0) {
        fd = open(log_file, O_WRONLY | O_CREAT | O_APPEND, 0666);
        if (fd >= 0) {
            write(fd, message, (size_t)n);
            close(fd);
        }
    }
}

static void add_seconds(struct timespec *ts, int seconds) {
    ts->tv_sec += seconds;
}

static int milliseconds_until(const struct timespec *now,
                              const struct timespec *target) {
    long long nanoseconds =
        (long long)(target->tv_sec - now->tv_sec) * 1000000000LL +
        (long long)(target->tv_nsec - now->tv_nsec);
    long long milliseconds;

    if (nanoseconds <= 0) return 0;
    milliseconds = (nanoseconds + 999999LL) / 1000000LL;
    return milliseconds > INT_MAX ? INT_MAX : (int)milliseconds;
}

static void sleep_ms(int ms) {
    struct timespec ts;
    ts.tv_sec = ms / 1000;
    ts.tv_nsec = (long)(ms % 1000) * 1000000L;
    while (nanosleep(&ts, &ts) != 0 && errno == EINTR) {
    }
}

struct path_list {
    char **items;
    size_t n;
    size_t cap;
};

struct scan_directory_identity {
    dev_t device;
    ino_t inode;
};

struct scan_directory_set {
    struct scan_directory_identity *items;
    size_t n;
    size_t cap;
};

#define FO_SCAN_PATH_CAPACITY 4096

static int path_list_add(struct path_list *list, const char *path) {
    char **next;

    if (list->n == list->cap) {
        size_t next_cap = list->cap == 0 ? 64 : list->cap * 2;
        next = realloc(list->items, next_cap * sizeof(char *));
        if (next == NULL) return 1;
        list->items = next;
        list->cap = next_cap;
    }
    list->items[list->n] = strdup(path);
    if (list->items[list->n] == NULL) return 1;
    list->n++;
    return 0;
}

static int path_cmp(const void *lhs, const void *rhs) {
    const char *const *a = lhs;
    const char *const *b = rhs;
    return strcmp(*a, *b);
}

static void path_list_free(struct path_list *list) {
    size_t i;

    for (i = 0; i < list->n; i++) free(list->items[i]);
    free(list->items);
    list->items = NULL;
    list->n = 0;
    list->cap = 0;
}

static int join_scan_path(char *path, size_t capacity, const char *dir,
                          const char *name) {
    int length = snprintf(path, capacity, "%s/%s", dir, name);
    if (length < 0 || (size_t)length >= capacity) {
        errno = ENAMETOOLONG;
        return -1;
    }
    return 0;
}

static void report_scan_path_too_long(void) {
    static const char message[] =
        "fo: source scan path exceeds supported length\n";
    (void)write(STDERR_FILENO, message, sizeof(message) - 1);
}

static int is_project_root(const char *dir, int *is_root) {
    char path[FO_SCAN_PATH_CAPACITY];
    struct stat st;

    if (join_scan_path(path, sizeof(path), dir, "fpm.toml") != 0) return -1;
    if (stat(path, &st) == 0) {
        *is_root = 1;
        return 0;
    }
    if (errno == ENAMETOOLONG) return -1;
    *is_root = 0;
    return 0;
}

/* Returns 1 for an already visited directory, 0 for a new one, and -1 on
   allocation failure. Device and inode identify the target reached through a
   directory symlink, so a cycle cannot recurse indefinitely. */
static int scan_directory_set_add(struct scan_directory_set *set,
                                  const struct stat *info) {
    struct scan_directory_identity *next;
    size_t i;

    for (i = 0; i < set->n; i++) {
        if (set->items[i].device == info->st_dev &&
            set->items[i].inode == info->st_ino) {
            return 1;
        }
    }
    if (set->n == set->cap) {
        size_t next_cap = set->cap == 0 ? 64 : set->cap * 2;
        if (next_cap < set->cap ||
            next_cap > SIZE_MAX / sizeof(*set->items)) {
            return -1;
        }
        next = realloc(set->items, next_cap * sizeof(*set->items));
        if (next == NULL) return -1;
        set->items = next;
        set->cap = next_cap;
    }
    set->items[set->n].device = info->st_dev;
    set->items[set->n].inode = info->st_ino;
    set->n++;
    return 0;
}

static int skip_dir_name(const char *name, int is_proj_root, int depth) {
    if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) return 1;
    /* Hidden directories never hold project Fortran sources: .git, .venv,
       .cache, .claude, .tox, .mypy_cache, ... Skipping any dot-directory
       matches the ripgrep/fd default and avoids descending into vendored
       Python virtualenvs whose dependencies ship .f90 fixtures. */
    if (name[0] == '.') return 1;
    /* Vendored and generated trees.  FPM scans only the configured source
       directories, so below them a directory named "dependencies" or "venv"
       is an ordinary source tree.  In an FPM project these names, the build
       trees and SRC are therefore skipped only directly under the project
       root; a root without fpm.toml has no such policy, so they stay skipped
       at any depth. */
    if (is_proj_root && depth != 0) return 0;
    if (strcmp(name, "node_modules") == 0) return 1;
    if (strcmp(name, "venv") == 0) return 1;
    if (strcmp(name, "__pycache__") == 0) return 1;
    if (strcmp(name, "site-packages") == 0) return 1;
    if (strcmp(name, "_deps") == 0) return 1;
    if (strcmp(name, "dependencies") == 0) return 1;
    if (strcmp(name, "deps-src") == 0) return 1;
    if (is_proj_root && strncmp(name, "build", 5) == 0) return 1;
    if (is_proj_root && strcmp(name, "SRC") == 0) return 1;
    return 0;
}

int fo_c_has_fortran_source_ext(const char *path) {
    size_t n;
    if (path == NULL) return 0;
    n = strlen(path);
    if (n >= 4 && strcmp(path + n - 4, ".f90") == 0) return 1;
    if (n >= 4 && strcmp(path + n - 4, ".F90") == 0) return 1;
    if (n >= 2 && strcmp(path + n - 2, ".f") == 0) return 1;
    if (n >= 2 && strcmp(path + n - 2, ".F") == 0) return 1;
    return 0;
}

/* A directory with a CMake cache is a build tree, whatever its name: its
   sources are generated or preprocessed copies. */
static int is_cmake_build_tree(const char *path) {
    char cache[FO_SCAN_PATH_CAPACITY];
    struct stat st;

    return join_scan_path(cache, sizeof(cache), path, "CMakeCache.txt") == 0 &&
           stat(cache, &st) == 0 && S_ISREG(st.st_mode);
}

static int scan_sources_recursive(const char *dir, struct path_list *list,
                                  struct scan_directory_set *visited,
                                  int required, int is_proj_root, int depth) {
    DIR *handle;
    struct dirent *entry;
    struct stat dir_info;
    int directory_fd, seen;

    handle = opendir(dir);
    if (handle == NULL) {
        if (errno == ENAMETOOLONG) {
            report_scan_path_too_long();
            return 1;
        }
        return required ? 1 : 0;
    }
    directory_fd = dirfd(handle);
    if (directory_fd < 0 || fstat(directory_fd, &dir_info) != 0) {
        closedir(handle);
        return 1;
    }
    seen = scan_directory_set_add(visited, &dir_info);
    if (seen != 0) {
        closedir(handle);
        return seen < 0 ? 1 : 0;
    }

    while ((entry = readdir(handle)) != NULL) {
        char path[FO_SCAN_PATH_CAPACITY];
        struct stat st;

        if (skip_dir_name(entry->d_name, is_proj_root, depth)) continue;
        if (join_scan_path(path, sizeof(path), dir, entry->d_name) != 0) {
            report_scan_path_too_long();
            closedir(handle);
            return 1;
        }
        if (stat(path, &st) != 0) {
            if (errno == ENAMETOOLONG) {
                report_scan_path_too_long();
                closedir(handle);
                return 1;
            }
            continue;
        }
        if (S_ISDIR(st.st_mode)) {
            int nested_project = 0;
            if (depth >= 0 && is_project_root(path, &nested_project) != 0) {
                report_scan_path_too_long();
                closedir(handle);
                return 1;
            }
            if (depth >= 0 && nested_project) continue;
            if (is_cmake_build_tree(path)) continue;
            if (scan_sources_recursive(path, list, visited, 0, is_proj_root,
                                       depth + 1) != 0) {
                closedir(handle);
                return 1;
            }
        } else if (S_ISREG(st.st_mode) && fo_c_has_fortran_source_ext(path)) {
            if (path_list_add(list, path) != 0) {
                closedir(handle);
                return 1;
            }
        }
    }

    closedir(handle);
    return 0;
}

void fo_c_scan_sources(const char *root, const char *output_file, int *exitcode) {
    struct path_list list = {0};
    struct scan_directory_set visited = {0};
    FILE *out;
    size_t i;
    int proj_root;

    *exitcode = 0;
    if (!has_text(root) || !has_text(output_file)) {
        *exitcode = 1;
        return;
    }
    if (is_project_root(root, &proj_root) != 0) {
        report_scan_path_too_long();
        *exitcode = 1;
        return;
    }
    if (scan_sources_recursive(root, &list, &visited, 1, proj_root, 0) != 0) {
        free(visited.items);
        path_list_free(&list);
        *exitcode = 1;
        return;
    }

    qsort(list.items, list.n, sizeof(char *), path_cmp);
    out = fopen(output_file, "w");
    if (out == NULL) {
        *exitcode = 1;
    } else {
        for (i = 0; i < list.n; i++) fprintf(out, "%s\n", list.items[i]);
        fclose(out);
    }

    free(visited.items);
    path_list_free(&list);
}

extern char **environ;

static int env_name_matches(const char *entry, const char *key, size_t key_len) {
    const char *equals = strchr(entry, '=');
    return equals != NULL && (size_t)(equals - entry) == key_len &&
           memcmp(entry, key, key_len) == 0;
}

static int env_extra_has_key(const char *extra, const char *entry) {
    const char *cursor = extra;
    const char *entry_equals = strchr(entry, '=');
    size_t entry_key_len;

    if (entry_equals == NULL) return 0;
    entry_key_len = (size_t)(entry_equals - entry);
    while (cursor != NULL && *cursor != '\0') {
        const char *end = strchr(cursor, ';');
        const char *equals = strchr(cursor, '=');
        size_t length = end ? (size_t)(end - cursor) : strlen(cursor);
        if (length == 0) {
            cursor = end ? end + 1 : NULL;
            continue;
        }
        if (equals != NULL && equals < cursor + length &&
            (size_t)(equals - cursor) == entry_key_len &&
            memcmp(cursor, entry, entry_key_len) == 0) return 1;
        cursor = end ? end + 1 : NULL;
    }
    return 0;
}

/* Child jobs need true KEY=VALUE replacement when the caller overrides an
   inherited setting. All strings are copied before fork, so the child only
   swaps environ and execs. */
static char **env_with_overrides(const char *extra) {
    size_t n = 0, capacity, used = 0, extras_start, i;
    const char *cursor;
    char **env;

    while (environ[n] != NULL) n++;
    capacity = n + 1;
    for (cursor = extra; cursor != NULL && *cursor != '\0'; ) {
        const char *end = strchr(cursor, ';');
        const char *equals = strchr(cursor, '=');
        size_t length = end ? (size_t)(end - cursor) : strlen(cursor);
        if (length == 0) {
            cursor = end ? end + 1 : NULL;
            continue;
        }
        if (equals == NULL || equals == cursor || equals >= cursor + length) {
            errno = EINVAL;
            return NULL;
        }
        capacity++;
        cursor = end ? end + 1 : NULL;
    }
    env = calloc(capacity + 1, sizeof(char *));
    if (env == NULL) return NULL;
    for (i = 0; i < n; i++) {
        if (env_extra_has_key(extra, environ[i])) continue;
        env[used] = strdup(environ[i]);
        if (env[used] == NULL) goto allocation_failed;
        used++;
    }
    extras_start = used;
    for (cursor = extra; cursor != NULL && *cursor != '\0'; ) {
        const char *end = strchr(cursor, ';');
        const char *equals = strchr(cursor, '=');
        size_t length = end ? (size_t)(end - cursor) : strlen(cursor);
        size_t key_len, j;
        if (length == 0) {
            cursor = end ? end + 1 : NULL;
            continue;
        }
        key_len = (size_t)(equals - cursor);
        for (j = extras_start; j < used; j++) {
            if (env_name_matches(env[j], cursor, key_len)) break;
        }
        if (j == used) used++;
        else free(env[j]);
        env[j] = strndup(cursor, length);
        if (env[j] == NULL) goto allocation_failed;
        cursor = end ? end + 1 : NULL;
    }
    return env;

allocation_failed:
    while (used > 0) free(env[--used]);
    free(env);
    errno = ENOMEM;
    return NULL;
}

/* Build a complete environment from individual KEY=VALUE overrides. Unlike
   the older semicolon form, values here may contain semicolons. */
static char **env_with_vector(char *const overrides[]) {
    size_t base_count = 0, override_count = 0, used = 0, extras_start, i;
    char **env;

    while (environ[base_count] != NULL) base_count++;
    if (overrides != NULL)
        while (overrides[override_count] != NULL) override_count++;
    env = calloc(base_count + override_count + 1, sizeof(*env));
    if (env == NULL) return NULL;
    for (i = 0; i < base_count; i++) {
        size_t j;
        int replaced = 0;
        for (j = 0; j < override_count; j++) {
            const char *equals = strchr(overrides[j], '=');
            if (equals == NULL || equals == overrides[j]) goto invalid;
            if (env_name_matches(environ[i], overrides[j],
                                 (size_t)(equals - overrides[j]))) {
                replaced = 1;
                break;
            }
        }
        if (!replaced) {
            env[used] = strdup(environ[i]);
            if (env[used] == NULL) goto allocation_failed;
            used++;
        }
    }
    extras_start = used;
    for (i = 0; i < override_count; i++) {
        const char *equals = strchr(overrides[i], '=');
        size_t j, key_len;
        if (equals == NULL || equals == overrides[i]) goto invalid;
        key_len = (size_t)(equals - overrides[i]);
        for (j = extras_start; j < used; j++) {
            if (env_name_matches(env[j], overrides[i], key_len)) break;
        }
        if (j < used) {
            free(env[j]);
            env[j] = strdup(overrides[i]);
            if (env[j] == NULL) goto allocation_failed;
        } else {
            env[used] = strdup(overrides[i]);
            if (env[used] == NULL) goto allocation_failed;
            used++;
        }
    }
    return env;

invalid:
    errno = EINVAL;
allocation_failed:
    for (i = 0; i < used; i++) free(env[i]);
    free(env);
    return NULL;
}

static void free_env_vector(char **env) {
    size_t i;
    if (env == NULL) return;
    for (i = 0; env[i] != NULL; i++) free(env[i]);
    free(env);
}

static void free_env_copy(char **env) {
    size_t i;
    if (env == NULL) return;
    for (i = 0; env[i] != NULL; i++) free(env[i]);
    free(env);
}

static void add_milliseconds(struct timespec *ts, int ms) {
    ts->tv_nsec += (long)(ms % 1000) * 1000000L;
    ts->tv_sec += ms / 1000 + ts->tv_nsec / 1000000000L;
    ts->tv_nsec %= 1000000000L;
}

enum { CPU_POLL_MS = 200, METER_POLL_MS = 200 };

struct run_budget {
    int cpu_s;         /* in: CPU-second budget; 0 means wall clock only */
    int kind;          /* out: 0 none, 1 CPU, 2 wall cap, 3 CPU unmeasurable */
    long long cpu_ms;  /* out: child CPU time at exit or kill, -1 if unknown */
    long long wall_ms; /* out: wall time at the kill */
    const char *slow_label; /* in: SLOW progress line label, NULL for none */
    long long peak_rss_kb; /* out: peak resident memory, -1 if unknown */
    long long write_bytes; /* out: bytes written to storage, -1 if unknown */
    long long memory_limit_kb; /* in: kill above this summed peak, 0 = none */
};

/* The meter of the last budgeted run on this thread (#364): tests run on
   several threads at once, and each reads its own run back. */
static __thread long long last_peak_rss_kb = -1;
static __thread long long last_write_bytes = -1;
static __thread long long next_memory_limit_kb = 0;

void fo_c_set_memory_limit(long long limit_kb) {
    next_memory_limit_kb = limit_kb > 0 ? limit_kb : 0;
}

void fo_c_last_run_meter(long long *peak_rss_kb, long long *write_bytes) {
    *peak_rss_kb = last_peak_rss_kb;
    *write_bytes = last_write_bytes;
}

#ifdef __linux__
/* One field of a small /proc file: the number after `key` (a "key: value"
   line) or, with key NULL, the field-th number of the first line. */
static long long proc_number(const char *path, const char *key, int field) {
    char buf[4096];
    ssize_t n;
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    char *p;

    if (fd < 0) return -1;
    n = read(fd, buf, sizeof(buf) - 1);
    close(fd);
    if (n <= 0) return -1;
    buf[n] = '\0';
    if (key != NULL) {
        p = strstr(buf, key);
        if (p == NULL) return -1;
        return strtoll(p + strlen(key), NULL, 10);
    }
    p = buf;
    while (--field > 0) {
        while (*p == ' ') p++;
        while (*p != ' ' && *p != '\0') p++;
        if (*p == '\0') return -1;
    }
    return strtoll(p, NULL, 10);
}

/* Over pid and all its live descendants, found through each thread's
   `children` list rather than a scan of /proc (a sample costs a few reads
   per process of the test itself): the sum of each process's peak resident
   memory since it started its program (VmHWM, kB), and of the bytes each
   wrote to storage. The kernel's rusage peak is not used: it also counts the
   parent's pages the child shared before exec. */
static void tree_meter(pid_t pid, int depth, long long *hwm_kb,
                       long long *written) {
    char path[96], buf[4096];
    long long value;
    DIR *tasks;
    struct dirent *entry;

    snprintf(path, sizeof(path), "/proc/%d/status", (int)pid);
    value = proc_number(path, "VmHWM:", 0);
    if (value > 0) *hwm_kb += value;
    snprintf(path, sizeof(path), "/proc/%d/io", (int)pid);
    value = proc_number(path, "write_bytes:", 0);
    if (value > 0) *written += value;
    if (depth > 64) return;
    snprintf(path, sizeof(path), "/proc/%d/task", (int)pid);
    tasks = opendir(path);
    if (tasks == NULL) return;
    while ((entry = readdir(tasks)) != NULL) {
        char *p, *end;
        ssize_t n;
        int fd;

        if (entry->d_name[0] < '0' || entry->d_name[0] > '9') continue;
        snprintf(path, sizeof(path), "/proc/%d/task/%.16s/children", (int)pid,
                 entry->d_name);
        fd = open(path, O_RDONLY | O_CLOEXEC);
        if (fd < 0) continue;
        n = read(fd, buf, sizeof(buf) - 1);
        close(fd);
        if (n <= 0) continue;
        buf[n] = '\0';
        for (p = buf;; p = end) {
            long child = strtol(p, &end, 10);
            if (end == p) break;
            tree_meter((pid_t)child, depth + 1, hwm_kb, written);
        }
    }
    closedir(tasks);
}
#endif

/* Memory the system can give to new work, in kB: MemAvailable on Linux,
   the physical memory on macOS; -1 where unknown. */
long long fo_c_memory_available_kb(void) {
#ifdef __linux__
    return proc_number("/proc/meminfo", "MemAvailable:", 0);
#elif defined(__APPLE__)
    unsigned long long bytes = 0;
    size_t size = sizeof(bytes);
    if (sysctlbyname("hw.memsize", &bytes, &size, NULL, 0) != 0) return -1;
    return (long long)(bytes / 1024ULL);
#else
    return -1;
#endif
}

/* After the reap: the kernel's peak of the child and the descendants it
   waited for. It also counts this process's pages the child shared before
   it started its program, so it is only evidence where it exceeds this
   process's own peak; a short large test is then still measured exactly. */
static void meter_finish(struct run_budget *budget, const struct rusage *usage) {
    long long peak, own;

    if (budget == NULL) return;
#ifdef __APPLE__
    peak = (long long)usage->ru_maxrss / 1024;
    {
        struct rusage self;
        own = getrusage(RUSAGE_SELF, &self) == 0 ? (long long)self.ru_maxrss / 1024 : -1;
    }
#else
    peak = (long long)usage->ru_maxrss;
    own = proc_number("/proc/self/status", "VmHWM:", 0);
#endif
    if (own >= 0 && peak > own && peak > budget->peak_rss_kb)
        budget->peak_rss_kb = peak;
}

#if defined(__APPLE__)
/* macOS counterpart of tree_meter: the lifetime peak physical footprint and
   the bytes written to storage of pid and its descendants. */
static void tree_meter(pid_t pid, int depth, long long *hwm_kb,
                       long long *written) {
    struct rusage_info_v4 info;
    pid_t children[256];
    int count;

    if (proc_pid_rusage(pid, RUSAGE_INFO_V4, (rusage_info_t *)&info) == 0) {
        *hwm_kb += (long long)(info.ri_lifetime_max_phys_footprint / 1024);
        *written += (long long)info.ri_diskio_byteswritten;
    }
    if (depth > 64) return;
    count = proc_listchildpids(pid, children, (int)sizeof(children));
    for (int i = 0; i < count && i < 256; i++)
        tree_meter(children[i], depth + 1, hwm_kb, written);
}
#endif

static void meter_sample(struct run_budget *budget, pid_t pid) {
    if (budget == NULL) return;
#if defined(__linux__) || defined(__APPLE__)
    {
        long long hwm = 0, written = 0;
        tree_meter(pid, 0, &hwm, &written);
        if (hwm > budget->peak_rss_kb) budget->peak_rss_kb = hwm;
        if (written > budget->write_bytes) budget->write_bytes = written;
    }
#else
    (void)pid;
#endif
}


/* User CPU time of a live (or zombie) child over all of its threads, in
   milliseconds; -1 where it cannot be read cheaply. Processes the child
   spawns are not counted. System time is left out on purpose: it is the part
   that host load inflates without bound. A trivial test that starts a thread
   pool on a node with many runnable processes spends tens of seconds in
   kernel lock contention (mmap, TLB shootdown, scheduler) while its user time
   stays at milliseconds, so charging it would make the budget measure the
   load. A test that really hangs in the kernel is caught by the wall cap. */
static long long child_cpu_ms(pid_t pid) {
#ifdef __linux__
    char path[64], buf[1024];
    char *p, *end;
    unsigned long long utime;
    long ticks = sysconf(_SC_CLK_TCK);
    ssize_t n;
    int fd, field;

    if (ticks <= 0) return -1;
    snprintf(path, sizeof(path), "/proc/%d/stat", (int)pid);
    fd = open(path, O_RDONLY);
    if (fd < 0) return -1;
    n = read(fd, buf, sizeof(buf) - 1);
    close(fd);
    if (n <= 0) return -1;
    buf[n] = '\0';
    p = strrchr(buf, ')');
    if (p == NULL) return -1;
    p++;
    /* After "pid (comm)" come field 3 (state) onward; utime is field 14. */
    for (field = 3; field < 14; field++) {
        while (*p == ' ') p++;
        while (*p != ' ' && *p != '\0') p++;
        if (*p == '\0') return -1;
    }
    utime = strtoull(p, &end, 10);
    if (end == p) return -1;
    return (long long)(utime * 1000ULL / (unsigned long long)ticks);
#elif defined(__APPLE__)
    /* rusage CPU times are Mach absolute-time units, not nanoseconds. */
    struct rusage_info_v2 info;
    mach_timebase_info_data_t timebase;
    unsigned long long units;

    if (proc_pid_rusage(pid, RUSAGE_INFO_V2, (rusage_info_t *)&info) != 0)
        return -1;
    if (mach_timebase_info(&timebase) != KERN_SUCCESS || timebase.denom == 0)
        return -1;
    units = info.ri_user_time;
    return (long long)(units * timebase.numer / timebase.denom / 1000000ULL);
#else
    (void)pid;
    return -1;
#endif
}

static void record_timeout(struct run_budget *budget, int kind,
                           long long cpu_ms, const struct timespec *start,
                           const struct timespec *now) {
    if (budget == NULL) return;
    budget->kind = kind;
    budget->cpu_ms = cpu_ms;
    budget->wall_ms =
        (long long)(now->tv_sec - start->tv_sec) * 1000LL +
        (long long)(now->tv_nsec - start->tv_nsec) / 1000000LL;
}


/* The command monitor cleans its own adopted descendants on SIGTERM. If it
   cannot finish, fail closed on that nested handle's group. */
static int kill_isolated_group(pid_t pid);

static int kill_group_and_reap(pid_t pid, int *status, int isolated_group) {
    int reaped = 0, cleanup_error = 0;
    pid_t waited;
    pid_t target = isolated_group ? -pid : pid;

    kill(target, SIGTERM);
    for (int k = 0; k < 15; k++) {
        siginfo_t info = {0};
        /* Keep the leader's identity anchored until group cleanup finishes. */
        waited = waitid(P_PID, (id_t)pid, &info, WEXITED | WNOHANG | WNOWAIT);
        if (waited == 0 && info.si_pid == pid) break;
        if (waited < 0 && errno != EINTR) break;
        sleep_ms(200);
    }
    if (!isolated_group) {
        waited = waitpid(pid, status, WNOHANG);
        reaped = waited == pid;
        if (reaped) return 0;
    }
    if (!isolated_group && getpgrp() == getpid() && getsid(0) != getpid())
        (void)kill(-getpgrp(), SIGKILL);
    if (isolated_group) cleanup_error = kill_isolated_group(pid);
    else kill(target, SIGKILL);
    if (!reaped) {
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
        }
    }
    return cleanup_error;
}

static int read_exact(int fd, void *buffer, size_t size);
int fo_c_self_executable(char *out, int capacity);

#if defined(__linux__) || defined(__APPLE__)
static int start_command_monitor(const char *cwd, char *const argv[],
                                 const char *log_file, int append,
                                 int capture_monitor,
                                 char **child_env, const char *monitor_executable,
                                 int stdin_fd, int stdout_fd, int stderr_fd,
                                 pid_t *monitor_pid,
                                 pid_t *target_pid, int *report_fd) {
    posix_spawn_file_actions_t actions;
    posix_spawnattr_t attrs;
    char mode[64];
    int attrs_ready = 0;
    char **monitor_argv;
    int pipefd[2], stream_fd[3] = {-1, -1, -1};
    int error, ready, actions_ready = 0;
    size_t count = 0;

    *target_pid = 0;
    if (monitor_executable == NULL || monitor_executable[0] != '/') return EINVAL;
    if (stdin_fd >= 0 || stdout_fd >= 0 || stderr_fd >= 0) {
        if (stdin_fd < 0 || stdout_fd < 0 || stderr_fd < 0) return EINVAL;
        stream_fd[0] = fcntl(stdin_fd, F_DUPFD_CLOEXEC, 16);
        stream_fd[1] = fcntl(stdout_fd, F_DUPFD_CLOEXEC, 16);
        stream_fd[2] = fcntl(stderr_fd, F_DUPFD_CLOEXEC, 16);
        if (stream_fd[0] < 0 || stream_fd[1] < 0 || stream_fd[2] < 0) {
            error = errno;
            for (size_t i = 0; i < 3; i++) if (stream_fd[i] >= 0) close(stream_fd[i]);
            return error;
        }
    }
    while (argv[count] != NULL) count++;
    monitor_argv = calloc(count + 6, sizeof(*monitor_argv));
    if (monitor_argv == NULL) {
        for (size_t i = 0; i < 3; i++) if (stream_fd[i] >= 0) close(stream_fd[i]);
        return ENOMEM;
    }
    monitor_argv[0] = (char *)monitor_executable;
    monitor_argv[1] = FO_MONITOR_ARG;
    monitor_argv[2] = (char *)(cwd != NULL ? cwd : "");
    monitor_argv[3] = (char *)(log_file != NULL ? log_file : "");
    if (capture_monitor == 2) {
        snprintf(mode, sizeof(mode), "L%d:%ld", append != 0, (long)getpid());
        monitor_argv[4] = mode;
    } else monitor_argv[4] = capture_monitor ? "C" : (append ? "1" : "0");
    for (size_t i = 0; i < count; i++) monitor_argv[i + 5] = argv[i];
#ifdef __linux__
    error = socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, pipefd);
#else
    error = socketpair(AF_UNIX, SOCK_STREAM, 0, pipefd);
    if (error == 0 && (fcntl(pipefd[0], F_SETFD, FD_CLOEXEC) != 0 ||
                       fcntl(pipefd[1], F_SETFD, FD_CLOEXEC) != 0)) {
        int saved = errno;
        close(pipefd[0]); close(pipefd[1]);
        errno = saved;
        error = -1;
    }
#endif
    if (error != 0) {
        error = errno;
        free(monitor_argv);
        for (size_t i = 0; i < 3; i++) if (stream_fd[i] >= 0) close(stream_fd[i]);
        return error;
    }
    for (int i = 0; i < 2; i++) {
        if (pipefd[i] == FO_MONITOR_FD) {
            int moved = fcntl(pipefd[i], F_DUPFD_CLOEXEC, FO_MONITOR_FD + 1);
            if (moved < 0) {
                error = errno;
                close(pipefd[0]); close(pipefd[1]);
                free(monitor_argv);
                for (size_t j = 0; j < 3; j++) if (stream_fd[j] >= 0) close(stream_fd[j]);
                return error;
            }
            close(pipefd[i]);
            pipefd[i] = moved;
        }
    }
    error = posix_spawn_file_actions_init(&actions);
    if (error == 0) actions_ready = 1;
    if (error == 0)
        error = posix_spawn_file_actions_adddup2(
            &actions, pipefd[1], FO_MONITOR_FD);
    for (int i = 0; error == 0 && i < 3; i++) {
        if (stream_fd[i] >= 0)
            error = posix_spawn_file_actions_adddup2(&actions, stream_fd[i], i);
    }
    for (int i = 0; error == 0 && i < 3; i++) {
        if (stream_fd[i] >= 0)
            error = posix_spawn_file_actions_addclose(&actions, stream_fd[i]);
    }
    if (error == 0)
        error = posix_spawn_file_actions_addclose(&actions, pipefd[0]);
    if (error == 0)
        error = posix_spawn_file_actions_addclose(&actions, pipefd[1]);
    if (error == 0 && capture_monitor == 2) {
        error = posix_spawnattr_init(&attrs);
        if (error == 0) attrs_ready = 1;
        if (error == 0)
            error = posix_spawnattr_setflags(&attrs, POSIX_SPAWN_SETPGROUP);
        if (error == 0) error = posix_spawnattr_setpgroup(&attrs, 0);
    }
    if (error == 0)
        error = posix_spawn(monitor_pid, monitor_executable, &actions,
                            attrs_ready ? &attrs : NULL,
                            monitor_argv, child_env ? child_env : environ);
    if (attrs_ready) posix_spawnattr_destroy(&attrs);
    if (actions_ready) posix_spawn_file_actions_destroy(&actions);
    free(monitor_argv);
    for (size_t i = 0; i < 3; i++) if (stream_fd[i] >= 0) close(stream_fd[i]);
    close(pipefd[1]);
    if (error != 0) {
        close(pipefd[0]);
        return error;
    }
    {
        struct pollfd reply = {.fd = pipefd[0], .events = POLLIN};
        do {
            ready = poll(&reply, 1, 5000);
        } while (ready < 0 && errno == EINTR);
    }
    if (ready <= 0 || read_exact(pipefd[0], target_pid,
                                 sizeof(*target_pid)) != 0 ||
        *target_pid <= 0) {
        int launch_error = *target_pid < 0 ? -*target_pid : EIO;
        (void)kill(*monitor_pid, SIGTERM);
        while (waitpid(*monitor_pid, NULL, 0) < 0 && errno == EINTR) {
        }
        close(pipefd[0]);
        return launch_error;
    }
    *report_fd = pipefd[0];
    return 0;
}
#endif

#if defined(__APPLE__) || defined(__linux__)
struct owned_process_record {
    pid_t pid;
    pid_t parent;
    pid_t group;
    pid_t session;
    uint64_t start;
    uint64_t parent_start;
    int owned;
    int alive;
};

static int owned_list_processes(pid_t **pids_out, size_t *count_out) {
#ifdef __APPLE__
    pid_t *pids = NULL;
    size_t capacity;
    int required, bytes;

    required = proc_listpids(PROC_ALL_PIDS, 0, NULL, 0);
    if (required < 0) return errno != 0 ? errno : EIO;
    capacity = (size_t)required / sizeof(pid_t) + 64;
    if (capacity < 64) capacity = 64;
    for (;;) {
        pid_t *next;
        size_t buffer_size;
        if (capacity > (size_t)INT_MAX / sizeof(pid_t)) {
            free(pids);
            return EOVERFLOW;
        }
        buffer_size = capacity * sizeof(pid_t);
        next = realloc(pids, buffer_size);
        if (next == NULL) {
            free(pids);
            return ENOMEM;
        }
        pids = next;
        bytes = proc_listpids(PROC_ALL_PIDS, 0, pids, (int)buffer_size);
        if (bytes < 0) {
            free(pids);
            return errno != 0 ? errno : EIO;
        }
        if ((size_t)bytes < buffer_size) {
            if (bytes % (int)sizeof(pid_t) != 0) {
                free(pids);
                return EIO;
            }
            *pids_out = pids;
            *count_out = (size_t)bytes / sizeof(pid_t);
            return 0;
        }
        if (capacity > SIZE_MAX / 2) {
            free(pids);
            return EOVERFLOW;
        }
        capacity *= 2;
    }
#else
    DIR *directory = opendir("/proc");
    struct dirent *entry;
    pid_t *pids = NULL;
    size_t used = 0, capacity = 0;
    if (directory == NULL) return errno;
    while ((entry = readdir(directory)) != NULL) {
        char *end;
        long value = strtol(entry->d_name, &end, 10);
        if (*entry->d_name == '\0' || *end != '\0' ||
            value <= 0 || value > INT_MAX) continue;
        if (used == capacity) {
            size_t next_capacity = capacity == 0 ? 64 : capacity * 2;
            pid_t *next = realloc(pids, next_capacity * sizeof(*pids));
            if (next == NULL) { free(pids); closedir(directory); return ENOMEM; }
            pids = next;
            capacity = next_capacity;
        }
        pids[used++] = (pid_t)value;
    }
    closedir(directory);
    *pids_out = pids;
    *count_out = used;
    return 0;
#endif
}

static int owned_record_compare(const void *left, const void *right) {
    const struct owned_process_record *a = left, *b = right;
    return (a->pid > b->pid) - (a->pid < b->pid);
}

static size_t owned_find_record(const struct owned_process_record *records,
                                 size_t count, pid_t pid) {
    size_t low = 0, high = count;
    while (low < high) {
        size_t middle = low + (high - low) / 2;
        if (records[middle].pid < pid) low = middle + 1;
        else high = middle;
    }
    return low < count && records[low].pid == pid ? low : SIZE_MAX;
}

#ifdef __linux__
static int lineage_push(pid_t **pids, size_t *used, size_t *capacity, pid_t pid) {
    for (size_t i = 0; i < *used; i++)
        if ((*pids)[i] == pid) return 0;
    if (*used == *capacity) {
        size_t next_capacity = *capacity == 0 ? 64 : *capacity * 2;
        pid_t *next = realloc(*pids, next_capacity * sizeof(**pids));
        if (next == NULL) return ENOMEM;
        *pids = next;
        *capacity = next_capacity;
    }
    (*pids)[(*used)++] = pid;
    return 0;
}

static int lineage_push_children(pid_t **pids, size_t *used, size_t *capacity,
                                 pid_t pid) {
    char path[96], list[8192];
    DIR *tasks;
    struct dirent *entry;
    int error = 0;

    snprintf(path, sizeof(path), "/proc/%d/task", (int)pid);
    tasks = opendir(path);
    if (tasks == NULL) return 0;
    while (error == 0 && (entry = readdir(tasks)) != NULL) {
        if (entry->d_name[0] < '0' || entry->d_name[0] > '9') continue;
        snprintf(path, sizeof(path), "/proc/%d/task/%.16s/children", (int)pid,
                 entry->d_name);
        int fd = open(path, O_RDONLY | O_CLOEXEC);
        if (fd < 0) continue;
        ssize_t n = read(fd, list, sizeof(list) - 1);
        close(fd);
        if (n <= 0) continue;
        list[n] = '\0';
        for (char *cursor = list; error == 0;) {
            char *end;
            long child = strtol(cursor, &end, 10);
            if (end == cursor) break;
            cursor = end;
            if (child > 0) error = lineage_push(pids, used, capacity, (pid_t)child);
        }
    }
    closedir(tasks);
    return error;
}

/* The owner is a subreaper, so every process descended from its job is still
   below the job leader, below a recorded member, or adopted by the owner; a
   session the job created holds only such descendants. Walking those trees
   finds every candidate without reading the whole process table. */
static int owned_lineage_processes(pid_t root,
                                   const struct owned_process_identity *seeds,
                                   pid_t **pids_out, size_t *count_out) {
    pid_t *pids = NULL;
    size_t used = 0, capacity = 0, next = 0;
    int error = lineage_push(&pids, &used, &capacity, root);

    for (; error == 0 && seeds != NULL; seeds = seeds->next)
        error = lineage_push(&pids, &used, &capacity, seeds->pid);
    if (error == 0) error = lineage_push_children(&pids, &used, &capacity, getpid());
    for (; error == 0 && next < used; next++)
        error = lineage_push_children(&pids, &used, &capacity, pids[next]);
    if (error != 0) { free(pids); return error; }
    *pids_out = pids;
    *count_out = used;
    return 0;
}
#endif

static int collect_owned_tree(pid_t root, uint64_t root_start,
                                     pid_t session, int owns_session,
                                     const struct owned_process_identity *seeds,
                                     int owner_side,
                                     struct owned_process_record **records_out,
                                     size_t *count_out) {
    pid_t *pids = NULL;
    struct owned_process_record *records = NULL;
    size_t count = 0, used = 0, root_index, i;
    int error;
#ifdef __linux__
    int subreaper = 0;
    if (owner_side && prctl(PR_GET_CHILD_SUBREAPER, &subreaper, 0, 0, 0) == 0 &&
        subreaper)
        error = owned_lineage_processes(root, seeds, &pids, &count);
    else
#endif
        error = owned_list_processes(&pids, &count);
    (void)owner_side;

    if (error != 0) return error;
    records = calloc(count > 0 ? count : 1, sizeof(*records));
    if (records == NULL) { free(pids); return ENOMEM; }
    for (i = 0; i < count; i++) {
        struct owned_process_record item;
        if (fo_sys_process_info(pids[i], &item.parent, &item.group,
                                   &item.session, &item.start, &item.alive) != 0) continue;
        item.pid = pids[i];
        item.owned = 0;
        records[used++] = item;
    }
    free(pids);
    qsort(records, used, sizeof(*records), owned_record_compare);
    root_index = owned_find_record(records, used, root);
    /* An absent or reused root never establishes numeric SID ownership. */
    if (root_index != SIZE_MAX && records[root_index].start != root_start)
        root_index = SIZE_MAX;
    for (i = 0; i < used; i++) {
        size_t parent_index = owned_find_record(records, used,
                                                 records[i].parent);
        records[i].parent_start = parent_index == SIZE_MAX ? 0 :
                                  records[parent_index].start;
    }
    if (root_index != SIZE_MAX) {
        records[root_index].owned = 1;
        if (owns_session && records[root_index].group == root &&
            (records[root_index].session == session ||
             (!records[root_index].alive && session == root))) {
            for (i = 0; i < used; i++) {
                if (records[i].session == session) records[i].owned = 1;
            }
        }
    }
    for (; seeds != NULL; seeds = seeds->next) {
        size_t index = owned_find_record(records, used, seeds->pid);
        if (index != SIZE_MAX && records[index].start == seeds->start)
            records[index].owned = 1;
    }
    for (size_t depth = 0; depth < used; depth++) {
        int changed = 0;
        for (i = 0; i < used; i++) {
            size_t parent_index;
            pid_t current_parent;
            uint64_t current_start, parent_start;
            if (records[i].owned) continue;
            parent_index = owned_find_record(records, used, records[i].parent);
            if (parent_index == SIZE_MAX || !records[parent_index].owned) continue;
            if (fo_sys_process_info(records[i].pid, &current_parent, NULL, NULL,
                                       &current_start, NULL) != 0 ||
                current_start != records[i].start ||
                current_parent != records[i].parent ||
                fo_sys_process_info(records[i].parent, NULL, NULL, NULL,
                                       &parent_start, NULL) != 0 ||
                parent_start != records[i].parent_start) continue;
            records[i].owned = 1;
            changed = 1;
        }
        if (!changed) break;
    }
    *records_out = records;
    *count_out = used;
    return 0;
}

/* Only a matching birth identity seeds ownership. Session membership is an
   additional edge while its exact leader is present; after leader exit use
   captured member identities and current, birth-validated PPID lineage. */
int fo_gremlin_admission_is_guardian(int pid, const char *start);
static int process_identity_text(pid_t pid, char *out, size_t cap);
static int parse_identity_text(const char *text, uint64_t *identity);

static int signal_owned_tree(pid_t root, uint64_t root_start,
                                 pid_t session, int owns_session,
                                 const struct owned_process_identity *seeds,
                                 int owner_side, int signal_number) {
    struct owned_process_record *records = NULL;
    size_t count = 0, i;
    int error = collect_owned_tree(root, root_start, session, owns_session, seeds,
                                         owner_side, &records, &count);
    int matched = 0;

    if (error != 0) { errno = error; return -1; }
    for (i = 0; i < count; i++) {
        uint64_t current_start;
        if (!records[i].owned || !records[i].alive) continue;
        char stamp[64];
        uint64_t guardian_identity;
        if (process_identity_text(records[i].pid, stamp, sizeof(stamp)) == 0 &&
            parse_identity_text(stamp, &guardian_identity) == 0 &&
            guardian_identity == records[i].start &&
            fo_gremlin_admission_is_guardian((int)records[i].pid, stamp)) continue;
        matched++;
        if (signal_number == 0) continue;
        if (fo_sys_process_info(records[i].pid, NULL, NULL, NULL,
                                   &current_start, NULL) != 0 ||
            current_start != records[i].start) continue;
#ifdef __linux__
#if defined(SYS_pidfd_open) && defined(SYS_pidfd_send_signal)
        {
            int fd = (int)syscall(SYS_pidfd_open, records[i].pid, 0);
            if (fd < 0) {
                if (errno == ESRCH) continue;
                error = errno; free(records); errno = error; return -1;
            }
            if (fo_sys_process_start(records[i].pid) == records[i].start &&
                syscall(SYS_pidfd_send_signal, fd, signal_number, NULL, 0) != 0 &&
                errno != ESRCH) {
                error = errno; close(fd); free(records); errno = error; return -1;
            }
            close(fd);
        }
#else
        free(records);
        errno = ENOTSUP;
        return -1;
#endif
#else
        if (kill(records[i].pid, signal_number) != 0 && errno != ESRCH) {
            error = errno;
            free(records);
            errno = error;
            return -1;
        }
#endif
    }
    free(records);
    return matched;
}
#endif

/* A delivered SIGKILL is not proof that descendants have stopped. Hold the
   exact child unreaped, anchoring its private group ID, until no member runs.
   Zombies can only be reaped by their parent/subreaper and do not run work. */
#if defined(__linux__)
static int ensure_async_subreaper(void);

/* Live members of process group `group` other than its leader. fo is a
   subreaper (spawn_direct), so every member of a command's group is a
   descendant of fo, and once its parent dies, a child of fo: no
   process-table scan is needed. Exited adopted members are reaped. */
static int own_group_members(pid_t group, int *running) {
    /* The kernel hands an orphan to the subreaper's first live thread, the
       main thread, so its child list holds every adopted member; members
       whose parent lives are inside the group behind that parent. */
    char path[96], list[8192];
    *running = 0;
    snprintf(path, sizeof(path), "/proc/self/task/%ld/children", (long)getpid());
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return errno;
    ssize_t n = read(fd, list, sizeof(list) - 1);
    close(fd);
    if (n <= 0) return 0;
    list[n] = '\0';
    for (char *cursor = list; *cursor;) {
        char *end;
        long child = strtol(cursor, &end, 10);
        if (end == cursor) break;
        cursor = end;
        if (child <= 0 || child == group) continue;
        pid_t member_group = 0;
        int alive = 0;
        if (fo_sys_process_info((pid_t)child, NULL, &member_group, NULL, NULL,
                                &alive) != 0 || member_group != group) continue;
        if (alive) *running = 1;
        else (void)waitpid((pid_t)child, NULL, WNOHANG);
    }
    return 0;
}
#endif

static int kill_isolated_group(pid_t pid) {
    struct timespec now, deadline;
    int signal_error = 0;
    if (kill(-pid, SIGKILL) != 0 && errno != ESRCH) signal_error = errno;
#if defined(__linux__) || defined(__APPLE__)
    if (clock_gettime(CLOCK_MONOTONIC, &deadline) != 0) return errno;
    add_seconds(&deadline, 2);
#if defined(__linux__)
    int subreaper = 0;
    int fast = prctl(PR_GET_CHILD_SUBREAPER, &subreaper, 0, 0, 0) == 0 && subreaper;
#endif
    for (;;) {
        int running = 0;
#if defined(__linux__)
        if (fast) {
            int error = own_group_members(pid, &running);
            if (error != 0) return error;
        } else
#endif
        {
#if defined(__APPLE__)
            /* Darwin lists a group's members directly. */
            pid_t members[256];
            int bytes = proc_listpgrppids(pid, members, (int)sizeof(members));
            if (bytes < 0) return errno != 0 ? errno : EIO;
            for (int i = 0; i < bytes / (int)sizeof(pid_t); i++) {
                int alive = 0;
                if (members[i] != pid &&
                    fo_sys_process_info(members[i], NULL, NULL, NULL, NULL, &alive) == 0 &&
                    alive) running = 1;
            }
#else
            pid_t *pids = NULL;
            size_t count = 0;
            int error = owned_list_processes(&pids, &count);
            if (error != 0) return error;
            for (size_t i = 0; i < count; i++) {
                pid_t group = 0;
                int alive = 0;
                if (fo_sys_process_info(pids[i], NULL, &group, NULL, NULL, &alive) == 0 &&
                    group == pid && alive) running = 1;
            }
            free(pids);
#endif
        }
        if (!running) return 0;
        /* Darwin can return EPERM for an already-dead group's zombie leader.
           A signal error matters only while there is still work to stop. */
        if (signal_error != 0) return signal_error;
        if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) return errno;
        if (timespec_at_or_after(&now, &deadline)) return ETIMEDOUT;
        sleep_ms(10);
    }
#else
    (void)now;
    (void)deadline;
    return signal_error;
#endif
}

#if defined(__APPLE__) || defined(__linux__)
/* The command gets its existing TERM grace before its guardian is escalated.
   Keep both exact leaders anchored until their own groups have drained. */
static int stop_lifeline_monitor(pid_t monitor, pid_t target, uint64_t target_start,
                                 int *status) {
    struct timespec now, deadline;
    int error = 0, done = 0;
    (void)kill(monitor, SIGTERM);
    clock_gettime(CLOCK_MONOTONIC, &deadline);
    add_seconds(&deadline, 6);
    for (;;) {
        siginfo_t info = {0};
        int waited = waitid(P_PID, (id_t)monitor, &info, WEXITED | WNOHANG | WNOWAIT);
        if (waited == 0 && info.si_pid == monitor) { done = 1; break; }
        if (waited < 0 && errno != EINTR) { error = errno; break; }
        clock_gettime(CLOCK_MONOTONIC, &now);
        if (timespec_at_or_after(&now, &deadline)) break;
        sleep_ms(10);
    }
    if (!done) {
        if (target_start == 0 ||
            signal_owned_tree(target, target_start, 0, 0, NULL, 0, SIGKILL) < 0)
            error = EIO;
        clock_gettime(CLOCK_MONOTONIC, &deadline);
        add_seconds(&deadline, 1);
        for (;;) {
            int remaining = signal_owned_tree(target, target_start, 0, 0, NULL, 0, 0);
            if (remaining == 0) break;
            if (remaining < 0) { error = errno; break; }
            clock_gettime(CLOCK_MONOTONIC, &now);
            if (timespec_at_or_after(&now, &deadline)) { error = ETIMEDOUT; break; }
            sleep_ms(10);
        }
    }
    int drainage = kill_isolated_group(monitor);
    if (!error) error = drainage;
    while (waitpid(monitor, status, 0) < 0) {
        if (errno == EINTR) continue;
        if (!error) error = errno;
        break;
    }
    if (!error && WIFEXITED(*status) && WEXITSTATUS(*status) == 126) error = EIO;
    return error;
}
#endif

#ifdef __linux__
/* FO_IO_STALL_TIMEOUT: seconds one process of a bounded command may stay in
   uninterruptible sleep (state D) before the command is stopped; 0 disables. */
static int io_stall_seconds(void) {
    const char *value = getenv("FO_IO_STALL_TIMEOUT");
    int seconds;

    if (!value || !value[0]) return 300;
    seconds = atoi(value);
    return seconds >= 0 ? seconds : 300;
}

static void read_small_file(const char *path, char *text, size_t size) {
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    ssize_t n = fd >= 0 ? read(fd, text, size - 1) : -1;

    if (fd >= 0) close(fd);
    if (n < 0) n = 0;
    text[n] = '\0';
    while (n > 0 && (text[n - 1] == '\n' || text[n - 1] == ' ')) text[--n] = '\0';
}

/* The first process of process group `group` in uninterruptible sleep. */
static pid_t blocked_group_member(pid_t group) {
    DIR *proc = opendir("/proc");
    struct dirent *entry;
    pid_t found = 0;

    if (!proc) return 0;
    while (found == 0 && (entry = readdir(proc)) != NULL) {
        char path[64], stat_text[512];
        const char *after_name;
        char state = 0;
        int parent = 0;
        long member_group = 0;

        if (entry->d_name[0] < '1' || entry->d_name[0] > '9') continue;
        snprintf(path, sizeof(path), "/proc/%.32s/stat", entry->d_name);
        read_small_file(path, stat_text, sizeof(stat_text));
        after_name = strrchr(stat_text, ')');
        if (!after_name || !after_name[1]) continue;
        if (sscanf(after_name + 2, "%c %d %ld", &state, &parent,
                   &member_group) != 3)
            continue;
        if (state == 'D' && member_group == (long)group)
            found = (pid_t)atol(entry->d_name);
    }
    closedir(proc);
    return found;
}

static void report_io_stall(const char *log_file, pid_t blocked, int seconds) {
    char path[64], name[64], wait_channel[128], directory[PATH_MAX];
    char message[PATH_MAX + 768];
    ssize_t n;
    int length;

    snprintf(path, sizeof(path), "/proc/%ld/comm", (long)blocked);
    read_small_file(path, name, sizeof(name));
    snprintf(path, sizeof(path), "/proc/%ld/wchan", (long)blocked);
    read_small_file(path, wait_channel, sizeof(wait_channel));
    snprintf(path, sizeof(path), "/proc/%ld/cwd", (long)blocked);
    n = readlink(path, directory, sizeof(directory) - 1);
    if (n < 0) n = 0;
    directory[n] = '\0';
    length = snprintf(message, sizeof(message),
        "fo: STALLED: %s (pid %ld) has been blocked in uninterruptible I/O for %ds "
        "(kernel wait %s, working directory %s). The file system it uses is not "
        "responding, so fo stops the command instead of waiting for its timeout; "
        "the blocked process may survive until that I/O returns. "
        "FO_IO_STALL_TIMEOUT sets this limit in seconds (0 disables it).\n",
        name[0] ? name : "?", (long)blocked, seconds,
        wait_channel[0] ? wait_channel : "?", directory[0] ? directory : "?");
    if (length > 0 && length < (int)sizeof(message))
        emit_heartbeat_text(log_file, message, (size_t)length);
}
#endif

#if defined(__linux__)
/* Start a command directly in its own process group, without a monitor
   process. The child dies with fo (PR_SET_PDEATHSIG), fo adopts the group's
   orphans as a subreaper, and kill_isolated_group drains them. */
static int spawn_direct(const char *cwd, char *const argv[], const char *log_file,
                        int append, char **child_env, pid_t *pid_out) {
    int errpipe[2];
    pid_t parent = getpid();
    int error = ensure_async_subreaper();
    if (error != 0) return error;
    if (pipe2(errpipe, O_CLOEXEC) != 0) return errno;
    pid_t pid = vfork();
    if (pid < 0) {
        error = errno;
        close(errpipe[0]);
        close(errpipe[1]);
        return error;
    }
    if (pid == 0) {
        int child_error = 0;
        (void)setpgid(0, 0);
        if (prctl(PR_SET_PDEATHSIG, SIGKILL, 0, 0, 0) != 0 || getppid() != parent)
            child_error = ESRCH;
        if (child_error == 0 && cwd && *cwd && chdir(cwd) != 0) child_error = errno;
        if (child_error == 0 && log_file && *log_file) {
            int fd = open(log_file, O_WRONLY | O_CREAT | O_CLOEXEC |
                          (append ? O_APPEND : O_TRUNC), 0666);
            if (fd < 0 || dup2(fd, STDOUT_FILENO) < 0 || dup2(fd, STDERR_FILENO) < 0)
                child_error = errno ? errno : EIO;
        }
        if (child_error == 0) {
            execvpe(argv[0], argv, child_env ? child_env : environ);
            child_error = errno;
        }
        (void)write(errpipe[1], &child_error, sizeof(child_error));
        _exit(127);
    }
    close(errpipe[1]);
    (void)setpgid(pid, pid);
    int child_error = 0;
    ssize_t n;
    do n = read(errpipe[0], &child_error, sizeof(child_error));
    while (n < 0 && errno == EINTR);
    close(errpipe[0]);
    if (n == (ssize_t)sizeof(child_error)) {
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {}
        return child_error ? child_error : EIO;
    }
    *pid_out = pid;
    return 0;
}
#endif

#if defined(__APPLE__)
/* Darwin has neither PR_SET_PDEATHSIG nor a subreaper. One guardian process
   per fo run replaces a monitor per command: fo registers each command's
   process group on a pipe, and when fo dies the pipe reaches end of file
   and the guardian kills every group still registered. */
#define FO_GUARDIAN_ARG "\037fo-lifeline-guardian-v1"
#define FO_GUARDIAN_FD 198
#include <pthread.h>
static pthread_mutex_t guardian_lock = PTHREAD_MUTEX_INITIALIZER;
static int guardian_fd = -1;

static void guardian_start(void) {
    char self[PATH_MAX];
    int fds[2];
    if (fo_c_self_executable(self, sizeof(self)) != 0) return;
    if (pipe(fds) != 0) return;
    (void)fcntl(fds[1], F_SETFD, FD_CLOEXEC);
    (void)fcntl(fds[1], F_SETNOSIGPIPE, 1);
    posix_spawn_file_actions_t actions;
    posix_spawnattr_t attrs;
    posix_spawn_file_actions_init(&actions);
    posix_spawn_file_actions_adddup2(&actions, fds[0], FO_GUARDIAN_FD);
    posix_spawnattr_init(&attrs);
    /* Its own group: a terminal interrupt must not take the guardian down. */
    posix_spawnattr_setflags(&attrs, POSIX_SPAWN_SETPGROUP);
    posix_spawnattr_setpgroup(&attrs, 0);
    char *argv[] = {self, FO_GUARDIAN_ARG, NULL};
    pid_t pid;
    if (posix_spawn(&pid, self, &actions, &attrs, argv, environ) == 0)
        guardian_fd = fds[1];
    else
        close(fds[1]);
    close(fds[0]);
    posix_spawn_file_actions_destroy(&actions);
    posix_spawnattr_destroy(&attrs);
}

static void guardian_register(pid_t group, int add) {
    char line[32];
    int n = snprintf(line, sizeof(line), "%c%ld\n", add ? '+' : '-', (long)group);
    pthread_mutex_lock(&guardian_lock);
    if (guardian_fd < 0 && add) guardian_start();
    if (guardian_fd >= 0) (void)write(guardian_fd, line, (size_t)n);
    pthread_mutex_unlock(&guardian_lock);
}

static int guardian_run(void) {
    pid_t groups[4096];
    size_t count = 0;
    char buffer[4096], line[64];
    size_t used = 0;
    signal(SIGHUP, SIG_IGN);
    signal(SIGINT, SIG_IGN);
    for (;;) {
        ssize_t n = read(FO_GUARDIAN_FD, buffer, sizeof(buffer));
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) break;
        for (ssize_t i = 0; i < n; i++) {
            if (buffer[i] != '\n') {
                if (used + 1 < sizeof(line)) line[used++] = buffer[i];
                continue;
            }
            line[used] = '\0';
            used = 0;
            pid_t group = (pid_t)strtol(line + 1, NULL, 10);
            if (group <= 1) continue;
            if (line[0] == '+' && count < sizeof(groups) / sizeof(groups[0])) {
                groups[count++] = group;
            } else if (line[0] == '-') {
                for (size_t k = 0; k < count; k++)
                    if (groups[k] == group) { groups[k] = groups[--count]; break; }
            }
        }
    }
    /* fo is gone: stop whatever it left running. */
    for (size_t k = 0; k < count; k++) (void)kill(-groups[k], SIGKILL);
    return 0;
}
#endif

static int run_argv_impl(const char *cwd, char *const argv[], const char *log_file,
                    int append, int jobs, int timeout_s, int heartbeat_s,
                    const char *env_extra, struct run_budget *budget,
                         pid_t *spawned) {
    pid_t pid;
    int status;
    int pid_fd = -1;
    int spawn_error;
    int isolated_group = 1, lifeline_monitor = 0;
    uint64_t target_start = 0;
    int report_fd = -1;
    int attrs_ready = 0;
    pid_t accounted_pid = 0;
    char **child_env = NULL;
    posix_spawn_file_actions_t actions;
    posix_spawnattr_t attrs;
    short attr_flags = POSIX_SPAWN_SETPGROUP;

    (void)jobs;
    if (has_text(env_extra)) {
        child_env = env_with_overrides(env_extra);
        if (!child_env) return 1;
    }

    spawn_error = posix_spawn_file_actions_init(&actions);
    if (spawn_error != 0) {
        free_env_copy(child_env);
        emit_spawn_error(log_file, "posix_spawn file-actions setup", spawn_error);
        return 1;
    }
    if (has_text(cwd)) {
        spawn_error = posix_spawn_file_actions_addchdir_np(&actions, cwd);
    }
    if (spawn_error == 0 && has_text(log_file)) {
        int flags = O_WRONLY | O_CREAT | (append ? O_APPEND : O_TRUNC);
        spawn_error = posix_spawn_file_actions_addopen(
            &actions, STDOUT_FILENO, log_file, flags, 0666);
        if (spawn_error == 0) {
            spawn_error = posix_spawn_file_actions_adddup2(
                &actions, STDOUT_FILENO, STDERR_FILENO);
        }
    }
    if (spawn_error != 0) {
        posix_spawn_file_actions_destroy(&actions);
        free_env_copy(child_env);
        emit_spawn_error(log_file, "posix_spawn file-action", spawn_error);
        return 1;
    }

    spawn_error = posix_spawnattr_init(&attrs);
    if (spawn_error == 0) attrs_ready = 1;
    if (spawn_error == 0) {
        spawn_error = posix_spawnattr_setflags(&attrs, attr_flags);
    }
    if (spawn_error == 0) {
        spawn_error = posix_spawnattr_setpgroup(&attrs, 0);
    }
    if (spawn_error == 0) {
        /* Linux needs no monitor process per command: the child dies with fo
           (PR_SET_PDEATHSIG) and fo adopts the group's orphans as a subreaper.
           Darwin uses one guardian per fo run (guardian_register). */
#if defined(__linux__)
        spawn_error = spawn_direct(cwd, argv, log_file, append, child_env, &pid);
#else
        spawn_error = posix_spawnp(&pid, argv[0], &actions, &attrs, argv,
                                   child_env ? child_env : environ);
#endif
    }
    /* A nested async job has a stricter inherited filter: its synchronous
       children stay in that job's group so its handle can cancel the tree. */
#ifdef __linux__
    if (spawn_error == EPERM && prctl(PR_GET_SECCOMP, 0, 0, 0, 0) == 2) {
        spawn_error = start_command_monitor(cwd, argv, log_file, append, 0,
                                            child_env, "/proc/self/exe", -1, -1, -1,
                                            &pid, &accounted_pid,
                                            &report_fd);
        if (spawn_error == 0) isolated_group = 0;
    }
#endif
    posix_spawn_file_actions_destroy(&actions);
    if (attrs_ready) posix_spawnattr_destroy(&attrs);
    free_env_copy(child_env);
    if (spawn_error != 0) {
        char operation[192];
        snprintf(operation, sizeof(operation), "posix_spawn of %.80s in %.80s",
                 argv[0] ? argv[0] : "(null)",
                 has_text(cwd) ? cwd : "(current directory)");
        emit_spawn_error(log_file, operation, spawn_error);
        return spawn_error == ENOENT ? 127 : 126;
    }
    if (accounted_pid == 0) accounted_pid = pid;
    *spawned = pid;
#if defined(__APPLE__)
    if (!lifeline_monitor) guardian_register(pid, 1);
#endif

#if defined(__linux__) && defined(SYS_pidfd_open)
    pid_fd = (int)syscall(SYS_pidfd_open, pid, 0);
#endif

    if (timeout_s > 0) {
        struct timespec start, deadline, next_heartbeat, cpu_check, now;
        struct timespec meter_check;
        int cpu_s = budget ? budget->cpu_s : 0;

        clock_gettime(CLOCK_MONOTONIC, &start);
        deadline = start;
        add_seconds(&deadline, timeout_s);
        next_heartbeat = deadline;
        if (heartbeat_s > 0) {
            next_heartbeat = start;
            add_seconds(&next_heartbeat, heartbeat_s);
        }
        /* The CPU budget is only consulted once the child has also been
           running for that long in wall time: a child cannot have used more
           CPU than that on one thread, and a multi-threaded one keeps the old
           wall-clock grace. Host load then never decides a timeout; only the
           wall-clock cap does, and it is meant to be generous. */
        if (cpu_s <= 0 || cpu_s >= timeout_s) cpu_s = 0;
        cpu_check = deadline;
        if (cpu_s > 0) {
            cpu_check = start;
            add_seconds(&cpu_check, cpu_s);
        }
        /* Sample early and then less often (2, 4, 8 ... ms), so a short
           test is still measured while it runs. */
        int meter_step_ms = 2;
        meter_check = start;
        add_milliseconds(&meter_check, meter_step_ms);
#ifdef __linux__
        /* A process blocked on a hung file system (a network or parallel
           file system, typically during a dependency clone) makes no
           progress and uses no CPU: report it long before the wall cap. */
        int stall_s = io_stall_seconds();
        struct timespec stall_check = deadline, stalled_since = start;
        pid_t stalled = 0;
        if (stall_s > 0 && stall_s < timeout_s) {
            stall_check = start;
            add_seconds(&stall_check, stall_s < 5 ? stall_s : 5);
        } else {
            stall_s = 0;
        }
#endif

        for (;;) {
            siginfo_t info;
            int waited;

            /* Peek without reaping, so the exited child's own CPU time can
               still be read; the rusage from wait4 would also count every
               process the test spawned and waited for (compilers, shells). */
            memset(&info, 0, sizeof(info));
            waited = waitid(P_PID, (id_t)pid, &info, WEXITED | WNOHANG | WNOWAIT);
            if (waited == 0 && info.si_pid == pid) {
                struct rusage usage;
                long long own = budget != NULL ? child_cpu_ms(accounted_pid) : -1;

                meter_sample(budget, accounted_pid);

                /* The leader's zombie keeps its private process-group ID
                   anchored while we terminate any background descendants.
                   The seccomp monitor owns cleanup when this group is shared. */
                int cleanup_error = isolated_group ? kill_isolated_group(pid) : 0;
                while (wait4(pid, &status, 0, &usage) < 0) {
                    if (errno == EINTR) continue;
                    if (pid_fd >= 0) close(pid_fd);
                    if (report_fd >= 0) close(report_fd);
                    return 1;
                }
                meter_finish(budget, &usage);
                if (budget != NULL) {
                    if (report_fd >= 0) {
                        long long reported[2];
                        if (read_exact(report_fd, reported,
                                       sizeof(reported)) == 0) {
                            own = reported[0];
                            if (reported[1] > budget->write_bytes)
                                budget->write_bytes = reported[1];
                        }
                    }
                    if (own < 0) {
                        own = (long long)usage.ru_utime.tv_sec * 1000LL +
                              (long long)usage.ru_utime.tv_usec / 1000LL;
                    }
                    budget->cpu_ms = own;
                }
                if (cleanup_error != 0) {
                    emit_spawn_error(log_file, "command group cleanup", cleanup_error);
                    if (pid_fd >= 0) close(pid_fd);
                    if (report_fd >= 0) close(report_fd);
                    return 126;
                }
                break;
            }
            if (waited < 0 && errno != EINTR) {
                if (pid_fd >= 0) close(pid_fd);
                if (report_fd >= 0) close(report_fd);
                return 1;
            }

            clock_gettime(CLOCK_MONOTONIC, &now);
            if (timespec_at_or_after(&now, &deadline)) {
                record_timeout(budget, 2, child_cpu_ms(accounted_pid), &start, &now);
                int cleanup_error = 0;
#if defined(__APPLE__) || defined(__linux__)
                if (lifeline_monitor)
                    cleanup_error = stop_lifeline_monitor(pid, accounted_pid,
                                                          target_start, &status);
                else
#endif
                    kill_group_and_reap(pid, &status, isolated_group);
                if (pid_fd >= 0) close(pid_fd);
                if (report_fd >= 0) close(report_fd);
                return cleanup_error == 0 ? 124 : 126;
            }
            if (budget != NULL && timespec_at_or_after(&now, &meter_check)) {
                meter_sample(budget, accounted_pid);
                if (budget->memory_limit_kb > 0 &&
                    budget->peak_rss_kb > budget->memory_limit_kb) {
                    record_timeout(budget, 4, child_cpu_ms(accounted_pid), &start, &now);
                    int cleanup_error = 0;
#if defined(__APPLE__) || defined(__linux__)
                    if (lifeline_monitor)
                        cleanup_error = stop_lifeline_monitor(pid, accounted_pid,
                                                              target_start, &status);
                    else
#endif
                        kill_group_and_reap(pid, &status, isolated_group);
                    if (pid_fd >= 0) close(pid_fd);
                    if (report_fd >= 0) close(report_fd);
                    return cleanup_error == 0 ? 124 : 126;
                }
                if (meter_step_ms < METER_POLL_MS) meter_step_ms *= 2;
                meter_check = now;
                add_milliseconds(&meter_check, meter_step_ms);
            }
            if (cpu_s > 0 && timespec_at_or_after(&now, &cpu_check)) {
                long long used = child_cpu_ms(accounted_pid);
                if (used < 0 || used >= (long long)cpu_s * 1000LL) {
                    record_timeout(budget, used < 0 ? 3 : 1, used, &start, &now);
                    int cleanup_error = 0;
#if defined(__APPLE__) || defined(__linux__)
                    if (lifeline_monitor)
                        cleanup_error = stop_lifeline_monitor(pid, accounted_pid,
                                                              target_start, &status);
                    else
#endif
                        kill_group_and_reap(pid, &status, isolated_group);
                    if (pid_fd >= 0) close(pid_fd);
                    if (report_fd >= 0) close(report_fd);
                    return cleanup_error == 0 ? 124 : 126;
                }
                cpu_check = now;
                add_milliseconds(&cpu_check, CPU_POLL_MS);
            }
#ifdef __linux__
            if (stall_s > 0 && timespec_at_or_after(&now, &stall_check)) {
                pid_t group = getpgid(accounted_pid);
                pid_t blocked = blocked_group_member(group > 0 ? group : pid);

                if (blocked == 0 || blocked != stalled) {
                    stalled = blocked;
                    stalled_since = now;
                } else if (now.tv_sec - stalled_since.tv_sec >= stall_s) {
                    report_io_stall(log_file, blocked, stall_s);
                    record_timeout(budget, 2, child_cpu_ms(accounted_pid), &start,
                                   &now);
                    int cleanup_error = 0;
                    if (lifeline_monitor)
                        cleanup_error = stop_lifeline_monitor(pid, accounted_pid,
                                                              target_start, &status);
                    else
                        kill_group_and_reap(pid, &status, isolated_group);
                    if (pid_fd >= 0) close(pid_fd);
                    if (report_fd >= 0) close(report_fd);
                    return cleanup_error == 0 ? 124 : 126;
                }
                stall_check = now;
                add_seconds(&stall_check, stall_s < 5 ? stall_s : 5);
            }
#endif
            if (heartbeat_s > 0 &&
                timespec_at_or_after(&now, &next_heartbeat)) {
                /* A truncated log is output the caller parses (ar t, compiler
                   probes), so progress goes to stderr only. */
                const char *progress_log = append ? log_file : NULL;
                if (budget != NULL && has_text(budget->slow_label)) {
                    char message[512];
                    int n = snprintf(message, sizeof(message),
                                     "fo: SLOW %.400s running for %lds\n",
                                     budget->slow_label,
                                     (long)(now.tv_sec - start.tv_sec));
                    if (n > 0 && n < (int)sizeof(message))
                        emit_heartbeat_text(progress_log, message, (size_t)n);
                } else {
                    emit_heartbeat(progress_log);
                }
                do {
                    add_seconds(&next_heartbeat, heartbeat_s);
                } while (timespec_at_or_after(&now, &next_heartbeat));
            }
            if (pid_fd >= 0) {
                struct pollfd child = {
                    .fd = pid_fd,
                    .events = POLLIN,
                    .revents = 0
                };
                int wait_ms = milliseconds_until(&now, &deadline);
                int poll_result;

                if (heartbeat_s > 0) {
                    int heartbeat_ms =
                        milliseconds_until(&now, &next_heartbeat);
                    if (heartbeat_ms < wait_ms) wait_ms = heartbeat_ms;
                }
                if (cpu_s > 0) {
                    int cpu_ms = milliseconds_until(&now, &cpu_check);
                    if (cpu_ms < wait_ms) wait_ms = cpu_ms;
                }
                if (budget != NULL) {
                    int meter_ms = milliseconds_until(&now, &meter_check);
                    if (meter_ms < wait_ms) wait_ms = meter_ms;
                }
#ifdef __linux__
                if (stall_s > 0) {
                    int stall_ms = milliseconds_until(&now, &stall_check);
                    if (stall_ms < wait_ms) wait_ms = stall_ms;
                }
#endif
                poll_result = poll(&child, 1, wait_ms);
                if (poll_result < 0 && errno == EINTR) continue;
                if (poll_result < 0) {
                    close(pid_fd);
                    if (report_fd >= 0) close(report_fd);
                    return 1;
                }
            } else {
                sleep_ms(1);
            }
        }
    } else {
        siginfo_t info;
        int waited;

        memset(&info, 0, sizeof(info));
        do {
            waited = waitid(P_PID, (id_t)pid, &info, WEXITED | WNOWAIT);
        } while (waited < 0 && errno == EINTR);
        if (waited < 0 || info.si_pid != pid) {
            if (report_fd >= 0) close(report_fd);
            return 1;
        }
        /* Keep the completed leader unreaped until its isolated children are
           gone, so the numeric group ID cannot be reused during cleanup. */
        int cleanup_error = isolated_group ? kill_isolated_group(pid) : 0;
        while (wait4(pid, &status, 0, NULL) < 0) {
            if (errno == EINTR) continue;
            if (report_fd >= 0) close(report_fd);
            return 1;
        }
        if (cleanup_error != 0) {
            emit_spawn_error(log_file, "command group cleanup", cleanup_error);
            if (pid_fd >= 0) close(pid_fd);
            if (report_fd >= 0) close(report_fd);
            return 126;
        }
    }
    if (pid_fd >= 0) close(pid_fd);
    if (report_fd >= 0) close(report_fd);
    if (WIFEXITED(status)) return WEXITSTATUS(status);
    if (WIFSIGNALED(status)) return 128 + WTERMSIG(status);
    return 1;
}

static int env_timeout(const char *var, int default_s) {
    const char *s = getenv(var);
    int v;
    if (!s || !s[0]) return default_s;
    v = atoi(s);
    return v > 0 ? v : default_s;
}

static int heartbeat_seconds(void) {
    const char *value = getenv("FO_HEARTBEAT_SECONDS");
    int seconds;

    if (heartbeats_suppressed) return 0;
    if (!value || !value[0]) return 10;
    seconds = atoi(value);
    return seconds >= 0 ? seconds : 10;
}

void fo_c_suppress_heartbeats(int suppress) {
    heartbeats_suppressed = suppress != 0;
}

#ifdef __linux__
/* CPUs a cgroup v2 quota allows (cpu.max of this cgroup and its ancestors),
 * or 0 without a quota. Containers limit CPUs this way rather than by
 * affinity, so the online count alone oversubscribes them. */
static long cgroup_cpu_quota(void) {
    char line[PATH_MAX], dir[PATH_MAX + 32], file[PATH_MAX + 48];
    long best = 0;
    FILE *f = fopen("/proc/self/cgroup", "r");
    if (!f) return 0;
    dir[0] = '\0';
    while (fgets(line, sizeof line, f)) {
        if (strncmp(line, "0::", 3) == 0) {
            line[strcspn(line, "\n")] = '\0';
            snprintf(dir, sizeof dir, "/sys/fs/cgroup%s", line + 3);
            break;
        }
    }
    fclose(f);
    if (!dir[0]) return 0;
    for (;;) {
        char quota[32];
        long long max, period;
        snprintf(file, sizeof file, "%s/cpu.max", dir);
        f = fopen(file, "r");
        if (f) {
            if (fscanf(f, "%31s %lld", quota, &period) == 2 && strcmp(quota, "max") != 0
                && period > 0) {
                max = atoll(quota);
                long cpus = (long)((max + period - 1) / period);
                if (cpus >= 1 && (best == 0 || cpus < best)) best = cpus;
            }
            fclose(f);
        }
        char *slash = strrchr(dir, '/');
        if (!slash || strcmp(dir, "/sys/fs/cgroup") == 0) break;
        *slash = '\0';
        if (strlen(dir) < strlen("/sys/fs/cgroup")) break;
    }
    return best;
}
#endif

void fo_c_detect_nproc(int *nproc) {
    long n = sysconf(_SC_NPROCESSORS_ONLN);
#ifdef __linux__
    cpu_set_t set;
    if (sched_getaffinity(0, sizeof set, &set) == 0 && CPU_COUNT(&set) > 0
        && CPU_COUNT(&set) < n)
        n = CPU_COUNT(&set);
    long quota = cgroup_cpu_quota();
    if (quota > 0 && quota < n) n = quota;
#endif
    if (n < 1) n = 1;
    *nproc = (int)n;
}

#if defined(__APPLE__)
/* /usr/bin/as and /usr/bin/ld are xcrun shims that locate the toolchain on
   every call; a build of 200 sources spends a fifth of its time there. Put
   the selected toolchain's own bin directory first in COMPILER_PATH, where
   the GCC driver looks for as and ld before PATH. PATH itself stays as the
   user set it: the toolchain directory also holds a cc without the SDK and
   an ar that would shadow the user's tools. */
static void configure_darwin_toolchain_path(void) {
    char developer[PATH_MAX], candidate[PATH_MAX], tool[PATH_MAX + 8];
    const char *selected = getenv("DEVELOPER_DIR");
    if (selected && *selected) {
        snprintf(developer, sizeof(developer), "%s", selected);
    } else {
        ssize_t n = readlink("/var/db/xcode_select_link", developer,
                             sizeof(developer) - 1);
        if (n <= 0) return;
        developer[n] = '\0';
    }
    const char *suffixes[] = {"/Toolchains/XcodeDefault.xctoolchain/usr/bin",
                              "/usr/bin"};
    for (size_t i = 0; i < 2; i++) {
        snprintf(candidate, sizeof(candidate), "%s%s", developer, suffixes[i]);
        snprintf(tool, sizeof(tool), "%s/as", candidate);
        if (access(tool, X_OK) != 0) continue;
        const char *path = getenv("COMPILER_PATH");
        if (path && strstr(path, candidate) == path) return;
        size_t length = strlen(candidate) + (path ? strlen(path) : 0) + 2;
        char *joined = malloc(length);
        if (!joined) return;
        snprintf(joined, length, "%s%s%s", candidate, path ? ":" : "", path ? path : "");
        setenv("COMPILER_PATH", joined, 1);
        free(joined);
        return;
    }
}
#endif

#if defined(__APPLE__)
static char *caller_compiler_path;
#endif

/* The toolchain of fo_c_configure_openmp for the build of `fo exec`, whose
   cache keys and build tree must be those of `fo build`. The program gets the
   caller's COMPILER_PATH back from fo_c_restore_toolchain. */
void fo_c_enter_toolchain(void) {
#if defined(__APPLE__)
    const char *path = getenv("COMPILER_PATH");
    free(caller_compiler_path);
    caller_compiler_path = path ? strdup(path) : NULL;
    configure_darwin_toolchain_path();
#endif
}

void fo_c_restore_toolchain(void) {
#if defined(__APPLE__)
    if (caller_compiler_path) setenv("COMPILER_PATH", caller_compiler_path, 1);
    else unsetenv("COMPILER_PATH");
#endif
}

void fo_c_configure_openmp(void) {
#if defined(__APPLE__)
    /* Called once before a build or test pipeline, like the policy below. */
    configure_darwin_toolchain_path();
#endif
    /* libgomp's default active wait burns a full worker team while fo waits
     * for compiler children.  Preserve an explicit user choice, but default
     * the build driver to sleeping workers before its first parallel region.
     * Target execution deliberately skips this hook in app/main.f90 so the
     * launched program keeps its own OpenMP/runtime policy. */
    if (getenv("OMP_WAIT_POLICY") == NULL) {
        setenv("OMP_WAIT_POLICY", "PASSIVE", 0);
    }
}

/* Publish a default into the environment that every test child inherits, but
   only when the user has not set the variable themselves: an explicit value
   in the shell is a request and outranks the driver's preference. This is how
   the parallel test team tells a conformance walker inside it to stop sharding
   (FFC_CONFORMANCE_JOBS=1): 24 tests each opening 16 compiler children is
   oversubscription, and the measured effect is that every one of them gets
   slower. */
void fo_c_setenv_default(const char *name, const char *value) {
    if (name == NULL || value == NULL) return;
    if (getenv(name) != NULL) return;
    setenv(name, value, 1);
}

/* Homebrew installs OpenBLAS and LAPACK keg-only, so their pkg-config files
   are outside pkg-config's default path and a `blas` dependency would not
   resolve without a hand-set PKG_CONFIG_PATH. Append the existing keg
   directories after anything the user set, so explicit choices still win. */
void fo_c_configure_pkg_config(void) {
    const char *prefixes[] = {getenv("HOMEBREW_PREFIX"), "/opt/homebrew", "/usr/local",
                              "/home/linuxbrew/.linuxbrew"};
    const char *kegs[] = {"openblas", "lapack"};
    const char *current = getenv("PKG_CONFIG_PATH");
    char value[16384], directory[PATH_MAX];
    struct stat st;
    size_t used;
    int changed = 0;

    snprintf(value, sizeof(value), "%s", current ? current : "");
    for (size_t i = 0; i < sizeof(prefixes) / sizeof(prefixes[0]); ++i) {
        if (prefixes[i] == NULL || prefixes[i][0] == '\0') continue;
        for (size_t k = 0; k < sizeof(kegs) / sizeof(kegs[0]); ++k) {
            if (snprintf(directory, sizeof(directory), "%s/opt/%s/lib/pkgconfig",
                         prefixes[i], kegs[k]) >= (int)sizeof(directory)) continue;
            if (stat(directory, &st) != 0 || !S_ISDIR(st.st_mode)) continue;
            /* Skip a directory already listed as a whole component. */
            size_t length = strlen(directory);
            const char *at = value;
            int listed = 0;
            while ((at = strstr(at, directory)) != NULL) {
                if ((at == value || at[-1] == ':') &&
                    (at[length] == '\0' || at[length] == ':')) { listed = 1; break; }
                at += length;
            }
            if (listed) continue;
            used = strlen(value);
            if (used + length + 2 > sizeof(value)) continue;
            if (used > 0) value[used++] = ':';
            memcpy(value + used, directory, length + 1);
            changed = 1;
        }
    }
    if (changed) setenv("PKG_CONFIG_PATH", value, 1);
}

/* Absolute path of the running fo image. Test children receive it as FO so
   they exercise this driver, not whichever fo PATH would find. */

static int run_argv(const char *cwd, char *const argv[], const char *log_file,
                    int append, int jobs, int timeout_s, int heartbeat_s,
                    const char *env_extra, struct run_budget *budget) {
    pid_t spawned = 0;
    int result = run_argv_impl(cwd, argv, log_file, append, jobs, timeout_s,
                               heartbeat_s, env_extra, budget, &spawned);
#if defined(__APPLE__)
    /* Every return path has reaped the group; the guardian must forget it
       before its number can be reused. */
    if (spawned > 0) guardian_register(spawned, 0);
#endif
    return result;
}

int fo_c_self_executable(char *out, int capacity) {
    char resolved[PATH_MAX];
    size_t length;
#if defined(__linux__)
    if (realpath("/proc/self/exe", resolved) == NULL) return -1;
#elif defined(__APPLE__)
    char raw[PATH_MAX];
    uint32_t raw_size = (uint32_t)sizeof(raw);
    if (_NSGetExecutablePath(raw, &raw_size) != 0) return -1;
    if (realpath(raw, resolved) == NULL) return -1;
#else
    return -1;
#endif
    length = strlen(resolved);
    if (out == NULL || capacity <= 0 || length >= (size_t)capacity) return -1;
    memcpy(out, resolved, length + 1);
    return 0;
}

/* Terminate with a status and no runtime banner: Fortran ERROR STOP prints
   "Error termination" and a backtrace, which buries the actual message. The
   Fortran side flushes its units first; exit() then runs the runtime's own
   cleanup. */
void fo_c_exit(int code) {
    fflush(NULL);
    exit(code);
}

void fo_c_getpid(int *pid_out) {
    *pid_out = (int)getpid();
}

void fo_c_getcwd(char *path, int path_len, int *exitcode) {
    if (path == NULL || path_len < 2) {
        *exitcode = EINVAL;
        return;
    }
    if (getcwd(path, (size_t)path_len) == NULL) {
        path[0] = '\0';
        *exitcode = errno;
        return;
    }
    *exitcode = 0;
}

/* Run a single executable with stdout/stderr redirected to log_file, enforcing
   a hard timeout. On timeout the whole process group is killed and 124 is
   returned (mirrors GNU timeout). Used for untrusted test binaries that may
   hang. */
void fo_c_run_logged(const char *cwd, const char *exe_path, const char *log_file,
                     int append, int timeout_s, const char *env_extra,
                     int *exitcode) {
    char *argv[2];

    if (!has_text(exe_path)) {
        *exitcode = 127;
        return;
    }
    argv[0] = (char *)exe_path;
    argv[1] = NULL;
    *exitcode = run_argv(has_text(cwd) ? cwd : NULL, argv, log_file, append, 0,
                         timeout_s, heartbeat_seconds(),
                         has_text(env_extra) ? env_extra : NULL, NULL);
}

/* Run an arbitrary command given as an argv vector, with no shell. args is a
   buffer of n_args NUL-terminated strings packed back-to-back (args_len bytes
   total); argv[0] is the program. This is the quote-proof, async-signal-safe
   path for compile/link invocations inside the OpenMP build loop: fork+execve
   with no /bin/sh, so quoting never breaks and libgomp is never corrupted. */
static void run_packed_argv(const char *cwd, const char *args, int args_len,
                            int n_args, const char *log_file, int append,
                            int timeout_s, int heartbeat_s,
                            const char *env_extra, struct run_budget *budget,
                            int *exitcode) {
    char **argv;
    const char *p;
    const char *end;
    int idx;

    if (n_args <= 0 || args == NULL) {
        *exitcode = 127;
        return;
    }
    argv = (char **)calloc((size_t)n_args + 1, sizeof(char *));
    if (argv == NULL) {
        *exitcode = 1;
        return;
    }
    p = args;
    end = args + args_len;
    idx = 0;
    while (idx < n_args && p < end) {
        argv[idx++] = (char *)p;
        p += strlen(p) + 1;
    }
    argv[idx] = NULL;
    *exitcode = run_argv(has_text(cwd) ? cwd : NULL, argv, log_file, append, 0,
                         timeout_s, heartbeat_s < 0 ? heartbeat_seconds() : heartbeat_s,
                         has_text(env_extra) ? env_extra : NULL, budget);
    free(argv);
}

void fo_c_run_argv_logged(const char *cwd, const char *args, int args_len,
                          int n_args, const char *log_file, int append,
                          int timeout_s, int heartbeat_s,
                          const char *env_extra, int *exitcode) {
    run_packed_argv(cwd, args, args_len, n_args, log_file, append, timeout_s,
                    heartbeat_s, env_extra, NULL, exitcode);
}

/* As fo_c_run_argv_logged, with a CPU-second budget below the wall-clock cap
   timeout_s. On a timeout (exit 124) timeout_kind reports which limit fired:
   1 CPU budget, 2 wall-clock cap, 3 budget reached where CPU time cannot be
   measured (the budget then acts as a wall clock). cpu_ms is -1 if unknown. */
void fo_c_run_argv_budget(const char *cwd, const char *args, int args_len,
                          int n_args, const char *log_file, int append,
                          int cpu_budget_s, int timeout_s, int heartbeat_s,
                          const char *env_extra, int *exitcode,
                          int *timeout_kind, long long *cpu_ms,
                          long long *wall_ms) {
    struct run_budget budget = {cpu_budget_s, 0, -1, 0, NULL, -1, -1,
                                next_memory_limit_kb};

    run_packed_argv(cwd, args, args_len, n_args, log_file, append, timeout_s,
                    heartbeat_s, env_extra, &budget, exitcode);
    last_peak_rss_kb = budget.peak_rss_kb;
    last_write_bytes = budget.write_bytes;
    *timeout_kind = budget.kind;
    *cpu_ms = budget.cpu_ms;
    *wall_ms = budget.wall_ms;
}

/* As fo_c_run_argv_budget, with a SLOW progress line "fo: SLOW <label>
   running for Ns" on standard error and in the log every slow_period_s
   seconds the child runs (#217). */
void fo_c_run_argv_slow(const char *cwd, const char *args, int args_len,
                        int n_args, const char *log_file, int append,
                        int cpu_budget_s, int timeout_s, int slow_period_s,
                        const char *slow_label, const char *env_extra,
                        int *exitcode, int *timeout_kind, long long *cpu_ms,
                        long long *wall_ms) {
    struct run_budget budget = {cpu_budget_s, 0, -1, 0, slow_label, -1, -1,
                                next_memory_limit_kb};

    run_packed_argv(cwd, args, args_len, n_args, log_file, append, timeout_s,
                    slow_period_s, env_extra, &budget, exitcode);
    last_peak_rss_kb = budget.peak_rss_kb;
    last_write_bytes = budget.write_bytes;
    *timeout_kind = budget.kind;
    *cpu_ms = budget.cpu_ms;
    *wall_ms = budget.wall_ms;
}

/* Linux's subreaper setting lets this owner reap orphaned grandchildren after
   their parent exits. It is process-wide, but waitpid below is always scoped
   to the session created for one async job. */
static int ensure_async_subreaper(void) {
#ifdef __linux__
    if (prctl(PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0) != 0) return errno;
#endif
    return 0;
}

/* Linux descendants may create native sessions. Owners track live members by
   birth identity and parent lineage for cancellation and stale recovery.
   Reject session/group changes through known compatibility ABIs and reject
   unknown architectures; strict fallback groups also deny native setpgid. */
#if defined(__linux__)
#if defined(FO_ASYNC_TEST_AARCH64) || defined(FO_ASYNC_TEST_ARM) || \
    defined(FO_ASYNC_TEST_X86_64) || defined(FO_ASYNC_TEST_UNSUPPORTED)
#define FO_ASYNC_TEST_SYNTHETIC_TARGET 1
#endif
#if defined(FO_ASYNC_TEST_UNSUPPORTED)
#define FO_ASYNC_AUDIT_ARCH 0
#elif defined(FO_ASYNC_TEST_AARCH64) || \
    (!defined(FO_ASYNC_TEST_SYNTHETIC_TARGET) && defined(__aarch64__))
#define FO_ASYNC_AUDIT_ARCH AUDIT_ARCH_AARCH64
#define FO_ASYNC_HAS_COMPAT_ABI 1
#define FO_ASYNC_COMPAT_AUDIT_ARCH AUDIT_ARCH_ARM
#define FO_ASYNC_COMPAT_SETSID 66
#define FO_ASYNC_COMPAT_SETPGID 57
#define FO_ASYNC_NATIVE_SETSID 157
#define FO_ASYNC_NATIVE_SETPGID 154
#define FO_ASYNC_NATIVE_MISMATCH_SKIP 6
#if defined(__aarch64__) && (__NR_setsid != 157 || __NR_setpgid != 154)
#error "AArch64 session syscall numbers differ from the containment filter"
#endif
#elif defined(FO_ASYNC_TEST_ARM) || \
    (!defined(FO_ASYNC_TEST_SYNTHETIC_TARGET) && defined(__arm__))
#define FO_ASYNC_AUDIT_ARCH AUDIT_ARCH_ARM
#define FO_ASYNC_NATIVE_SETSID 66
#define FO_ASYNC_NATIVE_SETPGID 57
#if defined(__arm__) && (__NR_setsid != 66 || __NR_setpgid != 57)
#error "ARM session syscall numbers differ from the containment filter"
#endif
#elif defined(FO_ASYNC_TEST_X86_64) || \
    (!defined(FO_ASYNC_TEST_SYNTHETIC_TARGET) && defined(__x86_64__))
#define FO_ASYNC_AUDIT_ARCH AUDIT_ARCH_X86_64
#define FO_ASYNC_HAS_COMPAT_ABI 1
#define FO_ASYNC_COMPAT_AUDIT_ARCH AUDIT_ARCH_I386
#define FO_ASYNC_COMPAT_SETSID 66
#define FO_ASYNC_COMPAT_SETPGID 57
#define FO_ASYNC_HAS_X32_ABI 1
#define FO_ASYNC_X32_SYSCALL_BIT 0x40000000U
#define FO_ASYNC_NATIVE_SETSID 112
#define FO_ASYNC_NATIVE_SETPGID 109
#define FO_ASYNC_NATIVE_MISMATCH_SKIP 13
#if defined(__x86_64__) && (__NR_setsid != 112 || __NR_setpgid != 109)
#error "x86-64 session syscall numbers differ from the containment filter"
#endif
#elif !defined(FO_ASYNC_TEST_SYNTHETIC_TARGET) && defined(__i386__)
#define FO_ASYNC_AUDIT_ARCH AUDIT_ARCH_I386
#else
#define FO_ASYNC_AUDIT_ARCH 0
#endif
#if FO_ASYNC_AUDIT_ARCH != 0 && !defined(FO_ASYNC_NATIVE_SETSID)
#define FO_ASYNC_NATIVE_SETSID __NR_setsid
#define FO_ASYNC_NATIVE_SETPGID __NR_setpgid
#endif
#ifndef FO_ASYNC_NATIVE_MISMATCH_SKIP
#define FO_ASYNC_NATIVE_MISMATCH_SKIP 7
#endif
#undef FO_ASYNC_TEST_SYNTHETIC_TARGET
#endif

#if defined(__linux__) && FO_ASYNC_AUDIT_ARCH != 0
static const struct sock_filter async_group_filter[] = {
        BPF_STMT(BPF_LD | BPF_W | BPF_ABS,
                 (unsigned int)offsetof(struct seccomp_data, arch)),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_AUDIT_ARCH, 0,
                 FO_ASYNC_NATIVE_MISMATCH_SKIP),
        BPF_STMT(BPF_LD | BPF_W | BPF_ABS,
                 (unsigned int)offsetof(struct seccomp_data, nr)),
#ifdef FO_ASYNC_HAS_X32_ABI
        BPF_JUMP(BPF_JMP | BPF_JSET | BPF_K,
                 FO_ASYNC_X32_SYSCALL_BIT, 5, 0),
#endif
        /* Native descendant sessions remain inside the birth-validated tree. */
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_NATIVE_SETSID, 0, 1),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_NATIVE_SETPGID, 0, 1),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW),
#ifdef FO_ASYNC_HAS_X32_ABI
        BPF_STMT(BPF_ALU | BPF_AND | BPF_K, ~FO_ASYNC_X32_SYSCALL_BIT),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_NATIVE_SETSID, 0, 1),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (EPERM & SECCOMP_RET_DATA)),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_NATIVE_SETPGID, 0, 1),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (EPERM & SECCOMP_RET_DATA)),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW),
#endif
#ifdef FO_ASYNC_HAS_COMPAT_ABI
        BPF_STMT(BPF_LD | BPF_W | BPF_ABS,
                 (unsigned int)offsetof(struct seccomp_data, arch)),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K,
                 FO_ASYNC_COMPAT_AUDIT_ARCH, 0, 6),
        BPF_STMT(BPF_LD | BPF_W | BPF_ABS,
                 (unsigned int)offsetof(struct seccomp_data, nr)),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_COMPAT_SETSID, 0, 1),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (EPERM & SECCOMP_RET_DATA)),
        BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, FO_ASYNC_COMPAT_SETPGID, 0, 1),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (EPERM & SECCOMP_RET_DATA)),
#endif
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ALLOW),
        BPF_STMT(BPF_RET | BPF_K, SECCOMP_RET_ERRNO | (EPERM & SECCOMP_RET_DATA))
};
#endif

static int install_async_group_containment(int strict_group) {
#if defined(__linux__) && FO_ASYNC_AUDIT_ARCH != 0
    struct sock_filter filter[sizeof(async_group_filter) /
                              sizeof(async_group_filter[0])];
    struct sock_fprog program = {
        (unsigned short)(sizeof(async_group_filter) / sizeof(async_group_filter[0])),
        filter
    };
    size_t i;
#if defined(SYS_pidfd_open) && defined(SYS_pidfd_send_signal)
    int fd = (int)syscall(SYS_pidfd_open, getpid(), 0);
    int probe_error;

    if (fd < 0) return errno;
    probe_error = (int)syscall(SYS_pidfd_send_signal, fd, 0, NULL, 0);
    if (probe_error != 0) probe_error = errno;
    close(fd);
    if (probe_error != 0) return probe_error;
#else
    return ENOTSUP;
#endif

    memcpy(filter, async_group_filter, sizeof(filter));
    if (strict_group) {
        for (i = 0; i + 1 < program.len; i++) {
            if (filter[i].code == (BPF_JMP | BPF_JEQ | BPF_K) &&
                filter[i].k == FO_ASYNC_NATIVE_SETPGID &&
                filter[i + 1].k == SECCOMP_RET_ALLOW) {
                filter[i + 1].k = SECCOMP_RET_ERRNO |
                                  (EPERM & SECCOMP_RET_DATA);
                break;
            }
        }
        if (i + 1 >= program.len) return EINVAL;
    }

    if (prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) != 0) return errno;
    if (prctl(PR_SET_SECCOMP, SECCOMP_MODE_FILTER, &program) != 0) return errno;
    return 0;
#else
#ifdef __APPLE__
    /* A fresh Darwin session is enumerable by SID. Keep rejecting the
       fallback process-group mode, which has no session-wide containment. */
    if (!strict_group) return 0;
#endif
    /* Without an inherited group-escape barrier, do not claim tree ownership. */
    (void)strict_group;
    return ENOTSUP;
#endif
}

static int read_exact(int fd, void *buffer, size_t size) {
    char *p = buffer;
    size_t used = 0;
    while (used < size) {
        ssize_t n = read(fd, p + used, size - used);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) return -1;
        used += (size_t)n;
    }
    return 0;
}

static int write_exact(int fd, const void *buffer, size_t size) {
    int e = fo_sys_write_all(fd, buffer, size);
    if (e == 0) return 0;
    errno = e;
    return -1;
}

static int process_identity_text(pid_t pid, char *out, size_t cap) {
    return fo_sys_identity_text(fo_sys_process_start(pid), out, cap);
}

static int parse_identity_text(const char *text, uint64_t *identity) {
    char *end;
    unsigned long long first;
#ifdef __APPLE__
    unsigned long long second;
#endif
    if (!has_text(text)) return EINVAL;
#ifdef __APPLE__
    first = strtoull(text, &end, 10);
    if (end == text || *end++ != '.' || strlen(end) != 6) return EINVAL;
    second = strtoull(end, &end, 10);
    if (*end != '\0' || second >= 1000000ULL ||
        first > (UINT64_MAX - second) / 1000000ULL) return EINVAL;
    *identity = (uint64_t)first * 1000000ULL + (uint64_t)second;
#else
    first = strtoull(text, &end, 10);
    if (end == text || *end != '\0') return EINVAL;
    *identity = (uint64_t)first;
#endif
    return *identity == 0 ? EINVAL : 0;
}

static int private_directory(const char *path, int create) {
    struct stat st;
    if (create && mkdir(path, 0700) != 0 && errno != EEXIST) return errno;
    if (lstat(path, &st) != 0) return errno;
    if (!S_ISDIR(st.st_mode) || S_ISLNK(st.st_mode) || st.st_uid != geteuid() ||
        (st.st_mode & 0077) != 0) return EPERM;
    return 0;
}

static int async_scope_owner(char *state_dir, size_t dircap, pid_t *owner_pid,
                             char *owner_start, size_t startcap) {
    const char *dir = getenv("FO_GREMLIN_PROCESS_SCOPE_DIR");
    const char *pid_text = getenv("FO_GREMLIN_PROCESS_SCOPE_PID");
    const char *start_text = getenv("FO_GREMLIN_PROCESS_SCOPE_START");
    char current[64], *end;
    long value;
    int e;

    if (!dir && !pid_text && !start_text) return ENOENT;
    if (!has_text(dir) || !has_text(pid_text) || !has_text(start_text)) return EINVAL;
    value = strtol(pid_text, &end, 10);
    if (end == pid_text || *end != '\0' || value <= 0 || value > INT_MAX)
        return EINVAL;
    if (strlen(dir) + 1 > dircap || strlen(start_text) + 1 > startcap)
        return ENAMETOOLONG;
    e = process_identity_text((pid_t)value, current, sizeof(current));
    if (e != 0 || strcmp(current, start_text) != 0) return ESTALE;
    e = private_directory(dir, 0);
    if (e != 0) return e;
    strcpy(state_dir, dir);
    strcpy(owner_start, start_text);
    *owner_pid = (pid_t)value;
    return 0;
}

static int async_owner_registry(const char *state_dir, pid_t owner_pid,
                                const char *owner_start, char *registry,
                                size_t cap, int create) {
    char base[PATH_MAX];
    int n, e;
    n = snprintf(base, sizeof(base), "%s/async-processes", state_dir);
    if (n < 0 || n >= (int)sizeof(base)) return ENAMETOOLONG;
    e = private_directory(base, create);
    if (e != 0) return e;
    n = snprintf(registry, cap, "%s/%ld-%s", base, (long)owner_pid,
                 owner_start);
    if (n < 0 || n >= (int)cap) return ENAMETOOLONG;
    return private_directory(registry, create);
}

static int async_member_record_equivalent(const char *existing,
                                         size_t existing_size,
                                         const char *requested,
                                         size_t requested_size);

static int async_record_matches(const char *path, const char *record,
                                size_t record_size, int member_record) {
    struct stat st;
    char current[512];
    size_t used = 0;
    int fd = open(path, O_RDONLY | O_CLOEXEC | O_NOFOLLOW);
    if (fd < 0) return errno;
    if (fstat(fd, &st) != 0) { int e = errno; close(fd); return e; }
    if (!S_ISREG(st.st_mode) || st.st_uid != geteuid() ||
        (st.st_mode & 0077) != 0 || st.st_size < 0 ||
        (size_t)st.st_size >= sizeof(current) ||
        record_size >= sizeof(current) ||
        (!member_record && (size_t)st.st_size != record_size)) {
        close(fd);
        return ESTALE;
    }
    while (used < (size_t)st.st_size) {
        ssize_t n = read(fd, current + used, (size_t)st.st_size - used);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) { int e = n < 0 ? errno : EIO; close(fd); return e; }
        used += (size_t)n;
    }
    if (close(fd) != 0) return errno;
    if (used == record_size && memcmp(current, record, record_size) == 0)
        return 0;
    if (member_record && async_member_record_equivalent(
            current, used, record, record_size)) return 0;
    return ESTALE;
}

static int async_publish_record(const char *registry, const char *path,
                                const char *stem, const char *record,
                                size_t record_size, int member_record) {
    char temporary[PATH_MAX];
    struct timespec ts;
    int e, n, fd, created = 0;
    if (clock_gettime(CLOCK_REALTIME, &ts) != 0) return errno;
    n = snprintf(temporary, sizeof(temporary), "%s/.%s.%ld.%lld.%09ld.tmp",
                 registry, stem, (long)getpid(), (long long)ts.tv_sec,
                 ts.tv_nsec);
    if (n < 0 || n >= (int)sizeof(temporary)) return ENAMETOOLONG;
    fd = open(temporary, O_CREAT | O_EXCL | O_WRONLY | O_CLOEXEC | O_NOFOLLOW,
              0600);
    if (fd < 0) return errno;
    e = write_exact(fd, record, record_size) == 0 ? 0 : errno;
    if (e == 0 && fsync(fd) != 0) e = errno;
    if (close(fd) != 0 && e == 0) e = errno;
    if (e == 0) {
        if (link(temporary, path) == 0) created = 1;
        else if (errno == EEXIST) e = async_record_matches(
            path, record, record_size, member_record);
        else e = errno;
    }
    if (unlink(temporary) != 0 && e == 0) e = errno;
    if (e != 0) return e;
    return created ? fo_sys_sync_dir(registry) : e;
}

static int register_async_session(struct async_process *item) {
    char state_dir[PATH_MAX], owner_start[64], registry[PATH_MAX];
    char child_start[64], path[PATH_MAX], record[256];
    pid_t owner_pid;
    uint64_t child_identity;
    int e, n;

    e = async_scope_owner(state_dir, sizeof(state_dir), &owner_pid,
                          owner_start, sizeof(owner_start));
    if (e == ENOENT) return 0;
    if (e != 0) return e;
    e = process_identity_text(item->pid, child_start, sizeof(child_start));
    if (e != 0 || parse_identity_text(child_start, &child_identity) != 0)
        return e != 0 ? e : EINVAL;
    if (child_identity != item->start_identity) return ESTALE;
    e = async_owner_registry(state_dir, owner_pid, owner_start, registry,
                             sizeof(registry), 1);
    if (e != 0) return e;
    n = snprintf(path, sizeof(path), "%s/%ld-%s.session", registry,
                 (long)item->pid, child_start);
    if (n < 0 || n >= (int)sizeof(path)) return ENAMETOOLONG;
    n = snprintf(record, sizeof(record), "%ld\n%s\n%ld\n%d\n%s\n",
                 (long)item->pid, child_start, (long)item->session,
                 item->owns_session, owner_start);
    if (n < 0 || n >= (int)sizeof(record)) return EOVERFLOW;
    e = async_publish_record(registry, path,
                             strrchr(path, '/') + 1, record, (size_t)n, 0);
    if (e != 0) {
        return e;
    }
    item->registry_path = strdup(path);
    if (item->registry_path == NULL) {
        unlink(path);
        return ENOMEM;
    }
    if (strlen(registry) + 1 > sizeof(item->registry_dir) ||
        strlen(owner_start) + 1 > sizeof(item->scope_owner_start)) {
        unlink(path);
        free(item->registry_path);
        item->registry_path = NULL;
        return ENAMETOOLONG;
    }
    strcpy(item->registry_dir, registry);
    strcpy(item->scope_owner_start, owner_start);
    strcpy(item->start_identity_text, child_start);
    return 0;
}

#if defined(__APPLE__) || defined(__linux__)
/* A long build spawns far more short-lived descendants than the member cap;
   an exited member has nothing left to signal or reap, so it frees its slot. */
static size_t prune_exited_members(struct async_process *item) {
    struct owned_process_identity **link = &item->members, *member;
    size_t kept = 0;
    while ((member = *link) != NULL) {
        char member_start[64], path[PATH_MAX];
        if (fo_sys_process_start(member->pid) == member->start) {
            kept++;
            link = &member->next;
            continue;
        }
        if (item->registry_dir[0] != '\0' &&
            fo_sys_identity_text(member->start, member_start,
                                 sizeof(member_start)) == 0 &&
            snprintf(path, sizeof(path), "%s/%ld-%s--member-%ld-%s.member",
                     item->registry_dir, (long)item->pid,
                     item->start_identity_text, (long)member->pid,
                     member_start) < (int)sizeof(path))
            (void)unlink(path);
        *link = member->next;
        free(member);
    }
    return kept;
}

static int register_async_descendants(struct async_process *item,
                                               int force) {
    struct owned_process_record *records = NULL;
    struct timespec now;
    size_t count = 0, i;
    int e;
    if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) return errno;
    if (!force && item->last_tree_scan.tv_sec != 0 &&
        (now.tv_sec - item->last_tree_scan.tv_sec) * 1000L +
        (now.tv_nsec - item->last_tree_scan.tv_nsec) / 1000000L < 100L)
        return 0;
    e = collect_owned_tree(item->pid, item->start_identity,
                                 item->session, item->owns_session, item->members,
                                 1, &records, &count);
    if (e != 0) return e;
    for (i = 0; i < count; i++) {
        char member_start[64], parent_start[64], path[PATH_MAX], record[512];
        int n;
        struct owned_process_identity *member;
        size_t member_count = 0;
        if (!records[i].owned || !records[i].alive ||
            records[i].pid == item->pid) continue;
        for (member = item->members; member != NULL; member = member->next) {
            if (member->pid == records[i].pid && member->start == records[i].start)
                break;
            member_count++;
        }
        if (member == NULL) {
            if (member_count == 4096) member_count = prune_exited_members(item);
            if (member_count == 4096) { e = EOVERFLOW; break; }
            member = calloc(1, sizeof(*member));
            if (member == NULL) { e = ENOMEM; break; }
            member->pid = records[i].pid;
            member->start = records[i].start;
            member->next = item->members;
            item->members = member;
        }
        if (item->registry_dir[0] == '\0') continue;
        e = fo_sys_identity_text(records[i].start, member_start,
                                        sizeof(member_start));
        if (e != 0) break;
        if (records[i].parent_start == 0) continue;
        e = fo_sys_identity_text(records[i].parent_start, parent_start,
                                        sizeof(parent_start));
        if (e != 0) break;
        n = snprintf(path, sizeof(path),
                     "%s/%ld-%s--member-%ld-%s.member",
                     item->registry_dir, (long)item->pid,
                     item->start_identity_text, (long)records[i].pid,
                     member_start);
        if (n < 0 || n >= (int)sizeof(path)) { e = ENAMETOOLONG; break; }
        n = snprintf(record, sizeof(record), "%ld\n%s\n%ld\n%s\n%ld\n%ld\n%s\n%s\n",
                     (long)item->pid, item->start_identity_text,
                     (long)records[i].pid, member_start,
                     (long)records[i].session, (long)records[i].parent,
                     parent_start, item->scope_owner_start);
        if (n < 0 || n >= (int)sizeof(record)) { e = EOVERFLOW; break; }
        e = async_publish_record(item->registry_dir, path,
                                 strrchr(path, '/') + 1, record, (size_t)n, 1);
        if (e != 0) break;
    }
    free(records);
    if (e == 0) item->last_tree_scan = now;
    return e;
}
#endif

static void unregister_async_session(struct async_process *item) {
    if (!item || !item->registry_path) return;
#if defined(__APPLE__) || defined(__linux__)
    if (item->registry_dir[0] != '\0') {
        DIR *directory = opendir(item->registry_dir);
        struct dirent *entry;
        char prefix[160];
        int n = snprintf(prefix, sizeof(prefix), "%ld-%s--member-",
                         (long)item->pid, item->start_identity_text);
        if (directory != NULL && n > 0 && n < (int)sizeof(prefix)) {
            while ((entry = readdir(directory)) != NULL) {
                if (strncmp(entry->d_name, prefix, (size_t)n) == 0) {
                    char path[PATH_MAX];
                    int m = snprintf(path, sizeof(path), "%s/%s",
                                     item->registry_dir, entry->d_name);
                    if (m > 0 && m < (int)sizeof(path)) (void)unlink(path);
                }
            }
            closedir(directory);
        } else if (directory != NULL) closedir(directory);
    }
#endif
    (void)unlink(item->registry_path);
    free(item->registry_path);
    item->registry_path = NULL;
}

struct recovery_session {
    pid_t pid;
    pid_t session;
    uint64_t identity;
    int owns_session;
    int is_member;
    pid_t root_pid;
    pid_t parent_pid;
    uint64_t root_identity;
    char root_start[64];
    char start[64];
    char path[PATH_MAX];
};

static int copy_line(char **cursor, char *out, size_t cap) {
    char *end = strchr(*cursor, '\n');
    size_t n;
    if (end == NULL) return EINVAL;
    n = (size_t)(end - *cursor);
    if (n == 0 || n >= cap) return EINVAL;
    memcpy(out, *cursor, n);
    out[n] = '\0';
    *cursor = end + 1;
    return 0;
}

static int parse_positive_pid(const char *text, pid_t *pid) {
    char *end;
    long value = strtol(text, &end, 10);
    if (end == text || *end != '\0' || value <= 0 || value > INT_MAX)
        return EINVAL;
    *pid = (pid_t)value;
    return 0;
}

static int async_member_record_fields_valid(char fields[8][64]) {
    pid_t root_pid, member_pid, session, parent_pid;
    uint64_t root_identity, identity, parent_identity;

    if (parse_positive_pid(fields[0], &root_pid) != 0 ||
        parse_identity_text(fields[1], &root_identity) != 0 ||
        parse_positive_pid(fields[2], &member_pid) != 0 ||
        parse_identity_text(fields[3], &identity) != 0 ||
        parse_positive_pid(fields[4], &session) != 0 ||
        parse_positive_pid(fields[5], &parent_pid) != 0 ||
        parse_identity_text(fields[6], &parent_identity) != 0 ||
        parse_identity_text(fields[7], &identity) != 0) return 0;
    return parent_pid != root_pid || parent_identity == root_identity;
}

static int async_member_record_equivalent(const char *existing,
                                         size_t existing_size,
                                         const char *requested,
                                         size_t requested_size) {
    char existing_buffer[512], requested_buffer[512];
    char existing_fields[8][64], requested_fields[8][64];
    char *cursor;

    if (existing_size == 0 || existing_size >= sizeof(existing_buffer) ||
        requested_size == 0 || requested_size >= sizeof(requested_buffer))
        return 0;
    memcpy(existing_buffer, existing, existing_size);
    existing_buffer[existing_size] = '\0';
    memcpy(requested_buffer, requested, requested_size);
    requested_buffer[requested_size] = '\0';
    cursor = existing_buffer;
    for (size_t i = 0; i < 8; i++) {
        if (copy_line(&cursor, existing_fields[i], sizeof(existing_fields[i])) != 0)
            return 0;
    }
    if (*cursor != '\0') return 0;
    cursor = requested_buffer;
    for (size_t i = 0; i < 8; i++) {
        if (copy_line(&cursor, requested_fields[i], sizeof(requested_fields[i])) != 0)
            return 0;
    }
    if (*cursor != '\0') return 0;
    for (size_t i = 0; i < 4; i++) {
        if (strcmp(existing_fields[i], requested_fields[i]) != 0) return 0;
    }
    if (strcmp(existing_fields[7], requested_fields[7]) != 0) return 0;
    return async_member_record_fields_valid(existing_fields) &&
           async_member_record_fields_valid(requested_fields);
}

static int read_recovery_session(const char *registry, const char *name,
                                 const char *owner_start,
                                 struct recovery_session *item) {
    char path[PATH_MAX], buffer[512], pid_text[32], session_text[32];
    char owns_session_text[8];
    char saved_start[64], saved_owner[64], file_name_start[64];
    struct stat st;
    char *cursor = buffer;
    const char *suffix = ".session";
    size_t name_len = strlen(name), suffix_len = strlen(suffix);
    int fd, e;
    ssize_t n;

    if (name_len <= suffix_len ||
        strcmp(name + name_len - suffix_len, suffix) != 0) return EINVAL;
    if (snprintf(path, sizeof(path), "%s/%s", registry, name) >=
        (int)sizeof(path)) return ENAMETOOLONG;
    fd = open(path, O_RDONLY | O_CLOEXEC | O_NOFOLLOW);
    if (fd < 0) return errno;
    if (fstat(fd, &st) != 0) { e = errno; close(fd); return e; }
    if (!S_ISREG(st.st_mode) || st.st_uid != geteuid() ||
        (st.st_mode & 0077) != 0) { close(fd); return EPERM; }
    do { n = read(fd, buffer, sizeof(buffer) - 1); } while (n < 0 && errno == EINTR);
    e = n < 0 ? errno : 0;
    if (close(fd) != 0 && e == 0) e = errno;
    if (e != 0) return e;
    if (n <= 0 || (size_t)n >= sizeof(buffer) - 1) return EOVERFLOW;
    buffer[n] = '\0';
    e = copy_line(&cursor, pid_text, sizeof(pid_text));
    if (e == 0) e = copy_line(&cursor, saved_start, sizeof(saved_start));
    if (e == 0) e = copy_line(&cursor, session_text, sizeof(session_text));
    if (e == 0) e = copy_line(&cursor, owns_session_text, sizeof(owns_session_text));
    if (e == 0) e = copy_line(&cursor, saved_owner, sizeof(saved_owner));
    if (e != 0 || *cursor != '\0') return e != 0 ? e : EINVAL;
    e = parse_positive_pid(pid_text, &item->pid);
    if (e != 0 || parse_identity_text(saved_start, &item->identity) != 0)
        return EINVAL;
    e = parse_positive_pid(session_text, &item->session);
    if (e != 0 || (strcmp(owns_session_text, "0") != 0 &&
                   strcmp(owns_session_text, "1") != 0) ||
        strcmp(saved_owner, owner_start) != 0) return EINVAL;
    item->owns_session = strcmp(owns_session_text, "1") == 0;
    if (item->owns_session && item->session != item->pid) return EINVAL;

    const char *dash = strchr(name, '-');
    if (dash == NULL || dash == name) return EINVAL;
    char name_pid[32];
    size_t pid_len = (size_t)(dash - name);
    if (pid_len >= sizeof(name_pid)) return EINVAL;
    memcpy(name_pid, name, pid_len);
    name_pid[pid_len] = '\0';
    pid_t filename_pid;
    if (parse_positive_pid(name_pid, &filename_pid) != 0 ||
        filename_pid != item->pid) return EINVAL;
    size_t start_len = name_len - suffix_len - pid_len - 1;
    if (start_len == 0 || start_len >= sizeof(file_name_start)) return EINVAL;
    memcpy(file_name_start, dash + 1, start_len);
    file_name_start[start_len] = '\0';
    if (strcmp(file_name_start, saved_start) != 0 ||
        parse_identity_text(file_name_start, &item->identity) != 0) return EINVAL;
    item->is_member = 0;
    item->root_pid = item->pid;
    item->root_identity = item->identity;
    strcpy(item->root_start, saved_start);
    strcpy(item->start, saved_start);
    strcpy(item->path, path);
    return 0;
}

#if defined(__APPLE__) || defined(__linux__)
static int read_recovery_member(const char *registry, const char *name,
                                const char *owner_start,
                                struct recovery_session *item) {
    char path[PATH_MAX], buffer[512], root_pid_text[32], root_start[64];
    char pid_text[32], start[64], session_text[32], parent_text[32];
    char parent_start[64], saved_owner[64], expected_name[256];
    char root_name[128];
    char *cursor = buffer;
    struct stat st;
    ssize_t n;
    int fd, e, expected_size;
    uint64_t parent_identity;

    if (snprintf(path, sizeof(path), "%s/%s", registry, name) >=
        (int)sizeof(path)) return ENAMETOOLONG;
    fd = open(path, O_RDONLY | O_CLOEXEC | O_NOFOLLOW);
    if (fd < 0) return errno;
    if (fstat(fd, &st) != 0) { e = errno; close(fd); return e; }
    if (!S_ISREG(st.st_mode) || st.st_uid != geteuid() ||
        (st.st_mode & 0077) != 0) { close(fd); return EPERM; }
    do { n = read(fd, buffer, sizeof(buffer) - 1); }
    while (n < 0 && errno == EINTR);
    e = n < 0 ? errno : 0;
    if (close(fd) != 0 && e == 0) e = errno;
    if (e != 0) return e;
    if (n <= 0 || (size_t)n >= sizeof(buffer) - 1) return EOVERFLOW;
    buffer[n] = '\0';
    e = copy_line(&cursor, root_pid_text, sizeof(root_pid_text));
    if (e == 0) e = copy_line(&cursor, root_start, sizeof(root_start));
    if (e == 0) e = copy_line(&cursor, pid_text, sizeof(pid_text));
    if (e == 0) e = copy_line(&cursor, start, sizeof(start));
    if (e == 0) e = copy_line(&cursor, session_text, sizeof(session_text));
    if (e == 0) e = copy_line(&cursor, parent_text, sizeof(parent_text));
    if (e == 0) e = copy_line(&cursor, parent_start, sizeof(parent_start));
    if (e == 0) e = copy_line(&cursor, saved_owner, sizeof(saved_owner));
    if (e != 0 || *cursor != '\0') return e != 0 ? e : EINVAL;
    if (parse_positive_pid(root_pid_text, &item->root_pid) != 0 ||
        parse_identity_text(root_start, &item->root_identity) != 0 ||
        parse_positive_pid(pid_text, &item->pid) != 0 ||
        parse_identity_text(start, &item->identity) != 0 ||
        parse_positive_pid(session_text, &item->session) != 0 ||
        parse_positive_pid(parent_text, &item->parent_pid) != 0 ||
        parse_identity_text(parent_start, &parent_identity) != 0 ||
        parent_identity == 0 || strcmp(saved_owner, owner_start) != 0 ||
        (item->parent_pid == item->root_pid && parent_identity != item->root_identity))
        return EINVAL;
    item->is_member = 1;
    item->owns_session = 0;
    strcpy(item->root_start, root_start);
    strcpy(item->start, start);
    strcpy(item->path, path);
    expected_size = snprintf(expected_name, sizeof(expected_name),
        "%ld-%s--member-%ld-%s.member", (long)item->root_pid,
        item->root_start, (long)item->pid, item->start);
    if (expected_size < 0 || expected_size >= (int)sizeof(expected_name) ||
        strcmp(expected_name, name) != 0) return EINVAL;
    expected_size = snprintf(root_name, sizeof(root_name), "%ld-%s.session",
                             (long)item->root_pid, item->root_start);
    if (expected_size < 0 || expected_size >= (int)sizeof(root_name))
        return ENAMETOOLONG;
    {
        struct recovery_session root = {0};
        e = read_recovery_session(registry, root_name, owner_start, &root);
        if (e != 0 || root.pid != item->root_pid ||
            root.identity != item->root_identity) return e != 0 ? e : ESTALE;
    }
    return 0;
}
#endif

/* Admission delegates only to a current descendant of the exact owned scope.
   Kernel ancestry is sufficient before reparenting; durable owned-member
   records retain the same relationship for reparented Darwin children. */
int fo_c_process_owned_by_scope(const char *state_dir, int owner_pid,
                                const char *owner_start) {
#if defined(__APPLE__) || defined(__linux__)
    uint64_t owner_identity, identity;
    pid_t current = getpid(), parent;
    char registry[PATH_MAX], start[64];
    int alive;
    if (owner_pid <= 0 || owner_pid == (int)getpid() ||
        parse_identity_text(owner_start, &owner_identity) != 0 ||
        !fo_gremlin_process_matches(owner_pid, owner_start)) return 0;
    for (int depth = 0; depth < 256 && current > 1; ++depth) {
        if (fo_sys_process_info(current, &parent, NULL, NULL, &identity,
                                  &alive) != 0 || !alive) break;
        if (current == (pid_t)owner_pid) return identity == owner_identity;
        if (parent == current) break;
        current = parent;
    }
    if (!has_text(state_dir) || strcmp(state_dir, "-") == 0 ||
        process_identity_text(getpid(), start, sizeof(start)) != 0 ||
        async_owner_registry(state_dir, (pid_t)owner_pid, owner_start,
                             registry, sizeof(registry), 0) != 0) return 0;
    DIR *directory = opendir(registry);
    if (!directory) return 0;
    struct dirent *entry;
    int owned = 0;
    while ((entry = readdir(directory)) != NULL) {
        struct recovery_session item = {0};
        size_t n = strlen(entry->d_name);
        int error = EINVAL;
        if (n > 7 && strcmp(entry->d_name + n - 7, ".member") == 0)
            error = read_recovery_member(registry, entry->d_name, owner_start, &item);
        else if (n > 8 && strcmp(entry->d_name + n - 8, ".session") == 0)
            error = read_recovery_session(registry, entry->d_name, owner_start, &item);
        if (error == 0 && item.pid == getpid() && strcmp(item.start, start) == 0) {
            owned = 1;
            break;
        }
    }
    closedir(directory);
    return owned && fo_gremlin_process_matches(owner_pid, owner_start);
#else
    (void)state_dir; (void)owner_pid; (void)owner_start;
    return 0;
#endif
}

static int recovery_session_count(const struct recovery_session *item) {
#if defined(__APPLE__) || defined(__linux__)
    int count = signal_owned_tree(item->pid, item->identity, item->session,
                                   item->owns_session, NULL, 0, 0);
    if (count == 0 && fo_sys_process_start(item->pid) == item->identity) {
        int status;
        pid_t got;
        do { got = waitpid(item->pid, &status, WNOHANG); }
        while (got < 0 && errno == EINTR);
    }
    return count;
#else
    errno = ENOTSUP;
    return -1;
#endif
}

static int signal_recovery_session(const struct recovery_session *item,
                                   int signal_number) {
#if defined(__APPLE__) || defined(__linux__)
    return signal_owned_tree(item->pid, item->identity, item->session,
                               item->owns_session, NULL, 0, signal_number) < 0 ? errno : 0;
#else
    return ENOTSUP;
#endif
}

#if defined(__APPLE__) || defined(__linux__)
static int capture_recovery_descendants(const char *registry,
                                        const char *owner_start,
                                        const struct recovery_session *items,
                                        size_t count) {
    for (size_t i = 0; i < count; ++i) {
        if (items[i].is_member) continue;
        struct async_process scope = {0};
        scope.pid = items[i].pid;
        scope.session = items[i].session;
        scope.owns_session = items[i].owns_session;
        scope.start_identity = items[i].identity;
        strcpy(scope.registry_dir, registry);
        strcpy(scope.scope_owner_start, owner_start);
        strcpy(scope.start_identity_text, items[i].start);
        int e = 0;
        for (size_t j = 0; j < count; ++j) {
            if (!items[j].is_member || items[j].root_pid != scope.pid ||
                items[j].root_identity != scope.start_identity) continue;
            struct owned_process_identity *member = calloc(1, sizeof(*member));
            if (!member) { e = ENOMEM; break; }
            member->pid = items[j].pid;
            member->start = items[j].identity;
            member->next = scope.members;
            scope.members = member;
        }
        if (!e) e = register_async_descendants(&scope, 1);
        while (scope.members) {
            struct owned_process_identity *next = scope.members->next;
            free(scope.members);
            scope.members = next;
        }
        if (e) return e;
    }
    return 0;
}
#endif

int fo_c_recover_async_scope(const char *state_dir, int owner_pid,
                             const char *owner_start) {
    char registry[PATH_MAX], current_owner[64];
    struct recovery_session *items = NULL;
    struct dirent *entry;
    DIR *directory = NULL;
    size_t count = 0, capacity = 0;
    int e, dirfd, captured = 0;
    struct timespec now, deadline;

    uint64_t parsed_owner;
    if (!has_text(state_dir) || owner_pid <= 0 ||
        parse_identity_text(owner_start, &parsed_owner) != 0) return EINVAL;
    e = process_identity_text((pid_t)owner_pid, current_owner,
                              sizeof(current_owner));
    if (e == 0 && strcmp(current_owner, owner_start) == 0 &&
        fo_gremlin_process_matches(owner_pid, owner_start)) return EBUSY;
    e = private_directory(state_dir, 0);
    if (e != 0) return e;
    e = async_owner_registry(state_dir, (pid_t)owner_pid, owner_start,
                             registry, sizeof(registry), 0);
    if (e == ENOENT) return 0;
    if (e != 0) return e;
read_registry:
    count = 0;
    e = 0;
    directory = opendir(registry);
    if (directory == NULL) return errno;
    while ((entry = readdir(directory)) != NULL) {
        struct stat st;
        char path[PATH_MAX];
        size_t name_len = strlen(entry->d_name);
        if (strcmp(entry->d_name, ".") == 0 || strcmp(entry->d_name, "..") == 0)
            continue;
        if (snprintf(path, sizeof(path), "%s/%s", registry,
                     entry->d_name) >= (int)sizeof(path)) { e = ENAMETOOLONG; break; }
        if (entry->d_name[0] == '.' && name_len > 4 &&
            strcmp(entry->d_name + name_len - 4, ".tmp") == 0) {
            /* A live descendant may rename or drop its staging file while
               this scan runs; a vanished entry needs no cleanup. */
            if (lstat(path, &st) != 0) {
                if (errno == ENOENT) continue;
                e = errno;
                break;
            }
            if (!S_ISREG(st.st_mode) || st.st_uid != geteuid()) {
                e = EPERM;
                break;
            }
            if (unlink(path) != 0 && errno != ENOENT) {
                e = errno;
                break;
            }
            continue;
        }
        if (count == 4096) { e = EOVERFLOW; break; }
        if (count == capacity) {
            size_t next_capacity = capacity == 0 ? 16 : capacity * 2;
            struct recovery_session *next = realloc(items,
                next_capacity * sizeof(*items));
            if (next == NULL) { e = ENOMEM; break; }
            items = next;
            capacity = next_capacity;
        }
        {
            size_t suffix_len = strlen(entry->d_name);
#if defined(__APPLE__) || defined(__linux__)
            if (suffix_len >= 7 &&
                strcmp(entry->d_name + suffix_len - 7, ".member") == 0)
                e = read_recovery_member(registry, entry->d_name, owner_start,
                                         &items[count]);
            else
#endif
                e = read_recovery_session(registry, entry->d_name, owner_start,
                                          &items[count]);
        }
        /* An entry removed after readdir belongs to a member that already
           finished; it leaves nothing to recover. */
        if (e == ENOENT) { e = 0; continue; }
        if (e != 0) break;
        /* So does a recorded member that has exited; without dropping it, a
           long build's records exceed the cap and the scope never drains. */
        if (items[count].is_member &&
            fo_sys_process_start(items[count].pid) != items[count].identity) {
            if (unlink(items[count].path) != 0 && errno != ENOENT) {
                e = errno;
                break;
            }
            continue;
        }
        count++;
    }
    if (closedir(directory) != 0 && e == 0) e = errno;
    directory = NULL;
    if (e != 0) { free(items); return e; }

#if defined(__APPLE__) || defined(__linux__)
    if (!captured) {
        /* TERM can remove a wrapper and reparent its isolated payload. Publish
           exact member births before signaling so drainage and retries retain
           ownership after the live ancestry edge disappears. */
        e = capture_recovery_descendants(registry, owner_start, items, count);
        if (e) { free(items); return e; }
        captured = 1;
        goto read_registry;
    }
#endif
    for (size_t i = 0; i < count; i++) {
        e = signal_recovery_session(&items[i], SIGTERM);
        if (e != 0) { free(items); return e; }
    }
    if (clock_gettime(CLOCK_MONOTONIC, &deadline) != 0) {
        free(items); return errno;
    }
    add_seconds(&deadline, 2);
    for (;;) {
        int remaining = 0;
        for (size_t i = 0; i < count; i++) {
            int live = recovery_session_count(&items[i]);
            if (live < 0) { e = errno; free(items); return e; }
            remaining += live > 0;
        }
        if (remaining == 0) break;
        if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) {
            e = errno; free(items); return e;
        }
        if (timespec_at_or_after(&now, &deadline)) break;
        sleep_ms(20);
    }
    for (size_t i = 0; i < count; i++) {
        int live = recovery_session_count(&items[i]);
        if (live < 0) { e = errno; free(items); return e; }
        if (live > 0) {
            e = signal_recovery_session(&items[i], SIGKILL);
            if (e != 0) { free(items); return e; }
        }
    }
    if (clock_gettime(CLOCK_MONOTONIC, &deadline) != 0) {
        free(items); return errno;
    }
    add_seconds(&deadline, 1);
    for (;;) {
        int remaining = 0;
        for (size_t i = 0; i < count; i++) {
            int live = recovery_session_count(&items[i]);
            if (live < 0) { e = errno; free(items); return e; }
            remaining += live > 0;
        }
        if (remaining == 0) break;
        if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) {
            e = errno; free(items); return e;
        }
        if (timespec_at_or_after(&now, &deadline)) {
            free(items);
            return ETIMEDOUT;
        }
        sleep_ms(10);
    }
    for (size_t i = 0; i < count; i++) {
        if (unlink(items[i].path) != 0 && errno != ENOENT) {
            e = errno; free(items); return e;
        }
    }
    free(items);
    dirfd = open(registry, O_RDONLY | O_CLOEXEC);
    if (dirfd >= 0) {
        if (fsync(dirfd) != 0) { e = errno; close(dirfd); return e; }
        close(dirfd);
    }
    if (rmdir(registry) != 0 && errno != ENOENT) return errno;
    return 0;
}

int fo_c_process_set_async_scope(const char *state_dir, int owner_pid,
                                 const char *owner_start) {
    char current[64];
    char pid_text[32];
    int e;
    if (!has_text(state_dir) || owner_pid != (int)getpid() ||
        !has_text(owner_start)) return EINVAL;
    e = process_identity_text((pid_t)owner_pid, current, sizeof(current));
    if (e != 0) return e;
    if (strcmp(current, owner_start) != 0) return ESTALE;
    e = private_directory(state_dir, 0);
    if (e != 0) return e;
    if (snprintf(pid_text, sizeof(pid_text), "%d", owner_pid) >=
        (int)sizeof(pid_text)) return EOVERFLOW;
    if (setenv("FO_GREMLIN_PROCESS_SCOPE_DIR", state_dir, 1) != 0 ||
        setenv("FO_GREMLIN_PROCESS_SCOPE_PID", pid_text, 1) != 0 ||
        setenv("FO_GREMLIN_PROCESS_SCOPE_START", owner_start, 1) != 0) {
        e = errno;
        unsetenv("FO_GREMLIN_PROCESS_SCOPE_DIR");
        unsetenv("FO_GREMLIN_PROCESS_SCOPE_PID");
        unsetenv("FO_GREMLIN_PROCESS_SCOPE_START");
        return e;
    }
    return 0;
}

struct saved_async_scope { char *values[3]; };
static const char *scope_environment[3] = {
    "FO_GREMLIN_PROCESS_SCOPE_DIR", "FO_GREMLIN_PROCESS_SCOPE_PID",
    "FO_GREMLIN_PROCESS_SCOPE_START"
};

int fo_c_process_pop_async_scope(void **token) {
    struct saved_async_scope *saved = *token;
    if (!saved) return 0;
    int error = 0;
    for (int i = 0; i < 3; ++i) {
        int e = saved->values[i] ? setenv(scope_environment[i], saved->values[i], 1)
                                : unsetenv(scope_environment[i]);
        if (e && !error) error = errno;
        free(saved->values[i]);
    }
    free(saved); *token = NULL;
    return error;
}

int fo_c_process_push_async_scope(const char *state_dir, void **token) {
    if (*token) return EBUSY;
    struct saved_async_scope *saved = calloc(1, sizeof(*saved));
    if (!saved) return ENOMEM;
    for (int i = 0; i < 3; ++i) {
        const char *value = getenv(scope_environment[i]);
        if (value && !(saved->values[i] = strdup(value))) {
            for (int j = 0; j < i; ++j) free(saved->values[j]);
            free(saved); return ENOMEM;
        }
    }
    char start[64];
    int e = process_identity_text(getpid(), start, sizeof(start));
    if (!e) e = fo_c_process_set_async_scope(state_dir, (int)getpid(), start);
    *token = saved;
    if (e) (void)fo_c_process_pop_async_scope(token);
    return e;
}

static int async_owner_exists(const struct async_process *item) {
#if defined(__APPLE__) || defined(__linux__)
    int count = signal_owned_tree(item->pid, item->start_identity, item->session,
                                   item->owns_session, item->members, 1, 0);
    return count < 0 ? -1 : count > 0;
#else
    errno = ENOTSUP;
    return -1;
#endif
}

static int signal_async_owner(const struct async_process *item, int signal_number) {
#if defined(__APPLE__) || defined(__linux__)
    return signal_owned_tree(item->pid, item->start_identity, item->session,
                               item->owns_session, item->members, 1,
                               signal_number) < 0 ? errno : 0;
#else
    return ENOTSUP;
#endif
}

static struct async_process *find_async_process(pid_t pid) {
    struct async_process *item;
    for (item = async_processes; item != NULL; item = item->next) {
        if (item->pid == pid) return item;
    }
    return NULL;
}

/* A subreaper may adopt an async owner after its launcher exits. Its durable
   session record keeps the exact birth identity, so reap that child when it
   exits even while its original async job is still running. */
static int reap_registered_scope_children(const struct async_process *item) {
#if defined(__APPLE__) || defined(__linux__)
    static const char suffix[] = ".session";
    DIR *directory;
    struct dirent *entry;
    int error = 0;

    if (item == NULL || item->registry_dir[0] == '\0' ||
        item->scope_owner_start[0] == '\0') return 0;
    directory = opendir(item->registry_dir);
    if (directory == NULL) return errno == ENOENT ? 0 : errno;
    while ((entry = readdir(directory)) != NULL) {
        struct recovery_session child = {0};
        pid_t parent = 0, got;
        uint64_t current_start = 0;
        size_t name_length = strlen(entry->d_name);
        int alive = 0;

        if (name_length <= sizeof(suffix) - 1 ||
            strcmp(entry->d_name + name_length - (sizeof(suffix) - 1),
                   suffix) != 0) continue;
        error = read_recovery_session(item->registry_dir, entry->d_name,
                                      item->scope_owner_start, &child);
        if (error == ENOENT) { error = 0; continue; }
        if (error != 0) break;
        if (child.pid == item->pid || find_async_process(child.pid) != NULL)
            continue;
        error = fo_sys_process_info(child.pid, &parent, NULL, NULL,
                                      &current_start, &alive);
        if (error == ESRCH || error == ENOENT) { error = 0; continue; }
        if (error != 0) break;
        if (current_start != child.identity || parent != getpid() || alive)
            continue;
        do {
            got = waitpid(child.pid, NULL, WNOHANG);
        } while (got < 0 && errno == EINTR);
        if (got < 0 && errno != ECHILD) { error = errno; break; }
    }
    if (closedir(directory) != 0 && error == 0) error = errno;
    return error;
#else
    (void)item;
    return 0;
#endif
}

#ifdef __linux__
static int pid_compare(const void *left, const void *right) {
    pid_t a = *(const pid_t *)left, b = *(const pid_t *)right;
    return (a > b) - (a < b);
}

/* Each task has its own children list; scan all of ours to avoid inspecting
   every host process on each idle tick without missing worker-owned children. */
static int own_child_pids(pid_t **pids_out, size_t *count_out) {
    DIR *tasks;
    struct dirent *entry;
    pid_t *pids = NULL;
    size_t used = 0, capacity = 0;
    int error = 0;

    *pids_out = NULL;
    *count_out = 0;
    tasks = opendir("/proc/self/task");
    if (tasks == NULL) return errno;
    for (;;) {
        char path[PATH_MAX];
        FILE *file;
        long child;

        errno = 0;
        entry = readdir(tasks);
        if (entry == NULL) { error = errno; break; }
        if (entry->d_name[0] < '0' || entry->d_name[0] > '9') continue;
        snprintf(path, sizeof(path), "/proc/self/task/%s/children",
                 entry->d_name);
        file = fopen(path, "r");
        if (file == NULL) {
            /* A listed task can exit before its list is opened. */
            if (errno == ENOENT || errno == ESRCH) continue;
            error = errno;
            break;
        }
        while (fscanf(file, "%ld", &child) == 1) {
            if (child <= 0 || child > INT_MAX) continue;
            if (used == capacity) {
                size_t next = capacity == 0 ? 32 : capacity * 2;
                if (next < capacity || next > SIZE_MAX / sizeof(*pids)) {
                    error = ENOMEM;
                    break;
                }
                pid_t *grown = realloc(pids, next * sizeof(*pids));
                if (grown == NULL) { error = ENOMEM; break; }
                pids = grown;
                capacity = next;
            }
            pids[used++] = (pid_t)child;
        }
        if (ferror(file) && error == 0) error = EIO;
        if (fclose(file) != 0 && error == 0) error = errno;
        if (error != 0) break;
    }
    if (closedir(tasks) != 0 && error == 0) error = errno;
    if (error != 0) { free(pids); return error; }
    if (used > 1) {
        qsort(pids, used, sizeof(*pids), pid_compare);
        size_t kept = 0;
        for (size_t i = 1; i < used; i++)
            if (pids[i] != pids[kept]) pids[++kept] = pids[i];
        used = kept + 1;
    }
    *pids_out = pids;
    *count_out = used;
    return 0;
}
#endif

/* The Gremlin owner is a Linux subreaper. A nested Fo process may exit before
   reaping a short-lived child; the adopted zombie then has no live launcher or
   async handle. Reap only direct, already-dead children outside this process's
   registered async leaders, whose exit status must remain available to poll. */
static int reap_adopted_scope_zombies(void) {
#ifdef __linux__
    pid_t *pids = NULL;
    size_t count = 0;
    int error;
    error = own_child_pids(&pids, &count);
    if (error != 0) return error;
    for (size_t i = 0; i < count; i++) {
        pid_t parent = 0, got;
        int alive = 1;
        if (find_async_process(pids[i]) != NULL) continue;
        error = fo_sys_process_info(pids[i], &parent, NULL, NULL,
                                      NULL, &alive);
        /* Only a child gone since the inventory is a benign race. */
        if (error == ENOENT || error == ESRCH) { error = 0; continue; }
        if (error != 0) break;
        if (parent != getpid() || alive) continue;
        do { got = waitpid(pids[i], NULL, WNOHANG); }
        while (got < 0 && errno == EINTR);
        if (got < 0 && errno != ECHILD) { error = errno; break; }
    }
    free(pids);
    return error;
#else
    return 0;
#endif
}

/* Every async job runs in a session of its own, and starting one makes this
   process a Linux subreaper, so descendants a job leaves behind are adopted
   here. Collect those that exited: direct children outside this process's own
   session that are not a registered job leader. Children this process starts
   synchronously stay in its session and are left to the call that waits for
   them. Rate-limited, as every job poll calls it. */
static void reap_adopted_job_orphans(void) {
#ifdef __linux__
    static struct timespec last;
    struct timespec now;
    pid_t *pids = NULL, own_session;
    size_t count = 0;
    int subreaper = 0;

    clock_gettime(CLOCK_MONOTONIC, &now);
    if ((last.tv_sec != 0 || last.tv_nsec != 0) &&
        (now.tv_sec - last.tv_sec) * 1000L +
            (now.tv_nsec - last.tv_nsec) / 1000000L < 200L) return;
    last = now;
    if (prctl(PR_GET_CHILD_SUBREAPER, &subreaper) != 0 || !subreaper) return;
    if (own_child_pids(&pids, &count) != 0) return;
    own_session = getsid(0);
    for (size_t i = 0; i < count; i++) {
        pid_t parent = 0, session, got;
        int alive = 1;
        if (find_async_process(pids[i]) != NULL) continue;
        if (fo_sys_process_info(pids[i], &parent, NULL, NULL, NULL, &alive) != 0)
            continue;
        if (parent != getpid() || alive) continue;
        session = getsid(pids[i]);
        if (session < 0 || session == own_session) continue;
        do { got = waitpid(pids[i], NULL, WNOHANG); }
        while (got < 0 && errno == EINTR);
    }
    free(pids);
#endif
}

static int reap_current_owner_scope_zombies(int reject_other_owner) {
    char state_dir[PATH_MAX], owner_start[64];
    pid_t owner_pid = 0;
    int error = async_scope_owner(state_dir, sizeof(state_dir), &owner_pid,
                                  owner_start, sizeof(owner_start));
    if (error != 0) return error;
    if (owner_pid != getpid()) return reject_other_owner ? ESTALE : 0;
#ifdef __linux__
    {
        int subreaper = 0;
        if (prctl(PR_GET_CHILD_SUBREAPER, &subreaper) != 0) return errno;
        if (!subreaper) return 0;
    }
#endif
    return reap_adopted_scope_zombies();
}

int fo_c_reap_adopted_scope_zombies(void) {
    return reap_current_owner_scope_zombies(1);
}

static void forget_async_process(struct async_process *item) {
    struct async_process **link = &async_processes;
    while (*link != NULL) {
        if (*link == item) {
            struct owned_process_identity *member = item->members;
            *link = item->next;
            while (member != NULL) {
                struct owned_process_identity *next = member->next;
                free(member);
                member = next;
            }
            free(item->registry_path);
            free(item);
            return;
        }
        link = &(*link)->next;
    }
}

static int async_identity_matches(const struct async_process *item) {
    pid_t group = getpgid(item->pid);
    if (group >= 0) {
        uint64_t current;
        if ((item->owns_group && group != item->pid) ||
            getsid(item->pid) != item->session) return 0;
        current = fo_sys_process_start(item->pid);
        if (item->start_identity != 0 && current != item->start_identity) return 0;
        return 1;
    }
    /* A dead leader can leave ordinary descendants in its original group. */
    return errno == ESRCH && async_owner_exists(item) != 0;
}

static int observe_async_leader(struct async_process *item) {
    int status;
    pid_t got;

    if (item->leader_done) return 0;
    do {
        got = waitpid(item->pid, &status, WNOHANG);
    } while (got < 0 && errno == EINTR);
    if (got == 0) return 0;
    if (got < 0) {
        if (errno != ECHILD) return errno;
        item->exitcode = ESRCH;
    } else if (WIFEXITED(status)) {
        item->exitcode = WEXITSTATUS(status);
    } else if (WIFSIGNALED(status)) {
        item->exitcode = 128 + WTERMSIG(status);
    } else {
        item->exitcode = 1;
    }
    item->leader_done = 1;
    return 0;
}

/* Reap our exact child before asking the live-process API to prove its PID.
   Darwin removes exited children from libproc's session scan immediately, but
   waitpid still holds their exact identity and exit status until we reap them. */
static int verify_or_reap_async_leader(struct async_process *item) {
    int error;
#if defined(__APPLE__) || defined(__linux__)
    siginfo_t info;
    int force = 0;
    if (!item->leader_done) {
        memset(&info, 0, sizeof(info));
        if (waitid(P_PID, (id_t)item->pid, &info,
                    WEXITED | WNOHANG | WNOWAIT) == 0)
            force = info.si_pid == item->pid;
        else if (errno != ECHILD) return errno;
    }
    /* Capture exact descendants before reaping the last leader identity. */
    error = register_async_descendants(item, force);
    if (error != 0) return error;
#endif
    error = reap_registered_scope_children(item);
    if (error != 0) return error;
    if (item->registry_dir[0] != '\0') {
        error = reap_current_owner_scope_zombies(0);
        if (error != 0) return error;
    }
    error = observe_async_leader(item);
    if (error != 0) return error;
    if (!item->leader_done && !async_identity_matches(item)) {
        error = observe_async_leader(item);
        if (error != 0) return error;
        if (!item->leader_done) return ESRCH;
    }
    return 0;
}

static int reap_owned_members(const struct async_process *item) {
    const struct owned_process_identity *member;
    int pending = 0;
    for (member = item->members; member != NULL; member = member->next) {
        if (fo_sys_process_start(member->pid) == member->start) {
            (void)waitpid(member->pid, NULL, WNOHANG);
            if (fo_sys_process_start(member->pid) == member->start) pending++;
        }
    }
    return pending;
}

/* A killed parent can turn its children into zombies after the first reap
   sweep. The async leader can exit between its last poll and the live-process
   scan too. Keep observing it and sweeping captured identities before
   reporting successful cancellation. */
static int finish_async_reaps(struct async_process *item) {
    struct timespec now, deadline;
    if (clock_gettime(CLOCK_MONOTONIC, &deadline) != 0) return errno;
    add_seconds(&deadline, 1);
    for (;;) {
        int error = observe_async_leader(item);
        int pending = reap_owned_members(item);
        if (error != 0) return error;
        if (item->leader_done && pending == 0) return 0;
        if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) return errno;
        if (timespec_at_or_after(&now, &deadline)) return ETIMEDOUT;
        sleep_ms(10);
    }
}

static int terminate_async_group(struct async_process *item) {
    struct timespec now, deadline;
    int error, exists;

    error = verify_or_reap_async_leader(item);
    if (error != 0) return error;
#if defined(__APPLE__) || defined(__linux__)
    error = register_async_descendants(item, 1);
    if (error != 0) return error;
#endif
    exists = async_owner_exists(item);
    if (exists < 0) return errno;
    if (!exists) return finish_async_reaps(item);
    error = signal_async_owner(item, SIGTERM);
    if (error != 0) return error;
    clock_gettime(CLOCK_MONOTONIC, &deadline);
    add_seconds(&deadline, 2);
    for (;;) {
        error = observe_async_leader(item);
        if (error != 0) return error;
        if (item->leader_done) {
            (void)reap_owned_members(item);
        }
        exists = async_owner_exists(item);
        if (exists < 0) return errno;
        if (!exists) return finish_async_reaps(item);
        clock_gettime(CLOCK_MONOTONIC, &now);
        if (timespec_at_or_after(&now, &deadline)) break;
        sleep_ms(25);
    }

    exists = async_owner_exists(item);
    if (exists < 0) return errno;
    if (exists) {
        error = signal_async_owner(item, SIGKILL);
        if (error != 0) return error;
    }
    clock_gettime(CLOCK_MONOTONIC, &deadline);
    add_seconds(&deadline, 1);
    for (;;) {
        error = observe_async_leader(item);
        if (error != 0) return error;
        if (item->leader_done) {
            (void)reap_owned_members(item);
        }
        exists = async_owner_exists(item);
        if (exists < 0) return errno;
        if (!exists) return finish_async_reaps(item);
        clock_gettime(CLOCK_MONOTONIC, &now);
        if (timespec_at_or_after(&now, &deadline)) return ETIMEDOUT;
        sleep_ms(10);
    }
}

static void start_argv_session(const char *cwd, const char *args, int args_len,
                               int n_args, const char *log_file,
                               const char *env_extra, int *pid_out,
                               int *exitcode) {
    char **argv = NULL;
    char **child_env = NULL;
    char **monitor_argv = NULL;
    const char *p, *end;
    int index, ready_pipe[2], gate_pipe[2], child_error = 0, reaper_error;
    int containment_status, monitor_mode = 0;
    pid_t pid;
    uint64_t identity;
    struct async_process *item;

    *pid_out = 0;
    *exitcode = 0;
    if (n_args <= 0 || args == NULL || args_len <= 0 || !has_text(log_file)) {
        *exitcode = EINVAL;
        return;
    }
    argv = calloc((size_t)n_args + 1, sizeof(char *));
    if (argv == NULL) {
        *exitcode = ENOMEM;
        return;
    }
    p = args;
    end = args + args_len;
    for (index = 0; index < n_args && p < end; index++) {
        size_t remaining = (size_t)(end - p);
        size_t token_len = strnlen(p, remaining);
        if (token_len == remaining) break;
        argv[index] = (char *)p;
        p += token_len + 1;
    }
    if (index != n_args) {
        free(argv);
        *exitcode = EINVAL;
        return;
    }
    containment_status = fo_c_process_containment_required();
    if (containment_status < 0) {
        free(argv);
        *exitcode = EIO;
        return;
    }
    monitor_mode = containment_status > 0;
    if (monitor_mode) {
#ifdef __linux__
        /* The async handle remains the gated child PID. After publication it
           execs the existing fresh monitor, which owns only this command's
           descendants while borrowing the caller's process group. */
        monitor_argv = calloc((size_t)n_args + 6, sizeof(char *));
        if (monitor_argv == NULL) {
            free(argv);
            *exitcode = ENOMEM;
            return;
        }
        monitor_argv[0] = "/proc/self/exe";
        monitor_argv[1] = FO_MONITOR_ARG;
        monitor_argv[2] = "";
        monitor_argv[3] = "";
        monitor_argv[4] = "0";
        for (index = 0; index < n_args; index++)
            monitor_argv[index + 5] = argv[index];
#else
        free(argv);
        *exitcode = ENOTSUP;
        return;
#endif
    }
    if (has_text(env_extra)) {
        child_env = env_with_overrides(env_extra);
        if (child_env == NULL) {
            free(monitor_argv);
            free(argv);
            *exitcode = errno != 0 ? errno : ENOMEM;
            return;
        }
    }
    reaper_error = ensure_async_subreaper();
    if (reaper_error != 0) {
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = reaper_error;
        return;
    }
    if (pipe(ready_pipe) != 0) {
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = errno;
        return;
    }
    if (pipe(gate_pipe) != 0) {
        *exitcode = errno;
        close(ready_pipe[0]);
        close(ready_pipe[1]);
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        return;
    }
    pid = fork();
    if (pid < 0) {
        *exitcode = errno;
        close(ready_pipe[0]); close(ready_pipe[1]);
        close(gate_pipe[0]); close(gate_pipe[1]);
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        return;
    }
    if (pid == 0) {
        int fd, release, nested = 0;
        close(ready_pipe[0]);
        close(gate_pipe[1]);
        if (!monitor_mode && setsid() < 0) {
            /* The inherited owner filter keeps this child in its session.
               A fresh process group gives the nested job its own handle. */
            if (errno != EPERM || setpgid(0, 0) != 0) child_error = errno;
            else nested = 1;
        }
        if (!monitor_mode && child_error == 0 && nested)
            child_error = ensure_async_subreaper();
        if (!monitor_mode && child_error == 0)
            child_error = install_async_group_containment(nested);
        if (child_error == 0 && has_text(cwd) && chdir(cwd) != 0) {
            child_error = errno;
        }
        if (child_error == 0 && has_text(log_file)) {
            fd = open(log_file, O_WRONLY | O_CREAT | O_TRUNC, 0666);
            if (fd < 0) child_error = errno;
            else {
                if (dup2(fd, STDOUT_FILENO) < 0 ||
                    dup2(fd, STDERR_FILENO) < 0) child_error = errno;
                close(fd);
            }
        }
        if (write_exact(ready_pipe[1], &child_error, sizeof(child_error)) != 0) {
            _exit(126);
        }
        close(ready_pipe[1]);
        if (child_error != 0) _exit(126);
        if (read_exact(gate_pipe[0], &release, sizeof(release)) != 0) _exit(126);
        close(gate_pipe[0]);
        if (child_env != NULL) environ = child_env;
        if (monitor_mode) {
#ifdef __linux__
            fd = open("/dev/null", O_WRONLY | O_CLOEXEC);
            if (fd < 0) _exit(126);
            if (fd == FO_MONITOR_FD) {
                int moved = fcntl(fd, F_DUPFD_CLOEXEC, FO_MONITOR_FD + 1);
                if (moved < 0) _exit(126);
                close(fd);
                fd = moved;
            }
            if (dup2(fd, FO_MONITOR_FD) < 0) _exit(126);
            close(fd);
            execv("/proc/self/exe", monitor_argv);
#endif
            _exit(errno == ENOENT ? 127 : 126);
        }
        execvp(argv[0], argv);
        _exit(errno == ENOENT ? 127 : 126);
    }

    close(ready_pipe[1]);
    close(gate_pipe[0]);
    if (read_exact(ready_pipe[0], &child_error, sizeof(child_error)) != 0 ||
        child_error != 0) {
        close(ready_pipe[0]); close(gate_pipe[1]);
        (void)kill(pid, SIGKILL);
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
        }
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = child_error != 0 ? child_error : EIO;
        return;
    }
    close(ready_pipe[0]);
    identity = fo_sys_process_start(pid);
#if defined(__linux__) || defined(__APPLE__)
    if (identity == 0) {
        close(gate_pipe[1]);
        (void)kill(pid, SIGKILL);
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
        }
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = EIO;
        return;
    }
#endif
    if ((!monitor_mode && getpgid(pid) != pid) || getsid(pid) <= 0) {
        close(gate_pipe[1]);
        (void)kill(pid, SIGKILL);
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
        }
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = EIO;
        return;
    }
    item = calloc(1, sizeof(*item));
    if (item == NULL) {
        close(gate_pipe[1]);
        (void)kill(pid, SIGKILL);
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
        }
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = ENOMEM;
        return;
    }
    item->pid = pid;
    item->session = getsid(pid);
    item->owns_session = item->session == pid;
    item->owns_group = !monitor_mode;
    item->start_identity = identity;
    item->next = async_processes;
    async_processes = item;
    reaper_error = register_async_session(item);
    if (reaper_error != 0) {
        close(gate_pipe[1]);
        forget_async_process(item);
        (void)kill(pid, SIGKILL);
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
        }
        free_env_copy(child_env);
        free(monitor_argv);
        free(argv);
        *exitcode = reaper_error;
        return;
    }
    {
        int release = 1;
        if (write_exact(gate_pipe[1], &release, sizeof(release)) != 0) {
            close(gate_pipe[1]);
            unregister_async_session(item);
            forget_async_process(item);
            (void)kill(pid, SIGKILL);
            while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
            }
            free_env_copy(child_env);
            free(monitor_argv);
            free(argv);
            *exitcode = EIO;
            return;
        }
    }
    close(gate_pipe[1]);
    free_env_copy(child_env);
    free(monitor_argv);
    free(argv);
    *pid_out = (int)pid;
}

void fo_c_start_argv_logged(const char *cwd, const char *args, int args_len,
                            int n_args, const char *log_file,
                            const char *env_extra, int *pid_out, int *exitcode) {
    start_argv_session(cwd, args, args_len, n_args, log_file, env_extra,
                       pid_out, exitcode);
}

void fo_c_poll_pid(int pid, int *done, int *exitcode) {
    struct async_process *item;
    int error;

    *done = 0;
    *exitcode = 0;
    reap_adopted_job_orphans();
    item = pid > 0 ? find_async_process((pid_t)pid) : NULL;
    if (item == NULL) {
        *done = 1;
        *exitcode = ESRCH;
        return;
    }
    error = verify_or_reap_async_leader(item);
    if (error != 0) {
        *exitcode = error;
        /* Retain exact ownership so the caller can retry or cancel safely. */
        return;
    }
    if (!item->leader_done) return;
    error = terminate_async_group(item);
    if (error != 0) {
        *exitcode = error;
        return;
    }
    unregister_async_session(item);
    *done = 1;
    *exitcode = item->exitcode;
    forget_async_process(item);
}

void fo_c_cancel_pid(int pid, int *exitcode) {
    struct async_process *item;
    int error;

    *exitcode = 0;
    item = pid > 0 ? find_async_process((pid_t)pid) : NULL;
    if (item == NULL) {
        *exitcode = ESRCH;
        return;
    }
    error = verify_or_reap_async_leader(item);
    if (error != 0) {
        *exitcode = error;
        return;
    }
    error = terminate_async_group(item);
    if (error != 0) {
        *exitcode = error;
        return;
    }
    unregister_async_session(item);
    forget_async_process(item);
}

/* Progress output helpers. isatty(2) lets the caller pick an animated bar vs
 * plain lines; fo_c_write_stderr does a raw, unbuffered write(2) to fd 2 so a
 * carriage-return progress line renders cleanly without Fortran record
 * formatting, and a single write() is atomic enough for one-thread-at-a-time
 * (the caller serializes it in an OpenMP critical). No fork: forking from a
 * multithreaded region corrupts libgomp. */
int fo_c_isatty(int fd) { return isatty(fd) ? 1 : 0; }

void fo_c_write_stderr(const char *buf, int n) {
    int off = 0;
    if (n <= 0) return;
    while (off < n) {
        ssize_t w = write(2, buf + off, (size_t)(n - off));
        if (w < 0) {
            if (errno == EINTR) continue;
            break;
        }
        off += (int)w;
    }
}

#if defined(__linux__) || defined(__APPLE__)
static volatile sig_atomic_t monitor_stop = 0;

static void monitor_term(int signal_number) {
    (void)signal_number;
    monitor_stop = 1;
}

#ifdef __linux__
/* The monitor is a fresh exec and the only subreaper for this command.
   Double-forked orphans become its direct children, so no other command's
   descendants can be mistaken for this one's. */
static int capture_handoff_child(pid_t child) {
    char state_dir[PATH_MAX], owner_start[64], registry[PATH_MAX];
    char current_owner_start[64];
    pid_t owner_pid = 0, current_owner_pid = 0;
    uint64_t owner_identity = 0, child_identity = 0, observed_identity = 0;
    DIR *directory;
    struct dirent *entry;
    int e, owner_alive = 0, child_alive = 0;

    e = async_scope_owner(state_dir, sizeof(state_dir), &owner_pid,
                          owner_start, sizeof(owner_start));
    if (e != 0 || owner_pid == getpid() ||
        parse_identity_text(owner_start, &owner_identity) != 0 ||
        fo_sys_process_info(owner_pid, NULL, NULL, NULL, &observed_identity,
                              &owner_alive) != 0 || !owner_alive ||
        observed_identity != owner_identity) return 0;
    e = async_owner_registry(state_dir, owner_pid, owner_start, registry,
                             sizeof(registry), 0);
    if (e != 0) return 0;
    directory = opendir(registry);
    if (directory == NULL) return 0;
    while ((entry = readdir(directory)) != NULL) {
        struct recovery_session session = {0};
        size_t length = strlen(entry->d_name);
        if (length <= 8 || strcmp(entry->d_name + length - 8, ".session") != 0)
            continue;
        if (read_recovery_session(registry, entry->d_name, owner_start,
                                  &session) != 0 ||
            session.pid != child ||
            fo_sys_process_info(child, NULL, NULL, NULL, &child_identity,
                                  &child_alive) != 0 || !child_alive ||
            child_identity != session.identity || getsid(child) != session.session)
            continue;
        e = async_scope_owner(state_dir, sizeof(state_dir), &current_owner_pid,
                              current_owner_start, sizeof(current_owner_start));
        if (e == 0 && current_owner_pid == owner_pid &&
            strcmp(current_owner_start, owner_start) == 0 &&
            fo_sys_process_info(owner_pid, NULL, NULL, NULL, &observed_identity,
                                  &owner_alive) == 0 && owner_alive &&
            observed_identity == owner_identity &&
            fo_sys_process_info(child, NULL, NULL, NULL, &child_identity,
                                  &child_alive) == 0 && child_alive &&
            child_identity == session.identity && getsid(child) == session.session &&
            !monitor_stop) {
            closedir(directory);
            return 1;
        }
    }
    closedir(directory);
    return 0;
}

static int monitor_kill_children(int preserve_registered_sessions) {
    char path[96];
    struct timespec start, now;
    int count;

    snprintf(path, sizeof(path), "/proc/self/task/%ld/children", (long)getpid());
    clock_gettime(CLOCK_MONOTONIC, &start);
    do {
        FILE *file = fopen(path, "r");
        long child;
        count = 0;
        if (file == NULL) return errno;
        while (fscanf(file, "%ld", &child) == 1) {
            if (child > 0 && child <= INT_MAX) {
                if (preserve_registered_sessions && !monitor_stop &&
                    capture_handoff_child((pid_t)child) && !monitor_stop) continue;
                (void)kill((pid_t)child, SIGKILL);
                count++;
            }
        }
        fclose(file);
        while (waitpid(-1, NULL, WNOHANG) > 0) {
        }
        if (count == 0) return 0;
        clock_gettime(CLOCK_MONOTONIC, &now);
        if (now.tv_sec - start.tv_sec >= 2) return ETIMEDOUT;
        sleep_ms(10);
    } while (count > 0);
    return 0;
}

#endif

static int monitor_run(int argc, char **argv) {
    posix_spawn_file_actions_t actions;
    posix_spawnattr_t attrs;
    struct sigaction action = {0};
    struct sigaction ignore_pipe = {0};
    struct rusage usage = {0};
    sigset_t default_signals;
    pid_t target = 0;
    int error, status = 1, code = 1, target_signal = 0, attrs_ready = 0;
    int target_done = 0, capture_monitor, lifeline;
    pid_t owner = 0;
    long long cpu_ms = -1;
    char **target_env = NULL;

    if (argc < 6) return 126;
    lifeline = argv[4][0] == 'L';
    if (lifeline) {
        owner = (pid_t)strtol(argv[4] + 3, NULL, 10);
        /* Process 1 is a valid owner: fo is the first process of a container. */
        if (owner < 1) return 126;
    }
#ifdef __linux__
    if (!lifeline && prctl(PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0) != 0) return 126;
#else
    if (!lifeline) return 126;
#endif
    capture_monitor = strcmp(argv[4], "C") == 0;
    action.sa_handler = monitor_term;
    sigemptyset(&action.sa_mask);
    if (sigaction(SIGTERM, &action, NULL) != 0) return 126;
    ignore_pipe.sa_handler = SIG_IGN;
    sigemptyset(&ignore_pipe.sa_mask);
    if (sigaction(SIGPIPE, &ignore_pipe, NULL) != 0) return 126;
    error = posix_spawn_file_actions_init(&actions);
    if (error != 0) return 126;
    error = posix_spawnattr_init(&attrs);
    if (error == 0) attrs_ready = 1;
    if (error == 0) {
        sigemptyset(&default_signals);
        sigaddset(&default_signals, SIGPIPE);
        error = posix_spawnattr_setsigdefault(&attrs, &default_signals);
    }
    if (error == 0)
        error = posix_spawnattr_setflags(&attrs, POSIX_SPAWN_SETSIGDEF |
                                        (lifeline ? POSIX_SPAWN_SETPGROUP : 0));
    if (error == 0 && lifeline) error = posix_spawnattr_setpgroup(&attrs, 0);
    if (has_text(argv[2]))
        if (error == 0) error = posix_spawn_file_actions_addchdir_np(&actions, argv[2]);
    if (error == 0 && has_text(argv[3])) {
        int flags = O_WRONLY | O_CREAT |
                    ((lifeline ? argv[4][1] : argv[4][0]) == '1' ?
                     O_APPEND : O_TRUNC);
        error = posix_spawn_file_actions_addopen(
            &actions, STDOUT_FILENO, argv[3], flags, 0666);
        if (error == 0)
            error = posix_spawn_file_actions_adddup2(
                &actions, STDOUT_FILENO, STDERR_FILENO);
    }
    if (error == 0)
        error = posix_spawn_file_actions_addclose(&actions, FO_MONITOR_FD);
    if (error == 0 && lifeline) {
        char identity[192];
        char *overrides[] = {identity, NULL};
        uint64_t guardian_start = fo_sys_process_start(getpid());
        uint64_t owner_start = fo_sys_process_start(owner);
        if (getppid() != owner || guardian_start == 0 || owner_start == 0)
            error = ESRCH;
        else {
            /* A nested task-owned CLI must follow the caller, not this guardian. */
            snprintf(identity, sizeof(identity),
                "_FO_LIFELINE_TASK_PARENT=%ld:%llu:%ld:%llu", (long)getpid(),
                (unsigned long long)guardian_start, (long)owner,
                (unsigned long long)owner_start);
            target_env = env_with_vector(overrides);
            if (target_env == NULL) error = errno;
        }
    }
    if (error == 0)
        error = posix_spawnp(&target, argv[5], &actions, &attrs,
                             argv + 5, target_env ? target_env : environ);
    free_env_vector(target_env);
    posix_spawn_file_actions_destroy(&actions);
    if (attrs_ready) posix_spawnattr_destroy(&attrs);
    if (error != 0) target = -(pid_t)error;
    (void)write_exact(FO_MONITOR_FD, &target, sizeof(target));
    if (error != 0) {
        emit_spawn_error(argv[3], "nested command", error);
        close(FO_MONITOR_FD);
        return error == ENOENT ? 127 : 126;
    }
    for (;;) {
#ifdef __linux__
        pid_t waited;
#endif
        if (monitor_stop) break;
        if (lifeline) {
            siginfo_t info = {0};
            struct pollfd life = {.fd = FO_MONITOR_FD, .events = POLLIN};
            error = waitid(P_PID, (id_t)target, &info, WEXITED | WNOHANG | WNOWAIT);
            if (error == 0 && info.si_pid == target) {
                target_done = 1;
                break;
            }
            if (error < 0 && errno != EINTR) break;
            error = poll(&life, 1, 20);
            /* The socket closes on owner death. The direct-parent relation
               also covers a writer briefly inherited by a concurrent spawn. */
            if (getppid() != owner ||
                (error > 0 && (life.revents & (POLLHUP | POLLERR | POLLNVAL))))
                break;
            continue;
        }
#ifdef __linux__
        /* Reap every orphan adopted by this subreaper while it waits, so
           exited descendants never linger as zombies that still answer
           kill(pid, 0). The target's status is kept when it is reaped. */
        waited = wait4(-1, &status, WNOHANG, &usage);
        while (waited > 0 && waited != target)
            waited = wait4(-1, &status, WNOHANG, &usage);
        if (waited == target) {
            target_done = 1;
            cpu_ms = (long long)usage.ru_utime.tv_sec * 1000LL +
                     (long long)usage.ru_utime.tv_usec / 1000LL;
            if (WIFEXITED(status)) {
                code = WEXITSTATUS(status);
            } else if (WIFSIGNALED(status)) {
                target_signal = WTERMSIG(status);
                code = 128 + target_signal;
            }
            break;
        }
        if (waited < 0 && errno != EINTR) break;
        sleep_ms(10);
#endif
    }
    if (lifeline) {
        if (target_done) {
            cpu_ms = child_cpu_ms(target);
            error = kill_isolated_group(target);
            while (wait4(target, &status, 0, &usage) < 0) {
                if (errno == EINTR) continue;
                error = errno;
                break;
            }
            if (cpu_ms < 0) cpu_ms = (long long)usage.ru_utime.tv_sec * 1000LL +
                                     usage.ru_utime.tv_usec / 1000LL;
            if (WIFEXITED(status)) code = WEXITSTATUS(status);
            else if (WIFSIGNALED(status)) {
                target_signal = WTERMSIG(status);
                code = 128 + target_signal;
            }
            if (error != 0) code = 126;
        } else {
            int cleanup_error = kill_group_and_reap(target, &status, 1);
            code = cleanup_error == 0 ? 125 : 126;
        }
    }
#ifdef __linux__
    else if (monitor_kill_children(capture_monitor && target_done &&
                                  !monitor_stop && WIFEXITED(status) &&
                                  WEXITSTATUS(status) == 0) != 0) code = 126;
#else
    (void)capture_monitor;
#endif
    {
        /* The program's writes, which the parent cannot read once the
           program is reaped: a container denies it a zombie's counters, but
           this process's own include every child it reaped. */
        long long report[2] = {cpu_ms, -1};
#ifdef __linux__
        report[1] = proc_number("/proc/self/io", "write_bytes:", 0);
#endif
        (void)write_exact(FO_MONITOR_FD, report, sizeof(report));
    }
    close(FO_MONITOR_FD);
    if (target_signal > 0 && code != 126) {
        struct sigaction default_action = {0};
        default_action.sa_handler = SIG_DFL;
        sigemptyset(&default_action.sa_mask);
        (void)sigaction(target_signal, &default_action, NULL);
        (void)kill(getpid(), target_signal);
    }
    return code;
}

#endif

#ifdef __linux__
int fo_c_process_containment_required(void) {
    pid_t probe_pid;
    pid_t waited;
    int status = 0;
    int seccomp_mode;

    seccomp_mode = prctl(PR_GET_SECCOMP, 0, 0, 0, 0);
    if (seccomp_mode < 0) return -1;
    if (seccomp_mode == 0) return 0;
    if (seccomp_mode != 2) return -1;
    probe_pid = fork();
    if (probe_pid < 0) return -1;
    if (probe_pid == 0) {
        if (setpgid(0, 0) == 0) _exit(0);
        _exit(errno == EPERM ? 1 : 2);
    }
    do {
        waited = waitpid(probe_pid, &status, 0);
    } while (waited < 0 && errno == EINTR);
    if (waited != probe_pid || !WIFEXITED(status)) return -1;
    if (WEXITSTATUS(status) == 0) return 0;
    if (WEXITSTATUS(status) == 1) return 1;
    return -1;
}

int fo_c_start_capture_monitor(const char *monitor_executable, const char *cwd,
                               char *const argv[], char *const overrides[],
                               int stdin_fd, int stdout_fd, int stderr_fd) {
    char **child_env;
    pid_t monitor_pid = 0, target_pid = 0;
    int report_fd = -1;
    int error;

    if (monitor_executable == NULL || monitor_executable[0] != '/' ||
        argv == NULL || argv[0] == NULL) return -EINVAL;
    if (access(monitor_executable, X_OK) != 0) return -errno;
    child_env = env_with_vector(overrides);
    if (child_env == NULL) return -(errno != 0 ? errno : ENOMEM);
    error = start_command_monitor(cwd, argv, "", 0, 1, child_env,
                                  monitor_executable, stdin_fd, stdout_fd,
                                  stderr_fd, &monitor_pid, &target_pid,
                                  &report_fd);
    free_env_vector(child_env);
    if (error != 0) return -error;
    if (report_fd >= 0) close(report_fd);
    return (int)monitor_pid;
}

#endif

#if defined(__linux__) || defined(__APPLE__)
/* The image this process started from: its path, file identity and argv.
   A long-running server compares the path's current file with the identity
   to notice a reinstalled fo, and execs the new one with the same argv. */
static char self_image_path[PATH_MAX];
static dev_t self_image_device;
static ino_t self_image_inode;
static int self_image_known;
static char **self_image_argv;

static void self_image_record(char **argv) {
    struct stat st;
    self_image_argv = argv;
    if (fo_c_self_executable(self_image_path, (int)sizeof(self_image_path)) != 0) return;
    if (stat(self_image_path, &st) != 0) return;
    self_image_device = st.st_dev;
    self_image_inode = st.st_ino;
    self_image_known = 1;
}

/* 1 when a different executable file now sits at this image's path. */
int fo_c_self_image_replaced(void) {
    struct stat st;
    if (!self_image_known) return 0;
    if (stat(self_image_path, &st) != 0 || !S_ISREG(st.st_mode)) return 0;
    if (access(self_image_path, X_OK) != 0) return 0;
    return st.st_dev != self_image_device || st.st_ino != self_image_inode;
}

/* Replace this process by the executable at its image path with the same
   argv; returns only on failure. Descriptors stay open, so a server keeps
   its client's pipes. */
int fo_c_self_reexec(void) {
    if (!self_image_known || self_image_argv == NULL) return EINVAL;
    fflush(NULL);
    execv(self_image_path, self_image_argv);
    return errno;
}

__attribute__((constructor))
static void fo_process_monitor_entry(int argc, char **argv, char **envp) {
    (void)envp;
    self_image_record(argv);
#if defined(__APPLE__)
    if (argc >= 2 && argv[1] != NULL && strcmp(argv[1], FO_GUARDIAN_ARG) == 0 &&
        fcntl(FO_GUARDIAN_FD, F_GETFD) >= 0)
        _exit(guardian_run());
#endif
    if (argc >= 6 && argv[1] != NULL &&
        strcmp(argv[1], FO_MONITOR_ARG) == 0 &&
        fcntl(FO_MONITOR_FD, F_GETFD) >= 0)
        _exit(monitor_run(argc, argv));
}
#endif

#if !defined(__linux__) && !defined(__APPLE__)
int fo_c_self_image_replaced(void) { return 0; }
int fo_c_self_reexec(void) { return ENOSYS; }
#endif

#ifndef __linux__
int fo_c_process_containment_required(void) { return 0; }

int fo_c_start_capture_monitor(const char *monitor_executable, const char *cwd,
                               char *const argv[], char *const overrides[],
                               int stdin_fd, int stdout_fd, int stderr_fd) {
    (void)monitor_executable;
    (void)cwd;
    (void)argv;
    (void)overrides;
    (void)stdin_fd;
    (void)stdout_fd;
    (void)stderr_fd;
    return -ENOTSUP;
}
#endif
#endif /* !_WIN32 */
