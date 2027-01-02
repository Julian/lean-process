#if defined(__linux__)
#define _GNU_SOURCE
#define PROC_HAVE_WAIT4 1
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#define PROC_HAVE_WAIT4 1
#elif defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__DragonFly__)
#define _BSD_SOURCE
#define PROC_HAVE_WAIT4 1
#elif defined(__NetBSD__)
#define _NETBSD_SOURCE
#define PROC_HAVE_WAIT4 1
#else
#define _XOPEN_SOURCE 700
#define PROC_HAVE_WAIT4 0
#endif

#include <lean/lean.h>

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#if !defined(__APPLE__)
#include <poll.h>
#endif
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#if defined(__linux__)
#include <stdio.h>
#endif
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#if defined(__APPLE__)
#include <Availability.h>
#include <crt_externs.h>
#include <libproc.h>
#include <mach/mach.h>
#include <mach/mach_time.h>
#include <mach/task_policy.h>
#include <pthread/qos.h>
#include <spawn.h>
#include <sys/attr.h>
#include <sys/event.h>
#if defined(RUSAGE_INFO_V6)
#include <sys/sysctl.h>
#endif
#define PROC_ENVIRON (*_NSGetEnviron())
#else
extern char **environ;
#define PROC_ENVIRON environ
#endif

#if defined(__linux__)
#include <linux/fs.h>
#include <sys/ioctl.h>
#include <sys/syscall.h>
#if defined(SYS_perf_event_open)
#include <linux/perf_event.h>
#define PROC_HAVE_LINUX_PERF 1
#else
#define PROC_HAVE_LINUX_PERF 0
#endif
#else
#define PROC_HAVE_LINUX_PERF 0
#endif

#define MAX_CTL_DRAIN_PER_CALL (64u * 1024u)
#define MAX_IO_DRAIN_PER_CALL  (64u * 1024u)
#define PROC_WIRE_INTS         10
#define PROC_WIRE_NATS         16
#define PROC_TIMING_CHILD_FD   3

enum {
    STDIN_MODE_NULL    = 0,
    STDIN_MODE_BYTES   = 1,
    STDIN_MODE_FILE    = 2,
    STDIN_MODE_INHERIT = 3
};

enum {
    STDOUT_MODE_CAPTURE     = 0,
    STDOUT_MODE_FILE_TRUNC  = 1,
    STDOUT_MODE_FILE_APPEND = 2,
    STDOUT_MODE_DISCARD     = 3,
    STDOUT_MODE_INHERIT     = 4
};

enum {
    STDERR_MODE_CAPTURE     = 0,
    STDERR_MODE_FILE_TRUNC  = 1,
    STDERR_MODE_FILE_APPEND = 2,
    STDERR_MODE_TO_STDOUT   = 3,
    STDERR_MODE_DISCARD     = 4,
    STDERR_MODE_INHERIT     = 5
};

enum {
    EXIT_KIND_EXITED       = 0,
    EXIT_KIND_SIGNALED     = 1,
    EXIT_KIND_SPAWN_FAILED = 2,
    EXIT_KIND_UNKNOWN      = 3
};

enum {
    TO_NONE      = 0,
    TO_TERM_SENT = 1,
    TO_KILL_SENT = 2
};

static uint64_t mono_ns(void) {
    struct timespec ts;
#if defined(__linux__) && defined(CLOCK_MONOTONIC_RAW)
    if (clock_gettime(CLOCK_MONOTONIC_RAW, &ts) == 0)
        return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
#elif defined(__APPLE__) && defined(CLOCK_UPTIME_RAW)
    if (clock_gettime(CLOCK_UPTIME_RAW, &ts) == 0)
        return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
#endif
    if (clock_gettime(CLOCK_MONOTONIC, &ts) == 0)
        return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
    return 0;
}

#if defined(__APPLE__)
static pthread_once_t g_tb_once = PTHREAD_ONCE_INIT;
static mach_timebase_info_data_t g_tb = {1, 1};
#if defined(RUSAGE_INFO_V6)
static int g_hetero_cores = 0;
#endif

static void init_tb(void) {
    mach_timebase_info(&g_tb);
    if (g_tb.denom == 0) { g_tb.numer = 1; g_tb.denom = 1; }
#if defined(RUSAGE_INFO_V6)
    int nlevels = 0;
    size_t sz = sizeof(nlevels);
    if (sysctlbyname("hw.nperflevels", &nlevels, &sz, NULL, 0) == 0 && nlevels > 1)
        g_hetero_cores = 1;
#endif
}

static uint64_t mach_to_ns(uint64_t ticks) {
    (void)pthread_once(&g_tb_once, init_tb);
    return (uint64_t)(((__uint128_t)ticks * g_tb.numer) / g_tb.denom);
}

#if defined(RUSAGE_INFO_V6)
static int is_hetero_cores(void) {
    (void)pthread_once(&g_tb_once, init_tb);
    return g_hetero_cores;
}
#endif

typedef struct {
    uint64_t user_ns;
    uint64_t sys_ns;
    uint64_t peak_mem_bytes;
    uint64_t instructions;
    uint64_t cycles;
    uint64_t p_instructions;
    uint64_t p_cycles;
    int has_pcore;
} darwin_rusage_t;

static int query_darwin_rusage(pid_t pid, darwin_rusage_t *out) {
    memset(out, 0, sizeof(*out));
    if (pid <= 0) return 0;
#if defined(RUSAGE_INFO_V6)
    struct rusage_info_v6 ri6;
    memset(&ri6, 0, sizeof(ri6));
    if (proc_pid_rusage(pid, RUSAGE_INFO_V6, (rusage_info_t *)&ri6) == 0) {
        out->user_ns = mach_to_ns(ri6.ri_user_time + ri6.ri_child_user_time);
        out->sys_ns = mach_to_ns(ri6.ri_system_time + ri6.ri_child_system_time);
        out->peak_mem_bytes = ri6.ri_lifetime_max_phys_footprint;
        out->instructions = ri6.ri_instructions;
        out->cycles = ri6.ri_cycles;
        if (is_hetero_cores()) {
            out->has_pcore = 1;
            out->p_instructions = ri6.ri_pinstructions;
            out->p_cycles = ri6.ri_pcycles;
        }
        return 1;
    }
#endif
    struct rusage_info_v4 ri4;
    memset(&ri4, 0, sizeof(ri4));
    if (proc_pid_rusage(pid, RUSAGE_INFO_V4, (rusage_info_t *)&ri4) == 0) {
        out->user_ns = mach_to_ns(ri4.ri_user_time + ri4.ri_child_user_time);
        out->sys_ns = mach_to_ns(ri4.ri_system_time + ri4.ri_child_system_time);
        out->peak_mem_bytes = ri4.ri_lifetime_max_phys_footprint;
        out->instructions = ri4.ri_instructions;
        out->cycles = ri4.ri_cycles;
        return 1;
    }
    return 0;
}
#endif

#if defined(RLIMIT_STACK)
/* Compute the raised RLIMIT_STACK soft limit clamped to [cur, max_lim].
   Returns 1 and writes `*out_target` if the limit should be raised; returns 0 if
   no raise is needed (req == 0, already >= req, or already at max_lim). */
static int compute_stack_raise_target(uint64_t req, rlim_t cur, rlim_t max_lim, rlim_t *out_target) {
    if (req == 0 || cur == RLIM_INFINITY) return 0;
    uint64_t cur_u = (cur > 0) ? (uint64_t)cur : 0u;
    if (req <= cur_u) return 0;
    uint64_t target_u = req;
    if (max_lim != RLIM_INFINITY) {
        uint64_t max_u = (max_lim > 0) ? (uint64_t)max_lim : 0u;
        if (target_u > max_u) target_u = max_u;
    } else {
        uint64_t inf_u = (uint64_t)RLIM_INFINITY;
        if (target_u >= inf_u) {
            *out_target = RLIM_INFINITY;
            return 1;
        }
    }
    if (target_u <= cur_u) return 0;
    rlim_t target = (rlim_t)target_u;
    if (!(target > 0) || (uint64_t)target != target_u) {
        target = max_lim;
    }
    if (target == cur) return 0;
    *out_target = target;
    return 1;
}
#endif

#if PROC_HAVE_LINUX_PERF
static pthread_once_t g_linux_pmu_once = PTHREAD_ONCE_INIT;
static int g_linux_pmu_avail = 0;
static int g_linux_pmu_exclude_hv = 1;

static int linux_perf_open_one(pid_t pid, uint64_t config, int group_fd, int exclude_hv) {
    struct perf_event_attr pea;
    memset(&pea, 0, sizeof(pea));
    pea.type = PERF_TYPE_HARDWARE;
    pea.size = (uint32_t)sizeof(pea);
    pea.config = config;
    pea.disabled = (group_fd < 0) ? 1u : 0u;
    pea.inherit = 1u;
    pea.enable_on_exec = (group_fd < 0) ? 1u : 0u;
    pea.exclude_kernel = 1u;
    pea.exclude_hv = exclude_hv ? 1u : 0u;
    pea.read_format = PERF_FORMAT_TOTAL_TIME_ENABLED | PERF_FORMAT_TOTAL_TIME_RUNNING;
    unsigned long flags = 0;
#if defined(PERF_FLAG_FD_CLOEXEC)
    flags |= PERF_FLAG_FD_CLOEXEC;
#endif
    int fd = (int)syscall(SYS_perf_event_open, &pea, pid, -1, group_fd, flags);
    if (fd >= 0) {
        int fl = fcntl(fd, F_GETFD, 0);
        if (fl >= 0 && !(fl & FD_CLOEXEC)) (void)fcntl(fd, F_SETFD, fl | FD_CLOEXEC);
    }
    return fd;
}

static int linux_pmu_probe_config(uint64_t config) {
    int fd = linux_perf_open_one(0, config, -1, 1);
    if (fd >= 0) {
        close(fd);
        g_linux_pmu_avail = 1;
        g_linux_pmu_exclude_hv = 1;
        return 1;
    }
    if (errno == EINVAL || errno == EOPNOTSUPP) {
        fd = linux_perf_open_one(0, config, -1, 0);
        if (fd >= 0) {
            close(fd);
            g_linux_pmu_avail = 1;
            g_linux_pmu_exclude_hv = 0;
            return 1;
        }
    }
    return 0;
}

static void init_linux_pmu(void) {
    if (linux_pmu_probe_config(PERF_COUNT_HW_CPU_CYCLES)) return;
    if (errno != EACCES && errno != EPERM && errno != ENOSYS) {
        (void)linux_pmu_probe_config(PERF_COUNT_HW_INSTRUCTIONS);
    }
}

static int linux_pmu_available(void) {
    (void)pthread_once(&g_linux_pmu_once, init_linux_pmu);
#if defined(__GNUC__) || defined(__clang__)
    return __atomic_load_n(&g_linux_pmu_avail, __ATOMIC_RELAXED);
#else
    return g_linux_pmu_avail;
#endif
}

static void linux_pmu_disable(void) {
#if defined(__GNUC__) || defined(__clang__)
    __atomic_store_n(&g_linux_pmu_avail, 0, __ATOMIC_RELAXED);
#else
    g_linux_pmu_avail = 0;
#endif
}

static uint64_t read_linux_perf_counter(int fd) {
    if (fd < 0) return 0;
    uint64_t vals[3] = {0, 0, 0};
    ssize_t r;
    do {
        r = read(fd, vals, sizeof(vals));
    } while (r < 0 && errno == EINTR);
    if (r != (ssize_t)sizeof(vals)) return 0;
    uint64_t count   = vals[0];
    uint64_t enabled = vals[1];
    uint64_t running = vals[2];
    if (count == 0 || running == 0) return 0;
    if (enabled <= running) return count;
#if defined(__SIZEOF_INT128__)
    __uint128_t scaled = ((__uint128_t)count * (__uint128_t)enabled) / (__uint128_t)running;
    return (scaled > (__uint128_t)UINT64_MAX) ? UINT64_MAX : (uint64_t)scaled;
#else
    double scaled = (double)count * ((double)enabled / (double)running);
    if (scaled >= (double)UINT64_MAX) return UINT64_MAX;
    return (uint64_t)scaled;
#endif
}
#endif

static pthread_once_t g_sigpipe_once = PTHREAD_ONCE_INIT;
static pthread_once_t g_pcores_once = PTHREAD_ONCE_INIT;

static void init_sigpipe_ignored(void) {
    (void)signal(SIGPIPE, SIG_IGN);
}

static void ensure_sigpipe_ignored(void) {
    (void)pthread_once(&g_sigpipe_once, init_sigpipe_ignored);
}

/* Promote current process/thread to Apple Silicon Performance cores and clear process-level
   background throttling (`PRIO_DARWIN_BG`). Never calls `setpriority(PRIO_DARWIN_THREAD, ...)`
   unconditionally because on XNU doing so zeroes thread QoS and causes subsequent
   `pthread_set_qos_class_self_np()` calls to fail with EPERM. */
static void init_darwin_pcores(void) {
#if defined(__APPLE__)
    errno = 0;
    int pprio = getpriority(PRIO_DARWIN_PROCESS, 0);
    if (errno == 0 && pprio > 0)
        (void)setpriority(PRIO_DARWIN_PROCESS, 0, 0);
    errno = 0;
    int tprio = getpriority(PRIO_DARWIN_THREAD, 0);
    if (errno == 0 && tprio > 0)
        (void)setpriority(PRIO_DARWIN_THREAD, 0, 0);
    task_category_policy_data_t cpol;
    cpol.role = TASK_FOREGROUND_APPLICATION;
    (void)task_policy_set(mach_task_self(), TASK_CATEGORY_POLICY,
                          (task_policy_t)&cpol, TASK_CATEGORY_POLICY_COUNT);
    struct task_qos_policy qpol;
    qpol.task_latency_qos_tier = LATENCY_QOS_TIER_0;
    qpol.task_throughput_qos_tier = THROUGHPUT_QOS_TIER_0;
    (void)task_policy_set(mach_task_self(), TASK_BASE_QOS_POLICY,
                          (task_policy_t)&qpol, TASK_QOS_POLICY_COUNT);
    (void)pthread_set_qos_class_self_np(QOS_CLASS_USER_INTERACTIVE, 0);
#endif
}

static void ensure_darwin_pcores(void) {
    (void)pthread_once(&g_pcores_once, init_darwin_pcores);
#if defined(__APPLE__)
    (void)pthread_set_qos_class_self_np(QOS_CLASS_USER_INTERACTIVE, 0);
#endif
}

/* Initialize SIGPIPE hygiene, optionally promote parent to Apple Silicon P-cores, and report
   whether this host has heterogeneous Apple Silicon performance levels. */
LEAN_EXPORT lean_obj_res lean_process_prepare_pcores(uint8_t promote) {
    ensure_sigpipe_ignored();
    if (promote) ensure_darwin_pcores();
    uint8_t hetero = 0;
#if defined(__APPLE__) && defined(RUSAGE_INFO_V6)
    hetero = is_hetero_cores() ? 1 : 0;
#endif
    return lean_io_result_mk_ok(lean_box(hetero));
}

static int make_pipe_cloexec(int p[2]) {
#if defined(__linux__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__) || defined(__DragonFly__)
    return pipe2(p, O_CLOEXEC);
#else
    if (pipe(p) != 0) return -1;
    for (int i = 0; i < 2; i++) {
        int fl = fcntl(p[i], F_GETFD, 0);
        if (fl >= 0) (void)fcntl(p[i], F_SETFD, fl | FD_CLOEXEC);
    }
    return 0;
#endif
}

static void set_nonblock(int fd) {
    if (fd < 0) return;
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) (void)fcntl(fd, F_SETFL, fl | O_NONBLOCK);
}

static int ensure_fd_ge(int *fd, int min_fd) {
    if (*fd < 0 || *fd >= min_fd) return 0;
    int m = fcntl(*fd, F_DUPFD_CLOEXEC, min_fd);
    if (m < 0) return -1;
    close(*fd);
    *fd = m;
    return 0;
}

static int make_pipe_cloexec_ge(int p[2], int min_fd) {
    if (make_pipe_cloexec(p) != 0) return -1;
    if (ensure_fd_ge(&p[0], min_fd) != 0 || ensure_fd_ge(&p[1], min_fd) != 0) {
        int e = errno;
        close(p[0]); p[0] = -1;
        close(p[1]); p[1] = -1;
        errno = e;
        return -1;
    }
    return 0;
}

typedef struct {
    char line[64];
    size_t len;
    int overflow;
    int saw_ready;
    int saw_done;
    uint64_t ready_ns;
    uint64_t done_ns;
} ctl_t;

static void ctl_handle_line(ctl_t *c, uint64_t now) {
    if (!c->overflow) {
        size_t n = c->len;
        while (n > 0 && c->line[n - 1] == '\r') n--;
        if (!c->saw_ready && n == 5 && memcmp(c->line, "READY", 5) == 0) {
            c->saw_ready = 1;
            c->ready_ns = now;
        } else if (c->saw_ready && !c->saw_done && n == 4 && memcmp(c->line, "DONE", 4) == 0) {
            c->saw_done = 1;
            c->done_ns = now;
        }
    }
    c->len = 0;
    c->overflow = 0;
}

static void drain_ctl_nb(int fd, ctl_t *c, int *open_flag) {
    if (!*open_flag || fd < 0) return;
    char tmp[256];
    size_t total = 0;
    while (total < MAX_CTL_DRAIN_PER_CALL) {
        ssize_t r = read(fd, tmp, sizeof(tmp));
        if (r > 0) {
            total += (size_t)r;
            uint64_t now = mono_ns();
            for (ssize_t i = 0; i < r; i++) {
                if (tmp[i] == '\n') {
                    ctl_handle_line(c, now);
                } else if (c->len < sizeof(c->line)) {
                    c->line[c->len++] = tmp[i];
                } else {
                    c->overflow = 1;
                }
            }
        } else if (r == 0) {
            *open_flag = 0;
            return;
        } else if (errno == EINTR) {
            continue;
        } else {
            if (errno != EAGAIN && errno != EWOULDBLOCK) *open_flag = 0;
            return;
        }
    }
}

typedef struct {
    char *data;
    size_t len;
    size_t cap;
    size_t max_bytes;
    int truncated;
} buf_t;

static size_t clamp_max_bytes(uint64_t raw) {
    const size_t hard_cap = SIZE_MAX / 2;
    if (raw >= (uint64_t)hard_cap) return hard_cap;
    return (size_t)raw;
}

static void buf_append(buf_t *b, const char *src, size_t n) {
    if (n == 0) return;
    if (b->len >= b->max_bytes) { b->truncated = 1; return; }
    size_t keep = b->max_bytes - b->len;
    if (n > keep) { n = keep; b->truncated = 1; }
    if (n == 0) return;
    if (b->len + n > b->cap) {
        size_t need = b->len + n;
        size_t ncap = b->cap ? b->cap : 4096;
        if (ncap > b->max_bytes) ncap = b->max_bytes;
        while (ncap < need) {
            if (ncap > b->max_bytes / 2) { ncap = b->max_bytes; break; }
            ncap *= 2;
        }
        char *p = (char *)realloc(b->data, ncap);
        if (!p) { b->truncated = 1; return; }
        b->data = p; b->cap = ncap;
    }
    memcpy(b->data + b->len, src, n);
    b->len += n;
}

static void drain_nb_cap(int fd, buf_t *b, int *open_flag, size_t max_bytes) {
    if (!*open_flag || fd < 0) return;
    char tmp[4096];
    size_t drained = 0;
    while (drained < max_bytes) {
        size_t want = max_bytes - drained;
        if (want > sizeof(tmp)) want = sizeof(tmp);
        ssize_t r = read(fd, tmp, want);
        if (r > 0) {
            drained += (size_t)r;
            buf_append(b, tmp, (size_t)r);
        } else if (r == 0) {
            *open_flag = 0;
            return;
        } else if (errno == EINTR) {
            continue;
        } else {
            if (errno != EAGAIN && errno != EWOULDBLOCK) *open_flag = 0;
            return;
        }
    }
}

static void drain_nb(int fd, buf_t *b, int *open_flag) {
    drain_nb_cap(fd, b, open_flag, MAX_IO_DRAIN_PER_CALL);
}

/* Feed up to MAX_IO_DRAIN_PER_CALL bytes into non-blocking child stdin pipe.
   Sets `*open_flag = 0` on completion or EPIPE/error; caller closes the fd. */
static void feed_stdin_nb(int fd, const uint8_t *data, size_t len, size_t *off, int *open_flag) {
    if (!*open_flag || fd < 0) return;
    size_t sent = 0;
    while (*off < len && sent < MAX_IO_DRAIN_PER_CALL) {
        size_t rem = len - *off;
        size_t chunk = rem > 4096 ? 4096 : rem;
        size_t cap = MAX_IO_DRAIN_PER_CALL - sent;
        if (chunk > cap) chunk = cap;
        ssize_t w = write(fd, data + *off, chunk);
        if (w > 0) {
            *off += (size_t)w;
            sent += (size_t)w;
        } else if (w < 0 && errno == EINTR) {
            continue;
        } else if (w < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
            return;
        } else {
            /* EPIPE or write error: child stopped reading stdin. */
            *open_flag = 0;
            return;
        }
    }
    if (*off >= len) {
        *open_flag = 0;
    }
}

static lean_object *mk_byte_array(const char *data, size_t len) {
    lean_object *ba = lean_alloc_sarray(1, len, len);
    if (data && len > 0) memcpy(lean_sarray_cptr(ba), data, len);
    return ba;
}

static lean_obj_res mk_wire(int64_t ints[PROC_WIRE_INTS], uint64_t nats[PROC_WIRE_NATS],
                            buf_t *ob, buf_t *eb) {
    lean_object *ia = lean_alloc_array(PROC_WIRE_INTS, PROC_WIRE_INTS);
    for (size_t i = 0; i < PROC_WIRE_INTS; i++) lean_array_set_core(ia, i, lean_int64_to_int(ints[i]));
    lean_object *na = lean_alloc_array(PROC_WIRE_NATS, PROC_WIRE_NATS);
    for (size_t i = 0; i < PROC_WIRE_NATS; i++) lean_array_set_core(na, i, lean_uint64_to_nat(nats[i]));
    lean_object *wire = lean_alloc_ctor(0, 4, 0);
    lean_ctor_set(wire, 0, ia);
    lean_ctor_set(wire, 1, na);
    lean_ctor_set(wire, 2, mk_byte_array(ob->data, ob->len));
    lean_ctor_set(wire, 3, mk_byte_array(eb->data, eb->len));
    free(ob->data); free(eb->data);
    return lean_io_result_mk_ok(wire);
}

static int lean_cstr_no_nul(b_lean_obj_arg s, const char **out_ptr, size_t *out_len) {
    const char *p = lean_string_cstr(s);
    size_t sz = lean_string_size(s);
    if (sz == 0) return 0;
    size_t len = strlen(p);
    if (len != sz - 1) return 0;
    *out_ptr = p;
    *out_len = len;
    return 1;
}

#if !defined(__APPLE__)
static void apply_min_stack_limit(uint64_t min_stack_bytes) {
#if defined(RLIMIT_STACK)
    if (min_stack_bytes > 0) {
        struct rlimit rl;
        if (getrlimit(RLIMIT_STACK, &rl) == 0) {
            rlim_t target = 0;
            if (compute_stack_raise_target(min_stack_bytes, rl.rlim_cur, rl.rlim_max, &target)) {
                rl.rlim_cur = target;
                (void)setrlimit(RLIMIT_STACK, &rl);
            }
        }
    }
#else
    (void)min_stack_bytes;
#endif
}
#endif

static pid_t waitpid_retry(pid_t pid, int *status, int options) {
    pid_t wr;
    do { wr = waitpid(pid, status, options); } while (wr < 0 && errno == EINTR);
    return wr;
}

#if !defined(__APPLE__) || defined(RLIMIT_STACK)
static void write_errno_and_exit(int fd, int e) {
    if (e == 0) e = EIO;
    ssize_t r;
    do { r = write(fd, &e, sizeof(e)); } while (r < 0 && errno == EINTR);
    (void)r;
    _exit(127);
}

static int read_exec_errno(int fd, int *out_err) {
    int child_err = 0;
    size_t got = 0;
    while (got < sizeof(child_err)) {
        ssize_t r = read(fd, ((char *)&child_err) + got, sizeof(child_err) - got);
        if (r > 0) got += (size_t)r;
        else if (r == 0) break;
        else if (errno != EINTR) break;
    }
    if (got == sizeof(child_err)) {
        *out_err = child_err;
        return 1;
    }
    return 0;
}
#endif

#if defined(__APPLE__) || defined(__linux__)
static uint64_t sat_add_u64(uint64_t a, uint64_t b) {
    return (b > UINT64_MAX - a) ? UINT64_MAX : (a + b);
}

static uint64_t mem_poll_interval_ms(uint64_t elapsed_ns) {
    if (elapsed_ns < 5000000ull)    return 2;
    if (elapsed_ns < 200000000ull)  return 5;
    if (elapsed_ns < 2000000000ull) return 20;
    return 50;
}

static uint64_t mem_poll_wait_cap_ms(uint64_t now_ns, uint64_t start_ns, uint64_t last_poll_ns) {
    uint64_t elapsed_ns = (now_ns >= start_ns) ? (now_ns - start_ns) : 0ull;
    uint64_t iv_ms = mem_poll_interval_ms(elapsed_ns);
    uint64_t iv_ns = iv_ms * 1000000ull;
    uint64_t since_ns = (now_ns >= last_poll_ns) ? (now_ns - last_poll_ns) : 0ull;
    if (since_ns >= iv_ns) return 1;
    uint64_t rem_ms = (iv_ns - since_ns + 999999ull) / 1000000ull;
    return (rem_ms > 0) ? rem_ms : 1;
}
#endif

#if defined(__APPLE__)
/* Sum live `ri_phys_footprint` across all processes in process group `pgid` (macOS).
   Excludes clean file-backed page cache and captures concurrent forked workers. */
static uint64_t query_darwin_pgroup_phys_footprint(pid_t pgid, int *out_nprocs) {
    if (out_nprocs) *out_nprocs = 0;
    if (pgid <= 0) return 0;
    pid_t stack_pids[128];
    pid_t *pids = stack_pids;
    int cap_bytes = (int)sizeof(stack_pids);
    int nb = proc_listpids(PROC_PGRP_ONLY, (uint32_t)pgid, pids, cap_bytes);
    pid_t *heap_pids = NULL;
    if (nb >= cap_bytes) {
        int probe = proc_listpids(PROC_PGRP_ONLY, (uint32_t)pgid, NULL, 0);
        size_t need_pids = (probe > 0) ? ((size_t)probe / sizeof(pid_t) * 2 + 64) : 4096;
        if (need_pids < 4096) need_pids = 4096;
        if (need_pids > 65536) need_pids = 65536;
        heap_pids = (pid_t *)malloc(need_pids * sizeof(pid_t));
        if (heap_pids) {
            pids = heap_pids;
            cap_bytes = (int)(need_pids * sizeof(pid_t));
            nb = proc_listpids(PROC_PGRP_ONLY, (uint32_t)pgid, pids, cap_bytes);
        }
    }
    if (nb > cap_bytes) nb = cap_bytes;
    int count = (nb > 0) ? (nb / (int)sizeof(pid_t)) : 0;
    uint64_t total = 0;
    int ok_count = 0;
    int seen_root = 0;
    for (int i = 0; i < count; i++) {
        pid_t p = pids[i];
        if (p <= 0) continue;
        if (p == pgid) seen_root = 1;
        struct rusage_info_v4 ri4;
        memset(&ri4, 0, sizeof(ri4));
        if (proc_pid_rusage(p, RUSAGE_INFO_V4, (rusage_info_t *)&ri4) == 0) {
            total = sat_add_u64(total, ri4.ri_phys_footprint);
            ok_count++;
        }
    }
    if (!seen_root && count == 0) {
        struct rusage_info_v4 ri4;
        memset(&ri4, 0, sizeof(ri4));
        if (proc_pid_rusage(pgid, RUSAGE_INFO_V4, (rusage_info_t *)&ri4) == 0) {
            total = sat_add_u64(total, ri4.ri_phys_footprint);
            ok_count++;
        }
    }
    if (heap_pids) free(heap_pids);
    if (out_nprocs) *out_nprocs = ok_count;
    return total;
}
#endif

#if defined(__linux__)

/* Parse a positive base-10 PID/TID token without calling `strtol` (which glibc 2.38+
   redirects to `__isoc23_strtol` under `_GNU_SOURCE`, breaking linkage against Lean's
   bundled older glibc sysroot when compiled with a newer host `cc`). */
static int parse_pid_token(const char *s, int require_end, const char **out_next, pid_t *out_pid) {
    if (!s || *s < '0' || *s > '9') return 0;
    uint64_t v = 0;
    const char *p = s;
    while (*p >= '0' && *p <= '9') {
        uint64_t d = (uint64_t)(*p - '0');
        if (v > ((uint64_t)INT32_MAX - d) / 10ull) return 0;
        v = v * 10ull + d;
        p++;
    }
    if (v == 0) return 0;
    if (require_end) {
        if (*p != '\0') return 0;
    } else {
        if (*p != '\0' && *p != ' ' && *p != '\t' && *p != '\n' && *p != '\r')
            return 0;
    }
    if (out_next) *out_next = p;
    *out_pid = (pid_t)v;
    return 1;
}

/* Stream `/proc/<pid>/status` or `smaps_rollup` line-by-line (4 KiB buffer, no truncation on
   long `Groups:` lines), fail closed on read error, and saturate safely to `UINT64_MAX`. */
static int read_proc_kb_field(const char *path, const char *prefix, uint64_t *out_bytes) {
    int fd;
    do { fd = open(path, O_RDONLY | O_CLOEXEC); } while (fd < 0 && errno == EINTR);
    if (fd < 0) return 0;
    size_t plen = strlen(prefix);
    char buf[4096];
    size_t carry = 0;
    int skip_line = 0;
    int found = 0;
    for (;;) {
        ssize_t r;
        do { r = read(fd, buf + carry, sizeof(buf) - 1 - carry); } while (r < 0 && errno == EINTR);
        if (r < 0) {
            close(fd);
            return 0;
        }
        size_t total = carry + (size_t)r;
        int eof = (r == 0);
        size_t pos = 0;
        while (pos < total) {
            char *nl = (char *)memchr(buf + pos, '\n', total - pos);
            if (!nl && !eof) {
                /* Line continues in next read. If buffer is full without newline, discard rest of this line. */
                if (pos == 0 && total == sizeof(buf) - 1) {
                    skip_line = 1;
                    pos = total;
                }
                break;
            }
            size_t line_end = nl ? (size_t)(nl - buf) : total;
            if (!skip_line) {
                size_t line_len = line_end - pos;
                if (line_len >= plen && memcmp(buf + pos, prefix, plen) == 0) {
                    size_t i = pos + plen;
                    while (i < line_end && (buf[i] == ' ' || buf[i] == '\t')) i++;
                    if (i < line_end && buf[i] >= '0' && buf[i] <= '9') {
                        uint64_t kb = 0;
                        int saturated = 0;
                        while (i < line_end && buf[i] >= '0' && buf[i] <= '9') {
                            uint64_t d = (uint64_t)(buf[i] - '0');
                            if (kb > (UINT64_MAX / 1024ull - d) / 10ull) {
                                saturated = 1;
                                while (i < line_end && buf[i] >= '0' && buf[i] <= '9') i++;
                                break;
                            }
                            kb = kb * 10ull + d;
                            i++;
                        }
                        if (i == line_end || buf[i] == ' ' || buf[i] == '\t' || buf[i] == '\r' || buf[i] == 'k') {
                            *out_bytes = saturated ? UINT64_MAX : (kb * 1024ull);
                            found = 1;
                            break;
                        }
                    }
                }
            }
            if (nl) {
                skip_line = 0;
                pos = line_end + 1;
            } else {
                pos = total;
            }
        }
        if (found || eof) break;
        carry = total - pos;
        if (carry > 0 && pos > 0) memmove(buf, buf + pos, carry);
    }
    close(fd);
    return found;
}

static int read_linux_pid_anon_bytes(pid_t p, int prefer_pss, uint64_t *out_bytes) {
    char path[96];
    if (prefer_pss) {
        (void)snprintf(path, sizeof(path), "/proc/%d/smaps_rollup", (int)p);
        if (read_proc_kb_field(path, "Pss_Anon:", out_bytes)) return 1;
        (void)snprintf(path, sizeof(path), "/proc/%d/status", (int)p);
        return read_proc_kb_field(path, "RssAnon:", out_bytes);
    } else {
        (void)snprintf(path, sizeof(path), "/proc/%d/status", (int)p);
        if (read_proc_kb_field(path, "RssAnon:", out_bytes)) return 1;
        (void)snprintf(path, sizeof(path), "/proc/%d/smaps_rollup", (int)p);
        return read_proc_kb_field(path, "Pss_Anon:", out_bytes);
    }
}

static int pid_list_contains(const pid_t *arr, size_t n, pid_t target) {
    for (size_t i = 0; i < n; i++) {
        if (arr[i] == target) return 1;
    }
    return 0;
}

static int read_linux_stat_pgrp(pid_t p, pid_t *out_pgrp) {
    char path[64];
    (void)snprintf(path, sizeof(path), "/proc/%d/stat", (int)p);
    int fd;
    do { fd = open(path, O_RDONLY | O_CLOEXEC); } while (fd < 0 && errno == EINTR);
    if (fd < 0) return 0;
    char buf[512];
    size_t len = 0;
    while (len + 1 < sizeof(buf)) {
        ssize_t r = read(fd, buf + len, sizeof(buf) - 1 - len);
        if (r > 0) len += (size_t)r;
        else if (r == 0) break;
        else if (errno == EINTR) continue;
        else { close(fd); return 0; }
    }
    close(fd);
    if (len == 0) return 0;
    buf[len] = '\0';
    /* Skip past the LAST ')' to avoid comm names containing spaces or parentheses. */
    const char *rp = strrchr(buf, ')');
    if (!rp || rp[1] != ' ') return 0;
    const char *q = rp + 2;
    /* Fields after ') ': state(3), ppid(4), pgrp(5) */
    while (*q && *q != ' ') q++;
    if (*q != ' ') return 0;
    q++;
    while (*q && *q != ' ') q++;
    if (*q != ' ') return 0;
    q++;
    return parse_pid_token(q, 0, NULL, out_pgrp);
}

static void stream_linux_children_file(int fd, pid_t *out_pids, size_t *n_ptr, size_t max_pids) {
    char buf[4096];
    size_t carry = 0;
    for (;;) {
        if (*n_ptr >= max_pids) break;
        ssize_t r;
        do { r = read(fd, buf + carry, sizeof(buf) - 1 - carry); } while (r < 0 && errno == EINTR);
        if (r < 0) break;
        size_t total = carry + (size_t)r;
        int eof = (r == 0);
        size_t parse_end = total;
        if (!eof && parse_end > 0) {
            /* Hold any trailing partial token across buffer refills so PIDs are never split. */
            while (parse_end > 0 && buf[parse_end - 1] != ' ' &&
                   buf[parse_end - 1] != '\t' && buf[parse_end - 1] != '\n') {
                parse_end--;
            }
            if (parse_end == 0 && total == sizeof(buf) - 1) {
                /* Pathological oversized token without whitespace; stop cleanly. */
                break;
            }
        }
        char saved = buf[parse_end];
        buf[parse_end] = '\0';
        const char *q = buf;
        while (*q && *n_ptr < max_pids) {
            while (*q == ' ' || *q == '\t' || *q == '\n') q++;
            if (*q == '\0') break;
            pid_t cpid = 0;
            const char *next = NULL;
            if (!parse_pid_token(q, 0, &next, &cpid)) {
                while (*q && *q != ' ' && *q != '\t' && *q != '\n') q++;
                continue;
            }
            q = next;
            if (!pid_list_contains(out_pids, *n_ptr, cpid)) {
                out_pids[(*n_ptr)++] = cpid;
            }
        }
        buf[parse_end] = saved;
        if (eof) break;
        carry = total - parse_end;
        if (carry > 0 && parse_end > 0) memmove(buf, buf + parse_end, carry);
    }
}

static size_t collect_linux_pgroup_pids(pid_t root_pid, pid_t *out_pids, size_t max_pids) {
    if (root_pid <= 0 || max_pids == 0) return 0;
    size_t n = 0;
    out_pids[n++] = root_pid;
    /* Fast path: BFS over /proc/<p>/task/<tid>/children (O(tree size)). */
    int saw_children_file = 0;
    for (size_t head = 0; head < n && n < max_pids; head++) {
        char task_dir[64];
        (void)snprintf(task_dir, sizeof(task_dir), "/proc/%d/task", (int)out_pids[head]);
        DIR *td = opendir(task_dir);
        if (!td) continue;
        struct dirent *tent;
        while ((tent = readdir(td)) != NULL && n < max_pids) {
            pid_t tid = 0;
            if (!parse_pid_token(tent->d_name, 1, NULL, &tid)) continue;
            char cpath[64];
            (void)snprintf(cpath, sizeof(cpath), "/proc/%d/task/%d/children",
                           (int)out_pids[head], (int)tid);
            int fd;
            do { fd = open(cpath, O_RDONLY | O_CLOEXEC); } while (fd < 0 && errno == EINTR);
            if (fd < 0) continue;
            saw_children_file = 1;
            stream_linux_children_file(fd, out_pids, &n, max_pids);
            close(fd);
        }
        closedir(td);
    }
    if (!saw_children_file) {
        /* Fallback when CONFIG_PROC_CHILDREN is disabled: scan /proc for pgrp == root_pid. */
        DIR *pd = opendir("/proc");
        if (pd) {
            struct dirent *ent;
            while ((ent = readdir(pd)) != NULL && n < max_pids) {
                pid_t p = 0;
                if (!parse_pid_token(ent->d_name, 1, NULL, &p)) continue;
                if (pid_list_contains(out_pids, n, p)) continue;
                pid_t pg = 0;
                if (read_linux_stat_pgrp(p, &pg) && pg == root_pid) {
                    out_pids[n++] = p;
                }
            }
            closedir(pd);
        }
    }
    return n;
}

static uint64_t query_linux_pgroup_anon_bytes(pid_t root_pid, int *out_nprocs) {
    if (out_nprocs) *out_nprocs = 0;
    if (root_pid <= 0) return 0;
    pid_t stack_pids[512];
    pid_t *pids = stack_pids;
    size_t cap = 512;
    size_t npids = collect_linux_pgroup_pids(root_pid, pids, cap);
    pid_t *heap_pids = NULL;
    if (npids >= cap) {
        size_t big_cap = 4096;
        heap_pids = (pid_t *)malloc(big_cap * sizeof(pid_t));
        if (heap_pids) {
            pids = heap_pids;
            npids = collect_linux_pgroup_pids(root_pid, pids, big_cap);
        }
    }
    int prefer_pss = (npids > 1) ? 1 : 0;
    uint64_t total = 0;
    int ok_count = 0;
    for (size_t i = 0; i < npids; i++) {
        uint64_t bytes = 0;
        if (read_linux_pid_anon_bytes(pids[i], prefer_pss, &bytes)) {
            total = sat_add_u64(total, bytes);
            ok_count++;
        }
    }
    if (heap_pids) free(heap_pids);
    if (out_nprocs) *out_nprocs = ok_count;
    return total;
}
#endif

static const char *lookup_env_path(char **envp) {
    char **e = envp ? envp : PROC_ENVIRON;
    if (e) {
        for (size_t i = 0; e[i] != NULL; i++) {
            if (strncmp(e[i], "PATH=", 5) == 0) return e[i] + 5;
        }
    }
    return "/usr/bin:/bin";
}

#if defined(__APPLE__)

/* Validate `cwd` and resolve `exe` against child `envp`'s `PATH` (returning an exact errno).
   Used both to pre-validate before `/usr/sbin/taskpolicy -a --` (which otherwise exits 66) AND
   when `use_tp == 0` with modified/cleared `envp` so child `PATH` overrides/unsets are honored
   (since Darwin `posix_spawnp` searches the calling process's `environ`, not `envp`).
   When `out_resolved != NULL` and `exe` contains no `/`, stores a heap-allocated path containing
   `/` (caller frees) on success. */
static int darwin_resolve_exec(const char *exe, const char *cwd, char **envp, char **out_resolved) {
    if (out_resolved) *out_resolved = NULL;
    int cwd_fd = AT_FDCWD;
    if (cwd) {
#if defined(O_SEARCH)
        int cflags = O_SEARCH | O_DIRECTORY | O_CLOEXEC;
#else
        int cflags = O_RDONLY | O_DIRECTORY | O_CLOEXEC;
#endif
        do { cwd_fd = open(cwd, cflags); } while (cwd_fd < 0 && errno == EINTR);
        if (cwd_fd < 0) return errno;
    }
    int rc = 0;
    if (!exe || exe[0] == '\0') {
        rc = ENOENT;
    } else if (strchr(exe, '/') != NULL) {
        struct stat st;
        if (fstatat(cwd_fd, exe, &st, 0) != 0) rc = errno;
        else if (!S_ISREG(st.st_mode) || (st.st_mode & (S_IXUSR | S_IXGRP | S_IXOTH)) == 0) rc = EACCES;
        else if (faccessat(cwd_fd, exe, X_OK, 0) != 0) rc = errno;
    } else {
        const char *path_env = lookup_env_path(envp);
        if (path_env[0] == '\0') {
            rc = ENOENT;
        } else {
            size_t elen = strlen(exe);
            int found = 0;
            int saw_eacces = 0;
            const char *p = path_env;
            for (;;) {
                const char *colon = strchr(p, ':');
                size_t dlen = colon ? (size_t)(colon - p) : strlen(p);
                size_t need = (dlen == 0 ? 1 : dlen) + 1 + elen + 1;
                char stack_buf[512];
                char *cand = (need <= sizeof(stack_buf)) ? stack_buf : (char *)malloc(need);
                if (!cand) { rc = ENOMEM; break; }
                if (dlen == 0) {
                    cand[0] = '.';
                    cand[1] = '/';
                    memcpy(cand + 2, exe, elen + 1);
                } else {
                    memcpy(cand, p, dlen);
                    cand[dlen] = '/';
                    memcpy(cand + dlen + 1, exe, elen + 1);
                }
                struct stat st;
                if (fstatat(cwd_fd, cand, &st, 0) == 0) {
                    if (S_ISREG(st.st_mode) &&
                        (st.st_mode & (S_IXUSR | S_IXGRP | S_IXOTH)) != 0 &&
                        faccessat(cwd_fd, cand, X_OK, 0) == 0) {
                        found = 1;
                        if (out_resolved) {
                            if (cand != stack_buf) {
                                *out_resolved = cand;
                                cand = NULL;
                            } else {
                                char *dup = (char *)malloc(need);
                                if (!dup) { rc = ENOMEM; found = 0; }
                                else { memcpy(dup, cand, need); *out_resolved = dup; }
                            }
                        }
                    } else if (!S_ISREG(st.st_mode) ||
                               (st.st_mode & (S_IXUSR | S_IXGRP | S_IXOTH)) == 0 ||
                               errno == EACCES) {
                        saw_eacces = 1;
                    }
                } else if (errno == EACCES) {
                    saw_eacces = 1;
                }
                if (cand && cand != stack_buf) free(cand);
                if (found || rc != 0) break;
                if (!colon) break;
                p = colon + 1;
            }
            if (rc == 0 && !found) rc = saw_eacces ? EACCES : ENOENT;
        }
    }
    if (cwd_fd >= 0 && cwd_fd != AT_FDCWD) close(cwd_fd);
    return rc;
}

static void kq_del_filter(int kq, int fd, int16_t filter) {
    if (kq < 0 || fd < 0) return;
    struct kevent d;
    EV_SET(&d, (uintptr_t)fd, filter, EV_DELETE, 0, 0, NULL);
    (void)kevent(kq, &d, 1, NULL, 0, NULL);
}

static void close_stdin_pipe_kq(int kq, int *fd_ptr, int *open_flag) {
    if (*fd_ptr >= 0) {
        kq_del_filter(kq, *fd_ptr, EVFILT_WRITE);
        close(*fd_ptr);
        *fd_ptr = -1;
    }
    *open_flag = 0;
}

#if defined(RLIMIT_STACK)
/* Close every open fd >= close_from except keep_fd before execve in the macOS fork child,
   restoring POSIX_SPAWN_CLOEXEC_DEFAULT FD isolation and preventing multithreaded pipe()/CLOEXEC
   inheritance races. Uses PROC_PIDLISTFDS (direct XNU syscall, zero heap allocation) with a
   bounded RLIMIT_NOFILE loop fallback. */
static void darwin_close_fds_from_except(int close_from, int keep_fd) {
    struct proc_fdinfo buf[512];
    pid_t self = getpid();
    for (int iter = 0; iter < 64; iter++) {
        int nb = proc_pidinfo(self, PROC_PIDLISTFDS, 0, buf, (int)sizeof(buf));
        if (nb < 0) goto fallback;
        int n = nb / (int)sizeof(struct proc_fdinfo);
        int closed_any = 0;
        for (int i = 0; i < n; i++) {
            int fd = buf[i].proc_fd;
            if (fd >= close_from && fd != keep_fd) {
                (void)close(fd);
                closed_any = 1;
            }
        }
        if (nb < (int)sizeof(buf) || !closed_any) return;
    }
fallback:;
    int max_fd = 4096;
    struct rlimit rl;
    if (getrlimit(RLIMIT_NOFILE, &rl) == 0 && rl.rlim_cur > 0) {
        if (rl.rlim_cur != RLIM_INFINITY && rl.rlim_cur < 65536) max_fd = (int)rl.rlim_cur;
        else max_fd = 65536;
    }
    for (int fd = close_from; fd < max_fd; fd++) {
        if (fd != keep_fd) (void)close(fd);
    }
}
#endif

/* macOS process spawn. Uses `posix_spawn` (zero `fork()`, zero post-fork Mach MIG RPCs) whenever
   the inherited `RLIMIT_STACK` already satisfies `min_stack_bytes`. When `RLIMIT_STACK` must be
   raised for the child, uses a `fork` + `setrlimit` + `execve` path (pre-resolving `PATH` and
   building `argv`/`envp` in the parent, invoking only direct syscalls with zero heap allocations
   or Mach MIG RPCs in the child, and closing stray fds to preserve `POSIX_SPAWN_CLOEXEC_DEFAULT`
   semantics) so the parent process's `RLIMIT_STACK` is never mutated from any thread. When
   `prefer_pcores` is enabled on heterogeneous Apple Silicon hosts, launches through
   `/usr/sbin/taskpolicy -a --`. */
static int darwin_spawn_child(
    char **argv,
    size_t argc,
    const char *cwd,
    char **envp,
    uint8_t prefer_pcores,
    uint64_t min_stack_bytes,
    int orig_stdin_open,
    int orig_stdout_open,
    int orig_stderr_open,
    uint8_t stdin_mode,
    int *stdin_fd,
    uint8_t stdout_mode,
    int *stdout_fd,
    uint8_t stderr_mode,
    int *stderr_fd,
    int *timing_fd,
    pid_t *out_pid,
    uint64_t *out_start_ns
) {
    int use_tp = 0;
#if defined(RUSAGE_INFO_V6)
    if (prefer_pcores && is_hetero_cores() && strcmp(argv[0], "/usr/sbin/taskpolicy") != 0 &&
        access("/usr/sbin/taskpolicy", X_OK) == 0) {
        use_tp = 1;
    }
#else
    (void)prefer_pcores;
#endif

    int need_stack_raise = 0;
#if defined(RLIMIT_STACK)
    struct rlimit new_rl;
    memset(&new_rl, 0, sizeof(new_rl));
    if (min_stack_bytes > 0) {
        struct rlimit orig_rl;
        if (getrlimit(RLIMIT_STACK, &orig_rl) == 0) {
            rlim_t target = 0;
            if (compute_stack_raise_target(min_stack_bytes, orig_rl.rlim_cur, orig_rl.rlim_max, &target)) {
                new_rl = orig_rl;
                new_rl.rlim_cur = target;
                need_stack_raise = 1;
            }
        }
    }
#else
    (void)min_stack_bytes;
#endif

    char *resolved_exe = NULL;
    if (use_tp) {
        int pre_err = darwin_resolve_exec(argv[0], cwd, envp, NULL);
        if (pre_err != 0) return pre_err;
    } else if ((need_stack_raise || envp != NULL || cwd != NULL || lookup_env_path(NULL)[0] == '\0') &&
               strchr(argv[0], '/') == NULL) {
        int res_err = darwin_resolve_exec(argv[0], cwd, envp, &resolved_exe);
        if (res_err != 0) return res_err;
    }

    int min_fd = PROC_TIMING_CHILD_FD + 1;
    if ((stdin_fd && *stdin_fd >= 0 && ensure_fd_ge(stdin_fd, min_fd)) ||
        (stdout_fd && *stdout_fd >= 0 && ensure_fd_ge(stdout_fd, min_fd)) ||
        (stderr_fd && *stderr_fd >= 0 && ensure_fd_ge(stderr_fd, min_fd)) ||
        (timing_fd && *timing_fd >= 0 && ensure_fd_ge(timing_fd, min_fd))) {
        int e = errno;
        free(resolved_exe);
        return e;
    }

    char **use_env = envp ? envp : PROC_ENVIRON;
    char **tp_argv = NULL;
    if (use_tp) {
        tp_argv = (char **)calloc(argc + 4, sizeof(char *));
        if (!tp_argv) {
            free(resolved_exe);
            return ENOMEM;
        }
        tp_argv[0] = "/usr/sbin/taskpolicy";
        tp_argv[1] = "-a";
        tp_argv[2] = "--";
        for (size_t i = 0; i < argc; i++) tp_argv[3 + i] = argv[i];
        tp_argv[3 + argc] = NULL;
    }

#if defined(RLIMIT_STACK)
    if (need_stack_raise) {
        int exec_p[2] = {-1, -1};
        if (make_pipe_cloexec_ge(exec_p, min_fd)) {
            int e = errno;
            free(tp_argv);
            free(resolved_exe);
            return e;
        }
        const char *exec_path = use_tp ? tp_argv[0] : (resolved_exe ? resolved_exe : argv[0]);
        char **exec_argv = use_tp ? tp_argv : argv;
        char **sh_argv = NULL;
        if (!use_tp) {
            sh_argv = (char **)calloc(argc + 2, sizeof(char *));
            if (!sh_argv) {
                close(exec_p[0]);
                close(exec_p[1]);
                free(tp_argv);
                free(resolved_exe);
                return ENOMEM;
            }
            sh_argv[0] = "/bin/sh";
            sh_argv[1] = (char *)exec_path;
            for (size_t i = 1; i < argc; i++) sh_argv[1 + i] = argv[i];
            sh_argv[1 + argc] = NULL;
        }
        int target_in  = (stdin_fd  && *stdin_fd  >= 0) ? *stdin_fd  : -1;
        int target_out = (stdout_fd && *stdout_fd >= 0) ? *stdout_fd : -1;
        int target_err = (stderr_fd && *stderr_fd >= 0) ? *stderr_fd : -1;
        int target_ctl = (timing_fd && *timing_fd >= 0) ? *timing_fd : -1;

        pid_t cpid = fork();
        if (cpid < 0) {
            int e = errno;
            close(exec_p[0]);
            close(exec_p[1]);
            free(sh_argv);
            free(tp_argv);
            free(resolved_exe);
            return e;
        }
        if (cpid == 0) {
            (void)signal(SIGPIPE, SIG_DFL);
            if (setsid() < 0) (void)setpgid(0, 0);
            close(exec_p[0]);
            (void)setrlimit(RLIMIT_STACK, &new_rl);
            if (cwd && chdir(cwd) != 0) write_errno_and_exit(exec_p[1], errno);

            /* Step 1: stdin (fd 0) */
            if (stdin_mode == STDIN_MODE_NULL) {
                int dn;
                do { dn = open("/dev/null", O_RDONLY | O_CLOEXEC); } while (dn < 0 && errno == EINTR);
                if (dn < 0) write_errno_and_exit(exec_p[1], errno);
                if (ensure_fd_ge(&dn, min_fd)) write_errno_and_exit(exec_p[1], errno);
                int d0;
                do { d0 = dup2(dn, STDIN_FILENO); } while (d0 < 0 && errno == EINTR);
                if (d0 < 0) write_errno_and_exit(exec_p[1], errno);
                close(dn);
            } else if (stdin_mode == STDIN_MODE_BYTES || stdin_mode == STDIN_MODE_FILE) {
                int d0;
                do { d0 = dup2(target_in, STDIN_FILENO); } while (d0 < 0 && errno == EINTR);
                if (d0 < 0) write_errno_and_exit(exec_p[1], errno);
            } else if (stdin_mode == STDIN_MODE_INHERIT && orig_stdin_open) {
                int fl = fcntl(STDIN_FILENO, F_GETFD, 0);
                if (fl >= 0 && (fl & FD_CLOEXEC)) (void)fcntl(STDIN_FILENO, F_SETFD, fl & ~FD_CLOEXEC);
            }

            /* Step 2: stdout (fd 1) */
            if (stdout_mode == STDOUT_MODE_CAPTURE || stdout_mode == STDOUT_MODE_FILE_TRUNC ||
                stdout_mode == STDOUT_MODE_FILE_APPEND) {
                int d1;
                do { d1 = dup2(target_out, STDOUT_FILENO); } while (d1 < 0 && errno == EINTR);
                if (d1 < 0) write_errno_and_exit(exec_p[1], errno);
            } else if (stdout_mode == STDOUT_MODE_DISCARD) {
                int dn;
                do { dn = open("/dev/null", O_WRONLY | O_CLOEXEC); } while (dn < 0 && errno == EINTR);
                if (dn < 0) write_errno_and_exit(exec_p[1], errno);
                if (ensure_fd_ge(&dn, min_fd)) write_errno_and_exit(exec_p[1], errno);
                int d1;
                do { d1 = dup2(dn, STDOUT_FILENO); } while (d1 < 0 && errno == EINTR);
                if (d1 < 0) write_errno_and_exit(exec_p[1], errno);
                close(dn);
            } else if (stdout_mode == STDOUT_MODE_INHERIT && orig_stdout_open) {
                int fl = fcntl(STDOUT_FILENO, F_GETFD, 0);
                if (fl >= 0 && (fl & FD_CLOEXEC)) (void)fcntl(STDOUT_FILENO, F_SETFD, fl & ~FD_CLOEXEC);
            }

            /* Step 3: stderr (fd 2) — always AFTER stdout */
            if (stderr_mode == STDERR_MODE_CAPTURE || stderr_mode == STDERR_MODE_FILE_TRUNC ||
                stderr_mode == STDERR_MODE_FILE_APPEND) {
                int d2;
                do { d2 = dup2(target_err, STDERR_FILENO); } while (d2 < 0 && errno == EINTR);
                if (d2 < 0) write_errno_and_exit(exec_p[1], errno);
            } else if (stderr_mode == STDERR_MODE_TO_STDOUT) {
                if (stdout_mode != STDOUT_MODE_INHERIT || orig_stdout_open) {
                    int d2;
                    do { d2 = dup2(STDOUT_FILENO, STDERR_FILENO); } while (d2 < 0 && errno == EINTR);
                    if (d2 < 0) write_errno_and_exit(exec_p[1], errno);
                } else {
                    close(STDERR_FILENO);
                }
            } else if (stderr_mode == STDERR_MODE_DISCARD) {
                int dn;
                do { dn = open("/dev/null", O_WRONLY | O_CLOEXEC); } while (dn < 0 && errno == EINTR);
                if (dn < 0) write_errno_and_exit(exec_p[1], errno);
                if (ensure_fd_ge(&dn, min_fd)) write_errno_and_exit(exec_p[1], errno);
                int d2;
                do { d2 = dup2(dn, STDERR_FILENO); } while (d2 < 0 && errno == EINTR);
                if (d2 < 0) write_errno_and_exit(exec_p[1], errno);
                close(dn);
            } else if (stderr_mode == STDERR_MODE_INHERIT && orig_stderr_open) {
                int fl = fcntl(STDERR_FILENO, F_GETFD, 0);
                if (fl >= 0 && (fl & FD_CLOEXEC)) (void)fcntl(STDERR_FILENO, F_SETFD, fl & ~FD_CLOEXEC);
            }

            /* Step 4: optional timing control pipe (fd 3) */
            if (target_ctl >= 0) {
                int d3;
                do { d3 = dup2(target_ctl, PROC_TIMING_CHILD_FD); } while (d3 < 0 && errno == EINTR);
                if (d3 < 0) write_errno_and_exit(exec_p[1], errno);
            }

            /* Close all stray fds >= close_from except exec_p[1] (parity with POSIX_SPAWN_CLOEXEC_DEFAULT). */
            int close_from = (target_ctl >= 0) ? (PROC_TIMING_CHILD_FD + 1) : PROC_TIMING_CHILD_FD;
            darwin_close_fds_from_except(close_from, exec_p[1]);

            execve(exec_path, exec_argv, use_env);
            if (errno == ENOEXEC && sh_argv != NULL) {
                execve("/bin/sh", sh_argv, use_env);
            }
            write_errno_and_exit(exec_p[1], errno);
        }

        close(exec_p[1]);
        int child_err = 0;
        int had_err = read_exec_errno(exec_p[0], &child_err);
        close(exec_p[0]);
        free(sh_argv);
        free(tp_argv);
        free(resolved_exe);
        if (had_err) {
            int wst = 0;
            (void)waitpid_retry(cpid, &wst, 0);
            *out_pid = -1;
            return child_err;
        }
        *out_start_ns = mono_ns();
        *out_pid = cpid;
        return 0;
    }
#endif

    posix_spawnattr_t attr;
    posix_spawn_file_actions_t fa;
    int rc = posix_spawnattr_init(&attr);
    if (rc != 0) {
        free(tp_argv);
        free(resolved_exe);
        return rc;
    }
    rc = posix_spawn_file_actions_init(&fa);
    if (rc != 0) {
        posix_spawnattr_destroy(&attr);
        free(tp_argv);
        free(resolved_exe);
        return rc;
    }

    short flags = POSIX_SPAWN_SETSID | POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_CLOEXEC_DEFAULT;
    sigset_t sigdef;
    sigemptyset(&sigdef);
    sigaddset(&sigdef, SIGPIPE);
    if ((rc = posix_spawnattr_setflags(&attr, flags)) != 0 ||
        (rc = posix_spawnattr_setsigdefault(&attr, &sigdef)) != 0) {
        goto done;
    }
    if (cwd) {
#if defined(__MAC_OS_X_VERSION_MIN_REQUIRED) && __MAC_OS_X_VERSION_MIN_REQUIRED >= 260000
        rc = posix_spawn_file_actions_addchdir(&fa, cwd);
#else
#if defined(__clang__)
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
        rc = posix_spawn_file_actions_addchdir_np(&fa, cwd);
#if defined(__clang__)
#pragma clang diagnostic pop
#endif
#endif
        if (rc != 0) goto done;
    }

    /* Step 1: stdin (fd 0) */
    if (stdin_mode == STDIN_MODE_NULL) {
        if ((rc = posix_spawn_file_actions_addopen(&fa, STDIN_FILENO, "/dev/null", O_RDONLY, 0)) != 0)
            goto done;
    } else if (stdin_mode == STDIN_MODE_BYTES || stdin_mode == STDIN_MODE_FILE) {
        if ((rc = posix_spawn_file_actions_adddup2(&fa, *stdin_fd, STDIN_FILENO)) != 0)
            goto done;
    } else if (stdin_mode == STDIN_MODE_INHERIT) {
        if (orig_stdin_open) {
            if ((rc = posix_spawn_file_actions_addinherit_np(&fa, STDIN_FILENO)) != 0)
                goto done;
        }
    }

    /* Step 2: stdout (fd 1) */
    if (stdout_mode == STDOUT_MODE_CAPTURE || stdout_mode == STDOUT_MODE_FILE_TRUNC ||
        stdout_mode == STDOUT_MODE_FILE_APPEND) {
        if ((rc = posix_spawn_file_actions_adddup2(&fa, *stdout_fd, STDOUT_FILENO)) != 0)
            goto done;
    } else if (stdout_mode == STDOUT_MODE_DISCARD) {
        if ((rc = posix_spawn_file_actions_addopen(&fa, STDOUT_FILENO, "/dev/null", O_WRONLY, 0)) != 0)
            goto done;
    } else if (stdout_mode == STDOUT_MODE_INHERIT) {
        if (orig_stdout_open) {
            if ((rc = posix_spawn_file_actions_addinherit_np(&fa, STDOUT_FILENO)) != 0)
                goto done;
        }
    }

    /* Step 3: stderr (fd 2) — always configured AFTER stdout so toStdout works for every stdout mode. */
    if (stderr_mode == STDERR_MODE_CAPTURE || stderr_mode == STDERR_MODE_FILE_TRUNC ||
        stderr_mode == STDERR_MODE_FILE_APPEND) {
        if ((rc = posix_spawn_file_actions_adddup2(&fa, *stderr_fd, STDERR_FILENO)) != 0)
            goto done;
    } else if (stderr_mode == STDERR_MODE_TO_STDOUT) {
        if (stdout_mode != STDOUT_MODE_INHERIT || orig_stdout_open) {
            if ((rc = posix_spawn_file_actions_adddup2(&fa, STDOUT_FILENO, STDERR_FILENO)) != 0)
                goto done;
        }
    } else if (stderr_mode == STDERR_MODE_DISCARD) {
        if ((rc = posix_spawn_file_actions_addopen(&fa, STDERR_FILENO, "/dev/null", O_WRONLY, 0)) != 0)
            goto done;
    } else if (stderr_mode == STDERR_MODE_INHERIT) {
        if (orig_stderr_open) {
            if ((rc = posix_spawn_file_actions_addinherit_np(&fa, STDERR_FILENO)) != 0)
                goto done;
        }
    }

    /* Step 4: optional phase-timing control pipe (fd 3) */
    if (timing_fd && *timing_fd >= 0) {
        if ((rc = posix_spawn_file_actions_adddup2(&fa, *timing_fd, PROC_TIMING_CHILD_FD)) != 0)
            goto done;
    }

    *out_start_ns = mono_ns();
    if (use_tp) {
        rc = posix_spawn(out_pid, tp_argv[0], &fa, &attr, tp_argv, use_env);
    } else {
        rc = posix_spawnp(out_pid, resolved_exe ? resolved_exe : argv[0], &fa, &attr, argv, use_env);
    }

done:
    free(tp_argv);
    free(resolved_exe);
    posix_spawn_file_actions_destroy(&fa);
    posix_spawnattr_destroy(&attr);
    return rc;
}
#endif

typedef struct {
    int exited;
    int reaped;
    int status;
    uint64_t end_ns;
#if PROC_HAVE_WAIT4
    struct rusage ru;
#endif
} child_wait_t;

static int check_exited(pid_t pid, child_wait_t *cw) {
    if (cw->exited) return 1;
#if defined(WEXITED) && defined(WNOWAIT)
    siginfo_t si;
    int w;
    do {
        memset(&si, 0, sizeof(si));
        w = waitid(P_PID, (id_t)pid, &si, WEXITED | WNOWAIT | WNOHANG);
    } while (w < 0 && errno == EINTR);
    if (w == 0) {
        if (si.si_pid == pid) {
            cw->exited = 1;
            cw->end_ns = mono_ns();
            return 1;
        }
        return 0;
    }
    if (errno == ECHILD) {
        cw->exited = 1;
        cw->end_ns = mono_ns();
        return 1;
    }
    if (errno != ENOSYS && errno != EPERM && errno != EINVAL) {
        return 0;
    }
    /* Fall through to non-blocking wait4/waitpid when waitid is blocked (e.g. seccomp). */
#endif
    int st = 0;
    pid_t wr;
#if PROC_HAVE_WAIT4
    struct rusage ru;
    memset(&ru, 0, sizeof(ru));
    do { wr = wait4(pid, &st, WNOHANG, &ru); } while (wr < 0 && errno == EINTR);
#else
    wr = waitpid_retry(pid, &st, WNOHANG);
#endif
    if (wr == pid) {
        cw->exited = 1;
        cw->reaped = 1;
        cw->status = st;
        cw->end_ns = mono_ns();
#if PROC_HAVE_WAIT4
        cw->ru = ru;
#endif
        return 1;
    }
    if (wr < 0 && errno == ECHILD) {
        cw->exited = 1;
        cw->end_ns = mono_ns();
        return 1;
    }
    return 0;
}

static uint64_t remaining_timeout_ms(uint64_t ref_ns, uint64_t limit_ms, uint64_t cap_ms) {
    uint64_t now = mono_ns();
    uint64_t elapsed_ms = (now >= ref_ns) ? ((now - ref_ns) / 1000000ull) : 0;
    if (elapsed_ms >= limit_ms) return 0;
    uint64_t rem = limit_ms - elapsed_ms;
    return (rem < cap_ms) ? rem : cap_ms;
}

static uint64_t compute_loop_wait_ms(
    uint8_t has_timeout, int to_state,
    uint64_t start_ns, uint64_t timeout_ms,
    uint64_t term_sent_ns, uint64_t kill_grace_ms,
    uint64_t cap_ms
) {
    if (has_timeout && to_state == TO_NONE)
        return remaining_timeout_ms(start_ns, timeout_ms, cap_ms);
    if (has_timeout && to_state == TO_TERM_SENT)
        return remaining_timeout_ms(term_sent_ns, kill_grace_ms, cap_ms);
    return cap_ms;
}

static int handle_timeout(
    pid_t pid, uint64_t start_ns,
    uint8_t has_timeout, uint64_t timeout_ms, uint64_t kill_grace_ms,
    int *to_state, uint64_t *term_sent_ns,
    int64_t *timed_out, child_wait_t *cw
) {
    if (!has_timeout || *to_state == TO_KILL_SENT) return 0;
    uint64_t now = mono_ns();
    if (*to_state == TO_NONE) {
        if (now < start_ns || (now - start_ns) / 1000000ull < timeout_ms) return 0;
        /* Re-check exit status before declaring timeout to avoid racing a clean exit. */
        if (check_exited(pid, cw)) return 1;
        *timed_out = 1;
        if (kill_grace_ms > 0) {
            (void)kill(-pid, SIGTERM);
            (void)kill(pid, SIGTERM);
            *term_sent_ns = mono_ns();
            *to_state = TO_TERM_SENT;
        } else {
            (void)kill(-pid, SIGKILL);
            (void)kill(pid, SIGKILL);
            *to_state = TO_KILL_SENT;
        }
        return 0;
    }
    /* TO_TERM_SENT: escalate to SIGKILL once kill_grace_ms has elapsed. */
    if (now < *term_sent_ns || (now - *term_sent_ns) / 1000000ull < kill_grace_ms) return 0;
    if (check_exited(pid, cw)) return 1;
    (void)kill(-pid, SIGKILL);
    (void)kill(pid, SIGKILL);
    *to_state = TO_KILL_SENT;
    return 0;
}

LEAN_EXPORT lean_obj_res lean_process_is_executable(b_lean_obj_arg path_str) {
    const char *p = NULL;
    size_t len = 0;
    if (!lean_cstr_no_nul(path_str, &p, &len) || len == 0) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    struct stat st;
    uint8_t ok = (stat(p, &st) == 0 && S_ISREG(st.st_mode) &&
                  (st.st_mode & (S_IXUSR | S_IXGRP | S_IXOTH)) != 0 &&
                  access(p, X_OK) == 0) ? 1 : 0;
    return lean_io_result_mk_ok(lean_box(ok));
}

/* Change mode bits on `name` inside `parent_fd` without following symlinks, verifying the target
   matches `want_dir ? S_ISDIR : S_ISREG`. On Linux uses `O_PATH | O_NOFOLLOW` + `/proc/self/fd`. */
static int chmod_entry_nofollow(int parent_fd, const char *name, mode_t add_bits,
                                int want_dir, int *out_enoent) {
    *out_enoent = 0;
#if defined(__linux__) && defined(O_PATH)
    int pfd = openat(parent_fd, name, O_PATH | O_NOFOLLOW | O_CLOEXEC);
    if (pfd < 0) {
        if (errno == ENOENT) *out_enoent = 1;
        return -1;
    }
    struct stat st;
    if (fstat(pfd, &st) != 0 || (want_dir ? !S_ISDIR(st.st_mode) : !S_ISREG(st.st_mode))) {
        close(pfd);
        return -1;
    }
    char fdpath[64];
    (void)snprintf(fdpath, sizeof(fdpath), "/proc/self/fd/%d", pfd);
    int rc = chmod(fdpath, (st.st_mode & 07777) | add_bits);
    close(pfd);
    return rc;
#elif defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__) || defined(__DragonFly__)
    struct stat st;
    if (fstatat(parent_fd, name, &st, AT_SYMLINK_NOFOLLOW) != 0) {
        if (errno == ENOENT) *out_enoent = 1;
        return -1;
    }
    if (want_dir ? !S_ISDIR(st.st_mode) : !S_ISREG(st.st_mode)) return -1;
    if (fchmodat(parent_fd, name, (st.st_mode & 07777) | add_bits, AT_SYMLINK_NOFOLLOW) != 0) {
        if (errno == ENOENT) *out_enoent = 1;
        return -1;
    }
    return 0;
#else
    (void)parent_fd;
    (void)name;
    (void)add_bits;
    (void)want_dir;
    return -1;
#endif
}

/* Open `name` inside `parent_fd` as a real directory without following symlinks.
   When `add_bits != 0`, applies `add_bits` via `fchmod`/`chmod_entry_nofollow` as needed. */
static int open_dir_nofollow(int parent_fd, const char *name, mode_t add_bits, int *out_enoent) {
    *out_enoent = 0;
    int fd = openat(parent_fd, name, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
    if (fd < 0 && errno == EACCES && add_bits != 0) {
        if (chmod_entry_nofollow(parent_fd, name, add_bits, 1, out_enoent) != 0) {
            return -1;
        }
        fd = openat(parent_fd, name, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
    }
    if (fd < 0) {
        if (errno == ENOENT) *out_enoent = 1;
        return -1;
    }
    struct stat st;
    if (fstat(fd, &st) != 0 || !S_ISDIR(st.st_mode)) {
        close(fd);
        return -1;
    }
    if (add_bits != 0 && (st.st_mode & add_bits) != add_bits) {
        if (fchmod(fd, (st.st_mode & 07777) | add_bits) != 0) {
            close(fd);
            return -1;
        }
    }
    return fd;
}

/* Safely unlink a symlink at path components `comps_arr` under `wt_root`, traversing every
   intermediate directory with `O_DIRECTORY | O_NOFOLLOW` so a swapped parent symlink can never
   escape `wt_root`. Only modifies directory permissions when `unlock_parents != 0`. */
LEAN_EXPORT lean_obj_res lean_process_unlink_symlink_safe(
    b_lean_obj_arg wt_root_str,
    b_lean_obj_arg comps_arr,
    uint8_t unlock_parents
) {
    const char *wt_root = NULL;
    size_t wt_len = 0;
    size_t n_comps = lean_array_size(comps_arr);
    if (!lean_cstr_no_nul(wt_root_str, &wt_root, &wt_len) ||
        wt_len == 0 || (wt_len > 1 && wt_root[wt_len - 1] == '/') ||
        n_comps == 0) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    for (size_t i = 0; i < n_comps; i++) {
        const char *comp = NULL;
        size_t clen = 0;
        if (!lean_cstr_no_nul(lean_array_get_core(comps_arr, i), &comp, &clen) ||
            clen == 0 || strchr(comp, '/') != NULL ||
            strcmp(comp, ".") == 0 || strcmp(comp, "..") == 0) {
            return lean_io_result_mk_ok(lean_box(0));
        }
    }

    mode_t dir_bits = unlock_parents ? (mode_t)0700 : (mode_t)0;
    int enoent = 0;
    int dirfd = open_dir_nofollow(AT_FDCWD, wt_root, dir_bits, &enoent);
    if (dirfd < 0) {
        return lean_io_result_mk_ok(lean_box(enoent ? 1 : 0));
    }

    for (size_t i = 0; i + 1 < n_comps; i++) {
        const char *comp = lean_string_cstr(lean_array_get_core(comps_arr, i));
        int next_enoent = 0;
        int nextfd = open_dir_nofollow(dirfd, comp, dir_bits, &next_enoent);
        close(dirfd);
        if (nextfd < 0) {
            return lean_io_result_mk_ok(lean_box(next_enoent ? 1 : 0));
        }
        dirfd = nextfd;
    }

    const char *leaf = lean_string_cstr(lean_array_get_core(comps_arr, n_comps - 1));
    struct stat st;
    uint8_t ok = 0;
    if (fstatat(dirfd, leaf, &st, AT_SYMLINK_NOFOLLOW) != 0) {
        ok = (errno == ENOENT) ? 1 : 0;
    } else if (S_ISLNK(st.st_mode)) {
        ok = (unlinkat(dirfd, leaf, 0) == 0 || errno == ENOENT) ? 1 : 0;
    }
    close(dirfd);
    return lean_io_result_mk_ok(lean_box(ok));
}

static int chmod_dir_nofollow_rec(int cur_fd, mode_t dir_add_bits, mode_t file_add_bits, int depth) {
    if (depth > 128) {
        close(cur_fd);
        return 0;
    }
    DIR *d = fdopendir(cur_fd);
    if (!d) {
        close(cur_fd);
        return 0;
    }
    int dfd = dirfd(d);
    int ok = 1;
    for (;;) {
        errno = 0;
        struct dirent *ent = readdir(d);
        if (!ent) {
            if (errno != 0) ok = 0;
            break;
        }
        const char *name = ent->d_name;
        if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0) continue;
        struct stat st;
        if (fstatat(dfd, name, &st, AT_SYMLINK_NOFOLLOW) != 0) {
            if (errno != ENOENT) ok = 0;
            continue;
        }
        if (S_ISLNK(st.st_mode)) continue;
        if (S_ISDIR(st.st_mode)) {
            int sub_enoent = 0;
            int subfd = open_dir_nofollow(dfd, name, dir_add_bits, &sub_enoent);
            if (subfd >= 0) {
                if (!chmod_dir_nofollow_rec(subfd, dir_add_bits, file_add_bits, depth + 1)) ok = 0;
            } else if (!sub_enoent) {
                ok = 0;
            }
        } else if (S_ISREG(st.st_mode) && file_add_bits != 0 &&
                   (st.st_mode & file_add_bits) != file_add_bits) {
            int ffd = openat(dfd, name, O_RDONLY | O_NOFOLLOW | O_NONBLOCK | O_CLOEXEC);
            if (ffd >= 0) {
                struct stat st2;
                if (fstat(ffd, &st2) == 0 && S_ISREG(st2.st_mode)) {
                    if (fchmod(ffd, (st2.st_mode & 07777) | file_add_bits) != 0) ok = 0;
                } else {
                    ok = 0;
                }
                close(ffd);
            } else if (errno == EACCES) {
                int f_enoent = 0;
                if (chmod_entry_nofollow(dfd, name, file_add_bits, 0, &f_enoent) != 0 && !f_enoent) {
                    ok = 0;
                }
            } else if (errno != ENOENT) {
                ok = 0;
            }
        }
    }
    closedir(d);
    return ok;
}

/* Recursively add `dir_add_bits` to directories and `file_add_bits` to regular files inside
   `root` without ever following or chmodding symlinks. */
LEAN_EXPORT lean_obj_res lean_process_chmod_tree_nofollow(
    b_lean_obj_arg root_str,
    uint32_t dir_add_bits_raw,
    uint32_t file_add_bits_raw
) {
    const char *root = NULL;
    size_t root_len = 0;
    if (!lean_cstr_no_nul(root_str, &root, &root_len)) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    if (root_len == 0 || (root_len > 1 && root[root_len - 1] == '/')) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    mode_t dir_bits = (mode_t)(dir_add_bits_raw & 07777u);
    mode_t file_bits = (mode_t)(file_add_bits_raw & 07777u);
    int enoent = 0;
    int rootfd = open_dir_nofollow(AT_FDCWD, root, dir_bits, &enoent);
    if (rootfd < 0) return lean_io_result_mk_ok(lean_box(enoent ? 1 : 0));
    uint8_t ok = chmod_dir_nofollow_rec(rootfd, dir_bits, file_bits, 0) ? 1 : 0;
    return lean_io_result_mk_ok(lean_box(ok));
}

/* O(1) preflight check: verify `src_dir` and `dst_parent` reside on the same filesystem AND that
   the filesystem supports Copy-on-Write clones (APFS VOL_CAP_INT_CLONE / Linux FICLONE). */
LEAN_EXPORT lean_obj_res lean_process_supports_cow_clone(
    b_lean_obj_arg src_dir_str,
    b_lean_obj_arg dst_parent_str
) {
    const char *src_dir = NULL;
    const char *dst_parent = NULL;
    size_t src_len = 0, dst_len = 0;
    if (!lean_cstr_no_nul(src_dir_str, &src_dir, &src_len) ||
        !lean_cstr_no_nul(dst_parent_str, &dst_parent, &dst_len) ||
        src_len == 0 || dst_len == 0) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    struct stat st_src, st_dst;
    if (stat(src_dir, &st_src) != 0 || !S_ISDIR(st_src.st_mode)) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    if (stat(dst_parent, &st_dst) != 0 || !S_ISDIR(st_dst.st_mode)) {
        return lean_io_result_mk_ok(lean_box(0));
    }
    if (st_src.st_dev != st_dst.st_dev) {
        return lean_io_result_mk_ok(lean_box(0));
    }
#if defined(__APPLE__)
    struct attrlist al;
    memset(&al, 0, sizeof(al));
    al.bitmapcount = ATTR_BIT_MAP_COUNT;
    al.volattr = ATTR_VOL_INFO | ATTR_VOL_CAPABILITIES;
    struct {
        uint32_t length;
        vol_capabilities_attr_t caps;
    } buf;
    memset(&buf, 0, sizeof(buf));
    if (getattrlist(dst_parent, &al, &buf, sizeof(buf), 0) == 0) {
        uint32_t valid = buf.caps.valid[VOL_CAPABILITIES_INTERFACES];
        uint32_t cap   = buf.caps.capabilities[VOL_CAPABILITIES_INTERFACES];
        if ((valid & VOL_CAP_INT_CLONE) && (cap & VOL_CAP_INT_CLONE)) {
            return lean_io_result_mk_ok(lean_box(1));
        }
    }
    return lean_io_result_mk_ok(lean_box(0));
#elif defined(__linux__) && defined(FICLONE)
    int dfd = open(dst_parent, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    if (dfd < 0) return lean_io_result_mk_ok(lean_box(0));
    int fd1 = -1, fd2 = -1;
    int unlink_named = 0;
    char n1[112], n2[112];
    n1[0] = '\0';
    n2[0] = '\0';
#if defined(O_TMPFILE)
    fd1 = openat(dfd, ".", O_RDWR | O_TMPFILE | O_CLOEXEC, 0600);
    if (fd1 >= 0) {
        fd2 = openat(dfd, ".", O_RDWR | O_TMPFILE | O_CLOEXEC, 0600);
        if (fd2 < 0) { close(fd1); fd1 = -1; }
    }
#endif
    if (fd1 < 0 || fd2 < 0) {
        unlink_named = 1;
        unsigned long long pid_u = (unsigned long long)getpid();
        for (unsigned attempt = 0; attempt < 16; attempt++) {
            unsigned long long ns_u = (unsigned long long)mono_ns();
            (void)snprintf(n1, sizeof(n1), ".proc_cow_src_%llu_%llu_%u", pid_u, ns_u, attempt);
            (void)snprintf(n2, sizeof(n2), ".proc_cow_dst_%llu_%llu_%u", pid_u, ns_u, attempt);
            fd1 = openat(dfd, n1, O_RDWR | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, 0600);
            if (fd1 < 0) {
                if (errno == EEXIST) continue;
                break;
            }
            fd2 = openat(dfd, n2, O_RDWR | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, 0600);
            if (fd2 < 0) {
                int e = errno;
                close(fd1); fd1 = -1;
                (void)unlinkat(dfd, n1, 0);
                if (e == EEXIST) continue;
                break;
            }
            break;
        }
    }
    if (fd1 < 0 || fd2 < 0) {
        if (fd1 >= 0) { close(fd1); if (unlink_named) (void)unlinkat(dfd, n1, 0); }
        close(dfd);
        return lean_io_result_mk_ok(lean_box(0));
    }
    char block[4096];
    memset(block, 'x', sizeof(block));
    size_t written = 0;
    while (written < sizeof(block)) {
        ssize_t w = write(fd1, block + written, sizeof(block) - written);
        if (w > 0) written += (size_t)w;
        else if (w < 0 && errno == EINTR) continue;
        else break;
    }
    uint8_t ok = (written == sizeof(block) && ioctl(fd2, FICLONE, fd1) == 0) ? 1 : 0;
    close(fd2);
    close(fd1);
    if (unlink_named) {
        (void)unlinkat(dfd, n2, 0);
        (void)unlinkat(dfd, n1, 0);
    }
    close(dfd);
    return lean_io_result_mk_ok(lean_box(ok));
#else
    return lean_io_result_mk_ok(lean_box(0));
#endif
}

/* Build a child envp array in the parent.
   When `env_clear != 0`, always allocates a non-NULL array containing only `"KEY=VAL"` entries
   from `env_arr` (even when empty: `{ NULL }`) so parent `environ` is never leaked.
   When `env_clear == 0` and `env_arr` is empty, returns `NULL` (inherit `PROC_ENVIRON`).
   Otherwise merges `PROC_ENVIRON` with pre-deduplicated `"KEY=VAL"` overrides and bare `"KEY"` unsets. */
static char **build_child_envp(b_lean_obj_arg env_arr, uint8_t env_clear, int *out_err) {
    *out_err = 0;
    size_t n_ov = lean_array_size(env_arr);
    for (size_t j = 0; j < n_ov; j++) {
        const char *ov = NULL;
        size_t olen = 0;
        if (!lean_cstr_no_nul(lean_array_get_core(env_arr, j), &ov, &olen)) {
            *out_err = EINVAL;
            return NULL;
        }
    }
    if (env_clear) {
        char **envp = (char **)calloc(n_ov + 1, sizeof(char *));
        if (!envp) { *out_err = ENOMEM; return NULL; }
        size_t out = 0;
        for (size_t j = 0; j < n_ov; j++) {
            const char *ov = lean_string_cstr(lean_array_get_core(env_arr, j));
            const char *oeq = strchr(ov, '=');
            if (oeq && oeq != ov) envp[out++] = (char *)ov;
        }
        envp[out] = NULL;
        return envp;
    }
    if (n_ov == 0) return NULL;

    char **cur_env = PROC_ENVIRON;
    size_t n_base = 0;
    if (cur_env) {
        while (cur_env[n_base] != NULL) n_base++;
    }
    char **envp = (char **)calloc(n_base + n_ov + 1, sizeof(char *));
    if (!envp) { *out_err = ENOMEM; return NULL; }

    size_t out = 0;
    for (size_t i = 0; i < n_base; i++) {
        char *entry = cur_env[i];
        const char *eq = strchr(entry, '=');
        size_t klen = eq ? (size_t)(eq - entry) : strlen(entry);
        int overridden = 0;
        for (size_t j = 0; j < n_ov; j++) {
            const char *ov = lean_string_cstr(lean_array_get_core(env_arr, j));
            const char *oeq = strchr(ov, '=');
            size_t oklen = oeq ? (size_t)(oeq - ov) : strlen(ov);
            if (oklen == klen && memcmp(entry, ov, klen) == 0) {
                overridden = 1;
                break;
            }
        }
        if (!overridden) envp[out++] = entry;
    }
    for (size_t j = 0; j < n_ov; j++) {
        const char *ov = lean_string_cstr(lean_array_get_core(env_arr, j));
        const char *oeq = strchr(ov, '=');
        if (oeq && oeq != ov) envp[out++] = (char *)ov;
    }
    envp[out] = NULL;
    return envp;
}

static char **build_child_argv(b_lean_obj_arg argv_arr, size_t *out_argc, int *out_err) {
    *out_err = 0;
    size_t argc = lean_array_size(argv_arr);
    if (argc == 0) { *out_err = EINVAL; return NULL; }
    char **argv = (char **)calloc(argc + 1, sizeof(char *));
    if (!argv) { *out_err = ENOMEM; return NULL; }
    for (size_t i = 0; i < argc; i++) {
        const char *arg = NULL;
        size_t alen = 0;
        if (!lean_cstr_no_nul(lean_array_get_core(argv_arr, i), &arg, &alen)) {
            free(argv);
            *out_err = EINVAL;
            return NULL;
        }
        argv[i] = (char *)arg;
    }
    *out_argc = argc;
    return argv;
}

static lean_obj_res mk_spawn_err(int err_code, buf_t *ob, buf_t *eb) {
    int64_t ints[PROC_WIRE_INTS];
    uint64_t nats[PROC_WIRE_NATS];
    memset(ints, 0, sizeof(ints));
    memset(nats, 0, sizeof(nats));
    ints[0] = EXIT_KIND_SPAWN_FAILED;
    ints[1] = (int64_t)err_code;
    return mk_wire(ints, nats, ob, eb);
}

LEAN_EXPORT lean_obj_res lean_process_exec(
    b_lean_obj_arg argv_arr,
    b_lean_obj_arg paths_arr,
    b_lean_obj_arg env_arr,
    b_lean_obj_arg stdin_bytes,
    b_lean_obj_arg modes_arr,
    uint64_t timeout_ms,
    uint64_t kill_grace_ms,
    uint64_t max_stdout_bytes,
    uint64_t max_stderr_bytes,
    uint64_t min_stack_bytes
) {
    ensure_sigpipe_ignored();
    /* ints: exitKind, exitVal, timedOut, outTrunc, errTrunc, sawReady, sawDone, hasPCore, hasRusage, hasAnon */
    int64_t ints[PROC_WIRE_INTS];
    /* nats: wallNs, userNs, sysNs, peakMemBytes, startupNs, steadyNs, teardownNs,
             instructions, cycles, pCoreInstructions, pCoreCycles,
             minorFaults, majorFaults, volCtxSwitches, involCtxSwitches, anonPeakMemBytes */
    uint64_t nats[PROC_WIRE_NATS];
    memset(ints, 0, sizeof(ints));
    memset(nats, 0, sizeof(nats));
    ints[0] = EXIT_KIND_UNKNOWN;
    buf_t ob = {0, 0, 0, clamp_max_bytes(max_stdout_bytes), 0};
    buf_t eb = {0, 0, 0, clamp_max_bytes(max_stderr_bytes), 0};

    if (lean_sarray_size(modes_arr) < 9 || lean_array_size(paths_arr) < 4) {
        return mk_spawn_err(EINVAL, &ob, &eb);
    }
    const uint8_t *modes = lean_sarray_cptr(modes_arr);
    uint8_t stdin_mode          = modes[0];
    uint8_t stdout_mode         = modes[1];
    uint8_t stderr_mode         = modes[2];
    uint8_t env_clear           = modes[3];
    uint8_t has_timeout         = modes[4];
    uint8_t has_timing          = modes[5];
    uint8_t prefer_pcores       = modes[6];
    uint8_t collect_hw_counters = modes[7];
    uint8_t poll_pgroup_mem     = modes[8];
    (void)collect_hw_counters;
    (void)poll_pgroup_mem;

    if (stdin_mode > STDIN_MODE_INHERIT || stdout_mode > STDOUT_MODE_INHERIT ||
        stderr_mode > STDERR_MODE_INHERIT) {
        return mk_spawn_err(EINVAL, &ob, &eb);
    }
    if (prefer_pcores) ensure_darwin_pcores();

    const char *cwd = NULL, *stdin_path = NULL, *stdout_path = NULL, *stderr_path = NULL;
    size_t cwd_len = 0, stdin_path_len = 0, stdout_path_len = 0, stderr_path_len = 0;
    if (!lean_cstr_no_nul(lean_array_get_core(paths_arr, 0), &cwd, &cwd_len) ||
        !lean_cstr_no_nul(lean_array_get_core(paths_arr, 1), &stdin_path, &stdin_path_len) ||
        !lean_cstr_no_nul(lean_array_get_core(paths_arr, 2), &stdout_path, &stdout_path_len) ||
        !lean_cstr_no_nul(lean_array_get_core(paths_arr, 3), &stderr_path, &stderr_path_len)) {
        return mk_spawn_err(EINVAL, &ob, &eb);
    }
    if (cwd_len == 0) cwd = NULL;
    if (stdin_mode == STDIN_MODE_FILE && stdin_path_len == 0) return mk_spawn_err(EINVAL, &ob, &eb);
    if ((stdout_mode == STDOUT_MODE_FILE_TRUNC || stdout_mode == STDOUT_MODE_FILE_APPEND) &&
        stdout_path_len == 0) return mk_spawn_err(EINVAL, &ob, &eb);
    if ((stderr_mode == STDERR_MODE_FILE_TRUNC || stderr_mode == STDERR_MODE_FILE_APPEND) &&
        stderr_path_len == 0) return mk_spawn_err(EINVAL, &ob, &eb);

    const uint8_t *stdin_data = lean_sarray_cptr(stdin_bytes);
    size_t stdin_len = lean_sarray_size(stdin_bytes);
    if (stdin_mode == STDIN_MODE_BYTES && stdin_len == 0) {
        stdin_mode = STDIN_MODE_NULL;
    }

    size_t argc = 0;
    int argv_err = 0;
    char **argv = build_child_argv(argv_arr, &argc, &argv_err);
    if (!argv) return mk_spawn_err(argv_err, &ob, &eb);

    int env_err = 0;
    char **child_envp = build_child_envp(env_arr, env_clear, &env_err);
    if (env_err != 0) {
        free(argv);
        return mk_spawn_err(env_err, &ob, &eb);
    }

    /* Snapshot original stdio state BEFORE creating any internal pipes or redirect files,
       and place every internal fd at >= PROC_TIMING_CHILD_FD + 1 so parent pipe ends can never
       occupy closed fds 0/1/2/3 and accidentally get inherited into the child. */
    int orig_stdin_open  = (fcntl(STDIN_FILENO,  F_GETFD, 0) >= 0);
    int orig_stdout_open = (fcntl(STDOUT_FILENO, F_GETFD, 0) >= 0);
    int orig_stderr_open = (fcntl(STDERR_FILENO, F_GETFD, 0) >= 0);
    int min_fd = PROC_TIMING_CHILD_FD + 1;

    int in_p[2] = {-1, -1}, out_p[2] = {-1, -1}, err_p[2] = {-1, -1}, ctl_p[2] = {-1, -1};
    int in_fd = -1, out_fd = -1, err_fd = -1;
    int spawn_err = 0;
#if !defined(__APPLE__)
    int exec_p[2] = {-1, -1};
#if PROC_HAVE_LINUX_PERF
    int go_p[2] = {-1, -1};
    int cyc_fd = -1, inst_fd = -1;
#endif
    if (make_pipe_cloexec_ge(exec_p, min_fd)) {
        spawn_err = errno;
        free(argv); free(child_envp);
        goto close_pipes;
    }
#endif
    if (has_timing && make_pipe_cloexec_ge(ctl_p, min_fd)) {
        spawn_err = errno;
        free(argv); free(child_envp);
        goto close_pipes;
    }
    if (stdin_mode == STDIN_MODE_BYTES) {
        if (make_pipe_cloexec_ge(in_p, min_fd)) {
            spawn_err = errno;
            free(argv); free(child_envp);
            goto close_pipes;
        }
    } else if (stdin_mode == STDIN_MODE_FILE) {
        do { in_fd = open(stdin_path, O_RDONLY | O_CLOEXEC); } while (in_fd < 0 && errno == EINTR);
        if (in_fd < 0 || ensure_fd_ge(&in_fd, min_fd) != 0) {
            spawn_err = errno;
            free(argv); free(child_envp);
            goto close_pipes;
        }
    }
    if (stdout_mode == STDOUT_MODE_CAPTURE) {
        if (make_pipe_cloexec_ge(out_p, min_fd)) {
            spawn_err = errno;
            free(argv); free(child_envp);
            goto close_pipes;
        }
    } else if (stdout_mode == STDOUT_MODE_FILE_TRUNC || stdout_mode == STDOUT_MODE_FILE_APPEND) {
        int oflags = O_WRONLY | O_CREAT | O_CLOEXEC |
                     (stdout_mode == STDOUT_MODE_FILE_APPEND ? O_APPEND : O_TRUNC);
        do { out_fd = open(stdout_path, oflags, 0666); } while (out_fd < 0 && errno == EINTR);
        if (out_fd < 0 || ensure_fd_ge(&out_fd, min_fd) != 0) {
            spawn_err = errno;
            free(argv); free(child_envp);
            goto close_pipes;
        }
    }
    if (stderr_mode == STDERR_MODE_CAPTURE) {
        if (make_pipe_cloexec_ge(err_p, min_fd)) {
            spawn_err = errno;
            free(argv); free(child_envp);
            goto close_pipes;
        }
    } else if (stderr_mode == STDERR_MODE_FILE_TRUNC || stderr_mode == STDERR_MODE_FILE_APPEND) {
        int eflags = O_WRONLY | O_CREAT | O_CLOEXEC |
                     (stderr_mode == STDERR_MODE_FILE_APPEND ? O_APPEND : O_TRUNC);
        do { err_fd = open(stderr_path, eflags, 0666); } while (err_fd < 0 && errno == EINTR);
        if (err_fd < 0 || ensure_fd_ge(&err_fd, min_fd) != 0) {
            spawn_err = errno;
            free(argv); free(child_envp);
            goto close_pipes;
        }
    }

    pid_t pid = -1;
    uint64_t start_ns = 0;
#if defined(__APPLE__)
    int *target_in_ptr  = (stdin_mode == STDIN_MODE_BYTES) ? &in_p[0]
                        : (stdin_mode == STDIN_MODE_FILE)  ? &in_fd : NULL;
    int *target_out_ptr = (stdout_mode == STDOUT_MODE_CAPTURE) ? &out_p[1]
                        : (stdout_mode == STDOUT_MODE_FILE_TRUNC || stdout_mode == STDOUT_MODE_FILE_APPEND)
                        ? &out_fd : NULL;
    int *target_err_ptr = (stderr_mode == STDERR_MODE_CAPTURE) ? &err_p[1]
                        : (stderr_mode == STDERR_MODE_FILE_TRUNC || stderr_mode == STDERR_MODE_FILE_APPEND)
                        ? &err_fd : NULL;
    int *ctl_w_ptr = has_timing ? &ctl_p[1] : NULL;
    int sp_rc = darwin_spawn_child(
        argv, argc, cwd, child_envp, prefer_pcores, min_stack_bytes,
        orig_stdin_open, orig_stdout_open, orig_stderr_open,
        stdin_mode, target_in_ptr,
        stdout_mode, target_out_ptr,
        stderr_mode, target_err_ptr,
        ctl_w_ptr, &pid, &start_ns
    );
    free(argv);
    free(child_envp);
    if (in_fd >= 0) { close(in_fd); in_fd = -1; }
    if (in_p[0] >= 0) { close(in_p[0]); in_p[0] = -1; }
    if (out_fd >= 0) { close(out_fd); out_fd = -1; }
    if (out_p[1] >= 0) { close(out_p[1]); out_p[1] = -1; }
    if (err_fd >= 0) { close(err_fd); err_fd = -1; }
    if (err_p[1] >= 0) { close(err_p[1]); err_p[1] = -1; }
    if (ctl_p[1] >= 0) { close(ctl_p[1]); ctl_p[1] = -1; }
    if (sp_rc != 0) {
        spawn_err = sp_rc;
        goto close_pipes;
    }
#else
#if PROC_HAVE_LINUX_PERF
    int use_pmu = collect_hw_counters ? linux_pmu_available() : 0;
    if (use_pmu && make_pipe_cloexec_ge(go_p, min_fd)) {
        use_pmu = 0;
    }
#endif
    pid = fork();
    if (pid < 0) {
        spawn_err = errno;
        free(argv); free(child_envp);
        goto close_pipes;
    }

    if (pid == 0) {
        (void)signal(SIGPIPE, SIG_DFL);
        if (setsid() < 0) (void)setpgid(0, 0);
        /* Defense-in-depth: close parent-only pipe ends immediately. */
        if (exec_p[0] >= 0) close(exec_p[0]);
        if (in_p[1] >= 0)   close(in_p[1]);
        if (out_p[0] >= 0)  close(out_p[0]);
        if (err_p[0] >= 0)  close(err_p[0]);
        if (ctl_p[0] >= 0)  close(ctl_p[0]);
#if PROC_HAVE_LINUX_PERF
        if (go_p[1] >= 0)   close(go_p[1]);
        if (go_p[0] >= 0) {
            char go_byte = 0;
            ssize_t gr;
            do { gr = read(go_p[0], &go_byte, 1); } while (gr < 0 && errno == EINTR);
            (void)gr;
            close(go_p[0]);
            go_p[0] = -1;
        }
#endif

        apply_min_stack_limit(min_stack_bytes);

        if (cwd && chdir(cwd) != 0) write_errno_and_exit(exec_p[1], errno);
        if (child_envp) PROC_ENVIRON = child_envp;

        int target_in  = (stdin_mode == STDIN_MODE_BYTES) ? in_p[0]
                       : (stdin_mode == STDIN_MODE_FILE)  ? in_fd : -1;
        int target_out = (stdout_mode == STDOUT_MODE_CAPTURE) ? out_p[1]
                       : (stdout_mode == STDOUT_MODE_FILE_TRUNC || stdout_mode == STDOUT_MODE_FILE_APPEND)
                       ? out_fd : -1;
        int target_err = (stderr_mode == STDERR_MODE_CAPTURE) ? err_p[1]
                       : (stderr_mode == STDERR_MODE_FILE_TRUNC || stderr_mode == STDERR_MODE_FILE_APPEND)
                       ? err_fd : -1;

        /* Step 1: stdin (fd 0) */
        if (stdin_mode == STDIN_MODE_NULL) {
            int dn;
            do { dn = open("/dev/null", O_RDONLY | O_CLOEXEC); } while (dn < 0 && errno == EINTR);
            if (dn < 0) write_errno_and_exit(exec_p[1], errno);
            if (ensure_fd_ge(&dn, min_fd)) write_errno_and_exit(exec_p[1], errno);
            int d0;
            do { d0 = dup2(dn, STDIN_FILENO); } while (d0 < 0 && errno == EINTR);
            if (d0 < 0) write_errno_and_exit(exec_p[1], errno);
            close(dn);
        } else if (stdin_mode == STDIN_MODE_BYTES || stdin_mode == STDIN_MODE_FILE) {
            int d0;
            do { d0 = dup2(target_in, STDIN_FILENO); } while (d0 < 0 && errno == EINTR);
            if (d0 < 0) write_errno_and_exit(exec_p[1], errno);
        } else if (stdin_mode == STDIN_MODE_INHERIT && orig_stdin_open) {
            int fl = fcntl(STDIN_FILENO, F_GETFD, 0);
            if (fl >= 0 && (fl & FD_CLOEXEC)) (void)fcntl(STDIN_FILENO, F_SETFD, fl & ~FD_CLOEXEC);
        }

        /* Step 2: stdout (fd 1) */
        if (stdout_mode == STDOUT_MODE_CAPTURE || stdout_mode == STDOUT_MODE_FILE_TRUNC ||
            stdout_mode == STDOUT_MODE_FILE_APPEND) {
            int d1;
            do { d1 = dup2(target_out, STDOUT_FILENO); } while (d1 < 0 && errno == EINTR);
            if (d1 < 0) write_errno_and_exit(exec_p[1], errno);
        } else if (stdout_mode == STDOUT_MODE_DISCARD) {
            int dn;
            do { dn = open("/dev/null", O_WRONLY | O_CLOEXEC); } while (dn < 0 && errno == EINTR);
            if (dn < 0) write_errno_and_exit(exec_p[1], errno);
            if (ensure_fd_ge(&dn, min_fd)) write_errno_and_exit(exec_p[1], errno);
            int d1;
            do { d1 = dup2(dn, STDOUT_FILENO); } while (d1 < 0 && errno == EINTR);
            if (d1 < 0) write_errno_and_exit(exec_p[1], errno);
            close(dn);
        } else if (stdout_mode == STDOUT_MODE_INHERIT && orig_stdout_open) {
            int fl = fcntl(STDOUT_FILENO, F_GETFD, 0);
            if (fl >= 0 && (fl & FD_CLOEXEC)) (void)fcntl(STDOUT_FILENO, F_SETFD, fl & ~FD_CLOEXEC);
        }

        /* Step 3: stderr (fd 2) — always AFTER stdout */
        if (stderr_mode == STDERR_MODE_CAPTURE || stderr_mode == STDERR_MODE_FILE_TRUNC ||
            stderr_mode == STDERR_MODE_FILE_APPEND) {
            int d2;
            do { d2 = dup2(target_err, STDERR_FILENO); } while (d2 < 0 && errno == EINTR);
            if (d2 < 0) write_errno_and_exit(exec_p[1], errno);
        } else if (stderr_mode == STDERR_MODE_TO_STDOUT) {
            if (stdout_mode != STDOUT_MODE_INHERIT || orig_stdout_open) {
                int d2;
                do { d2 = dup2(STDOUT_FILENO, STDERR_FILENO); } while (d2 < 0 && errno == EINTR);
                if (d2 < 0) write_errno_and_exit(exec_p[1], errno);
            } else {
                close(STDERR_FILENO);
            }
        } else if (stderr_mode == STDERR_MODE_DISCARD) {
            int dn;
            do { dn = open("/dev/null", O_WRONLY | O_CLOEXEC); } while (dn < 0 && errno == EINTR);
            if (dn < 0) write_errno_and_exit(exec_p[1], errno);
            if (ensure_fd_ge(&dn, min_fd)) write_errno_and_exit(exec_p[1], errno);
            int d2;
            do { d2 = dup2(dn, STDERR_FILENO); } while (d2 < 0 && errno == EINTR);
            if (d2 < 0) write_errno_and_exit(exec_p[1], errno);
            close(dn);
        } else if (stderr_mode == STDERR_MODE_INHERIT && orig_stderr_open) {
            int fl = fcntl(STDERR_FILENO, F_GETFD, 0);
            if (fl >= 0 && (fl & FD_CLOEXEC)) (void)fcntl(STDERR_FILENO, F_SETFD, fl & ~FD_CLOEXEC);
        }

        /* Step 4: timing control pipe (fd 3) */
        if (has_timing) {
            int d3;
            do { d3 = dup2(ctl_p[1], PROC_TIMING_CHILD_FD); } while (d3 < 0 && errno == EINTR);
            if (d3 < 0) write_errno_and_exit(exec_p[1], errno);
        }

        if (strchr(argv[0], '/') == NULL && lookup_env_path(PROC_ENVIRON)[0] == '\0') {
            write_errno_and_exit(exec_p[1], ENOENT);
        }

        execvp(argv[0], argv);
        write_errno_and_exit(exec_p[1], errno);
    }

    free(argv);
    free(child_envp);
    if (in_fd >= 0) { close(in_fd); in_fd = -1; }
    if (in_p[0] >= 0) { close(in_p[0]); in_p[0] = -1; }
    if (out_fd >= 0) { close(out_fd); out_fd = -1; }
    if (out_p[1] >= 0) { close(out_p[1]); out_p[1] = -1; }
    if (err_fd >= 0) { close(err_fd); err_fd = -1; }
    if (err_p[1] >= 0) { close(err_p[1]); err_p[1] = -1; }
    close(exec_p[1]); exec_p[1] = -1;
    if (ctl_p[1] >= 0) { close(ctl_p[1]); ctl_p[1] = -1; }
#if PROC_HAVE_LINUX_PERF
    if (go_p[0] >= 0) { close(go_p[0]); go_p[0] = -1; }
    if (use_pmu) {
        int cyc_err = 0, inst_err = 0;
        cyc_fd = linux_perf_open_one(pid, PERF_COUNT_HW_CPU_CYCLES, -1, g_linux_pmu_exclude_hv);
        if (cyc_fd < 0) cyc_err = errno;
        inst_fd = linux_perf_open_one(pid, PERF_COUNT_HW_INSTRUCTIONS, cyc_fd, g_linux_pmu_exclude_hv);
        if (inst_fd < 0 && cyc_fd >= 0) {
            inst_fd = linux_perf_open_one(pid, PERF_COUNT_HW_INSTRUCTIONS, -1, g_linux_pmu_exclude_hv);
        }
        if (inst_fd < 0) inst_err = errno;
        /* If self-probe succeeded but cross-PID perf_event_open is denied (e.g. Yama ptrace_scope >= 2),
           latch PMU unavailable so subsequent spawns skip the handshake and failing syscalls. */
        if (cyc_fd < 0 && inst_fd < 0 &&
            (cyc_err == EACCES || cyc_err == EPERM || cyc_err == ENOSYS) &&
            (inst_err == EACCES || inst_err == EPERM || inst_err == ENOSYS)) {
            linux_pmu_disable();
        }
    }
    if (go_p[1] >= 0) {
        char go_byte = 'g';
        ssize_t gw;
        do { gw = write(go_p[1], &go_byte, 1); } while (gw < 0 && errno == EINTR);
        (void)gw;
        close(go_p[1]);
        go_p[1] = -1;
    }
#endif

    /* Synchronize start_ns with execvp(2): exec_p[1] has FD_CLOEXEC so EOF fires right at execve,
       or sizeof(int) bytes arrive immediately on pre-exec failure. */
    (void)read_exec_errno(exec_p[0], &spawn_err);
    close(exec_p[0]); exec_p[0] = -1;
    start_ns = mono_ns();
#endif

    if (in_p[1] >= 0) {
        set_nonblock(in_p[1]);
#if defined(__APPLE__) && defined(F_SETNOSIGPIPE)
        (void)fcntl(in_p[1], F_SETNOSIGPIPE, 1);
#endif
    }
    set_nonblock(out_p[0]);
    set_nonblock(err_p[0]);
    set_nonblock(ctl_p[0]);

    int in_open  = (in_p[1] >= 0 && spawn_err == 0) ? 1 : 0;
    int out_open = (out_p[0] >= 0) ? 1 : 0;
    int err_open = (err_p[0] >= 0) ? 1 : 0;
    int ctl_open = (ctl_p[0] >= 0) ? 1 : 0;
    size_t stdin_off = 0;
    int to_state = TO_NONE;
    uint64_t term_sent_ns = 0;
    child_wait_t cw;
    memset(&cw, 0, sizeof(cw));
    cw.exited = (spawn_err != 0) ? 1 : 0;
    cw.end_ns = cw.exited ? start_ns : 0;
    ctl_t ctl;
    memset(&ctl, 0, sizeof(ctl));

    uint64_t last_mem_poll_ns = start_ns;
    uint64_t pgroup_anon_peak_bytes = 0;
    int saw_pgroup_anon = 0;

#if defined(__APPLE__)
    int kq = cw.exited ? -1 : kqueue();
    if (kq >= 0) {
        (void)fcntl(kq, F_SETFD, FD_CLOEXEC);
        struct kevent evs[5];
        int nevs = 0;
        EV_SET(&evs[nevs++], (uintptr_t)pid, EVFILT_PROC, EV_ADD | EV_ONESHOT, NOTE_EXIT, 0, NULL);
        if (ctl_open) EV_SET(&evs[nevs++], (uintptr_t)ctl_p[0], EVFILT_READ, EV_ADD, 0, 0, NULL);
        if (out_open) EV_SET(&evs[nevs++], (uintptr_t)out_p[0], EVFILT_READ, EV_ADD, 0, 0, NULL);
        if (err_open) EV_SET(&evs[nevs++], (uintptr_t)err_p[0], EVFILT_READ, EV_ADD, 0, 0, NULL);
        if (in_open)  EV_SET(&evs[nevs++], (uintptr_t)in_p[1],  EVFILT_WRITE, EV_ADD, 0, 0, NULL);
        for (int i = 0; i < nevs; i++) {
            int kr;
            do { kr = kevent(kq, &evs[i], 1, NULL, 0, NULL); } while (kr < 0 && errno == EINTR);
            if (kr < 0) {
                if (i == 0 && errno == ESRCH) {
                    cw.exited = 1; cw.end_ns = mono_ns();
                } else {
                    close(kq);
                    kq = -1;
                }
                break;
            }
        }
        if (kq >= 0 && !cw.exited) (void)check_exited(pid, &cw);
    }
    if (poll_pgroup_mem && !cw.exited && pid > 0) {
        int np0 = 0;
        uint64_t cur0 = query_darwin_pgroup_phys_footprint(pid, &np0);
        if (np0 > 0 && cur0 > 0) {
            saw_pgroup_anon = 1;
            if (cur0 > pgroup_anon_peak_bytes) pgroup_anon_peak_bytes = cur0;
        }
        last_mem_poll_ns = mono_ns();
    }
    while (!cw.exited) {
        if (handle_timeout(pid, start_ns, has_timeout, timeout_ms, kill_grace_ms,
                           &to_state, &term_sent_ns, &ints[2], &cw)) break;
        if (to_state != TO_NONE && in_open) {
            close_stdin_pipe_kq(kq, &in_p[1], &in_open);
        }
        if (kq >= 0) {
            struct kevent fired[8];
            struct timespec ts;
            const struct timespec *ts_ptr = NULL;
            if (poll_pgroup_mem) {
                uint64_t now_pre = mono_ns();
                uint64_t mem_cadence_ms = mem_poll_wait_cap_ms(now_pre, start_ns, last_mem_poll_ns);
                uint64_t wait_ms = compute_loop_wait_ms(has_timeout, to_state, start_ns, timeout_ms,
                                                        term_sent_ns, kill_grace_ms, mem_cadence_ms);
                ts.tv_sec = (time_t)(wait_ms / 1000ull);
                ts.tv_nsec = (long)((wait_ms % 1000ull) * 1000000ull);
                ts_ptr = &ts;
            } else if (has_timeout && to_state != TO_KILL_SENT) {
                uint64_t wait_ms = compute_loop_wait_ms(has_timeout, to_state, start_ns, timeout_ms,
                                                        term_sent_ns, kill_grace_ms, 60000ull);
                ts.tv_sec = (time_t)(wait_ms / 1000ull);
                ts.tv_nsec = (long)((wait_ms % 1000ull) * 1000000ull);
                ts_ptr = &ts;
            }
            int nev = kevent(kq, NULL, 0, fired, 8, ts_ptr);
            if (nev < 0) {
                if (errno != EINTR) {
                    close(kq);
                    kq = -1;
                }
            } else {
                /* Process timing control events first so stdout/stdin bursts do not delay READY/DONE timestamps. */
                for (int i = 0; i < nev; i++) {
                    if (ctl_open && fired[i].filter == EVFILT_READ &&
                        fired[i].ident == (uintptr_t)ctl_p[0]) {
                        drain_ctl_nb(ctl_p[0], &ctl, &ctl_open);
                        if (!ctl_open) kq_del_filter(kq, ctl_p[0], EVFILT_READ);
                    }
                }
                for (int i = 0; i < nev; i++) {
                    if (fired[i].filter == EVFILT_PROC) {
                        cw.exited = 1; cw.end_ns = mono_ns();
                    } else if (out_open && fired[i].filter == EVFILT_READ &&
                               fired[i].ident == (uintptr_t)out_p[0]) {
                        drain_nb(out_p[0], &ob, &out_open);
                        if (!out_open) kq_del_filter(kq, out_p[0], EVFILT_READ);
                    } else if (err_open && fired[i].filter == EVFILT_READ &&
                               fired[i].ident == (uintptr_t)err_p[0]) {
                        drain_nb(err_p[0], &eb, &err_open);
                        if (!err_open) kq_del_filter(kq, err_p[0], EVFILT_READ);
                    } else if (in_open && fired[i].filter == EVFILT_WRITE &&
                               fired[i].ident == (uintptr_t)in_p[1]) {
                        if (fired[i].flags & EV_EOF) {
                            close_stdin_pipe_kq(kq, &in_p[1], &in_open);
                        } else {
                            feed_stdin_nb(in_p[1], stdin_data, stdin_len, &stdin_off, &in_open);
                            if (!in_open) close_stdin_pipe_kq(kq, &in_p[1], &in_open);
                        }
                    }
                }
            }
        } else {
            size_t prev_out = ob.len, prev_err = eb.len, prev_in = stdin_off;
            int prev_ctl_open = ctl_open, prev_out_open = out_open, prev_err_open = err_open, prev_in_open = in_open;
            drain_ctl_nb(ctl_p[0], &ctl, &ctl_open);
            if (in_open) {
                feed_stdin_nb(in_p[1], stdin_data, stdin_len, &stdin_off, &in_open);
                if (!in_open && in_p[1] >= 0) { close(in_p[1]); in_p[1] = -1; }
            }
            drain_nb(out_p[0], &ob, &out_open);
            drain_nb(err_p[0], &eb, &err_open);
            if (ob.len == prev_out && eb.len == prev_err && stdin_off == prev_in &&
                ctl_open == prev_ctl_open && out_open == prev_out_open &&
                err_open == prev_err_open && in_open == prev_in_open) {
                struct timespec sl = {0, 1000000};
                nanosleep(&sl, NULL);
            }
        }
        if (!cw.exited) (void)check_exited(pid, &cw);
        if (poll_pgroup_mem && !cw.exited && pid > 0) {
            uint64_t now_m = mono_ns();
            uint64_t iv_ns = mem_poll_interval_ms((now_m >= start_ns) ? (now_m - start_ns) : 0ull) * 1000000ull;
            if (now_m >= last_mem_poll_ns && (now_m - last_mem_poll_ns) >= iv_ns) {
                int np = 0;
                uint64_t cur_mem = query_darwin_pgroup_phys_footprint(pid, &np);
                if (np > 0 && cur_mem > 0) {
                    saw_pgroup_anon = 1;
                    if (cur_mem > pgroup_anon_peak_bytes) pgroup_anon_peak_bytes = cur_mem;
                }
                last_mem_poll_ns = mono_ns();
            }
        }
    }
    if (kq >= 0) close(kq);
#else
    int pidfd = -1;
#if defined(__linux__) && defined(SYS_pidfd_open)
    if (!cw.exited) {
        pidfd = (int)syscall(SYS_pidfd_open, pid, 0u);
        if (pidfd >= 0) {
            int fl = fcntl(pidfd, F_GETFD, 0);
            if (fl >= 0) (void)fcntl(pidfd, F_SETFD, fl | FD_CLOEXEC);
        }
    }
#endif
#if defined(__linux__)
    if (poll_pgroup_mem && !cw.exited && pid > 0) {
        int np0 = 0;
        uint64_t cur0 = query_linux_pgroup_anon_bytes(pid, &np0);
        if (np0 > 0 && cur0 > 0) {
            saw_pgroup_anon = 1;
            if (cur0 > pgroup_anon_peak_bytes) pgroup_anon_peak_bytes = cur0;
        }
        last_mem_poll_ns = mono_ns();
    }
#endif
    while (!cw.exited) {
        if (handle_timeout(pid, start_ns, has_timeout, timeout_ms, kill_grace_ms,
                           &to_state, &term_sent_ns, &ints[2], &cw)) break;
        if (to_state != TO_NONE && in_open) {
            if (in_p[1] >= 0) { close(in_p[1]); in_p[1] = -1; }
            in_open = 0;
        }
        struct pollfd pfds[5]; int nfds = 0;
        int pidfd_idx = -1, in_idx = -1;
        if (pidfd >= 0) { pidfd_idx = nfds; pfds[nfds].fd = pidfd; pfds[nfds].events = POLLIN; pfds[nfds].revents = 0; nfds++; }
        if (ctl_open) { pfds[nfds].fd = ctl_p[0]; pfds[nfds].events = POLLIN; pfds[nfds].revents = 0; nfds++; }
        if (out_open) { pfds[nfds].fd = out_p[0]; pfds[nfds].events = POLLIN; pfds[nfds].revents = 0; nfds++; }
        if (err_open) { pfds[nfds].fd = err_p[0]; pfds[nfds].events = POLLIN; pfds[nfds].revents = 0; nfds++; }
        if (in_open)  { in_idx = nfds; pfds[nfds].fd = in_p[1]; pfds[nfds].events = POLLOUT; pfds[nfds].revents = 0; nfds++; }
        if (nfds > 0) {
            int poll_ms = -1;
            if (poll_pgroup_mem) {
#if defined(__linux__)
                uint64_t now_pre = mono_ns();
                uint64_t cap_ms = mem_poll_wait_cap_ms(now_pre, start_ns, last_mem_poll_ns);
#else
                uint64_t cap_ms = (pidfd >= 0) ? 100 : 10;
#endif
                poll_ms = (int)compute_loop_wait_ms(has_timeout, to_state, start_ns, timeout_ms,
                                                    term_sent_ns, kill_grace_ms, cap_ms);
            } else if (pidfd >= 0) {
                if (has_timeout && to_state != TO_KILL_SENT) {
                    poll_ms = (int)compute_loop_wait_ms(has_timeout, to_state, start_ns, timeout_ms,
                                                        term_sent_ns, kill_grace_ms, 60000ull);
                } else {
                    poll_ms = -1;
                }
            } else {
                poll_ms = (int)compute_loop_wait_ms(has_timeout, to_state, start_ns, timeout_ms,
                                                    term_sent_ns, kill_grace_ms, 10ull);
            }
            int pr = poll(pfds, (nfds_t)nfds, poll_ms);
            if (pr > 0) {
                /* Process timing control events first so stdout/stdin bursts do not delay READY/DONE timestamps. */
                drain_ctl_nb(ctl_p[0], &ctl, &ctl_open);
                if (pidfd_idx >= 0 && pfds[pidfd_idx].revents != 0) {
                    if (!check_exited(pid, &cw)) {
                        close(pidfd); pidfd = -1;
                    }
                }
                drain_nb(out_p[0], &ob, &out_open);
                drain_nb(err_p[0], &eb, &err_open);
                if (in_idx >= 0 && pfds[in_idx].revents != 0) {
                    if (pfds[in_idx].revents & (POLLERR | POLLHUP | POLLNVAL)) {
                        close(in_p[1]); in_p[1] = -1; in_open = 0;
                    } else if (pfds[in_idx].revents & POLLOUT) {
                        feed_stdin_nb(in_p[1], stdin_data, stdin_len, &stdin_off, &in_open);
                        if (!in_open && in_p[1] >= 0) { close(in_p[1]); in_p[1] = -1; }
                    }
                }
            } else if (pr < 0 && errno != EINTR) {
                struct timespec sl = {0, 1000000};
                nanosleep(&sl, NULL);
            }
        } else {
            struct timespec sl = {0, 100000};
            nanosleep(&sl, NULL);
        }
        if (!cw.exited && pidfd < 0) (void)check_exited(pid, &cw);
#if defined(__linux__)
        if (poll_pgroup_mem && !cw.exited && pid > 0) {
            uint64_t now_m = mono_ns();
            uint64_t iv_ns = mem_poll_interval_ms((now_m >= start_ns) ? (now_m - start_ns) : 0ull) * 1000000ull;
            if (now_m >= last_mem_poll_ns && (now_m - last_mem_poll_ns) >= iv_ns) {
                int np = 0;
                uint64_t cur_mem = query_linux_pgroup_anon_bytes(pid, &np);
                if (np > 0 && cur_mem > 0) {
                    saw_pgroup_anon = 1;
                    if (cur_mem > pgroup_anon_peak_bytes) pgroup_anon_peak_bytes = cur_mem;
                }
                last_mem_poll_ns = mono_ns();
            }
        }
#endif
    }
    if (pidfd >= 0) close(pidfd);
#endif
    (void)last_mem_poll_ns;
    (void)pgroup_anon_peak_bytes;
    (void)saw_pgroup_anon;
    if (in_p[1] >= 0) { close(in_p[1]); in_p[1] = -1; in_open = 0; }

    /* Drain bounded control events immediately at exit, then sweep/reap the process group BEFORE
       the bounded final stdout/stderr flush so a flooding grandchild can never block kill(-pid). */
    drain_ctl_nb(ctl_p[0], &ctl, &ctl_open);
    uint64_t end_clamped = (cw.end_ns >= start_ns) ? cw.end_ns : start_ns;
    nats[0] = end_clamped - start_ns;
    if (spawn_err == 0 && ctl.saw_ready) {
        uint64_t r_ns = (ctl.ready_ns < start_ns) ? start_ns
                      : ((ctl.ready_ns > end_clamped) ? end_clamped : ctl.ready_ns);
        uint64_t s_end = ctl.saw_done
            ? ((ctl.done_ns < r_ns) ? r_ns : ((ctl.done_ns > end_clamped) ? end_clamped : ctl.done_ns))
            : end_clamped;
        ints[5] = 1;
        ints[6] = ctl.saw_done ? 1 : 0;
        nats[4] = r_ns - start_ns;
        nats[5] = s_end - r_ns;
        nats[6] = end_clamped - s_end;
    }

#if defined(__APPLE__)
    if (spawn_err == 0 && !cw.reaped && pid > 0) {
        if (poll_pgroup_mem) {
            int np_final = 0;
            uint64_t cur_final = query_darwin_pgroup_phys_footprint(pid, &np_final);
            if (np_final > 0 && cur_final > 0) {
                saw_pgroup_anon = 1;
                if (cur_final > pgroup_anon_peak_bytes) pgroup_anon_peak_bytes = cur_final;
            }
        }
        if (collect_hw_counters || poll_pgroup_mem) {
            darwin_rusage_t dru;
            if (query_darwin_rusage(pid, &dru)) {
                if (poll_pgroup_mem && dru.peak_mem_bytes > 0) {
                    saw_pgroup_anon = 1;
                    if (dru.peak_mem_bytes > pgroup_anon_peak_bytes)
                        pgroup_anon_peak_bytes = dru.peak_mem_bytes;
                }
                if (collect_hw_counters) {
                    nats[7] = dru.instructions;
                    nats[8] = dru.cycles;
                    if (dru.has_pcore) {
                        ints[7] = 1;
                        nats[9] = dru.p_instructions;
                        nats[10] = dru.p_cycles;
                    }
                }
            }
        }
    }
#endif

    /* Kill any detached grandchildren still in the child's process group before reaping `pid`
       (while `pid` is still a zombie so its pgid cannot be recycled). */
    if (spawn_err == 0 && !cw.reaped && pid > 0) {
        (void)kill(-pid, SIGKILL);
        if (ints[2]) (void)kill(pid, SIGKILL);
    }

    int st = cw.status;
    pid_t wr = cw.reaped ? pid : -1;
#if PROC_HAVE_WAIT4
    struct rusage ru = cw.ru;
    if (!cw.reaped && pid > 0) {
        memset(&ru, 0, sizeof(ru));
        do { wr = wait4(pid, &st, 0, &ru); } while (wr < 0 && errno == EINTR);
    }
#else
    if (!cw.reaped && pid > 0) {
        wr = waitpid_retry(pid, &st, 0);
    }
#endif
    if (spawn_err == 0) {
        size_t final_out_cap = ints[2] ? MAX_IO_DRAIN_PER_CALL : (ob.max_bytes + MAX_IO_DRAIN_PER_CALL);
        size_t final_err_cap = ints[2] ? MAX_IO_DRAIN_PER_CALL : (eb.max_bytes + MAX_IO_DRAIN_PER_CALL);
        drain_nb_cap(out_p[0], &ob, &out_open, final_out_cap);
        drain_nb_cap(err_p[0], &eb, &err_open, final_err_cap);
#if PROC_HAVE_WAIT4
        if (wr == pid && pid > 0) {
            if (nats[1] == 0 && ru.ru_utime.tv_sec >= 0 && ru.ru_utime.tv_usec >= 0) {
                nats[1] = (uint64_t)ru.ru_utime.tv_sec * 1000000000ull +
                          (uint64_t)ru.ru_utime.tv_usec * 1000ull;
            }
            if (nats[2] == 0 && ru.ru_stime.tv_sec >= 0 && ru.ru_stime.tv_usec >= 0) {
                nats[2] = (uint64_t)ru.ru_stime.tv_sec * 1000000000ull +
                          (uint64_t)ru.ru_stime.tv_usec * 1000ull;
            }
            if (nats[3] == 0 && ru.ru_maxrss > 0) {
#if defined(__APPLE__)
                nats[3] = (uint64_t)ru.ru_maxrss;
#else
                nats[3] = (uint64_t)ru.ru_maxrss * 1024ull;
#endif
            }
            ints[8]  = 1;
            nats[11] = (ru.ru_minflt > 0) ? (uint64_t)ru.ru_minflt : 0ull;
            nats[12] = (ru.ru_majflt > 0) ? (uint64_t)ru.ru_majflt : 0ull;
            nats[13] = (ru.ru_nvcsw  > 0) ? (uint64_t)ru.ru_nvcsw  : 0ull;
            nats[14] = (ru.ru_nivcsw > 0) ? (uint64_t)ru.ru_nivcsw : 0ull;
        }
#endif
        if (saw_pgroup_anon) {
            if (pgroup_anon_peak_bytes > nats[3]) nats[3] = pgroup_anon_peak_bytes;
            if (ints[9] == 0) {
                ints[9] = 1;
                nats[15] = pgroup_anon_peak_bytes;
            }
        }
#if PROC_HAVE_LINUX_PERF
        if (cyc_fd >= 0) (void)ioctl(cyc_fd, PERF_EVENT_IOC_DISABLE, 0UL);
        if (inst_fd >= 0) (void)ioctl(inst_fd, PERF_EVENT_IOC_DISABLE, 0UL);
        if (inst_fd >= 0) nats[7] = read_linux_perf_counter(inst_fd);
        if (cyc_fd >= 0)  nats[8] = read_linux_perf_counter(cyc_fd);
#endif
        if (wr < 0) {
            ints[0] = EXIT_KIND_UNKNOWN;
            ints[1] = 0;
        } else if (WIFEXITED(st)) {
            ints[0] = EXIT_KIND_EXITED;
            ints[1] = WEXITSTATUS(st);
        } else if (WIFSIGNALED(st)) {
            ints[0] = EXIT_KIND_SIGNALED;
            ints[1] = WTERMSIG(st);
        } else {
            ints[0] = EXIT_KIND_UNKNOWN;
            ints[1] = 0;
        }
    }
    ints[3] = ob.truncated;
    ints[4] = eb.truncated;

close_pipes:
    if (spawn_err != 0) {
        memset(ints, 0, sizeof(ints));
        ints[0] = EXIT_KIND_SPAWN_FAILED;
        ints[1] = (int64_t)spawn_err;
        memset(nats, 0, sizeof(nats));
        ob.len = 0;
        eb.len = 0;
    }
    if (in_fd >= 0) close(in_fd);
    if (in_p[0] >= 0) close(in_p[0]);
    if (in_p[1] >= 0) close(in_p[1]);
    if (out_fd >= 0) close(out_fd);
    if (out_p[0] >= 0) close(out_p[0]);
    if (out_p[1] >= 0) close(out_p[1]);
    if (err_fd >= 0) close(err_fd);
    if (err_p[0] >= 0) close(err_p[0]);
    if (err_p[1] >= 0) close(err_p[1]);
#if !defined(__APPLE__)
    if (exec_p[0] >= 0) close(exec_p[0]);
    if (exec_p[1] >= 0) close(exec_p[1]);
#if PROC_HAVE_LINUX_PERF
    if (go_p[0] >= 0) close(go_p[0]);
    if (go_p[1] >= 0) close(go_p[1]);
    if (inst_fd >= 0) close(inst_fd);
    if (cyc_fd >= 0) close(cyc_fd);
#endif
#endif
    if (ctl_p[0] >= 0) close(ctl_p[0]);
    if (ctl_p[1] >= 0) close(ctl_p[1]);
    return mk_wire(ints, nats, &ob, &eb);
}

/* Query live child rusage telemetry
   `[userNs, sysNs, peakMemBytes, instructions, cycles, pCoreInstructions, pCoreCycles, hasPCore]`
   on macOS for persistent worker processes (returns zeros on non-Apple or inaccessible PIDs). */
LEAN_EXPORT lean_obj_res lean_process_pid_rusage(uint32_t pid) {
    uint64_t out[8] = {0, 0, 0, 0, 0, 0, 0, 0};
#if defined(__APPLE__)
    if (pid > 0 && pid <= (uint32_t)INT32_MAX) {
        darwin_rusage_t dru;
        if (query_darwin_rusage((pid_t)pid, &dru)) {
            out[0] = dru.user_ns;
            out[1] = dru.sys_ns;
            out[2] = dru.peak_mem_bytes;
            out[3] = dru.instructions;
            out[4] = dru.cycles;
            if (dru.has_pcore) {
                out[5] = dru.p_instructions;
                out[6] = dru.p_cycles;
                out[7] = 1;
            }
        }
    }
#else
    (void)pid;
#endif
    lean_object *arr = lean_alloc_array(8, 8);
    for (int i = 0; i < 8; i++) {
        lean_array_set_core(arr, (size_t)i, lean_uint64_to_nat(out[i]));
    }
    return lean_io_result_mk_ok(arr);
}

/* Query live process-group anonymous/physical memory in bytes for `pgid` (macOS: summed
   `ri_phys_footprint` over `PROC_PGRP_ONLY`; Linux: summed `Pss_Anon` / `RssAnon`). */
LEAN_EXPORT lean_obj_res lean_process_pgroup_anon_mem(uint32_t pgid) {
    uint64_t bytes = 0;
    if (pgid > 0 && pgid <= (uint32_t)INT32_MAX) {
#if defined(__APPLE__)
        int np = 0;
        bytes = query_darwin_pgroup_phys_footprint((pid_t)pgid, &np);
#elif defined(__linux__)
        int np = 0;
        bytes = query_linux_pgroup_anon_bytes((pid_t)pgid, &np);
#endif
    }
    return lean_io_result_mk_ok(lean_uint64_to_nat(bytes));
}

/* ============================================================================
   Persistent session-isolated worker process lifecycle (`Process.Worker`)
   ============================================================================ */

typedef struct {
    pthread_mutex_t mu;
    pid_t pid;
    int stop_kill;      /* set under mu before waitpid so kill/pid never touch a reaped PID */
    int reaped;         /* set under mu after waitpid completes */
    int wait_kind;      /* EXIT_KIND_EXITED / EXIT_KIND_SIGNALED / EXIT_KIND_UNKNOWN */
    uint32_t wait_val;  /* exit code (0..255) or terminating signal number */
    int fds[3];         /* 0=stdin (inTask), 1=stdout (outTask), 2=stderr (errTask) */
} worker_proc_t;

static pthread_once_t g_worker_class_once = PTHREAD_ONCE_INIT;
static lean_external_class *g_worker_class = NULL;

static void worker_proc_finalize(void *data) {
    worker_proc_t *wp = (worker_proc_t *)data;
    if (!wp) return;
    for (int i = 0; i < 3; i++) {
        if (wp->fds[i] >= 0) { close(wp->fds[i]); wp->fds[i] = -1; }
    }
    if (!wp->reaped && wp->pid > 0) {
        int st = 0;
        (void)waitpid_retry(wp->pid, &st, WNOHANG);
    }
    pthread_mutex_destroy(&wp->mu);
    free(wp);
}

static void worker_proc_foreach(void *data, b_lean_obj_arg f) { (void)data; (void)f; }
static void init_worker_class(void) { g_worker_class = lean_register_external_class(worker_proc_finalize, worker_proc_foreach); }

static int write_all_fd(int fd, const uint8_t *p, size_t n) {
    size_t off = 0;
    while (off < n) {
        ssize_t w = write(fd, p + off, n - off);
        if (w > 0) off += (size_t)w;
        else if (w < 0 && errno == EINTR) continue;
        else return 0;
    }
    return 1;
}

/* Decode spawn errno via Lean's native IO.Error decoder.
   Passes non-NULL `fname` only for `ENOENT`/`EINTR` (preserving path context and avoiding
   NULL-fname asserts on older Lean runtimes) and `NULL` for all other errnos (satisfying
   `lean_assert(fname == nullptr)` in `decode_uv_error_impl` for `EIO`/`ETXTBSY`/etc.). */
static lean_obj_res worker_spawn_err(int err, b_lean_obj_arg fname) {
    int e = (err != 0) ? err : EIO;
    b_lean_obj_arg fn = (e == ENOENT || e == EINTR) ? fname : NULL;
    return lean_io_result_mk_error(lean_decode_io_error(e, fn));
}

/* Spawn a persistent session-isolated worker process with piped stdin/stdout/stderr,
   optional Apple Silicon P-core `taskpolicy -a --`, and pre-exec `RLIMIT_STACK` boost. */
LEAN_EXPORT lean_obj_res lean_process_worker_spawn(
    b_lean_obj_arg argv_arr,
    b_lean_obj_arg cwd_str,
    b_lean_obj_arg env_arr,
    uint8_t env_clear,
    uint8_t prefer_pcores,
    uint64_t min_stack_bytes
) {
    ensure_sigpipe_ignored();
    if (prefer_pcores) ensure_darwin_pcores();

    const char *cwd = NULL;
    size_t cwd_len = 0;
    if (!lean_cstr_no_nul(cwd_str, &cwd, &cwd_len))
        return worker_spawn_err(EINVAL, cwd_str);
    if (cwd_len == 0) cwd = NULL;

    size_t argc = 0;
    int err = 0;
    char **argv = build_child_argv(argv_arr, &argc, &err);
    if (!argv) return worker_spawn_err(err, cwd_str);
    b_lean_obj_arg exe_obj = lean_array_get_core(argv_arr, 0);
    if (argv[0][0] == '\0') {
        free(argv);
        return worker_spawn_err(EINVAL, exe_obj);
    }

    char **child_envp = build_child_envp(env_arr, env_clear, &err);
    if (err != 0) {
        free(argv);
        return worker_spawn_err(err, exe_obj);
    }

    int min_fd = PROC_TIMING_CHILD_FD + 1;
    int in_p[2] = {-1, -1}, out_p[2] = {-1, -1}, err_p[2] = {-1, -1};
#if !defined(__APPLE__)
    int exec_p[2] = {-1, -1};
#endif
    pid_t pid = -1;

    if (make_pipe_cloexec_ge(in_p, min_fd) ||
        make_pipe_cloexec_ge(out_p, min_fd) ||
        make_pipe_cloexec_ge(err_p, min_fd)) {
        err = errno;
        goto fail;
    }

#if defined(__APPLE__)
    uint64_t start_ns = 0;
    int sp_rc = darwin_spawn_child(
        argv, argc, cwd, child_envp, prefer_pcores, min_stack_bytes,
        0, 0, 0,
        STDIN_MODE_BYTES, &in_p[0],
        STDOUT_MODE_CAPTURE, &out_p[1],
        STDERR_MODE_CAPTURE, &err_p[1],
        NULL, &pid, &start_ns
    );
    (void)start_ns;
    free(argv);       argv = NULL;
    free(child_envp); child_envp = NULL;
    close(in_p[0]);   in_p[0] = -1;
    close(out_p[1]);  out_p[1] = -1;
    close(err_p[1]);  err_p[1] = -1;
    if (sp_rc != 0 || pid <= 0) {
        err = (sp_rc != 0) ? sp_rc : EIO;
        goto fail;
    }
#else
    if (make_pipe_cloexec_ge(exec_p, min_fd)) { err = errno; goto fail; }
    pid = fork();
    if (pid < 0) { err = errno; goto fail; }
    if (pid == 0) {
        (void)signal(SIGPIPE, SIG_DFL);
        if (setsid() < 0) (void)setpgid(0, 0);
        close(exec_p[0]); close(in_p[1]); close(out_p[0]); close(err_p[0]);
        apply_min_stack_limit(min_stack_bytes);
        if (cwd && chdir(cwd) != 0) write_errno_and_exit(exec_p[1], errno);
        if (child_envp) PROC_ENVIRON = child_envp;
        int srcs[3] = { in_p[0], out_p[1], err_p[1] };
        int dsts[3] = { STDIN_FILENO, STDOUT_FILENO, STDERR_FILENO };
        for (int i = 0; i < 3; i++) {
            int d;
            do { d = dup2(srcs[i], dsts[i]); } while (d < 0 && errno == EINTR);
            if (d < 0) write_errno_and_exit(exec_p[1], errno);
            close(srcs[i]);
        }
        if (strchr(argv[0], '/') == NULL && lookup_env_path(PROC_ENVIRON)[0] == '\0')
            write_errno_and_exit(exec_p[1], ENOENT);
        execvp(argv[0], argv);
        write_errno_and_exit(exec_p[1], errno);
    }
    free(argv);       argv = NULL;
    free(child_envp); child_envp = NULL;
    close(exec_p[1]); exec_p[1] = -1;
    close(in_p[0]);   in_p[0] = -1;
    close(out_p[1]);  out_p[1] = -1;
    close(err_p[1]);  err_p[1] = -1;
    int child_err = 0;
    int had_err = read_exec_errno(exec_p[0], &child_err);
    close(exec_p[0]); exec_p[0] = -1;
    if (had_err) {
        int wst = 0;
        (void)waitpid_retry(pid, &wst, 0);
        pid = -1;
        err = child_err;
        goto fail;
    }
#endif

#if defined(__APPLE__) && defined(F_SETNOSIGPIPE)
    (void)fcntl(in_p[1], F_SETNOSIGPIPE, 1);
#endif
    worker_proc_t *wp = (worker_proc_t *)calloc(1, sizeof(worker_proc_t));
    if (!wp || pthread_mutex_init(&wp->mu, NULL) != 0) {
        free(wp);
        (void)kill(-pid, SIGKILL);
        (void)kill(pid, SIGKILL);
        int wst = 0;
        (void)waitpid_retry(pid, &wst, 0);
        err = ENOMEM;
        goto fail;
    }
    wp->pid = pid;
    wp->wait_kind = EXIT_KIND_UNKNOWN;
    wp->fds[0] = in_p[1];
    wp->fds[1] = out_p[0];
    wp->fds[2] = err_p[0];
    (void)pthread_once(&g_worker_class_once, init_worker_class);
    return lean_io_result_mk_ok(lean_alloc_external(g_worker_class, wp));

fail:
    free(argv);
    free(child_envp);
    if (in_p[0] >= 0)  close(in_p[0]);
    if (in_p[1] >= 0)  close(in_p[1]);
    if (out_p[0] >= 0) close(out_p[0]);
    if (out_p[1] >= 0) close(out_p[1]);
    if (err_p[0] >= 0) close(err_p[0]);
    if (err_p[1] >= 0) close(err_p[1]);
#if !defined(__APPLE__)
    if (exec_p[0] >= 0) close(exec_p[0]);
    if (exec_p[1] >= 0) close(exec_p[1]);
#endif
    return worker_spawn_err(err, exe_obj);
}

LEAN_EXPORT uint32_t lean_process_worker_pid(b_lean_obj_arg wp_obj) {
    worker_proc_t *wp = (worker_proc_t *)lean_get_external_data(wp_obj);
    pthread_mutex_lock(&wp->mu);
    uint32_t p = (!wp->stop_kill && wp->pid > 0) ? (uint32_t)wp->pid : 0u;
    pthread_mutex_unlock(&wp->mu);
    return p;
}

LEAN_EXPORT uint8_t lean_process_worker_write(b_lean_obj_arg wp_obj, b_lean_obj_arg data, uint8_t append_nl) {
    worker_proc_t *wp = (worker_proc_t *)lean_get_external_data(wp_obj);
    int fd = wp->fds[0];
    if (fd < 0) return 0;
    const uint8_t *ptr = lean_sarray_cptr(data);
    size_t len = lean_sarray_size(data);
    int ok = 1;
    if (append_nl && len <= 4096) {
        uint8_t stack_buf[4097];
        if (len > 0) memcpy(stack_buf, ptr, len);
        stack_buf[len] = (uint8_t)'\n';
        ok = write_all_fd(fd, stack_buf, len + 1);
    } else {
        if (len > 0) ok = write_all_fd(fd, ptr, len);
        if (ok && append_nl) {
            uint8_t nl = (uint8_t)'\n';
            ok = write_all_fd(fd, &nl, 1);
        }
    }
    return ok ? 1 : 0;
}

/* Read up to `max_bytes` from stdout (`is_stderr == 0`, `fds[1]`) or stderr (`is_stderr != 0`, `fds[2]`). */
LEAN_EXPORT lean_obj_res lean_process_worker_read(b_lean_obj_arg wp_obj, uint8_t is_stderr, uint32_t max_bytes) {
    worker_proc_t *wp = (worker_proc_t *)lean_get_external_data(wp_obj);
    int fd = wp->fds[is_stderr ? 2 : 1];
    if (fd < 0 || max_bytes == 0) return lean_alloc_sarray(1, 0, 0);
    size_t cap = (max_bytes > 65536u) ? 65536u : (size_t)max_bytes;
    char stack_buf[4096];
    char *buf = (cap <= sizeof(stack_buf)) ? stack_buf : (char *)malloc(cap);
    if (!buf) return lean_alloc_sarray(1, 0, 0);
    ssize_t r;
    do { r = read(fd, buf, cap); } while (r < 0 && errno == EINTR);
    lean_object *ba = (r > 0) ? mk_byte_array(buf, (size_t)r) : lean_alloc_sarray(1, 0, 0);
    if (buf != stack_buf) free(buf);
    return ba;
}

/* Close one worker pipe fd (`which`: 0=stdin, 1=stdout, 2=stderr) from its sole owning task. */
LEAN_EXPORT lean_obj_res lean_process_worker_close_fd(b_lean_obj_arg wp_obj, uint8_t which) {
    worker_proc_t *wp = (worker_proc_t *)lean_get_external_data(wp_obj);
    if (which < 3 && wp->fds[which] >= 0) {
        close(wp->fds[which]);
        wp->fds[which] = -1;
    }
    return lean_box(0);
}

LEAN_EXPORT lean_obj_res lean_process_worker_kill(b_lean_obj_arg wp_obj, uint8_t force) {
    worker_proc_t *wp = (worker_proc_t *)lean_get_external_data(wp_obj);
    int sig = force ? SIGKILL : SIGTERM;
    pthread_mutex_lock(&wp->mu);
    if (!wp->stop_kill && wp->pid > 0) {
        (void)kill(-wp->pid, sig);
        (void)kill(wp->pid, sig);
    }
    pthread_mutex_unlock(&wp->mu);
    return lean_box(0);
}

/* Wait for exit, sweep same-pgid grandchildren via `kill(-pid, SIGKILL)` while the worker is still
   a zombie (preventing pgid reuse), then reap. Returns `(wait_kind << 32) | wait_val`. */
LEAN_EXPORT uint64_t lean_process_worker_wait(b_lean_obj_arg wp_obj) {
    worker_proc_t *wp = (worker_proc_t *)lean_get_external_data(wp_obj);
    pthread_mutex_lock(&wp->mu);
    if (wp->reaped || wp->pid <= 0) {
        uint64_t packed = ((uint64_t)(uint32_t)wp->wait_kind << 32) | (uint64_t)wp->wait_val;
        pthread_mutex_unlock(&wp->mu);
        return packed;
    }
    pid_t pid = wp->pid;
    pthread_mutex_unlock(&wp->mu);

    int st = 0;
    pid_t wr = -1;
    int used_waitid = 0;
#if defined(WEXITED) && defined(WNOWAIT)
    siginfo_t si;
    int w;
    do { memset(&si, 0, sizeof(si)); w = waitid(P_PID, (id_t)pid, &si, WEXITED | WNOWAIT); }
    while (w < 0 && errno == EINTR);
    if (w == 0 && si.si_pid == pid) {
        used_waitid = 1;
        pthread_mutex_lock(&wp->mu);
        if (!wp->stop_kill) { (void)kill(-pid, SIGKILL); wp->stop_kill = 1; }
        pthread_mutex_unlock(&wp->mu);
        wr = waitpid_retry(pid, &st, 0);
    } else if (w < 0 && errno == ECHILD) {
        used_waitid = 1;
        pthread_mutex_lock(&wp->mu);
        wp->stop_kill = 1;
        pthread_mutex_unlock(&wp->mu);
    }
#endif
    if (!used_waitid) {
        /* Fallback when `waitid(WNOWAIT)` is unavailable (e.g. OpenBSD or seccomp):
           poll `waitpid(WNOHANG)` under `wp->mu` so `stop_kill` is latched atomically with
           reaping and concurrent `kill`/`pid` can never touch a recycled PID. */
        for (;;) {
            pthread_mutex_lock(&wp->mu);
            if (wp->reaped) {
                uint64_t packed = ((uint64_t)(uint32_t)wp->wait_kind << 32) | (uint64_t)wp->wait_val;
                pthread_mutex_unlock(&wp->mu);
                return packed;
            }
            wr = waitpid_retry(pid, &st, WNOHANG);
            if (wr == pid || wr < 0) {
                wp->stop_kill = 1;
                pthread_mutex_unlock(&wp->mu);
                break;
            }
            pthread_mutex_unlock(&wp->mu);
            struct timespec sl = {0, 1000000};
            nanosleep(&sl, NULL);
        }
    }

    int kind = EXIT_KIND_UNKNOWN;
    uint32_t val = 0;
    if (wr == pid) {
        if (WIFEXITED(st)) { kind = EXIT_KIND_EXITED; val = (uint32_t)WEXITSTATUS(st); }
        else if (WIFSIGNALED(st)) { kind = EXIT_KIND_SIGNALED; val = (uint32_t)WTERMSIG(st); }
    }

    pthread_mutex_lock(&wp->mu);
    wp->stop_kill = 1;
    if (wr == pid || !wp->reaped) { wp->wait_kind = kind; wp->wait_val = val; wp->reaped = 1; }
    uint64_t packed = ((uint64_t)(uint32_t)wp->wait_kind << 32) | (uint64_t)wp->wait_val;
    pthread_mutex_unlock(&wp->mu);
    return packed;
}
