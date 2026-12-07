/* POSIX operations missing from Lean's process API. */
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/resource.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

#ifdef LEAN_WATCHDOG
#include <lean/lean.h>
#include <stdatomic.h>

_Static_assert(ATOMIC_INT_LOCK_FREE == 2, "signal handler requires lock-free atomics");
static _Atomic int cancelled;

static void cancel(int sig) {
    atomic_store_explicit(&cancelled, sig, memory_order_relaxed);
}

LEAN_EXPORT lean_obj_res concrete_fuzz_watch_signals(lean_obj_arg world) {
    const int signals[] = {SIGHUP, SIGINT, SIGTERM};
    struct sigaction action = {0};
    action.sa_handler = cancel;
    action.sa_flags = SA_RESTART;
    sigemptyset(&action.sa_mask);
    for (unsigned i = 0; i < sizeof(signals) / sizeof(signals[0]); ++i)
        if (sigaction(signals[i], &action, NULL) < 0)
            return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string("sigaction failed")));
    return lean_io_result_mk_ok(lean_box(0));
}

LEAN_EXPORT lean_obj_res concrete_fuzz_cancelled(lean_obj_arg world) {
    return lean_io_result_mk_ok(lean_box_uint32(atomic_load_explicit(&cancelled, memory_order_relaxed)));
}

LEAN_EXPORT lean_obj_res concrete_fuzz_signal_group(uint32_t pid, uint8_t force, lean_obj_arg world) {
    pid_t leader = (pid_t)pid;
    if (kill(-leader, force ? SIGKILL : SIGTERM) == 0)
        return lean_io_result_mk_ok(lean_box(0));
    if (errno != ESRCH)
        goto failed;
    if (force) {
        /* Cancellation can arrive before Lean's forked child calls setsid.
           Kill the unreaped leader directly, then cover a concurrent setsid. */
        if (kill(leader, SIGKILL) < 0 && errno != ESRCH)
            goto failed;
        if (kill(-leader, SIGKILL) < 0 && errno != ESRCH)
            goto failed;
    }
    return lean_io_result_mk_ok(lean_box(0));
failed:
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string("cannot signal fuzz process group")));
}
#else

static int lower_limit(int resource, rlim_t cap) {
    struct rlimit limit;
    if (getrlimit(resource, &limit) < 0)
        return -1;
    if (limit.rlim_cur > cap)
        limit.rlim_cur = cap;
    if (limit.rlim_max > cap)
        limit.rlim_max = cap;
    return setrlimit(resource, &limit);
}

static int redirect(const char *path, int target) {
    int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0600);
    if (fd < 0 || fd == target)
        return fd;
    int result = dup2(fd, target);
    close(fd);
    return result;
}

static int mark_ready(const char *path) {
    int fd = open(path, O_WRONLY | O_CREAT | O_EXCL, 0600);
    return fd < 0 ? -1 : close(fd);
}

/* The retry must acquire the lock held by the TERM-ignoring grandchild. */
static int grandchild(const char *path, const char *ready) {
    if (access(ready, F_OK) == 0) {
        int fd = open(path, O_RDWR);
        return fd < 0 || flock(fd, LOCK_EX | LOCK_NB) < 0;
    }
    /* A partial first-attempt diagnostic must neither hide the timeout nor be replayed. */
    fputs("control waiting for grandchild", stderr);
    pid_t pid = fork();
    if (pid < 0)
        return 1;
    if (pid > 0) {
        int status;
        return waitpid(pid, &status, 0) < 0 || status != 0;
    }
    int fd = open(path, O_RDWR | O_CREAT, 0600);
    if (fd < 0 || flock(fd, LOCK_EX) < 0 || signal(SIGTERM, SIG_IGN) == SIG_ERR ||
        mark_ready(ready) < 0)
        return 1;
    for (;;)
        pause();
}

static const rlim_t address_space = 64ULL * 1024 * 1024 * 1024;

static int address_space_probe(void) {
    struct rlimit limit;
    if (getrlimit(RLIMIT_AS, &limit) < 0 || limit.rlim_max > address_space)
        return 1;
    void *page = mmap(NULL, 4096, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
    if (page == MAP_FAILED)
        return 1;
    munmap(page, 4096);
    /* A PROT_NONE mapping reserves address space without allocating physical pages. */
    void *mapping = mmap(NULL, limit.rlim_cur, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
    if (mapping == MAP_FAILED)
        return errno != ENOMEM;
    munmap(mapping, limit.rlim_cur);
    return 1;
}

static int fork_probe(int expect_cap) {
    pid_t children[8];
    unsigned count = 0;
    while (count < sizeof(children) / sizeof(children[0])) {
        pid_t pid = fork();
        if (pid == 0) {
            for (;;)
                pause();
        }
        if (pid < 0)
            break;
        children[count++] = pid;
    }
    int capped = count < sizeof(children) / sizeof(children[0]) && errno == EAGAIN;
    for (unsigned i = 0; i < count; ++i) {
        kill(children[i], SIGKILL);
        waitpid(children[i], NULL, 0);
    }
    if (expect_cap) {
        struct rlimit limit;
        return getrlimit(RLIMIT_NPROC, &limit) < 0 || limit.rlim_cur != 1 ||
            limit.rlim_max != 1 || !capped;
    }
    return count != sizeof(children) / sizeof(children[0]);
}

int main(int argc, char **argv) {
    if (argc == 2 && !strcmp(argv[1], "banner")) {
        fputs("timeout: sending signal TEST\n", stderr);
        return 124;
    }
    if (argc == 2 && !strcmp(argv[1], "address-space"))
        return address_space_probe();
    if (argc == 3 && !strcmp(argv[1], "fork"))
        return fork_probe(!strcmp(argv[2], "capped"));
    if (argc == 4 && !strcmp(argv[1], "grandchild"))
        return grandchild(argv[2], argv[3]);
    if (argc < 6)
        return 125;

    if (lower_limit(RLIMIT_AS, address_space) < 0 ||
        lower_limit(RLIMIT_NPROC, strtoull(argv[1], NULL, 10)) < 0 ||
        redirect(argv[2], STDOUT_FILENO) < 0 || redirect(argv[3], STDERR_FILENO) < 0 ||
        mark_ready(argv[4]) < 0) {
        perror("fuzz child setup");
        return 125;
    }
    execvp(argv[5], &argv[5]);
    perror(argv[5]);
    return 127;
}
#endif
