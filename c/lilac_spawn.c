/*
 * lilac-spawn: exec trampoline for lilac-init (PID 1).
 *
 *   lilac-spawn [OPTIONS] -- <prog> [args...]
 *
 * Sets up the calling process, then execvp()s <prog> in place (same PID), in
 * this order: cgroup, setsid, tty/null stdin, notify fifo, chdir, environment,
 * supplementary groups, close inherited fds, setgid, setuid, execvp.
 *
 * Exit: 125 bad arguments or setup failure, 126 exec failed, 127 exec ENOENT.
 */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <grp.h>
#include <limits.h>
#include <pwd.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/syscall.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#define EXIT_SETUP 125
#define MAX_ENV 128
#define NOTIFY_FD 3
#define DEFAULT_PATH "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"

/* Print "lilac-spawn: <message>[: <strerror(err)>]" on stderr. */
__attribute__((format(printf, 2, 3)))
static void warn(int err, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    fputs("lilac-spawn: ", stderr);
    vfprintf(stderr, fmt, ap);
    va_end(ap);
    if (err)
        fprintf(stderr, ": %s", strerror(err));
    fputc('\n', stderr);
}

#define die(err, ...) (warn((err), __VA_ARGS__), exit(EXIT_SETUP))

static void set_env(const char *key, const char *val)
{
    if (setenv(key, val, 1) != 0)
        die(errno, "setenv %s", key);
}

/* 1 and *out set if S is all digits, 0 if it is a name. */
static int parse_id(const char *s, unsigned long *out)
{
    if (s[strspn(s, "0123456789")] != '\0' || s[0] == '\0')
        return 0;
    errno = 0;
    unsigned long long v = strtoull(s, NULL, 10);
    if (errno != 0 || v >= 0xffffffffULL) /* (uid_t)-1 means "no change" */
        die(0, "id '%s' is out of range", s);
    *out = (unsigned long)v;
    return 1;
}

static void join_cgroup(const char *dir, int optional)
{
    char path[PATH_MAX], pid[32];
    int err = ENAMETOOLONG, fd = -1;
    int len = snprintf(pid, sizeof pid, "%ld\n", (long)getpid());
    int n = snprintf(path, sizeof path, "%s/cgroup.procs", dir);

    if (n > 0 && (size_t)n < sizeof path) {
        fd = open(path, O_WRONLY | O_CLOEXEC);
        if (fd >= 0 && write(fd, pid, (size_t)len) == len) {
            close(fd);
            return;
        }
        err = errno;
    }
    if (fd >= 0)
        close(fd);
    if (!optional)
        die(err, "cannot join cgroup %s", dir);
    warn(err, "cannot join cgroup %s (ignored, --cgroup-optional)", dir);
}

/* Close every fd >= LO, so PID 1's sockets never reach the child. */
static void close_from(int lo)
{
#if defined(SYS_close_range) && !defined(LILAC_SPAWN_NO_CLOSE_RANGE)
    if (syscall(SYS_close_range, (unsigned)lo, ~0U, 0U) == 0)
        return;
#endif
    DIR *d = opendir("/proc/self/fd");
    if (d) {
        struct dirent *e;
        while ((e = readdir(d)) != NULL) {
            char *end;
            long fd = strtol(e->d_name, &end, 10);
            if (end != e->d_name && *end == '\0' && fd >= lo && fd != dirfd(d))
                close((int)fd);
        }
        closedir(d);
        return;
    }
    long max = sysconf(_SC_OPEN_MAX); /* no /proc: brute force */
    if (max < 0 || max > 65536)
        max = 65536;
    for (long fd = lo; fd < max; fd++)
        close((int)fd);
}

int main(int argc, char **argv)
{
    const char *cgroup = NULL, *tty = NULL, *dir = NULL, *fifo = NULL;
    const char *user = NULL, *group = NULL;
    char *envs[MAX_ENV];
    int nenv = 0, cgroup_optional = 0, new_session = 0, null_stdin = 0, clear_env = 0;
    int i;

    for (i = 1; i < argc && strcmp(argv[i], "--") != 0; i++) {
        const char *a = argv[i];
        const char **value = NULL;
        int is_env = !strcmp(a, "--env");
        if (!strcmp(a, "--cgroup-optional")) cgroup_optional = 1;
        else if (!strcmp(a, "--setsid")) new_session = 1;
        else if (!strcmp(a, "--null-stdin")) null_stdin = 1;
        else if (!strcmp(a, "--clear-env")) clear_env = 1;
        else if (!strcmp(a, "--cgroup")) value = &cgroup;
        else if (!strcmp(a, "--tty")) value = &tty;
        else if (!strcmp(a, "--chdir")) value = &dir;
        else if (!strcmp(a, "--notify-fifo")) value = &fifo;
        else if (!strcmp(a, "--user")) value = &user;
        else if (!strcmp(a, "--group")) value = &group;
        else if (!is_env) die(0, "unknown option '%s'", a);
        if (!value && !is_env)
            continue; /* a flag: no argument to consume */
        if (++i >= argc)
            die(0, "option %s requires an argument", a);
        if (value) {
            *value = argv[i];
        } else {
            char *eq = strchr(argv[i], '=');
            if (!eq || eq == argv[i])
                die(0, "--env '%s' is not KEY=VALUE", argv[i]);
            if (nenv == MAX_ENV)
                die(0, "too many --env entries (max %d)", MAX_ENV);
            envs[nenv++] = argv[i];
        }
    }
    if (i >= argc)
        die(0, "missing '--' (usage: lilac-spawn [OPTIONS] -- <prog> [args...])");
    char **prog = &argv[i + 1];
    if (!prog[0])
        die(0, "missing program after '--'");

    if (cgroup)
        join_cgroup(cgroup, cgroup_optional);

    /* EPERM from a process that already leads its session is success.
     * If already a process group leader (e.g. spawned by SBCL run-program),
     * fork a child inside the already-joined cgroup so setsid() succeeds, and
     * wait for its exit status so the supervisor still tracks the lifecycle. */
    if (new_session && setsid() < 0 && getsid(0) != getpid()) {
        if (errno == EPERM && getpgrp() == getpid()) {
            pid_t child = fork();
            if (child < 0)
                die(errno, "fork for setsid");
            if (child > 0) {
                int status = 0;
                while (waitpid(child, &status, 0) < 0 && errno == EINTR)
                    ;
                if (WIFEXITED(status))
                    _exit(WEXITSTATUS(status));
                if (WIFSIGNALED(status))
                    _exit(128 + WTERMSIG(status));
                _exit(1);
            }
            if (setsid() < 0)
                die(errno, "setsid");
        } else {
            die(errno, "setsid");
        }
    }

    if (tty) {
        int fd = open(tty, O_RDWR | O_NOCTTY);
        if (fd < 0)
            die(errno, "cannot open tty %s", tty);
        (void)ioctl(fd, TIOCSCTTY, 0); /* best effort: needs a session leader */
        for (int std = 0; std <= 2; std++)
            if (dup2(fd, std) < 0)
                die(errno, "dup2 tty onto fd %d", std);
        if (fd > 2)
            close(fd);
    } else if (null_stdin) {
        int fd = open("/dev/null", O_RDONLY);
        if (fd < 0 || dup2(fd, 0) < 0)
            die(errno, "cannot redirect stdin from /dev/null");
        if (fd > 0)
            close(fd);
    }

    if (fifo) {
        /* PID 1 holds the read end, so this never blocks; ENXIO means it is
         * gone. The fd stays non-blocking: a child cannot hang on notifying. */
        int fd = open(fifo, O_WRONLY | O_NONBLOCK);
        if (fd < 0)
            die(errno, "cannot open notify fifo %s", fifo);
        if (fd != NOTIFY_FD) {
            if (dup2(fd, NOTIFY_FD) < 0)
                die(errno, "dup2 notify fifo onto fd %d", NOTIFY_FD);
            close(fd);
        }
        if (fcntl(NOTIFY_FD, F_SETFD, 0) < 0)
            die(errno, "cannot clear FD_CLOEXEC on fd %d", NOTIFY_FD);
    }

    if (dir && chdir(dir) < 0)
        die(errno, "cannot chdir to %s", dir);

    uid_t uid = 0;
    gid_t gid = 0;
    struct passwd *pw = NULL;
    unsigned long id;
    if (user) {
        if (parse_id(user, &id)) {
            uid = (uid_t)id;
            pw = getpwuid(uid);
        } else if (!(pw = getpwnam(user))) {
            die(0, "unknown user '%s'", user);
        }
        if (pw) {
            uid = pw->pw_uid;
            gid = pw->pw_gid;
        } else if (!group) {
            die(0, "uid %s has no passwd entry: --group is required", user);
        }
    }
    if (group) {
        struct group *gr;
        if (parse_id(group, &id))
            gid = (gid_t)id;
        else if (!(gr = getgrnam(group)))
            die(0, "unknown group '%s'", group);
        else
            gid = gr->gr_gid;
    }

    /* Environment, weakest first: defaults, passwd entry, notify fd, --env. */
    if (clear_env) {
        if (clearenv() != 0)
            die(errno, "clearenv");
        set_env("PATH", DEFAULT_PATH);
    }
    if (pw) {
        set_env("USER", pw->pw_name);
        set_env("LOGNAME", pw->pw_name);
        set_env("HOME", pw->pw_dir);
    }
    if (fifo)
        set_env("LILAC_NOTIFY_FD", "3");
    else
        unsetenv("LILAC_NOTIFY_FD"); /* an inherited one names a closed fd */
    for (int k = 0; k < nenv; k++)
        if (putenv(envs[k]) != 0)
            die(errno, "putenv %s", envs[k]);

    /* Privilege drop, last. The fds are closed between the group lookup (NSS
     * may open some) and setuid (after which /proc/self/fd may be unreadable). */
    if ((user || group) && (pw ? initgroups(pw->pw_name, gid) : setgroups(0, NULL)) < 0)
        die(errno, "cannot set supplementary groups");
    close_from(fifo ? NOTIFY_FD + 1 : 3);
    if ((user || group) && setgid(gid) < 0)
        die(errno, "setgid %lu", (unsigned long)gid);
    if (user && setuid(uid) < 0)
        die(errno, "setuid %lu", (unsigned long)uid);

    execvp(prog[0], prog);
    int err = errno;
    warn(err, "cannot exec %s", prog[0]);
    return err == ENOENT ? 127 : 126;
}
