/*
 * lilac-switch-root: minimal C11 initramfs -> real-root switch_root helper for lilac-init.
 *
 * Usage:
 *   lilac-switch-root <newroot> <init> [init-args...]
 *
 * Design & safety invariants:
 *   - Must run as PID 1 (refuses otherwise, matching util-linux switch_root).
 *   - Old root "/" MUST be RAMFS_MAGIC or TMPFS_MAGIC (never touches real disks).
 *   - <newroot> MUST be a mounted directory on a different st_dev than "/".
 *   - <newroot><init> MUST exist and be executable BEFORE unlinking any initramfs file.
 *   - Moves mounted /dev, /proc, /sys, /run into <newroot> via MS_MOVE when present.
 *   - Recursively unlinks old initramfs files strictly on root_dev to reclaim RAM.
 *   - Performs chdir(newroot) -> mount(".", "/", MS_MOVE) -> chroot(".") -> chdir("/") -> execv(init).
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mount.h>
#include <sys/stat.h>
#include <sys/statfs.h>
#include <sys/types.h>
#include <unistd.h>

#ifndef RAMFS_MAGIC
#define RAMFS_MAGIC 0x858458f6UL
#endif

#ifndef TMPFS_MAGIC
#define TMPFS_MAGIC 0x01021994UL
#endif

#ifndef MNT_DETACH
#define MNT_DETACH 2
#endif

static void die_msg(int code, const char *msg) {
    fprintf(stderr, "lilac-switch-root: %s\n", msg);
    _exit(code);
}

static void die_errno(int code, const char *ctx, const char *path) {
    if (path) {
        fprintf(stderr, "lilac-switch-root: %s (%s): %s\n", ctx, path, strerror(errno));
    } else {
        fprintf(stderr, "lilac-switch-root: %s: %s\n", ctx, strerror(errno));
    }
    _exit(code);
}

static void wipe_dir_fd(int dirfd, dev_t root_dev) {
    DIR *dir = fdopendir(dirfd);
    if (!dir) {
        close(dirfd);
        return;
    }

    struct dirent *ent;
    while ((ent = readdir(dir)) != NULL) {
        if (strcmp(ent->d_name, ".") == 0 || strcmp(ent->d_name, "..") == 0) {
            continue;
        }

        struct stat st;
        if (fstatat(dirfd, ent->d_name, &st, AT_SYMLINK_NOFOLLOW) != 0) {
            continue;
        }

        /* Never cross a mount boundary (protects newroot and any mounted virtual fs). */
        if (st.st_dev != root_dev) {
            continue;
        }

        if (S_ISDIR(st.st_mode)) {
            int subfd = openat(dirfd, ent->d_name,
                               O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
            if (subfd >= 0) {
                wipe_dir_fd(subfd, root_dev);
            }
            (void)unlinkat(dirfd, ent->d_name, AT_REMOVEDIR);
        } else {
            (void)unlinkat(dirfd, ent->d_name, 0);
        }
    }

    closedir(dir);
}

static void move_virtual_mounts(const char *newroot, dev_t root_dev) {
    static const char *const vmounts[] = { "/dev", "/proc", "/sys", "/run", NULL };

    for (size_t i = 0; vmounts[i] != NULL; i++) {
        const char *src = vmounts[i];
        struct stat src_st;
        if (stat(src, &src_st) != 0 || src_st.st_dev == root_dev) {
            continue; /* Not mounted on old root */
        }

        char dst[PATH_MAX];
        int n = snprintf(dst, sizeof(dst), "%s%s", newroot, src);
        if (n < 0 || (size_t)n >= sizeof(dst)) {
            continue;
        }

        struct stat dst_st;
        if (stat(dst, &dst_st) != 0) {
            (void)mkdir(dst, 0755);
        }

        if (stat(dst, &dst_st) == 0 && S_ISDIR(dst_st.st_mode)) {
            if (mount(src, dst, NULL, MS_MOVE, NULL) == 0) {
                continue;
            }
        }

        /* Fallback: detach old virtual mount so real root starts clean. */
        (void)umount2(src, MNT_DETACH);
    }
}

static void close_extra_fds(void) {
    long max_fd = sysconf(_SC_OPEN_MAX);
    if (max_fd < 0 || max_fd > 4096) {
        max_fd = 1024;
    }
    for (int fd = 3; fd < (int)max_fd; fd++) {
        (void)close(fd);
    }
}

int main(int argc, char **argv) {
    if (argc < 3) {
        die_msg(2, "usage: lilac-switch-root <newroot> <init> [args...]");
    }

    const char *newroot = argv[1];
    const char *init_path = argv[2];

    if (newroot[0] != '/' || newroot[1] == '\0') {
        die_msg(2, "newroot must be an absolute non-root path");
    }
    if (init_path[0] != '/') {
        die_msg(2, "init path must be absolute");
    }

    if (getpid() != 1) {
        die_msg(2, "refusing to run unless PID == 1");
    }

    struct statfs root_sfs;
    if (statfs("/", &root_sfs) != 0) {
        die_errno(3, "statfs", "/");
    }
    unsigned long ftype = (unsigned long)root_sfs.f_type;
    if (ftype != RAMFS_MAGIC && ftype != TMPFS_MAGIC) {
        fprintf(stderr,
                "lilac-switch-root: refusing to wipe non-initramfs root (f_type=0x%lx)\n",
                ftype);
        _exit(3);
    }

    struct stat root_st;
    if (stat("/", &root_st) != 0) {
        die_errno(3, "stat", "/");
    }

    struct stat new_st;
    if (stat(newroot, &new_st) != 0) {
        die_errno(4, "stat", newroot);
    }
    if (!S_ISDIR(new_st.st_mode)) {
        die_msg(4, "newroot is not a directory");
    }
    if (new_st.st_dev == root_st.st_dev) {
        die_msg(4, "newroot is on the same filesystem as '/' (not mounted)");
    }

    char full_init[PATH_MAX];
    int n = snprintf(full_init, sizeof(full_init), "%s%s", newroot, init_path);
    if (n < 0 || (size_t)n >= sizeof(full_init)) {
        die_msg(4, "newroot + init path too long");
    }
    if (access(full_init, X_OK) != 0) {
        die_errno(4, "target init not executable", full_init);
    }

    /* 1. Move mounted /dev, /proc, /sys, /run into newroot while old root is intact. */
    move_virtual_mounts(newroot, root_st.st_dev);

    /* 2. Open old root fd before chdir/mount so we can free initramfs memory. */
    int old_root_fd = open("/", O_RDONLY | O_DIRECTORY | O_CLOEXEC);

    if (chdir(newroot) != 0) {
        die_errno(5, "chdir", newroot);
    }

    /* 3. Free old initramfs entries (strictly on root_st.st_dev). */
    if (old_root_fd >= 0) {
        wipe_dir_fd(old_root_fd, root_st.st_dev);
    }

    /* 4. Atomically promote newroot to "/" and chroot into it. */
    if (mount(".", "/", NULL, MS_MOVE, NULL) != 0) {
        die_errno(6, "mount(MS_MOVE)", "/");
    }
    if (chroot(".") != 0) {
        die_errno(6, "chroot", ".");
    }
    if (chdir("/") != 0) {
        die_errno(6, "chdir", "/");
    }

    /* 5. Ensure clean fd table and exec real PID 1. */
    close_extra_fds();

    /* Re-attach stdio to newroot /dev/console when available. */
    int cfd = open("/dev/console", O_RDWR);
    if (cfd >= 0) {
        for (int fd = 0; fd <= 2; fd++) {
            if (cfd != fd) {
                (void)dup2(cfd, fd);
            }
        }
        if (cfd > 2) {
            close(cfd);
        }
    }

    execv(init_path, &argv[2]);
    die_errno(127, "execv", init_path);
    return 127;
}
