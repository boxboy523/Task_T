#define _GNU_SOURCE
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <string.h>

#ifdef __linux__
#include <errno.h>
#include <fcntl.h>
#include <linux/openat2.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/random.h>
#include <stdio.h>
#include <unistd.h>
#endif

CAMLprim value taskt_read_beneath(value root, value path)
{
    CAMLparam2(root, path);
#if defined(__linux__) && defined(SYS_openat2)
    if (strlen(String_val(root)) != caml_string_length(root) ||
        strlen(String_val(path)) != caml_string_length(path) ||
        String_val(root)[0] != '/')
        caml_failwith("Invalid workspace or file path");

    int dir = open(String_val(root), O_PATH | O_DIRECTORY | O_CLOEXEC | O_NOFOLLOW);
    if (dir < 0) caml_failwith("Cannot open the agent workspace");

    struct open_how how = {
        .flags = O_RDONLY | O_CLOEXEC | O_NONBLOCK | O_NOCTTY,
        .resolve = RESOLVE_BENEATH | RESOLVE_NO_SYMLINKS | RESOLVE_NO_XDEV,
    };
    int fd = syscall(SYS_openat2, dir, String_val(path), &how, sizeof(how));
    int open_error = errno;
    close(dir);
    if (fd < 0) {
        if (open_error == ENOSYS) caml_failwith("read_file requires Linux openat2");
        caml_failwith("Cannot open a file within the agent workspace");
    }

    struct stat st;
    if (fstat(fd, &st) < 0 || !S_ISREG(st.st_mode)) {
        close(fd);
        caml_failwith("Only regular files can be read");
    }

    /* Read one extra byte to detect oversized files, including growing files. */
    char buffer[64 * 1024 + 1];
    size_t used = 0;
    while (used < sizeof(buffer)) {
        ssize_t n = read(fd, buffer + used, sizeof(buffer) - used);
        if (n == 0) break;
        if (n < 0) {
            if (errno == EINTR) continue;
            close(fd);
            caml_failwith("Cannot read the workspace file");
        }
        used += (size_t)n;
    }
    close(fd);
    if (used == sizeof(buffer)) caml_failwith("File exceeds the 64 KiB read limit");
    CAMLreturn(caml_alloc_initialized_string(used, buffer));
#else
    caml_failwith("read_file requires Linux openat2");
#endif
}

CAMLprim value taskt_write_beneath(value root, value directory, value name, value content)
{
    CAMLparam4(root, directory, name, content);
#if defined(__linux__) && defined(SYS_openat2)
    const char *filename = String_val(name);
    if (strlen(String_val(root)) != caml_string_length(root) ||
        strlen(String_val(directory)) != caml_string_length(directory) ||
        strlen(filename) != caml_string_length(name) || String_val(root)[0] != '/' ||
        !filename[0] || strchr(filename, '/') || !strcmp(filename, ".") ||
        !strcmp(filename, "..") || !strncmp(filename, ".taskt-write-", 13))
        caml_failwith("Invalid workspace or file path");

    unsigned long long random;
    if (getrandom(&random, sizeof(random), 0) != sizeof(random))
        caml_failwith("Cannot generate temporary file name");
    char temp[32];
    snprintf(temp, sizeof(temp), ".taskt-write-%016llx", random);

    int workspace = open(String_val(root), O_PATH | O_DIRECTORY | O_CLOEXEC | O_NOFOLLOW);
    if (workspace < 0) caml_failwith("Cannot open the agent workspace");
    struct open_how how = {
        .flags = O_PATH | O_DIRECTORY | O_CLOEXEC,
        .resolve = RESOLVE_BENEATH | RESOLVE_NO_SYMLINKS | RESOLVE_NO_XDEV,
    };
    int dir = syscall(SYS_openat2, workspace, String_val(directory), &how, sizeof(how));
    close(workspace);
    if (dir < 0) caml_failwith("Cannot open the writable directory within the agent workspace");

    struct stat st;
    int exists = fstatat(dir, filename, &st, AT_SYMLINK_NOFOLLOW);
    if ((exists == 0 && !S_ISREG(st.st_mode)) || (exists < 0 && errno != ENOENT)) {
        close(dir);
        caml_failwith("Write target must be a new or regular file");
    }

    int fd = openat(dir, temp, O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, 0600);
    if (fd < 0) {
        close(dir);
        caml_failwith("Cannot create a temporary output file");
    }
    size_t length = caml_string_length(content), offset = 0;
    while (offset < length) {
        ssize_t n = write(fd, String_val(content) + offset, length - offset);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) break;
        offset += (size_t)n;
    }
    int closed = close(fd);
    /* Replace the entry, never open the old target for writing. */
    if (offset != length || closed < 0 || renameat(dir, temp, dir, filename) < 0) {
        unlinkat(dir, temp, 0);
        close(dir);
        caml_failwith("Cannot replace the output file");
    }
    close(dir);
    CAMLreturn(Val_unit);
#else
    caml_failwith("write_file requires Linux openat2");
#endif
}
