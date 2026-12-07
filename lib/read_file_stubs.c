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
