/* POSIX services that Fortran cannot reach portably: a FIFO through which a
   later `fed` hands files to the running window, a detached child for the
   window, directory listing for path completion, file modes kept across a
   save. */
#define _DEFAULT_SOURCE
#define _DARWIN_C_SOURCE
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

int fed_isatty(int fd) { return isatty(fd); }

int fed_getuid(void) { return (int)getuid(); }

int fed_getcwd(char *buf, int cap) {
    if (!getcwd(buf, (size_t)cap)) return 0;
    return (int)strlen(buf);
}

int fed_is_dir(const char *path) {
    struct stat st;
    return stat(path, &st) == 0 && S_ISDIR(st.st_mode);
}

int fed_exists(const char *path) {
    struct stat st;
    return stat(path, &st) == 0;
}

int fed_mkdir_p(const char *path) {
    char tmp[4096];
    size_t n = strlen(path);
    if (n == 0 || n >= sizeof tmp) return -1;
    memcpy(tmp, path, n + 1);
    for (size_t i = 1; i < n; i++) {
        if (tmp[i] == '/') {
            tmp[i] = 0;
            if (mkdir(tmp, 0700) != 0 && errno != EEXIST) return -1;
            tmp[i] = '/';
        }
    }
    if (mkdir(tmp, 0700) != 0 && errno != EEXIST) return -1;
    return 0;
}

/* Write `tmp` over `path` by rename, with the mode `path` had. */
int fed_replace(const char *tmp, const char *path) {
    struct stat st;
    if (stat(path, &st) == 0) chmod(tmp, st.st_mode & 07777);
    return rename(tmp, path) == 0 ? 0 : -1;
}

int fed_remove(const char *path) { return unlink(path); }

/* Entries of `dir` separated by newlines, directories with a trailing slash,
   hidden ones only when `hidden`. Returns the bytes written. */
int fed_list_dir(const char *dir, int hidden, char *buf, int cap) {
    DIR *d = opendir(dir[0] ? dir : ".");
    int n = 0;
    if (!d) return 0;
    struct dirent *e;
    while ((e = readdir(d))) {
        const char *name = e->d_name;
        if (!strcmp(name, ".") || !strcmp(name, "..")) continue;
        if (name[0] == '.' && !hidden) continue;
        char full[4096];
        snprintf(full, sizeof full, "%s/%s", dir[0] ? dir : ".", name);
        int isdir = fed_is_dir(full);
        int len = (int)strlen(name);
        if (n + len + 2 >= cap) break;
        memcpy(buf + n, name, (size_t)len);
        n += len;
        if (isdir) buf[n++] = '/';
        buf[n++] = '\n';
    }
    closedir(d);
    return n;
}

/* Start `args` (`nargs` strings separated by NUL) detached from the terminal:
   own session, standard streams on /dev/null, so closing the terminal leaves
   the window open. */
int fed_spawn_detached(const char *args, int nargs) {
    char **argv = calloc((size_t)nargs + 1, sizeof *argv);
    if (!argv) return -1;
    const char *p = args;
    for (int i = 0; i < nargs; i++) {
        argv[i] = (char *)p;
        p += strlen(p) + 1;
    }
    pid_t pid = fork();
    if (pid < 0) { free(argv); return -1; }
    if (pid == 0) {
        setsid();
        if (fork() != 0) _exit(0);
        int fd = open("/dev/null", O_RDWR);
        if (fd >= 0) { dup2(fd, 0); dup2(fd, 1); dup2(fd, 2); if (fd > 2) close(fd); }
        execvp(argv[0], argv);
        _exit(127);
    }
    free(argv);
    int status;
    while (waitpid(pid, &status, 0) < 0 && errno == EINTR) {}
    return 0;
}

/* Hand `msg` to the window listening on the FIFO `path`: 0 when delivered, 1
   when no window listens (ENXIO, or no FIFO), -1 on another error. */
int fed_ipc_send(const char *path, const char *msg, int len) {
    signal(SIGPIPE, SIG_IGN);
    int fd = open(path, O_WRONLY | O_NONBLOCK);
    if (fd < 0) return (errno == ENXIO || errno == ENOENT) ? 1 : -1;
    ssize_t w = write(fd, msg, (size_t)len);
    close(fd);
    return w == len ? 0 : -1;
}

static int ipc_fd = -1, ipc_keep = -1;
static pthread_mutex_t ipc_lock = PTHREAD_MUTEX_INITIALIZER;
static char *ipc_buf;
static size_t ipc_len, ipc_cap;
static void (*ipc_wake)(void);

static void *ipc_reader(void *unused) {
    (void)unused;
    char chunk[4096];
    struct pollfd pfd = {ipc_fd, POLLIN, 0};
    for (;;) {
        if (poll(&pfd, 1, -1) < 0) { if (errno == EINTR) continue; break; }
        ssize_t r = read(ipc_fd, chunk, sizeof chunk);
        if (r <= 0) { if (r < 0 && (errno == EAGAIN || errno == EINTR)) continue; break; }
        pthread_mutex_lock(&ipc_lock);
        if (ipc_len + (size_t)r > ipc_cap) {
            size_t cap = ipc_cap ? ipc_cap : 8192;
            while (cap < ipc_len + (size_t)r) cap *= 2;
            char *b = realloc(ipc_buf, cap);
            if (b) { ipc_buf = b; ipc_cap = cap; }
        }
        if (ipc_len + (size_t)r <= ipc_cap) {
            memcpy(ipc_buf + ipc_len, chunk, (size_t)r);
            ipc_len += (size_t)r;
        }
        pthread_mutex_unlock(&ipc_lock);
        if (ipc_wake) ipc_wake();
    }
    return NULL;
}

/* Listen on the FIFO `path` (made anew) from a thread that calls `wake`, when
   not null, after each message. */
int fed_ipc_listen(const char *path, void (*wake)(void)) {
    unlink(path);
    if (mkfifo(path, 0600) != 0) return -1;
    ipc_fd = open(path, O_RDONLY | O_NONBLOCK);
    if (ipc_fd < 0) return -1;
    /* Our own writer keeps the FIFO from reporting end of file between
       senders. */
    ipc_keep = open(path, O_WRONLY | O_NONBLOCK);
    ipc_wake = wake;
    pthread_t t;
    if (pthread_create(&t, NULL, ipc_reader, NULL) != 0) return -1;
    pthread_detach(t);
    return 0;
}

/* Take what arrived since the last call, at most `cap` bytes. */
int fed_ipc_take(char *buf, int cap) {
    pthread_mutex_lock(&ipc_lock);
    size_t n = ipc_len < (size_t)cap ? ipc_len : (size_t)cap;
    memcpy(buf, ipc_buf, n);
    memmove(ipc_buf, ipc_buf + n, ipc_len - n);
    ipc_len -= n;
    pthread_mutex_unlock(&ipc_lock);
    return (int)n;
}

void fed_ipc_close(const char *path) {
    if (ipc_fd >= 0) unlink(path);
}
