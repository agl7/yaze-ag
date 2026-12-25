/* compat.h - the POSIX functions yaze-ag needs, for native Windows builds
   with Visual C++ or MinGW-w64 (no Cygwin).  See Makefile.win, Makefile.mingw
   and compat.c.

   This file is part of yaze-ag - yet another Z80 emulator by ag.
   It is distributed under the terms of the GNU General Public License,
   version 2 or later; see the file COPYING.

   The makefiles force-include this header into every source file, and
   the other headers in this directory (unistd.h, termios.h, ...) only include
   this one.  It must not include <windows.h>, whose names (BYTE, WORD, Insert,
   ...) collide with those of the emulator. */

#ifndef YAZE_WIN32_COMPAT_H
#define YAZE_WIN32_COMPAT_H

/* The real headers come first: some of their names are redefined below. */
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <errno.h>
#include <signal.h>
#include <fcntl.h>
#include <io.h>
#include <direct.h>
#include <process.h>
#include <sys/types.h>
#include <sys/stat.h>

/* ---- <unistd.h> ---- */

#define STDIN_FILENO	0
#define STDOUT_FILENO	1
#define STDERR_FILENO	2
#define R_OK		4
#define W_OK		2
#define F_OK		0
#define _SC_CLK_TCK	2

typedef char *caddr_t;

extern char *optarg;
extern int optind, opterr, optopt;
int getopt(int argc, char *const argv[], const char *optstring);

char *ttyname(int fd);
long sysconf(int name);

/* read() and isatty() know about the console and about serial ports */
int yaze_isatty(int fd);
int yaze_read(int fd, void *buf, unsigned int count);
int yaze_write(int fd, const void *buf, unsigned int count);
#define isatty(fd)	yaze_isatty(fd)
#define read(fd,b,n)	yaze_read(fd,b,n)
#define write(fd,b,n)	yaze_write(fd,b,n)

/* ---- <stdlib.h>, <stdio.h>, <signal.h>, <libgen.h> ---- */

/* supplies SHELL (cmd.exe) and HOME (the user profile) */
char *yaze_getenv(const char *name);
#define getenv(name)	yaze_getenv(name)

/* the only user is the pager of cdm, which wants text mode */
#undef popen
#undef pclose
#define popen(cmd,mode)	_popen(cmd, *(mode) == 'w' ? "wt" : "rt")
#define pclose(f)	_pclose(f)

#define SIGPIPE		13
#define SIGWINCH	28
typedef void (*yaze_sighandler)(int);
yaze_sighandler yaze_signal(int sig, yaze_sighandler handler);
#define signal(s,h)	yaze_signal(s,h)

struct sigaction {
    void (*sa_handler)(int);
    int sa_mask;
    int sa_flags;
};
int sigaction(int sig, const struct sigaction *act, struct sigaction *old);

char *basename(char *path);

/* ---- <sys/stat.h> ---- */

#ifndef S_ISDIR
#define S_ISDIR(m)	(((m) & S_IFMT) == S_IFDIR)
#define S_ISREG(m)	(((m) & S_IFMT) == S_IFREG)
#endif
/* MinGW has some of these */
#undef S_IRWXU
#undef S_IRWXG
#undef S_IROTH
#undef S_IXOTH
#define S_IRWXU		0700
#define S_IRWXG		0070
#define S_IROTH		0004
#define S_IXOTH		0001
int yaze_mkdir(const char *path, int mode);
#define mkdir(path,mode) yaze_mkdir(path,mode)

/* ---- <termios.h>, <sys/ioctl.h> ---- */

#define NCCS		20
#define VINTR		0
#define VMIN		6
#define ISIG		0x01
#define ICANON		0x02
#define ECHO		0x08
#define TCSAFLUSH	2

struct termios {
    unsigned int c_iflag, c_oflag, c_cflag, c_lflag;
    unsigned char c_cc[NCCS];
};
int tcgetattr(int fd, struct termios *t);
int tcsetattr(int fd, int actions, const struct termios *t);

#define TIOCGWINSZ	0x5413
struct winsize {
    unsigned short ws_row, ws_col, ws_xpixel, ws_ypixel;
};
int ioctl(int fd, int request, struct winsize *ws);

/* ---- <sys/time.h>, <sys/times.h>, <time.h> ---- */

#ifdef __MINGW32__
/* MinGW has the types, and functions which must not clash with ours */
#define gettimeofday	yaze_gettimeofday
#define nanosleep	yaze_nanosleep
#else
struct timeval {
    long tv_sec;
    long tv_usec;
};
struct timezone {
    int tz_minuteswest;
    int tz_dsttime;
};
#endif
int gettimeofday(struct timeval *tv, struct timezone *tz);
int nanosleep(const struct timespec *req, struct timespec *rem);

struct tms {
    clock_t tms_utime, tms_stime, tms_cutime, tms_cstime;
};
clock_t times(struct tms *t);

/* unlike winsock's select() this one takes file descriptors */
#define FD_SETSIZE	2048
typedef struct {
    unsigned char bits[FD_SETSIZE / 8];
} fd_set;
#define FD_ZERO(s)	((void) memset((s), 0, sizeof(fd_set)))
#define FD_SET(fd,s)	((void) ((s)->bits[(fd) >> 3] |= 1 << ((fd) & 7)))
#define FD_CLR(fd,s)	((void) ((s)->bits[(fd) >> 3] &= ~(1 << ((fd) & 7))))
#define FD_ISSET(fd,s)	(((s)->bits[(fd) >> 3] >> ((fd) & 7)) & 1)
int select(int nfds, fd_set *rd, fd_set *wr, fd_set *ex, struct timeval *t);

/* ---- <sys/mman.h> ---- */

#define PROT_READ	1
#define PROT_WRITE	2
#define MAP_SHARED	1
#define MAP_FAILED	((void *) -1)
/* only whole-file shared mappings (addr NULL, offset 0) are supported */
void *mmap(void *addr, size_t len, int prot, int flags, int fd, long offset);
int munmap(void *addr, size_t len);

/* ---- <dirent.h> ---- */

struct dirent {
    char d_name[260];
};
typedef struct yaze_dir DIR;
DIR *opendir(const char *name);
struct dirent *readdir(DIR *dir);
int closedir(DIR *dir);

/* ---- <glob.h> ---- */

#define GLOB_ERR	1
#define GLOB_NOSPACE	1
#define GLOB_ABORTED	2
#define GLOB_NOMATCH	3
typedef struct {
    size_t gl_pathc;
    char **gl_pathv;
} glob_t;
int glob(const char *pattern, int flags,
	 int (*errfunc)(const char *, int), glob_t *g);
void globfree(glob_t *g);

#endif /* YAZE_WIN32_COMPAT_H */
