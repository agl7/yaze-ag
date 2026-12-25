/* compat.c - the POSIX functions yaze-ag needs, for native Windows builds
   with Visual C++ or MinGW-w64 (no Cygwin).  See Makefile.win, Makefile.mingw
   and compat.h.

   This file is part of yaze-ag - yet another Z80 emulator by ag.
   It is distributed under the terms of the GNU General Public License,
   version 2 or later; see the file COPYING.

   Needs Windows 10 or later: the console has to understand VT sequences. */

#include "compat.h"
#include <ctype.h>

/* here we want the real ones */
#undef isatty
#undef read
#undef write
#undef getenv
#undef signal
#undef mkdir

#define WIN32_LEAN_AND_MEAN
#include <windows.h>

/* ------------------------------------------------------------ console ---- */

static HANDLE con_in = INVALID_HANDLE_VALUE;	/* set if stdin is a console */
static HANDLE con_out = INVALID_HANDLE_VALUE;	/* set if there is a console */
static DWORD orig_in, orig_out;			/* modes to restore at exit */
static struct termios tio = { 0, 0, 0, ISIG | ICANON | ECHO };

static unsigned char inq[1024];			/* keyboard bytes not yet read */
static unsigned inq_head, inq_len;
static WCHAR high_surrogate;

static void (*winch_handler)(int);
static int winch_pending;
static struct winsize last_size;

static ULONGLONG start_ticks;			/* for times() */

static void
con_restore(void)
{
    if (con_in != INVALID_HANDLE_VALUE)
	SetConsoleMode(con_in, orig_in);
    if (con_out != INVALID_HANDLE_VALUE)
	SetConsoleMode(con_out, orig_out);
}

static int
is_console(int fd)
{
    DWORD mode;

    /* 0..2 are never reopened, and this is called for every character */
    static signed char known[3] = { -1, -1, -1 };

    if (fd < 0)
	return 0;
    if (fd < 3 && known[fd] >= 0)
	return known[fd];
    mode = GetConsoleMode((HANDLE) _get_osfhandle(fd), &mode) != 0;
    if (fd < 3)
	known[fd] = (signed char) mode;
    return mode;
}

static int
is_serial(int fd)
{
    DCB dcb;
    HANDLE h = (HANDLE) _get_osfhandle(fd);

    dcb.DCBlength = sizeof dcb;
    return GetFileType(h) == FILE_TYPE_CHAR && GetCommState(h, &dcb);
}

/* By default the C library ends the program when it gets a bad argument, e.g.
   stat(NULL) after "mount d" without a file.  Let it return an error. */
static void __cdecl
bad_argument(const wchar_t *expr, const wchar_t *func, const wchar_t *file,
	     unsigned int line, uintptr_t reserved)
{
    (void) expr; (void) func; (void) file; (void) line; (void) reserved;
}

/* Runs before main(): files are binary by default, as on unix, and the
   console interprets escape sequences. */
static void __cdecl
compat_init(void)
{
    int fd;

    start_ticks = GetTickCount64();
    _set_invalid_parameter_handler(bad_argument);
    _set_fmode(_O_BINARY);
    for (fd = 0; fd < 3; fd++)
	if (_get_osfhandle(fd) >= 0 && !is_console(fd))
	    _setmode(fd, _O_BINARY);

    if (is_console(0)) {
	con_in = (HANDLE) _get_osfhandle(0);
	GetConsoleMode(con_in, &orig_in);
    }
    con_out = CreateFileA("CONOUT$", GENERIC_READ | GENERIC_WRITE,
			  FILE_SHARE_READ | FILE_SHARE_WRITE, NULL,
			  OPEN_EXISTING, 0, NULL);
    if (con_out != INVALID_HANDLE_VALUE) {
	GetConsoleMode(con_out, &orig_out);
	SetConsoleMode(con_out, orig_out | ENABLE_PROCESSED_OUTPUT |
				ENABLE_VIRTUAL_TERMINAL_PROCESSING);
    }
    atexit(con_restore);
}

#ifdef __GNUC__
static void __attribute__((constructor))
yaze_compat_init(void)
{
    compat_init();
}
#else
#pragma section(".CRT$XCU", read)
__declspec(allocate(".CRT$XCU")) void (__cdecl *yaze_compat_init)(void) =
    compat_init;
#pragma comment(linker, "/include:yaze_compat_init")
#endif

static int
get_size(struct winsize *ws)
{
    CONSOLE_SCREEN_BUFFER_INFO info;

    if (con_out == INVALID_HANDLE_VALUE ||
	!GetConsoleScreenBufferInfo(con_out, &info))
	return 0;
    memset(ws, 0, sizeof *ws);
    ws->ws_row = info.srWindow.Bottom - info.srWindow.Top + 1;
    ws->ws_col = info.srWindow.Right - info.srWindow.Left + 1;
    return 1;
}

static void
inq_put(int c)
{
    if (inq_len < sizeof inq)
	inq[(inq_head + inq_len++) % sizeof inq] = (unsigned char) c;
}

/* queue a UTF-16 unit as UTF-8, which is what conin.c decodes */
static void
inq_putw(WCHAR w)
{
    WCHAR u[2];
    char utf8[8];
    int i, n = 0;

    if (IS_HIGH_SURROGATE(w)) {
	high_surrogate = w;
	return;
    }
    if (IS_LOW_SURROGATE(w)) {
	if (!high_surrogate)
	    return;
	u[n++] = high_surrogate;
    }
    high_surrogate = 0;
    u[n++] = w;
    n = WideCharToMultiByte(CP_UTF8, 0, u, n, utf8, sizeof utf8, NULL, NULL);
    for (i = 0; i < n; i++)
	inq_put(utf8[i]);
}

/* Move whatever the console has for us to inq, without waiting. */
static void
pump(void)
{
    INPUT_RECORD r;
    DWORD n;
    struct winsize ws;

    /* leave room for the bytes of one repeated key */
    while (inq_len < sizeof inq / 2 &&
	   GetNumberOfConsoleInputEvents(con_in, &n) && n > 0 &&
	   ReadConsoleInputW(con_in, &r, 1, &n) && n == 1) {
	if (r.EventType == WINDOW_BUFFER_SIZE_EVENT) {
	    if (winch_handler && get_size(&ws) &&
		memcmp(&ws, &last_size, sizeof ws) != 0) {
		last_size = ws;
		winch_pending = 1;
	    }
	}
	else if (r.EventType == KEY_EVENT) {
	    KEY_EVENT_RECORD *k = &r.Event.KeyEvent;
	    WCHAR w = k->uChar.UnicodeChar;
	    DWORD ctl = k->dwControlKeyState;
	    int i;

	    if (!k->bKeyDown) {
		/* Alt + digits on the keypad arrives when Alt is released */
		if (k->wVirtualKeyCode == VK_MENU && w)
		    inq_putw(w);
		continue;
	    }
	    if (w == 0 &&	/* a real NUL, or just a shift key? */
		!((ctl & (LEFT_CTRL_PRESSED | RIGHT_CTRL_PRESSED)) &&
		  (k->wVirtualKeyCode == VK_SPACE ||
		   k->wVirtualKeyCode == '2')))
		continue;
	    for (i = 0; i < k->wRepeatCount && i < 64; i++)
		inq_putw(w);
	}
    }
}

int
yaze_isatty(int fd)
{
    /* _isatty() is also true for NUL */
    return is_console(fd) || is_serial(fd);
}

char *
ttyname(int fd)
{
    if (!is_console(fd))
	return NULL;
    return fd == 0 ? "CONIN$" : "CONOUT$";
}

int
yaze_read(int fd, void *buf, unsigned int count)
{
    unsigned char *p = buf;
    unsigned int n;

    /* cooked mode: the console does the line editing */
    if (fd != 0 || !is_console(0) || (tio.c_lflag & ICANON) || count == 0)
	return _read(fd, buf, count);

    for (;;) {
	pump();
	if (winch_pending) {
	    winch_pending = 0;
	    winch_handler(SIGWINCH);
	    errno = EINTR;
	    return -1;
	}
	if (inq_len)
	    break;
	WaitForSingleObject(con_in, INFINITE);
    }
    for (n = 0; n < count && inq_len; n++) {
	p[n] = inq[inq_head];
	inq_head = (inq_head + 1) % sizeof inq;
	inq_len--;
	if ((tio.c_lflag & ISIG) && p[n] == tio.c_cc[VINTR]) {
	    con_restore();		/* the default action is to die */
	    raise(SIGINT);
	    tcsetattr(0, TCSAFLUSH, &tio);
	    errno = EINTR;
	    return -1;
	}
    }
    return n;
}

int
yaze_write(int fd, const void *buf, unsigned int count)
{
    DWORD n;

    if (!is_console(fd))
	return _write(fd, buf, count);
    /* _write() would turn \n into \r\n */
    if (!WriteFile((HANDLE) _get_osfhandle(fd), buf, count, &n, NULL)) {
	errno = EIO;
	return -1;
    }
    return n;
}

int
tcgetattr(int fd, struct termios *t)
{
    if (!is_console(fd)) {
	errno = ENOTTY;
	return -1;
    }
    *t = tio;
    return 0;
}

int
tcsetattr(int fd, int actions, const struct termios *t)
{
    DWORD in = orig_in;
    DWORD out = orig_out | ENABLE_PROCESSED_OUTPUT |
		ENABLE_VIRTUAL_TERMINAL_PROCESSING;

    if (fd != 0 || !is_console(0)) {
	errno = ENOTTY;
	return -1;
    }
    fflush(stdout);
    tio = *t;
    if (!(t->c_lflag & ICANON)) {
	in &= ~(ENABLE_PROCESSED_INPUT | ENABLE_LINE_INPUT |
		ENABLE_ECHO_INPUT | ENABLE_MOUSE_INPUT);
	in |= ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT;
	/* a line feed must not return to column 1 */
	out |= DISABLE_NEWLINE_AUTO_RETURN;
    }
    if (!SetConsoleMode(con_in, in)) {
	errno = EIO;
	return -1;
    }
    if (con_out != INVALID_HANDLE_VALUE)
	SetConsoleMode(con_out, out);
    if (actions == TCSAFLUSH) {
	FlushConsoleInputBuffer(con_in);
	inq_head = inq_len = 0;
	high_surrogate = 0;
    }
    return 0;
}

int
ioctl(int fd, int request, struct winsize *ws)
{
    if (request != TIOCGWINSZ || !get_size(ws)) {
	errno = ENOTTY;
	return -1;
    }
    last_size = *ws;
    return 0;
}

/* only the window size signal */
int
sigaction(int sig, const struct sigaction *act, struct sigaction *old)
{
    if (sig != SIGWINCH) {
	errno = EINVAL;
	return -1;
    }
    if (old) {
	memset(old, 0, sizeof *old);
	old->sa_handler = winch_handler;
    }
    if (act)
	winch_handler = act->sa_handler;
    return 0;
}

yaze_sighandler
yaze_signal(int sig, yaze_sighandler handler)
{
    if (sig == SIGPIPE)		/* there is no such thing */
	return SIG_DFL;
    return signal(sig, handler);
}

/* May data be read from fd now? */
static int
readable(int fd)
{
    COMSTAT st;
    DWORD errors;

    if (fd == 0 && is_console(0) && !(tio.c_lflag & ICANON)) {
	pump();
	return inq_len != 0;
    }
    if (fd > 2 && is_serial(fd))
	return ClearCommError((HANDLE) _get_osfhandle(fd), &errors, &st) &&
	       st.cbInQue != 0;
    return 1;
}

/* writing never blocks for long: descriptors in wr are always ready */
int
select(int nfds, fd_set *rd, fd_set *wr, fd_set *ex, struct timeval *t)
{
    ULONGLONG end = 0, now;
    fd_set ready;
    int fd, count, console;

    if (t)
	end = GetTickCount64() + t->tv_sec * 1000ULL + (t->tv_usec + 999) / 1000;
    if (ex)
	FD_ZERO(ex);
    for (;;) {
	FD_ZERO(&ready);
	count = console = 0;
	for (fd = 0; fd < nfds; fd++) {
	    if (wr && FD_ISSET(fd, wr))
		count++;
	    if (rd && FD_ISSET(fd, rd)) {
		if (fd == 0)
		    console = 1;
		if (readable(fd)) {
		    FD_SET(fd, &ready);
		    count++;
		}
	    }
	}
	if (count || (t && (t->tv_sec | t->tv_usec) == 0) ||
	    (t && (now = GetTickCount64()) >= end))
	    break;
	/* serial ports are polled */
	if (console)
	    WaitForSingleObject(con_in, t ? (DWORD) (end - now) : INFINITE);
	else
	    Sleep(5);
    }
    if (rd)
	*rd = ready;
    return count;
}

/* --------------------------------------------------------------- time ---- */

int
gettimeofday(struct timeval *tv, struct timezone *tz)
{
    FILETIME ft;
    ULONGLONG us;

    GetSystemTimePreciseAsFileTime(&ft);
    us = (((ULONGLONG) ft.dwHighDateTime << 32) | ft.dwLowDateTime) / 10
	 - 11644473600000000ULL;		/* 1601 -> 1970 */
    tv->tv_sec = (long) (us / 1000000);
    tv->tv_usec = (long) (us % 1000000);
    if (tz)
	memset(tz, 0, sizeof *tz);
    return 0;
}

int
nanosleep(const struct timespec *req, struct timespec *rem)
{
    /* The "clock" command sleeps in slices of up to 10 ms; Sleep() alone is
       too coarse for that. */
    static HANDLE timer;
    LARGE_INTEGER due;

    if (!timer)
	timer = CreateWaitableTimerExW(NULL, NULL,
				       CREATE_WAITABLE_TIMER_HIGH_RESOLUTION,
				       TIMER_ALL_ACCESS);
    due.QuadPart = -(req->tv_sec * 10000000LL + req->tv_nsec / 100);
    if (timer && SetWaitableTimer(timer, &due, 0, NULL, NULL, FALSE))
	WaitForSingleObject(timer, INFINITE);
    else
	Sleep((DWORD) (req->tv_sec * 1000 + req->tv_nsec / 1000000));
    if (rem)
	memset(rem, 0, sizeof *rem);
    return 0;
}

long
sysconf(int name)
{
    return name == _SC_CLK_TCK ? 1000 : -1;
}

static clock_t
ft_ms(FILETIME ft)
{
    return (clock_t)
	((((ULONGLONG) ft.dwHighDateTime << 32) | ft.dwLowDateTime) / 10000);
}

clock_t
times(struct tms *t)
{
    FILETIME created, ended, kernel, user;

    memset(t, 0, sizeof *t);
    if (GetProcessTimes(GetCurrentProcess(), &created, &ended, &kernel, &user)) {
	t->tms_utime = ft_ms(user);
	t->tms_stime = ft_ms(kernel);
    }
    /* clock_t has only 32 bits here, so do not count from system start */
    return (clock_t) (GetTickCount64() - start_ticks);
}

/* -------------------------------------------------------------- files ---- */

char *
yaze_getenv(const char *name)
{
    char *v;

    if (strcmp(name, "SHELL") == 0)	/* system() uses cmd.exe as well */
	return (v = getenv("COMSPEC")) ? v : "cmd.exe";
    v = getenv(name);
    if (v == NULL && strcmp(name, "HOME") == 0)
	v = getenv("USERPROFILE");
    return v;
}

int
yaze_mkdir(const char *path, int mode)
{
    (void) mode;
    return _mkdir(path);
}

char *
basename(char *path)
{
    static char buf[MAX_PATH];
    size_t end = strlen(path), start;

    while (end > 1 && strchr("/\\", path[end - 1]))
	end--;
    for (start = end; start > 0 && !strchr("/\\:", path[start - 1]); start--)
	;
    if (end - start >= sizeof buf)
	end = start + sizeof buf - 1;
    memcpy(buf, path + start, end - start);
    buf[end - start] = 0;
    return buf;
}

void *
mmap(void *addr, size_t len, int prot, int flags, int fd, long offset)
{
    HANDLE map;
    void *p = NULL;
    long long size = _filelengthi64(fd);
    int rw = prot & PROT_WRITE;

    if (addr || offset || flags != MAP_SHARED || size <= 0) {
	errno = EINVAL;
	return MAP_FAILED;
    }
    /* A larger mapping is fine on unix, but would make the file grow here. */
    if ((unsigned long long) size < len)
	len = (size_t) size;
    map = CreateFileMappingA((HANDLE) _get_osfhandle(fd), NULL,
			     rw ? PAGE_READWRITE : PAGE_READONLY, 0, 0, NULL);
    if (map) {
	p = MapViewOfFile(map, rw ? FILE_MAP_WRITE : FILE_MAP_READ, 0, 0, len);
	CloseHandle(map);		/* the view keeps it alive */
    }
    if (p == NULL) {
	errno = EACCES;
	return MAP_FAILED;
    }
    return p;
}

int
munmap(void *addr, size_t len)
{
    (void) len;
    if (UnmapViewOfFile(addr))
	return 0;
    errno = EINVAL;
    return -1;
}

struct yaze_dir {
    HANDLE h;
    int first;
    WIN32_FIND_DATAA data;
    struct dirent ent;
};

DIR *
opendir(const char *name)
{
    DIR *d;
    size_t len = strlen(name);
    char *pattern = malloc(len + 3);
    struct stat st;

    if (pattern == NULL)
	return NULL;
    if (stat(name, &st) == 0 && !S_ISDIR(st.st_mode)) {
	free(pattern);
	errno = ENOTDIR;
	return NULL;
    }
    memcpy(pattern, name, len);
    if (len && !strchr("/\\:", name[len - 1]))
	pattern[len++] = '/';
    strcpy(pattern + len, "*");
    if ((d = malloc(sizeof *d)) != NULL) {
	d->first = 1;
	d->h = FindFirstFileA(pattern, &d->data);
	if (d->h == INVALID_HANDLE_VALUE) {
	    errno = GetLastError() == ERROR_ACCESS_DENIED ? EACCES : ENOENT;
	    free(d);
	    d = NULL;
	}
    }
    free(pattern);
    return d;
}

struct dirent *
readdir(DIR *d)
{
    if (!d->first && !FindNextFileA(d->h, &d->data))
	return NULL;
    d->first = 0;
    strcpy(d->ent.d_name, d->data.cFileName);
    return &d->ent;
}

int
closedir(DIR *d)
{
    FindClose(d->h);
    free(d);
    return 0;
}

/* --------------------------------------------------------------- glob ---- */

static int
wild(const char *s, size_t n)
{
    while (n--)
	if (strchr("*?[", *s++))
	    return 1;
    return 0;
}

/* Match one path component, p..pe is the pattern.  As on unix "*.*" needs a
   dot, but upper and lower case are the same. */
static int
match(const char *p, const char *pe, const char *s)
{
    for (; p < pe; p++, s++) {
	if (*p == '*') {
	    while (p < pe && *p == '*')
		p++;
	    for (;; s++) {
		if (match(p, pe, s))
		    return 1;
		if (*s == 0)
		    return 0;
	    }
	}
	if (*s == 0)
	    return 0;
	if (*p == '[') {
	    const char *q = p + 1;
	    int neg = q < pe && (*q == '!' || *q == '^'), hit = 0;
	    int c = tolower((unsigned char) *s);
	    const char *first = q += neg;

	    for (; q < pe && (*q != ']' || q == first); q++) {
		int lo = tolower((unsigned char) *q), hi = lo;
		if (q + 2 < pe && q[1] == '-' && q[2] != ']') {
		    hi = tolower((unsigned char) q[2]);
		    q += 2;
		}
		if (lo <= c && c <= hi)
		    hit = 1;
	    }
	    if (q < pe) {
		if (hit == neg)
		    return 0;
		p = q;
		continue;
	    }
	    /* no closing bracket: an ordinary character */
	}
	if (*p != '?' &&
	    tolower((unsigned char) *p) != tolower((unsigned char) *s))
	    return 0;
    }
    return *s == 0;
}

static int
glob_add(glob_t *g, const char *path)
{
    char **v = realloc(g->gl_pathv, (g->gl_pathc + 2) * sizeof *v);

    if (v == NULL)
	return GLOB_NOSPACE;
    g->gl_pathv = v;
    if ((v[g->gl_pathc] = _strdup(path)) == NULL)
	return GLOB_NOSPACE;
    v[++g->gl_pathc] = NULL;
    return 0;
}

/* path[0..len) is expanded already, rest is the remaining pattern */
static int
glob_walk(glob_t *g, char *path, size_t len, const char *rest)
{
    size_t n;
    int r = 0;
    DIR *d;
    struct dirent *e;

    /* copy everything up to the first component with a wildcard */
    for (;;) {
	n = strcspn(rest, "/\\");
	if (wild(rest, n))
	    break;
	if (rest[n])
	    n++;
	if (len + n >= MAX_PATH)
	    return 0;
	memcpy(path + len, rest, n);
	len += n;
	rest += n;
	if (len && path[len - 1] == '\\')
	    path[len - 1] = '/';	/* CP/M programs look for this one */
	path[len] = 0;
	if (*rest == 0)
	    return _access(path, 0) == 0 ? glob_add(g, path) : 0;
    }

    path[len] = 0;
    if ((d = opendir(len ? path : ".")) == NULL)
	return errno == EACCES ? GLOB_ABORTED : 0;
    while (r == 0 && (e = readdir(d)) != NULL) {
	size_t l = strlen(e->d_name);
	if ((e->d_name[0] == '.' && *rest != '.') ||
	    !match(rest, rest + n, e->d_name) || len + l >= MAX_PATH)
	    continue;
	strcpy(path + len, e->d_name);
	r = rest[n] ? glob_walk(g, path, len + l, rest + n) : glob_add(g, path);
    }
    closedir(d);
    return r;
}

static int
glob_cmp(const void *a, const void *b)
{
    return strcmp(*(char *const *) a, *(char *const *) b);
}

int
glob(const char *pattern, int flags,
     int (*errfunc)(const char *, int), glob_t *g)
{
    char path[MAX_PATH + 1];
    int r;

    (void) flags;
    (void) errfunc;
    g->gl_pathc = 0;
    g->gl_pathv = NULL;
    if ((r = glob_walk(g, path, 0, pattern)) != 0)
	return r;
    if (g->gl_pathc == 0)
	return GLOB_NOMATCH;
    qsort(g->gl_pathv, g->gl_pathc, sizeof *g->gl_pathv, glob_cmp);
    return 0;
}

void
globfree(glob_t *g)		/* may be called more than once */
{
    size_t i;

    for (i = 0; i < g->gl_pathc; i++)
	free(g->gl_pathv[i]);
    free(g->gl_pathv);
    g->gl_pathv = NULL;
    g->gl_pathc = 0;
}

/* ------------------------------------------------------------- getopt ---- */

char *optarg;
int optind = 1, opterr = 1, optopt;

int
getopt(int argc, char *const argv[], const char *optstring)
{
    static const char *next = "";
    const char *o;

    if (*next == 0) {
	if (optind >= argc || argv[optind][0] != '-' || argv[optind][1] == 0)
	    return -1;
	next = argv[optind++] + 1;
	if (strcmp(next, "-") == 0) {
	    next = "";
	    return -1;
	}
    }
    optopt = *next++;
    if (optopt == ':' || (o = strchr(optstring, optopt)) == NULL) {
	if (opterr)
	    fprintf(stderr, "%s: unknown option -%c\n", argv[0], optopt);
	return '?';
    }
    if (o[1] == ':') {
	if (*next)
	    optarg = (char *) next;
	else if (optind < argc)
	    optarg = argv[optind++];
	else {
	    if (opterr)
		fprintf(stderr, "%s: option -%c needs an argument\n",
			argv[0], optopt);
	    return '?';
	}
	next = "";
    }
    return optopt;
}
