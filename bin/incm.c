/*
 *  incm - incorporating new mails
 *
 *  Author:  Yasunari Momoi <momo@bug.org>
 *  Created: 2000/10/19
 */

#include "mew.h"

private char version_message[] = "version 7.1 20261120 Mew developing team";

#include <stdio.h>
#include <stdlib.h>
#include <stdarg.h>
#include <ctype.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <signal.h>
#include <errno.h>
#include <limits.h>

#if TIME_WITH_SYS_TIME
# include <sys/time.h>
# include <time.h>
#else
# include <sys/time.h>
#endif

#if HAVE_DIRENT_H
# include <dirent.h>
#endif

#if HAVE_FCNTL_H
# include <fcntl.h>
#endif

#if HAVE_PWD_H
# include <pwd.h>
#endif

#if HAVE_SYS_FILE_H
# include <sys/file.h>
#endif

#if HAVE_UNISTD_H
# include <unistd.h>
#endif

enum MBOXTYPE {
	T_UNKNOWN,
	T_MAILDIR,
	T_MBOX,
	T_STDIN,
};

enum MBOXSTATE {
	ST_UNKNOWN,
	ST_HEADER,
	ST_BODY_AFTER_EMPTY_LINE,
	ST_BODY,
};

#define FBUFSIZ (BUFSIZ * 32)
#ifndef PATH_MAX
# define PATH_MAX 1024
#endif

private char FileBuf[FBUFSIZ];
private char Mbox[PATH_MAX];
private char MboxLock[PATH_MAX];
private char *InboxDir = NULL;
private char *Suffix = NULL;
private int Use_Suffix = FALSE;
private int Suffix_len;
private int MboxType;
private int Backup;
private int GetCur;
private int UseCL;
private int PreserveUnixFrom;
private int CreateMTime = TRUE;
private int FileMode = S_IRUSR | S_IWUSR;
private volatile sig_atomic_t Exit = 0;

/****************************************************************
 *
 * prototype
 *
 */

private NORETURN void error(const char *, ...);
private void usage(const char *);
private void help(const char *);
private void version(const char *);
private void init_env(void);
private int get_number(char *);
private int get_last_seq(void);
private int compare_string(const void *, const void *);
private int copyfile(char *, char *);
private int movefile(char *, char *, char *, int);
private int maildir_names(const char *, char **, char **, char **);
private int new_inbox_file(int, char[]);
private FILE *open_new_inbox_file(int *, char[]);
private int get_from_dir(int, char *, char *, int);
private int process_maildir(int);
private int lock_mbox(char *);
private void unlock_mbox(char *);
private int cl_ends_message(FILE *, long);
private int process_mbox(int);
private int process_stdin(int);
private void process(void);
private int check_mbox_type(const char *);
private void sanity_check(void);

#if !HAVE_FLOCK
# if HAVE_LOCKF
#  define flock(a, b) lockf(a, b, 0)
#  define LOCK_EX     F_LOCK
# endif
#endif

#ifndef S_ISDIR
# define S_ISDIR(m) (((m) & S_IFMT) == S_IFDIR)
#endif
#ifndef S_ISREG
# define S_ISREG(m) (((m) & S_IFMT) == S_IFREG)
#endif

private char *
Getlogin(void)
{
#ifdef HAVE_GETLOGIN
	{
		char *user;
		if ((user = getlogin()) != NULL)
			return user;
	}
#endif
#ifdef HAVE_GETPWUID
	{
		struct passwd *pw;
		if ((pw = getpwuid(getuid())) == NULL)
			return NULL;
		else
			return pw->pw_name;
	}
#endif
	return NULL;
}

private char *
Gethomedir(void)
{
	char *home;

	if ((home = getenv("HOME")) != NULL)
		return home;
#ifdef HAVE_GETPWUID
	{
		struct passwd *pw;
		if ((pw = getpwuid(getuid())) != NULL)
			return pw->pw_dir;
	}
#endif
	return NULL;
}

private NORETURN void
error(const char *fmt, ...)
{
	va_list ap;
	if (warn_prog != NULL)
		fprintf(stderr, "%s: ", warn_prog);
	va_start(ap, fmt);
	if (fmt != NULL)
		vfprintf(stderr, fmt, ap);
	va_end(ap);
	fprintf(stderr, "\n");
	if (strlen(MboxLock) > 0)
		unlock_mbox(MboxLock);
	exit(EXIT_FAILURE);
}

/****************************************************************
 *
 * options and usages
 *
 */

#define LOCK_SUFFIX ".lock"
#define MAILDIR     "Maildir"
#define MAILDIR_NEW "new"
#define MAILDIR_CUR "cur"
#define MAILDIR_TMP "tmp"

private void
usage(const char *progname)
{
	fprintf(stderr,
	    "Usage: %s [-abchosv] [-d maildir] [-i inboxdir] [-x suffix]\n",
	    progname);
}

private const char *help_message[] = {
	"    -h            Display this help message.",
	"    -v            Display the version.",
	"    -d <mail>     Path to mbox/maildir.",
	"    -m <mail>     Path to mbox/maildir.",
	"    -s            Read one mail from stdin instead of mbox/maildir.",
	"    -i <inboxdir> Path to inboxdir.",
	"    -b            Backup mail.",
	"                    mbox: No truncate mbox file.",
	"                    maildir: To maildir/cur directory.",
	"    -a            Retrieve all mail from maildir/{cur,new} directory.",
	"                  (no backup) (for maildir)",
	"    -c            Use Content-Length: field. (for mbox)",
	"    -u            Don't create inboxdir/.mew-mtime file.",
	"    -f            Preserve Unix From (Envelope Sender). (for mbox)",
	"    -p <fmode>    Specify file permission. (for mbox)",
	"    -o            Use the suffix when creating messages.",
	"    -x <suffix>   Use this suffix.",
	NULL,
};

private void
help(const char *progname)
{
	const char **p = help_message;

	fprintf(stderr, "Help: %s\n\n", progname);
	fprintf(stderr, " Incorporating new mails.\n\n");
	usage(progname);
	while (*p)
		fprintf(stderr, "%s\n", *p++);
}

private void
version(const char *progname)
{
	fprintf(stderr, "%s %s\n", progname, version_message);
}

private int
check_mbox_type(const char *path)
{
	struct stat sb;

	if (stat(path, &sb))
		return T_UNKNOWN;
	if (S_ISDIR(sb.st_mode)) {
		char *newdir;
		char *curdir;
		int type = T_MAILDIR;

		if (maildir_names(path, &newdir, &curdir, NULL))
			error("maildir name is not set (%s)", path);
		if (stat(newdir, &sb) || !S_ISDIR(sb.st_mode) ||
		    access(newdir, R_OK | W_OK | X_OK))
			type = T_UNKNOWN;
		else if (Backup &&
		    (stat(curdir, &sb) || !S_ISDIR(sb.st_mode) ||
		        access(curdir, W_OK)))
			type = T_UNKNOWN;
		free(newdir);
		free(curdir);
		return type;
	} else if (S_ISREG(sb.st_mode))
		return T_MBOX;
	else
		return T_UNKNOWN;
}

private const char *mbox_path_list[] = {
	"/var/mail/",
	"/var/spool/mail/",
	"/usr/spool/mail/",
	NULL,
};

private void
search_mbox_path(void)
{
	char *home, *mail, *user;

	if ((home = Gethomedir()) != NULL) {
		if (strlen(home) + 9 > PATH_MAX)
			error("pathname too long (%s)", home);
		snprintf(Mbox, sizeof(Mbox), "%s/%s", home, MAILDIR);
		if (check_mbox_type(Mbox) != T_UNKNOWN)
			return;
	}
	if ((mail = getenv("MAIL")) != NULL) {
		if (strlen(mail) + 1 > PATH_MAX)
			error("pathname too long (%s)", mail);
		STRCPY(Mbox, mail);
		if (check_mbox_type(Mbox) != T_UNKNOWN)
			return;
	}
	if ((user = Getlogin()) != NULL) {
		int i, len;
		for (i = 0; mbox_path_list[i] != NULL; i++) {
			len = snprintf(Mbox, sizeof(Mbox), "%s%s",
			    mbox_path_list[i], user);
			if (len < 0)
				error("snprintf(%s%s)", mbox_path_list[i],
				    user);
			/* sizeof(Mbox) is PATH_MAX */
			if (len >= (int)sizeof(Mbox))
				error("pathname too long (%s)", user);
			if (check_mbox_type(Mbox) != T_UNKNOWN)
				return;
		}
	}
	snprintf(Mbox, sizeof(Mbox), ".");
	return;
}

void
sig_exit(int signo)
{
	(void)signo; /* a signal handler takes it */
	Exit = 1;
}

void
sig_ignore(int signo)
{
	/* ignore signal */
	(void)signo; /* a signal handler takes it */
}

private void
set_sighandler(void)
{
#if HAVE_SIGHUP
	if (signal(SIGHUP, sig_ignore) == SIG_ERR)
		error("can't catch SIGHUP\n");
#endif
	if (signal(SIGINT, sig_exit) == SIG_ERR)
		error("can't catch SIGINT\n");
#if HAVE_SIGHUP
	if (signal(SIGALRM, sig_ignore) == SIG_ERR)
		error("can't catch SIGALRM\n");
#endif
	if (signal(SIGTERM, sig_ignore) == SIG_ERR)
		error("can't catch SIGTERM\n");
}

private void
init_env(void)
{
	set_sighandler();
	STRDUP(InboxDir, ".");
	MboxType = T_UNKNOWN;
	Backup = FALSE;
	UseCL = FALSE;
	search_mbox_path();
	STRDUP(Suffix, SUFFIX);
	Suffix_len = strlen(Suffix);
}

private int
get_number(char *s)
{
	int num = 0;
	unsigned char c;

	while ((c = *s) != NUL && isdigit(c)) {
		if (num > (INT_MAX - 9) / 10)
			return 0; /* too large to be a message number */
		num = num * 10 + c - '0';
		s++;
	}

	if (num == 0)
		return 0;
	else if (*s == NUL)
		return num;
	else if (strncmp(s, Suffix, Suffix_len) == 0 && s[Suffix_len] == NUL)
		return num;
	else
		return 0;
}

private int
get_last_seq(void)
{
	struct dirent *dp;
	DIR *dirp;
	int last = 0;
	int seq;

	if ((dirp = opendir(InboxDir)) == NULL)
		error("opendir(%s)", InboxDir);
	while ((dp = readdir(dirp)) != NULL) {
		if ((seq = get_number(dp->d_name)) == 0)
			continue;
		last = last > seq ? last : seq;
	}
	closedir(dirp);
	return last;
}

private int
compare_string(const void *i, const void *j)
{
	return strcmp(*(char *const *)i, *(char *const *)j);
}

/* Copy src to dst, which must not exist.  Returns 1 if dst exists.
   On other failures, a warning is printed, dst is removed and -1 is
   returned. */
private int
copyfile(char *src, char *dst)
{
	struct timeval tv[2];
	struct stat sb;
	int srcfd, dstfd;
	ssize_t rlen, wlen;

	if ((srcfd = open(src, O_RDONLY, 0)) < 0) {
		warning("open(%s) for read", src);
		return -1;
	}
	if (fstat(srcfd, &sb)) {
		warning("fstat(%s)", src);
		close(srcfd);
		return -1;
	}
	if ((dstfd = open(dst, O_EXCL | O_CREAT | O_WRONLY | O_TRUNC, 0)) < 0) {
		int exists = errno == EEXIST;
		if (!exists)
			warning("open(%s) for write", dst);
		close(srcfd);
		return exists ? 1 : -1;
	}
	while ((rlen = read(srcfd, FileBuf, FBUFSIZ)) > 0) {
		if ((wlen = write(dstfd, FileBuf, rlen)) != rlen) {
			warning("write(%s) (read %ld bytes/write %ld bytes)",
			    dst, (long)rlen, (long)wlen);
			goto err;
		}
	}
	if (rlen < 0) {
		warning("read(%s)", src);
		goto err;
	}

	tv[0].tv_sec = sb.st_atime;
	tv[0].tv_usec = 0;
	tv[1].tv_sec = sb.st_mtime;
	tv[1].tv_usec = 0;
#if HAVE_FUTIMES
	if (futimes(dstfd, tv))
		warning("futimes(%s) failed", dst);
#endif
#if HAVE_FCHMOD
	if (fchmod(dstfd, sb.st_mode))
		warning("fchmod(%s) failed", dst);
#endif
	/* The caller may remove src next, so the copy must be on disk. */
	if (fsync(dstfd)) {
		warning("fsync(%s)", dst);
		goto err;
	}
	if (close(dstfd)) {
		dstfd = -1;
		warning("close(%s)", dst);
		goto err;
	}
	close(srcfd);
#if !HAVE_FUTIMES && HAVE_UTIMES
	if (utimes(dst, tv))
		warning("utimes(%s) failed", dst);
#endif
#if !HAVE_FCHMOD && HAVE_CHMOD
	if (chmod(dst, sb.st_mode))
		warning("chmod(%s) failed", dst);
#endif
	return 0;

err:
	if (dstfd >= 0)
		close(dstfd);
	close(srcfd);
	unlink(dst);
	return -1;
}

/* Never replaces tofile: returns 1 if it exists, so that the caller
   can try the next number.  Another incm may have taken the number
   since new_inbox_file() checked it. */
private int
movefile(char *fromfile, char *tofile, char *backupfile, int backup)
{
	int ret;

	if (backup) {
		if ((ret = copyfile(fromfile, tofile)) != 0) {
			if (ret > 0)
				return 1;
			error("copyfile(%s, %s)", fromfile, tofile);
		}
		if (backupfile != NULL && rename(fromfile, backupfile))
			error("rename(%s, %s)", fromfile, backupfile);
		return 0;
	}
	/* Unlike rename(), link() fails if tofile exists. */
	if (link(fromfile, tofile) == 0) {
		if (unlink(fromfile))
			error("unlink(%s)", fromfile);
		return 0;
	}
	if (errno == EEXIST)
		return 1;
	/* EXDEV, or no hard links on this file system. */
	if ((ret = copyfile(fromfile, tofile)) != 0) {
		if (ret > 0)
			return 1;
		error("copyfile(%s, %s)", fromfile, tofile);
	}
	if (unlink(fromfile))
		error("unlink(%s)", fromfile);
	return 0;
}

/* maildir has {new,cur,tmp} subdirectory. */
private int
maildir_names(const char *maildir, char **newdir, char **curdir, char **tmpdir)
{
	int len = strlen(maildir) + strlen(MAILDIR_NEW) + 2;

	if (maildir == NULL || strlen(maildir) <= 0)
		return -1;
	if (newdir != NULL) {
		MALLOC(*newdir, len);
		snprintf(*newdir, len, "%s/%s", maildir, MAILDIR_NEW);
	}
	if (curdir != NULL) {
		MALLOC(*curdir, len);
		snprintf(*curdir, len, "%s/%s", maildir, MAILDIR_CUR);
	}
	if (tmpdir != NULL) {
		MALLOC(*tmpdir, len);
		snprintf(*tmpdir, len, "%s/%s", maildir, MAILDIR_TMP);
	}
	return 0;
}

/* *WARNING* inboxfile requires PATH_MAX bytes */
private int
new_inbox_file(int seq, char inboxfile[])
{
	char num[PATH_MAX];
	char *suffix = (Use_Suffix == YES) ? Suffix : "";

	do {
		snprintf(num, sizeof(num), "%d%s", ++seq, suffix);
		if (snprintf(inboxfile, PATH_MAX, "%s/%s", InboxDir, num) >=
		    PATH_MAX)
			error("pathname too long (%s/%s)", InboxDir, num);
		if (access(inboxfile, F_OK) && errno == ENOENT)
			break;
	} while (TRUE);
	return seq;
}

/* *WARNING* inboxfile requires PATH_MAX bytes */
private FILE *
open_new_inbox_file(int *seq, char inboxfile[])
{
	char num[PATH_MAX];
	int flag = O_EXCL | O_CREAT | O_WRONLY;
	int fd;
	FILE *fp = NULL;
	char *suffix = (Use_Suffix == YES) ? Suffix : "";

	for (;;) {
		snprintf(num, sizeof(num), "%d%s", ++*seq, suffix);
		if (snprintf(inboxfile, PATH_MAX, "%s/%s", InboxDir, num) >=
		    PATH_MAX)
			error("pathname too long (%s/%s)", InboxDir, num);
		if ((fd = open(inboxfile, flag, FileMode)) >= 0 ||
		    errno != EEXIST)
			break;
		usleep(rand() % 199);
	}
	if (fd < 0)
		warning("open(%s) for write", inboxfile);
	else {
		if ((fp = fdopen(fd, FDWRITE)) == NULL)
			warning("open(%s) for write", inboxfile);
	}
	return fp;
}

private int
get_from_dir(int seq, char *fromdir, char *backupdir, int backup)
{
	struct stat sb;
	struct dirent *dp;
	DIR *dirp;
	char mailfile[PATH_MAX];
	char inboxfile[PATH_MAX];
	char backupfile[PATH_MAX];
	char **list;
	int listsize = BUFSIZ;
	int listend = 0;
	int i;
	int len;

	MALLOC(list, sizeof(char *) * listsize);
	if ((dirp = opendir(fromdir)) == NULL)
		error("opendir(%s)", fromdir);
	while ((dp = readdir(dirp)) != NULL) {
		len = snprintf(mailfile, sizeof(mailfile), "%s/%s", fromdir,
		    dp->d_name);
		if (len < 0)
			error("snprintf(%s/%s)", fromdir, dp->d_name);
		/* sizeof(mailfile) is PATH_MAX */
		if (len >= (int)sizeof(mailfile))
			error("pathname too long (%s/%s)", fromdir, dp->d_name);
		if (stat(mailfile, &sb))
			continue;
		if (!(S_ISREG(sb.st_mode) && (sb.st_mode & S_IRUSR)))
			continue;
		if (listend >= listsize) {
			listsize *= 2;
			if ((list = (char **)realloc(list,
			         sizeof(char *) * listsize)) == NULL)
				error("realloc");
		}
		STRDUP(list[listend++], dp->d_name);
	}
	closedir(dirp);

	qsort(list, listend, sizeof(char *), compare_string);

	for (i = 0; i < listend; i++) {
		len = snprintf(mailfile, sizeof(mailfile), "%s/%s", fromdir,
		    list[i]);
		if (len < 0)
			error("snprintf(%s/%s)", fromdir, list[i]);
		/* sizeof(mailfile) is PATH_MAX */
		if (len >= (int)sizeof(mailfile))
			error("pathname too long (%s/%s)", fromdir, list[i]);
		if (backup && backupdir != NULL) {
			len = snprintf(backupfile, sizeof(backupfile),
			    "%s/%s:2,S", backupdir, list[i]);
			if (len < 0)
				error("snprintf(%s/%s:2,S)", backupdir,
				    list[i]);
			/* sizeof(backupfile) is PATH_MAX */
			if (len >= (int)sizeof(backupfile))
				error("pathname too long (%s/%s)", backupdir,
				    list[i]);
		}
		do
			seq = new_inbox_file(seq, inboxfile);
		while (movefile(mailfile, inboxfile,
		           backup && backupdir != NULL ? backupfile : NULL,
		           backup) > 0);
		printf("%d\n", seq);
		free(list[i]);
	}
	free(list);
	return seq;
}

private int
process_maildir(int seq)
{
	char *newdir, *curdir;
	if (maildir_names(Mbox, &newdir, &curdir, NULL))
		error("maildir name is not set (%s)", Mbox);
	if (GetCur)
		seq = get_from_dir(seq, curdir, NULL, Backup);
	seq = get_from_dir(seq, newdir, curdir, Backup);
	free(newdir);
	free(curdir);
	return seq;
}

private int
lock_mbox(char *lockfile)
{
	int fd;
	int retry = 5;
	ssize_t wb;

	while (TRUE) {
		if ((fd = open(lockfile, O_WRONLY | O_CREAT | O_EXCL, 0666)) <
		    0) {
			if (errno == EACCES || errno == EROFS)
				return 1; /* doesn't need a lockfile, maybe. */
			else if (errno != EEXIST)
				error("open(%s)", lockfile);
			if (retry-- <= 0) {
				char buf[PATH_MAX];
				STRCPY(buf, lockfile);
				MboxLock[0] = NUL; /* no unlinking lockfile */
				error("can't get lock(%s)", buf);
			} else {
				if (warn_prog != NULL)
					fprintf(stderr, "%s: ", warn_prog);
				fprintf(stderr,
				    "waiting for lockfile (%s) "
				    "released (%d)\n",
				    lockfile, retry);
			}
		} else {
			/* lock succeeded. */
			wb = write(fd, "0", 1);
			(void)wb; /* the file is the lock, not its content */
			close(fd);
			return 0;
		}
		sleep(2);
	}
}

private void
unlock_mbox(char *lockfile)
{
	/* Forget the name so that error() does not remove a lock file
	   that another process has created since. */
	if (strlen(lockfile) > 0) {
		unlink(lockfile);
		lockfile[0] = NUL;
	}
}

/*
 * TRUE if a body of n bytes from here ends a line and is followed only by
 * blank lines and then "From " or the end, so that Content-Length cannot
 * take in the next message.
 */
private int
cl_ends_message(FILE *fp, long n)
{
	off_t here = ftello(fp);
	struct stat sb;
	char from[5];
	int c, ok = FALSE;

	if (here < 0 || fstat(fileno(fp), &sb) < 0 || here + n > sb.st_size)
		return FALSE;
	if (fseeko(fp, here + n - (n > 0), SEEK_SET) == 0 &&
	    (n == 0 || getc(fp) == '\n')) {
		while ((c = getc(fp)) == '\n' || c == '\r')
			;
		from[0] = c;
		ok = c == EOF ||
		    (fread(from + 1, 1, 4, fp) == 4 &&
		        memcmp(from, "From ", 5) == 0);
	}
	if (fseeko(fp, here, SEEK_SET) != 0)
		error("fseeko(%s)", Mbox);
	return ok;
}

private int
process_mbox(int seq)
{
	char inboxfile[PATH_MAX];
	char emptyline[3];
	char *ln;
	size_t len;
	int srcfd, oflag;
	FILE *srcfp = NULL;
	FILE *dstfp = NULL;
	int state = ST_UNKNOWN;
	int bytes = -1; /* UseCL (Content-Length:) */
	int locklen;

	locklen =
	    snprintf(MboxLock, sizeof(MboxLock), "%s%s", Mbox, LOCK_SUFFIX);
	/* sizeof(MboxLock) is PATH_MAX */
	if (locklen < 0 || locklen >= (int)sizeof(MboxLock)) {
		MboxLock[0] = NUL; /* no unlinking a cut or broken name */
		if (locklen < 0)
			error("snprintf(%s%s)", Mbox, LOCK_SUFFIX);
		else
			error("pathname too long (%s%s)", Mbox, LOCK_SUFFIX);
	}
	if (lock_mbox(MboxLock))
		MboxLock[0] = NUL; /* doesn't need a lockfile, maybe. */

	oflag = O_RDWR;
#if defined(O_EXLOCK)
	oflag |= O_EXLOCK;
#endif
	if ((srcfd = open(Mbox, oflag, 0)) < 0) {
		warning("open(%s) for rw/truncate", Mbox);
		goto rerr;
	}
#if !defined(O_EXLOCK) && (HAVE_FLOCK || HAVE_LOCKF)
	if (flock(srcfd, LOCK_EX) < 0) {
		warning("flock(%s)", Mbox);
		goto rerr;
	}
#endif
	if ((srcfp = fdopen(srcfd, FDREAD)) == NULL) {
		warning("fdopen(%s) for read", Mbox);
		goto rerr;
	}

	while ((ln = Getline(srcfp, &len)) != NULL) {
		if (Exit)
			goto werr;
		switch (state) {
		case ST_UNKNOWN:
			if (strncmp(ln, "From ", 5) == 0) {
				dstfp = open_new_inbox_file(&seq, inboxfile);
				if (dstfp == NULL)
					goto rerr;
				if (PreserveUnixFrom &&
				    fwrite(ln, 1, len, dstfp) != len) {
					warning("fputs(%s)", inboxfile);
					goto werr;
				}
				state = ST_HEADER;
			}
			break;
		case ST_HEADER:
			if (len < 3 && (ln[0] == '\n' || ln[0] == '\r')) {
				STRCPY(emptyline, ln);
				state = ST_BODY_AFTER_EMPTY_LINE;
				if (bytes >= 0 &&
				    !cl_ends_message(srcfp, bytes))
					bytes = -1;
				break;
			}
			if (fwrite(ln, 1, len, dstfp) != len) {
				warning("fputs(%s)", inboxfile);
				goto werr;
			}
			if (UseCL &&
			    strncasecmp(ln, "Content-Length:", 15) == 0) {
				char *end;
				long n;

				errno = 0;
				n = strtol(ln + 15, &end, 10);
				bytes = (end != ln + 15 && errno == 0 &&
				            n >= 0 && n <= INT_MAX)
				    ? (int)n
				    : -1;
			}
			break;
		case ST_BODY_AFTER_EMPTY_LINE:
			if (bytes < 0 && strncmp(ln, "From ", 5) == 0) {
				if (fclose(dstfp)) {
					dstfp = NULL;
					goto cerr;
				}
				printf("%d\n", seq);

				dstfp = open_new_inbox_file(&seq, inboxfile);
				if (dstfp == NULL)
					goto rerr;
				if (PreserveUnixFrom &&
				    fwrite(ln, 1, len, dstfp) != len) {
					warning("fputs(%s)", inboxfile);
					goto werr;
				}
				state = ST_HEADER;
				break;
			} else if (fputs(emptyline, dstfp) == EOF)
				goto werr;
			/* FALLTHRU */
		case ST_BODY:
			if (len < 3 && (ln[0] == '\n' || ln[0] == '\r')) {
				STRCPY(emptyline, ln);
				state = ST_BODY_AFTER_EMPTY_LINE;
			} else
				state = ST_BODY;

			if (state == ST_BODY &&
			    fwrite(ln, 1, len, dstfp) != len)
				goto werr;
			if (bytes >= 0) {
				bytes -= len;
				if (bytes <= 0) {
					if (fclose(dstfp)) {
						dstfp = NULL;
						goto cerr;
					}
					dstfp = NULL;
					printf("%d\n", seq);
					state = ST_UNKNOWN;
					bytes = -1;
					break;
				}
			}
			break;
		}
		free(ln);
	}
	if (ferror(srcfp)) {
		warning("read(%s)", Mbox);
		goto werr;
	}
	if (dstfp) {
		if (fclose(dstfp)) {
			dstfp = NULL;
			goto cerr;
		}
		printf("%d\n", seq);
	}
	if (!Backup) {
		/* An MDA that does not honor our locks may have appended
		   mail after we hit EOF; truncating would lose it.  Keep
		   the mbox then; the next run takes the mail in again. */
		struct stat sb;
		off_t end = ftello(srcfp);

		if (end < 0 || fstat(srcfd, &sb)) {
			unlock_mbox(MboxLock);
			error("fstat(%s)", Mbox);
		}
		if (sb.st_size != end)
			warning("%s changed while reading; not truncated",
			    Mbox);
		else if (ftruncate(srcfd, 0)) {
			unlock_mbox(MboxLock);
			error("ftruncate");
		}
	}
	fclose(srcfp);
	unlock_mbox(MboxLock);
	return seq;

werr:
	/* Only a message being written is removed; inboxfile may be
	   unset or name a finished message when dstfp is NULL. */
	if (dstfp) {
		fclose(dstfp);
		unlink(inboxfile);
	}
	goto rerr;
cerr:
	warning("fclose(%s)", inboxfile);
	unlink(inboxfile);
rerr:
	if (srcfp)
		fclose(srcfp);
	unlock_mbox(MboxLock);
	error("process_mbox(%s)", Mbox);
	return -1; /* error. not reached */
}

private int
process_stdin(int seq)
{
	char inboxfile[PATH_MAX];
	char *ln;
	size_t len;
	FILE *srcfp = stdin;
	FILE *dstfp;

	if ((dstfp = open_new_inbox_file(&seq, inboxfile)) == NULL)
		goto rerr;

	while ((ln = Getline(srcfp, &len)) != NULL) {
		if (Exit)
			goto werr;
		if (fwrite(ln, 1, len, dstfp) != len) {
			warning("fputs(%s)", inboxfile);
			goto werr;
		}
		free(ln);
	}
	if (ferror(srcfp)) {
		warning("read(stdin)");
		goto werr;
	}
	/* fclose() flushes the data; a failure means a short message. */
	if (fclose(dstfp)) {
		dstfp = NULL;
		warning("fclose(%s)", inboxfile);
		goto werr;
	}
	printf("%d\n", seq);
	return seq;

werr:
	if (dstfp)
		fclose(dstfp);
	unlink(inboxfile);
rerr:
	error("process_stdin");
	return -1; /* error. not reached */
}

private void
process(void)
{
	char mtimefile[PATH_MAX];
	FILE *fp;
	size_t wb;
	size_t len = strlen(MEW_MTIME_PHRASE);
	int seq = get_last_seq();
	int newseq = 0;

	switch (MboxType) {
	case T_MAILDIR:
		newseq = process_maildir(seq);
		break;
	case T_MBOX:
		newseq = process_mbox(seq);
		break;
	case T_STDIN:
		newseq = process_stdin(seq);
		break;
	default:
		error("unknown mbox type (%s)", Mbox);
	}

	/* update .mew-mtime file if new mail arrived */
	if (!CreateMTime || newseq <= seq)
		return; /* no new mail */
	if (snprintf(mtimefile, sizeof(mtimefile), "%s/%s", InboxDir,
	        MEW_MTIME_FILE) >= (int)sizeof(mtimefile))
		error("pathname too long (%s/%s)", InboxDir, MEW_MTIME_FILE);

	if ((fp = fopen(mtimefile, FDWRITE)) == NULL)
		error("can't create file (%s)", mtimefile);
	if ((wb = fwrite(MEW_MTIME_PHRASE, sizeof(char), len, fp)) != len) {
		fclose(fp);
		error("fwrite failed (%lu, %s)", (unsigned long)wb, mtimefile);
	}
	fclose(fp);
}

private void
sanity_check(void)
{
	struct stat sb;

	/* was directory exists? */
	if (stat(InboxDir, &sb))
		error("stat(%s)", InboxDir);
	if (!S_ISDIR(sb.st_mode) || access(InboxDir, W_OK))
		error("can't write directory (%s)", InboxDir);

	/* mbox type checking */
	if (MboxType == T_UNKNOWN &&
	    (MboxType = check_mbox_type(Mbox)) == T_UNKNOWN)
		error("can't find mbox (%s)", Mbox);
}

int
main(int argc, char **argv)
{
	extern char *Optarg;
	extern int Optind;
	char *progname = getprognm(argv[0]);
	int ch;

	warn_prog = progname;
	init_env();

	while ((ch = Getopt(argc, argv, "abcd:fhi:m:op:suvx:")) != EOF) {
		switch (ch) {
		case 'a':
			GetCur = TRUE;
			break;
		case 'b':
			Backup = TRUE;
			break;
		case 'c':
			UseCL = TRUE;
			break;
		case 'd':
		case 'm':
			if (strlen(Optarg) + 1 > PATH_MAX)
				error("pathname too long (%s)", Optarg);
			snprintf(Mbox, sizeof(Mbox), "%s", Optarg);
			break;
		case 'f':
			PreserveUnixFrom = TRUE;
			break;
		case 'i':
			free(InboxDir);
			STRDUP(InboxDir, Optarg);
			break;
		case 'o':
			Use_Suffix = TRUE;
			break;
		case 'x':
			free(Suffix);
			STRDUP(Suffix, Optarg);
			Suffix_len = strlen(Suffix);
			break;
		case 'p':
			{
				/* Base 0 as "%i" of sscanf(): 0600 is octal. */
				char *end;
				long mode = strtol(Optarg, &end, 0);
				if (end == Optarg || *end != NUL || mode < 0 ||
				    mode > 07777)
					error("invalid file mode (%s)", Optarg);
				FileMode = (int)mode;
			}
			break;
		case 's':
			MboxType = T_STDIN;
			break;
		case 'u':
			CreateMTime = FALSE;
			break;
		case 'v':
			version(progname);
			exit(EXIT_SUCCESS);
		case 'h':
			help(progname);
			exit(EXIT_SUCCESS);
		default:
			usage(progname);
			exit(EXIT_SUCCESS);
		}
	}
	argc -= Optind;
	argv += Optind;

	sanity_check();
	process();
	return EXIT_SUCCESS;
}

/*
 * Copyright (C) 2001-2005 Mew developing team.
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 * 3. Neither the name of the team nor the names of its contributors
 *    may be used to endorse or promote products derived from this software
 *    without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE TEAM AND CONTRIBUTORS ``AS IS'' AND
 * ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
 * PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE TEAM OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR
 * BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
 * WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE
 * OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN
 * IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

/*
 * incm.c ends here
 */
