/*
 * mewl -- Message scanner for Mew 4 or later
 *
 * Author:  Mew developing team
 * Created: Jul  7, 2000
 *
 * Code:
 */

#include "mew.h"

private char version_message[] = "version 7.1 20261120 Mew developing team";

#ifdef HAVE_UNISTD_H
# include <sys/types.h>
# include <unistd.h>
#endif /* HAVE_UNISTD_H */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <errno.h>
#include <limits.h>
#include <sys/stat.h>
#ifdef HAVE_ICONV
# include <iconv.h>
#endif /* HAVE_ICONV */
#ifdef HAVE_UTF8PROC
# include <utf8proc.h>
#endif /* HAVE_UTF8PROC */

#ifdef HAVE_DIRENT_H
# include <dirent.h>
#else /* HAVE_DIRENT_H */
# define dirent direct
# ifdef HAVE_SYS_NDIR_H
#  include <sys/ndir.h>
# endif /* HAVE_SYS_NDIR_H */
# ifdef HAVE_SYS_DIR_H
#  include <sys/dir.h>
# endif /* HAVE_SYS_DIR_H */
# ifdef HAVE_NDIR_H
#  include <ndir.h>
# endif /* HAVE_NDIR_H */
#endif  /* HAVE_DIRENT_H */
#ifdef HAVE_DIRECT_H
#include <direct.h>
#endif

/* for chdir() */
#ifdef HAVE_DIR_H
# include <dir.h>
#endif /* HAVE_DIR_H */

#ifdef HAVE_PWD_H
# include <pwd.h>
#endif /* HAVE_PWD_H */

#ifdef HAVE_FORK
# include <sys/wait.h>
#endif /* HAVE_FORK */

/****************************************************************
 *
 * Macro, structure, and tables
 *
 */

#define MAILHOME       "Mail"
#define CHDIR          "CD:"
#define INBOX          "+inbox"
#define STDINFILE      "-"
#define HEAD           "head"
#define FILE_SEPARATOR '\7'

/* 64k, now even 16k is not enough. */
#define MAX_HEADER     65536
#define MAX_FIELD_LEN  5
#define MAX_BODY_LEN   20
#define MAX_FOLDER     16
#define NUMBER_OF_FILE 128
#define MAX_ARGC       16

#ifdef PATH_MAX
# define MAX_FILE_NAME_LEN PATH_MAX
#else
# define MAX_FILE_NAME_LEN 1024
#endif

#define DEFAULT_FIELDS \
	"Subject:,Date:,From:,To:,Cc:,Content-Type:,Content-Transfer-Encoding:,X-Mew-UIDL:,Message-ID:,In-Reply-To:,References:,X-Mew-Ref:"

#define REFERENCES "References:"

struct fld_rng {
	char *folder;
	unsigned int first;
	unsigned int last;
	unsigned int num;
};

struct dbuf {
	char *buf;
	size_t len; /* excluding the terminating NUL */
	size_t siz;
};

#ifdef HAVE_ICONV
/* how to rewrite an encoded-word into Shift_JIS (see to_sjis()) */
enum sjis {
	SJIS_NONE,
	SJIS_ISO2022, /* rewrite ISO-2022-JP into Shift_JIS */
	SJIS_EUC      /* rewrite EUC-JP into Shift_JIS */
};
#endif

/* + 1 for an appended LF, + 1 for a NUL */
private char Buf_header[MAX_HEADER + 2];
private char Buf_filenm[MAX_FILE_NAME_LEN];
private char Buf_filenm2[MAX_FILE_NAME_LEN];
private char *Mail_home;
private char Current_folder[MAX_FILE_NAME_LEN];
private struct fld_rng Folders[MAX_FOLDER];

private char *Key_field = NULL;
private char *Exec_cmd = NULL;
private char *Exec_arg = NULL;
private char *Input_file = NULL;
private char *Suffix = NULL;

private int All_fields = 0;
private unsigned int Field_len = MAX_FIELD_LEN;
private unsigned int Body_len = MAX_BODY_LEN;
private int PrintNumOfMsg = NO;
private int Suffix_len = 0;

private int no_fld_flag = 0;
private int default_fld_error_flag = 0;

/****************************************************************
 *
 * prototype
 *
 */

private void usage(const char *);
private void help(const char *);
private void version(const char *);
private void ch_home(void);
private void ch_mail_home(char *);
private void ch_folder(char *);
private char *nextline(char *, char *, int);
private char *nextfield(char *, char *, char **, char **, int);
private char *eoh(char *, char *);
private int read_header(FILE *);
private int field_is(const char *, unsigned int, char *, char *);
private void init_fields(char *);
private void print_field(char *, int, char *, char *);
private void init_search(char *, int);
private char *mystrcasechr(char *, int);
private char *mystrcasestr(char *, char *);
#ifdef HAVE_UTF8PROC
private char *map_utf8(const char *, utf8proc_option_t);
private void free_utf8(char *);
#endif /* HAVE_UTF8PROC */
private int field_match(char *, char *, int);
private int print_for_scan(FILE *, char *, char *);
private int print_for_sort(FILE *, char *, char *);
private int print_for_pick(FILE *, char *, char *);
private int scan_numfile(char *, unsigned int, unsigned int, unsigned int *);
private int scan_intcompare(const void *, const void *);
private unsigned int str_to_uint(const char *);
private int scan_folder(struct fld_rng *);
private void scan_init(unsigned int);
private FILE *open_message(const char *);
private FILE *scan_getfile(char **, char **);
private void exec_init(unsigned int);
private char *read_filename_line(char *, size_t);
private FILE *exec_getfile(char **, char **);
private int exec_wait(void);
private void stdin_init(unsigned int);
private int hexval(int);
private char *unhex(const char *);
private void set_fld_rng(struct fld_rng *, char *, char *);
private void dbuf_reserve(struct dbuf *, size_t);
private void dbuf_append(struct dbuf *, const char *, size_t);
private void append_unfolded(struct dbuf *, const char *, const char *);
private char *decode_field(const char *);
private char *decode_header(char *, char *);
private int decode_word(const char *, size_t, struct dbuf *);
#ifdef HAVE_ICONV
private int charset_to_utf8(const char *, const char *, size_t, struct dbuf *);
private int charset_to_utf8_strict(const char *, enum sjis, const char *,
    size_t, struct dbuf *);
private const char *utf16_by_bom(const char **, size_t *);
private int looks_like_euc_kr(const char *, size_t);
private int leaks_ascii(const char *, size_t, const char *, size_t);
private int to_sjis(enum sjis, const char *, size_t, char *, size_t *);
private int sjis_to_utf8(enum sjis, const char *, size_t, struct dbuf *);
private iconv_t get_iconv_to_utf8(const char *);
private void iconv_flush(iconv_t, struct dbuf *);
private int holds_letter(const char *);
private int iconv_to_utf8(const char *, const char *, size_t, struct dbuf *,
    int);
private int iconv_to_utf8_strict(const char *, const char *, size_t,
    struct dbuf *);
private int iconv_to_utf8_lenient(const char *, const char *, size_t,
    struct dbuf *);
#endif /* HAVE_ICONV */
private int b64_pton(const char *, unsigned char *, size_t);

/****************************************************************
 *
 * options and usages
 *
 */

private void
usage(const char *progname)
{
	fprintf(stderr, "Usage: %s [options] [folder [range]]\n", progname);
}

private const char *help_message[] = {
	" -a            Print all necessary fields when picking.",
	" -b  <mdir>    Mail home.",
	" -c  <bodylen> Max body length to dump.",
	" -d  <field>   A field to be extracted.",
	" -e  <command> An external command to fetch mailbox.",
	" -m  <options> The second argument for the external command.",
	" -f  <fields>  Fields to display.",
	" -h            Display this help message.",
	" -i  <file>    A file name to be read.",
	" -l  <length>  Field max length to dump. (0 means no limit)",
	" -n            Don't use fstat().",
	" -p  <pattern> Pick pattern.",
	" -P  <hex>     Pick pattern in hexadecimal.",
	" -s  <src>     Message source: '+folder range'.",
	" -w            Wait for stdio input to synchronize.",
	" -v            Display the version.",
	" -x  <suffix>  Use this suffix.",
	"",
	"<range> = N | [start]-[end] | last:N",
	"<pattern> = 'key=val' | 'key!=val' | '!<pattern>' | '(<pattern>)' ",
	"          | '<pattern>&<pattern>' ",
	"          | '<pattern>|<pattern>' ",
	"          A value with a space must be double-quoted, e.g. key=\"a b\".",
	"",
	"Default is mdir = ~/Mail,",
	"length = 5, folder = +inbox, range = 0, bodylen = 20",
	"field = Subject:,Date:,From:,To:,Cc:,Content-Type:,Content-Transfer-Encoding:,X-Mew-UIDL:,Message-ID:,In-Reply-To:,References:,X-Mew-Ref:",
	NULL,
};

private void
help(const char *progname)
{
	const char **p = help_message;

	fprintf(stderr, "Help: %s\n\n", progname);
	fprintf(stderr, " Message scanner.\n\n");
	usage(progname);
	while (*p)
		fprintf(stderr, "%s\n", *p++);
}

private void
version(const char *progname)
{
	fprintf(stderr, "%s %s\n", progname, version_message);
}

/****************************************************************
 *
 * folder function
 *
 */

private void
ch_home()
{
	char *home = getenv("HOME");
#ifdef HAVE_GETPWUID
	if (home == NULL || home[0] == NUL) {
		struct passwd *pw = getpwuid(getuid());
		if (pw == NULL)
			warn_exit("failed in getting home directory.");
		home = pw->pw_dir;
	}
#endif /* HAVE_GETPWUID */
	if (home == NULL)
		warn_exit("can't change directory to home.");
	if (chdir(home) != 0)
		warn_exit("can't change directory to %s.", home);
}

private void
ch_mail_home(char *dir)
{
	char *p, c;

	if (dir == NULL)
		warn_exit("mail home directory is not set.");
	p = dir + 1;
	c = *dir;
	switch (c) {
	case '~':
		ch_home();
		if (*p == NUL)
			break;
		if (*p++ != FILESEP)
			warn_exit("can't change directory to %s.", dir);
		if (*p == NUL)
			break;
		if (chdir(p) != 0)
			warn_exit("can't change directory to %s.", dir);
		break;
	case FILESEP:
		if (chdir(dir) != 0)
			warn_exit("can't change directory to %s.", dir);
		break;
	default:
		ch_home();
		if (chdir(dir) != 0)
			warn_exit("can't change directory to %s.", dir);
		break;
	}
}

private void
ch_folder(char *folder)
{
	char c = *folder, *p = folder + 1;
	switch (c) {
	case '+':
		ch_mail_home(Mail_home);
		if (*p == NUL)
			break;
		if (chdir(p) != 0) {
			if (no_fld_flag != 0)
				default_fld_error_flag = 1;
			else
				warn_exit("can't change folder to %s.", folder);
		}
		break;
	case '~':
		ch_home();
		if (*p == NUL)
			break;
		if (*p++ != FILESEP)
			warn_exit("can't change folder to %s.", folder);
		if (*p == NUL)
			break;
		if (chdir(p) != 0)
			warn_exit("can't change folder to %s.", folder);
		break;
	default:
		if (chdir(folder) != 0)
			warn_exit("can't change folder to %s.", folder);
		break;
	}
}

/****************************************************************
 *
 * header sub functions
 *
 */

/*
 * p:            a point to be scanned in the buffer.
 * lim:          the end of the buffer.
 * hdr_only:     if YES, scan the header only (not the body).
 *
 * return value: the beginning point of the next line. NULL pointer is
 *               returned if either the buffer or the header ends.
 */

private char *
nextline(char *p, char *lim, int hdr_only)
{
	if (p == lim)
		return NULL;
	if (*p == LF && hdr_only == YES)
		return NULL;
	while (p < lim) {
		if (*p == LF)
			break;
		p++;
	}
	p++;
	if (p < lim)
		return p;
	else
		return NULL;
}

/*
 * p:             a point to be scanned in the buffer.
 * lim:           the end of the buffer.
 * truncated_end: if the number of the lines of the field is over
 *                Field_len, it is truncated. And the end point is
 *                set to truncated_end.
 * prev_beg:      if not NULL pointer, the beginning point of the previous
 *                line of the last line is set to prev_beg. This is used
 *                for the References: field.
 * hdr_only:     if YES, scan the header only (not the body).
 *
 * return value:  a point of the next field. NULL pointer is returned
 *                if either the buffer or the header ends.
 */

private char *
nextfield(char *p, char *lim, char **truncated_end, char **prev_beg,
    int hdr_only)
{
	unsigned int i = 0;
	char *q;
	*truncated_end = NULL;

	do {
		q = p;
		p = nextline(p, lim, hdr_only);
		if (p == NULL)
			break;
		i++;
		if (Field_len != 0 && i == Field_len)
			*truncated_end = p;
	} while (*p == SP || *p == TAB);
	if (prev_beg != NULL)
		*prev_beg = q;
	return p;
}

private char *
eoh(char *p, char *lim)
{
	if (p < lim && *p == LF)
		return p + 1; /* empty header: the body begins immediately */
	while (p < lim) {
		if (*p == LF && p + 1 < lim && *(p + 1) == LF)
			return p + 1;
		p++;
	}
	return lim; /* Buf_header keeps a NUL there */
}

/*
 * Read the start of a message into Buf_header, end it with a newline when
 * it has none, and then with a NUL, so that nothing which scans it runs past
 * what was read, even when it is empty.
 */
private int
read_header(FILE *fp)
{
	int lim = fread(Buf_header, sizeof(char), MAX_HEADER, fp);

	/* End the data with a newline when it has none, so that the line
	   scanning always finds a terminator without overwriting the last
	   byte that was read. */
	if (lim > 0 && Buf_header[lim - 1] != LF)
		Buf_header[lim++] = LF;
	Buf_header[lim] = NUL;
	return lim;
}

/****************************************************************
 *
 * print sub-functions
 *
 */

private char **Scan_ctx_beg;
private char **Scan_ctx_end;
private char **Scan_ctx_fields;
private unsigned int *Scan_ctx_slen;
private int Scan_ctx_ref_idx = -1;
private unsigned int Scan_ctx_ptr_size;
private unsigned int Scan_ctx_fld_num;

private void
init_fields(char *fields)
{
	unsigned int i;
	char *start, *p;

	if (fields != NULL)
		p = fields;
	else
		p = DEFAULT_FIELDS;
	STRDUP(start, p);

	for (i = 1, p = start; (p = strchr(p, ',')) != NULL; i++)
		*p++ = NUL;

	Scan_ctx_fld_num = i;

	Scan_ctx_ptr_size = Scan_ctx_fld_num * sizeof(char *);

	MALLOC(Scan_ctx_fields, Scan_ctx_ptr_size);
	MALLOC(Scan_ctx_slen, Scan_ctx_fld_num * sizeof(int));
	MALLOC(Scan_ctx_beg, Scan_ctx_ptr_size);
	MALLOC(Scan_ctx_end, Scan_ctx_ptr_size);

	i = 0;
	p = start;
	do {
		Scan_ctx_fields[i] = p;
		Scan_ctx_slen[i] = strlen(p);
		if (strcmp(p, REFERENCES) == 0)
			Scan_ctx_ref_idx = i;
		p = strchr(p, NUL);
		p++;
		i++;
	} while (i < Scan_ctx_fld_num);
}

private void
print_field(char *buf, int lim, char *fname, char *fld)
{
	unsigned int i;
	int match;
	char *p, *q, *limp, *end, *prev, *body_beg = NULL;

	memset(Scan_ctx_beg, 0, Scan_ctx_ptr_size);
	memset(Scan_ctx_end, 0, Scan_ctx_ptr_size);

	p = buf;
	limp = p + lim;

	for (;;) {
		i = 0;
		match = NO;
		while (i < Scan_ctx_fld_num) {
			if (strncasecmp(Scan_ctx_fields[i], p,
			        Scan_ctx_slen[i]) == 0) {
				match = YES;
				break;
			}
			i++;
		}

		if (match == YES) {
			Scan_ctx_beg[i] = p;
			p = nextfield(p, limp, &end, &prev, NO);

			if ((int)i == Scan_ctx_ref_idx) {
				/* For the References: field, the bottom
				   part of its value is important. */
				if (Scan_ctx_beg[i] == prev)
					/* Skip the field name since
					   it will be printed below. */
					Scan_ctx_beg[i] =
					    Scan_ctx_beg[i] + Scan_ctx_slen[i];
				else
					/* The last line only */
					Scan_ctx_beg[i] = prev;
				if (p == NULL)
					Scan_ctx_end[i] = limp;
				else
					Scan_ctx_end[i] = p;

			} else {
				if (end != NULL)
					Scan_ctx_end[i] = end;
				else if (p == NULL)
					Scan_ctx_end[i] = limp;
				else
					Scan_ctx_end[i] = p;
			}
		} else
			/* not a target field. let's skip this */
			p = nextfield(p, limp, &end, NULL, NO);

		if (p == NULL)
			break; /* for */

		if (*p == LF) {
			/* header ends */
			p++;
			body_beg = p;
			break; /* for */
		}
	}

	if (fld != NULL)
		printf("Folder: %s\n", fld);
	printf("Filename: %s\n", fname);
	for (i = 0; i < Scan_ctx_fld_num; i++)
		if (Scan_ctx_beg[i] != NULL) {
			if ((int)i == Scan_ctx_ref_idx)
				printf("%s", REFERENCES);
			p = Scan_ctx_beg[i];
			while (p < Scan_ctx_end[i])
				putchar(*p++);
		}
	printf("\n");
	if (body_beg != NULL) {
		p = body_beg;
		i = 0;
		while (i < Body_len) {
			q = p;
			p = nextline(q, limp, NO);
			/* Double a leading dot, also on the last line. */
			if (q < limp && *q == '.')
				printf(".");
			if (p == NULL) {
				while (q < limp) {
					putchar(*q);
					q++;
				}
				break;
			}
			i++;
			while (q < p) {
				putchar(*q);
				q++;
			}
		}
	}
	printf(".\n");
}

/****************************************************************
 *
 * String search
 *
 */

private char *Search_ctx_buf;
private int Search_ctx_lim;

private void
init_search(char *buf, int lim)
{
	Search_ctx_buf = buf;
	Search_ctx_lim = lim;
}

private char *
mystrcasechr(char *s, int c)
{
	int lc = tolower((unsigned char)c);
	int uc = toupper((unsigned char)c);

	do {
		if ((unsigned char)*s == lc || (unsigned char)*s == uc)
			return s;
	} while (*s++);
	return NULL;
}

private char *
mystrcasestr(char *s1, char *s2)
{
	char *p;
	unsigned int len = strlen(s2);

	for (p = s1; (p = mystrcasechr(p, *s2)) != NULL; p++)
		if (strncasecmp(p, s2, len) == 0)
			return p;
	return NULL;
}

#ifdef HAVE_UTF8PROC
/*
 * Map s, a NUL-terminated UTF-8 string, with utf8proc_map() and the
 * given options.  Returns a malloc()ed string, or NULL if s is not
 * valid UTF-8 or on any other utf8proc error; on failure utf8proc_map()
 * allocates nothing.
 */
private char *
map_utf8(const char *s, utf8proc_option_t options)
{
	utf8proc_uint8_t *out;

	if (utf8proc_map((const utf8proc_uint8_t *)s, 0, &out,
	        UTF8PROC_NULLTERM | UTF8PROC_STABLE | options) < 0)
		return NULL;
	return (char *)out;
}

/*
 * Free a string returned by map_utf8().  utf8proc_free(), new in
 * utf8proc 2.12, frees it with the C library that utf8proc itself
 * uses, which matters when that is not the one mewl is linked with.
 */
private void
free_utf8(char *s)
{
#ifdef HAVE_UTF8PROC_FREE
	utf8proc_free((utf8proc_uint8_t *)s);
#else
	free(s);
#endif /* HAVE_UTF8PROC_FREE */
}
#endif /* HAVE_UTF8PROC */

/*
 * TRUE if value occurs in s, a field body.  With utf8proc both strings
 * are normalized first.  Comparing case-sensitively, they are composed
 * canonically (NFC), so that precomposed and decomposed spellings of
 * the same text compare equal while everything visible stays distinct.
 * Ignoring case, they are also case-folded (Unicode full case folding,
 * so that the sharp s matches both "ss" and "SS").  With
 * UTF8PROC_CHAR_FOLD (configure --enable-utf8proc-char-fold, or
 * -DUTF8PROC_CHAR_FOLD on Windows) they are further composed by
 * compatibility (so that fullwidth letters and halfwidth katakana
 * match their ordinary forms) and stripped of default ignorable code
 * points such as variation selectors; that is NFKC_Casefold.  When
 * either string is not valid UTF-8 (a raw header in another charset,
 * or a pattern given as bytes), or when value consists of ignorable
 * code points only and so maps to nothing, the comparison falls back
 * to the byte-wise one, which, when ignoring case, folds ASCII letters
 * only.
 */
private int
field_match(char *s, char *value, int case_sensitive)
{
#ifdef HAVE_UTF8PROC
	utf8proc_option_t options = UTF8PROC_COMPOSE;
	char *fs, *fv;
	int found;

	if (case_sensitive != YES) {
		options |= UTF8PROC_CASEFOLD;
#ifdef UTF8PROC_CHAR_FOLD
		options |= UTF8PROC_COMPAT | UTF8PROC_IGNORE;
#endif /* UTF8PROC_CHAR_FOLD */
	}
	if ((fv = map_utf8(value, options)) != NULL) {
		if (*fv != NUL && (fs = map_utf8(s, options)) != NULL) {
			found = strstr(fs, fv) != NULL;
			free_utf8(fs);
			free_utf8(fv);
			return found;
		}
		free_utf8(fv);
	}
#endif /* HAVE_UTF8PROC */
	if (case_sensitive == YES)
		return strstr(s, value) != NULL;
	return mystrcasestr(s, value) != NULL;
}

/*
 * TRUE if the field that p points to is named key. The name has to end
 * at the ":", so that the key "to" does not also match "Token:". A key
 * may spell the ":" out itself, as "to:" does.
 */
private int
field_is(const char *key, unsigned int len, char *p, char *limp)
{
	if (len == 0 || p >= limp || len >= (unsigned int)(limp - p))
		return FALSE;
	if (strncasecmp(key, p, len) != 0)
		return FALSE;
	return (key[len - 1] == ':' || p[len] == ':');
}

public int
search_string(char *key, char *value, int case_sensitive)
{
	unsigned int len = strlen(key);
	char *beg = NULL, *end = NULL, *val = NULL, *dec;
	char *p = Search_ctx_buf, *limp = p + Search_ctx_lim, tmp;

	if (strcmp(HEAD, key) == 0) {
		int found;

		if ((dec = decode_header(p, limp)) != NULL) {
			found = field_match(dec, value, case_sensitive);
			free(dec);
			return found;
		}
		end = eoh(p, limp);
		tmp = *end;
		*end = NUL;
		found = field_match(p, value, case_sensitive);
		*end = tmp;
		return found;
	}

	for (;;) {
		if (field_is(key, len, p, limp)) {
			dec = NULL;
			beg = p + len;
			p = nextfield(p, limp, &end, NULL, YES);
			if (end != NULL)
				end--; /* end == LF */
			else if (p == NULL)
				/* end == LF, see read_header() */
				end = limp - 1;
			else
				end = p - 1; /* end == LF */
			tmp = *end;
			*end = NUL;

			if (strstr(beg, "=?") != NULL)
				/* the field body begins after ":" */
				val = dec =
				    decode_field(*beg == ':' ? beg + 1 : beg);
			else
				val = beg;

			if (field_match(val, value, case_sensitive)) {
				free(dec);
				*end = tmp;
				return TRUE;
			}
			*end = tmp;
			free(dec);
		} else
			p = nextfield(p, limp, &end, NULL, YES);
		if (p == NULL)
			break;
	}
	return FALSE;
}

private int
ends_with(const char *str, const char *suffix)
{
	if (!str || !suffix)
		return FALSE;

	size_t str_len = strlen(str);
	size_t suffix_len = strlen(suffix);

	if (str_len < suffix_len)
		return FALSE;
	return strncmp(str + str_len - suffix_len, suffix, suffix_len) == 0;
}

/****************************************************************
 *
 * RFC 2047 decoding
 *
 */

/* Make room for "n" more bytes, growing the buffer as needed. */
private void
dbuf_reserve(struct dbuf *d, size_t n)
{
	while (d->len + n > d->siz) {
		d->siz *= 2;
		REALLOC(d->buf, d->siz);
	}
}

private void
dbuf_append(struct dbuf *d, const char *s, size_t n)
{
	dbuf_reserve(d, n + 1);
	memcpy(d->buf + d->len, s, n);
	d->len += n;
	d->buf[d->len] = NUL;
}

#define IS_LWSP(c) ((c) == SP || (c) == TAB || (c) == CR || (c) == LF)

/* Append the white space from "start" up to "end", unfolding it. */
private void
append_unfolded(struct dbuf *d, const char *start, const char *end)
{
	const char *p;

	for (p = start; p < end; p++) {
		if (*p != CR && *p != LF)
			dbuf_append(d, p, 1);
	}
}

/*
 * Decode RFC 2047 encoded-words delimited by white space in a field body.
 * In a comment, an encoded-word may also be delimited by "(" and ")"
 * (RFC 2047 5(3)), so these are kept around the decoded text.
 */
private char *
decode_field(const char *str)
{
	struct dbuf ret;
	/* the white space before a word */
	const char *space = str;
	/* the word */
	const char *word, *word_end;
	/* the word without the "(" at its start and the ")" at its end */
	const char *inner, *inner_end;
	const char *p;
	/* the previous word was decoded and has no ")" after it */
	int joinable = NO;
	/* the word is right after such a word and has no "(" at its start */
	int adjacent;

	ret.len = 0;
	ret.siz = strlen(str) + 1;
	MALLOC(ret.buf, ret.siz);
	ret.buf[0] = NUL;
	while (*space != NUL) {
		for (p = space; IS_LWSP(*p); p++)
			;
		word = p;
		for (; *p != NUL && !IS_LWSP(*p); p++)
			;
		word_end = p;
		for (p = word; p < word_end && *p == '('; p++)
			;
		inner = p;
		for (p = word_end; p > inner && *(p - 1) == ')'; p--)
			;
		inner_end = p;
		/*
		 * The white space between encoded-words is removed, so it
		 * is appended only after the word turns out not to be one.
		 * decode_word() appends nothing when it fails.
		 */
		adjacent = (joinable == YES && inner == word) ? YES : NO;
		if (adjacent == NO) {
			append_unfolded(&ret, space, word);
			dbuf_append(&ret, word, inner - word); /* "(" */
		}
		if (inner < inner_end &&
		    decode_word(inner, inner_end - inner, &ret) == 0) {
			dbuf_append(&ret, inner_end, word_end - inner_end);
			joinable = (inner_end == word_end) ? YES : NO;
		} else {
			if (adjacent == YES) /* there is no "(" */
				append_unfolded(&ret, space, word);
			dbuf_append(&ret, inner, word_end - inner);
			joinable = NO;
		}
		space = word_end;
	}

	return ret.buf;
}

/*
 * Decode the encoded-words in every field of the header at hdr, for the
 * key "head".  Each field keeps its name and its terminating newline,
 * so that a match cannot run from one field into the next, and a field
 * body without "=?" is copied as it is.  The header ends at the blank
 * line, or at the end of the buffer when there is none (see eoh()).
 * Returns a malloc()ed string, or NULL when no field has an
 * encoded-word, in which case the header is to be compared as it is.
 */
private char *
decode_header(char *hdr, char *lim)
{
	struct dbuf ret;
	char *p;    /* a field */
	char *next; /* the next field, the blank line or lim */
	char *lf;   /* the LF ending the field */
	char *colon, *dec, *dummy;
	int any = NO;

	ret.len = 0;
	ret.siz = (size_t)(lim - hdr) + 1;
	MALLOC(ret.buf, ret.siz);
	ret.buf[0] = NUL;
	for (p = hdr; p < lim && *p != LF; p = next) {
		next = nextfield(p, lim, &dummy, NULL, YES);
		if (next == NULL) /* the last field */
			next = lim;
		colon = NULL;
		dec = NULL;
		lf = next - 1; /* see read_header() */
		if (lf > p && *lf == LF) {
			*lf = NUL;
			colon = strchr(p, ':');
			if (colon != NULL && strstr(colon + 1, "=?") != NULL)
				dec = decode_field(colon + 1);
			*lf = LF;
		}
		if (dec != NULL) {
			dbuf_append(&ret, p, colon + 1 - p);
			dbuf_append(&ret, dec, strlen(dec));
			dbuf_append(&ret, "\n", 1);
			free(dec);
			any = YES;
		} else
			dbuf_append(&ret, p, next - p);
	}
	if (any == NO) {
		free(ret.buf);
		return NULL;
	}
	return ret.buf;
}

#define CHARSET_MAX 64

/* token of RFC 2047, with "\" of erratum 506 */
#define IS_TOKEN(c) \
	((c) > SP && (c) < DEL && strchr("()<>@,;:\\\"/[]?.=", (c)) == NULL)

#ifndef nitems
#define nitems(x) (sizeof((x)) / sizeof((x)[0]))
#endif

/* clang-format off */
#define IS_XDIGIT(c) (                  \
	(('0' <= (c) && (c) <= '9')) || \
	(('a' <= (c) && (c) <= 'f')) || \
	(('A' <= (c) && (c) <= 'F')))
#define XDIGIT(c) (                                    \
	(('0' <= (c) && (c) <= '9'))? (c) - '0' :      \
	(('a' <= (c) && (c) <= 'f'))? (c) - 'a' + 10 : \
	(('A' <= (c) && (c) <= 'F'))? (c) - 'A' + 10 : -1)
/* clang-format on */

/* Decode the word of "size" bytes at "str" if it is an encoded-word. */
private int
decode_word(const char *str, size_t size, struct dbuf *out)
{
	int i, j, len, enc, retsz;
	const char *p;
	char cs[CHARSET_MAX];
	char *tmp = NULL, *in;
	size_t tmpsz = 0, insz, olen, s, d;

	/* "=?" charset "?" encoding "?" encoded-text "?=" */
	if (size < 9 || str[0] != '=' || str[1] != '?' ||
	    str[size - 2] != '?' || str[size - 1] != '=')
		goto fail;
	p = str + 2;
	len = size - 2; /* where the last "?" is */

	/* charset, ignoring the language of RFC 2231 */
	for (i = 0; p[i] != '?'; i++) {
		if (!IS_TOKEN(p[i]))
			goto fail;
	}
	if (i + 5 >= len)
		goto fail; /* no encoding or empty encoded-text */
	for (j = 0; j < i && p[j] != '*'; j++)
		;
	if (j == 0 || j >= (int)sizeof(cs))
		goto fail;
	memcpy(cs, p, j);
	cs[j] = NUL;

	p += i + 1;
	len -= i + 1;

	if ((p[0] == 'B' || p[0] == 'Q' || p[0] == 'b' || p[0] == 'q') &&
	    p[1] == '?') {
		enc = toupper(p[0]);
		p += 2;
		len -= 4;
	} else
		goto fail; /* unknown encoding */
	/* Never true after the check of i + 5 above, but gcc cannot
	   see that and warns about the memcpy() of the "B" encoding. */
	if (len <= 0)
		goto fail;

	switch (enc) {
	case 'B': /* "B" encoding, similar to base64 */
		tmpsz = 4 * ((len + 3) / 4) + 1;
		MALLOC(tmp, tmpsz);
		/* repair the padding of a buggy client, as Mew does */
		while (len > 0 && p[len - 1] == '=')
			len--;
		memcpy(tmp, p, len);
		switch (len % 4) {
		case 2:
			tmp[len++] = '=';
			tmp[len++] = '=';
			break;
		case 3:
			tmp[len++] = '=';
			break;
		}
		tmp[len] = NUL;
		if ((retsz = b64_pton(tmp, (unsigned char *)tmp, tmpsz)) == -1)
			goto fail;
		in = tmp;
		insz = retsz;
		break;
	case 'Q': /* "Q" encoding, similar to quoted printable */
		tmpsz = len + 1;
		MALLOC(tmp, tmpsz);
		memcpy(tmp, p, len);
		tmp[len] = NUL;
		i = j = 0;
		while (i < len) {
			if (tmp[i] == '=') {
				if (IS_XDIGIT(tmp[i + 1]) &&
				    IS_XDIGIT(tmp[i + 2])) {
					tmp[j++] = (XDIGIT(tmp[i + 1]) << 4) |
					    XDIGIT(tmp[i + 2]);
					i += 3;
				} else
					goto fail;
			} else if (tmp[i] == '_') {
				tmp[j++] = SP;
				i++;
			} else if ((unsigned char)tmp[i] > SP &&
			    (unsigned char)tmp[i] < DEL && tmp[i] != '?')
				tmp[j++] = tmp[i++];
			else
				goto fail; /* not in encoded-text */
		}
		tmp[j] = NUL;
		in = tmp;
		insz = j;
		break;
	default:
		goto fail;
		break;
	}

	olen = out->len;
#ifdef HAVE_ICONV
	if (charset_to_utf8(cs, in, insz, out) != 0)
		goto fail; /* unknown charset */
#else  /* HAVE_ICONV */
	/*
	 * Without iconv, append the bytes as they are whatever the charset
	 * is: UTF-8 and US-ASCII are right as they are, and ASCII in the
	 * others, such as the name of a mailing list, can still be found.
	 */
	dbuf_append(out, in, insz);
#endif /* HAVE_ICONV */

	/* remove control characters but TAB as Mew does */
	for (s = d = olen; s < out->len; s++) {
		if (out->buf[s] == TAB ||
		    ((unsigned char)out->buf[s] >= SP && out->buf[s] != DEL))
			out->buf[d++] = out->buf[s];
	}
	out->len = d;
	out->buf[out->len] = NUL;
	free(tmp);

	return 0;
fail:
	free(tmp);
	return -1;
}

#ifdef HAVE_ICONV
/*
 * MIME charsets renamed for iconv, and charsets to retry with on failure.
 * EUC-KR is opened as CP949, which extends it, since the converter of glibc
 * for EUC-KR takes the lead bytes 0x81-0x9F of CP949 for C1 controls
 * and succeeds, so that a retry would never happen.  Both EUC-KR and
 * ks_c_5601-1987 are retried as EUC-KR for U+327E (A2 E8), added to
 * KS X 1001 later, which CP949 of glibc and GNU libiconv lacks.  Since
 * EUC-KR is a subset of CP949, it is tried only strictly (see
 * charset_to_utf8()).
 * TIS-620 is opened as CP874, its superset, since the converter of macOS
 * for TIS-620 takes the byte 0x80 of CP874 for a C1 control, as glibc
 * does for EUC-KR.  Big5 has the same problem on macOS, whose converter
 * for Big5 takes 88 40 of Big5-HKSCS for private use, but is not opened
 * as BIG5-HKSCS, since the two map 0xC6A1-0xC8FE differently in glibc
 * and GNU libiconv.
 * GB2312 and CN-GB are opened as GB18030, which extends GB2312, since
 * the converter of macOS for GB2312 takes a trailing byte 0x40-0x7E of
 * GBK for 0xC0-0xFE (B0 40 for B0 C0) and succeeds with another
 * character.  Mew decodes them as GBK, whose characters GB18030 gives
 * the same; GBK is not used, since that of glibc takes the byte 0x80
 * for the euro sign but that of GNU libiconv does not.  Both map A1 A4
 * to U+00B7 and A1 AA to U+2014, where GB2312 gives U+30FB and U+2015.
 *
 * The NEC and IBM extensions in ISO-2022-JP and EUC-JP, such as the
 * circled digits, are known to CP50221 and EUC-JP-MS, but glibc has no
 * CP50221 and GNU libiconv has no EUC-JP-MS.  When those fail as well,
 * the bytes are rewritten into Shift_JIS and converted with CP932, which
 * both have (see to_sjis()).
 */
private struct {
	const char *mime;
	const char *iconv; /* NULL: as it is */
	const char *retry; /* NULL: no retry */
	int subset;        /* the retry is a subset */
} rfc2047_charsets[] = {
	{ "ks_c_5601-1987", "CP949",      "EUC-KR",     YES },
	{ "euc-kr",         "CP949",      "EUC-KR",     YES },
	{ "windows-31j",    "CP932",      NULL,         NO  },
	{ "iso-8859-8-i",   "ISO-8859-8", NULL,         NO  },
	{ "utf8",           "UTF-8",      NULL,         NO  },
	{ "tis-620",        "CP874",      NULL,         NO  },
	{ "iso-2022-jp",    NULL,         "CP50221",    NO  },
	{ "shift_jis",      NULL,         "CP932",      NO  },
	{ "euc-jp",         NULL,         "EUC-JP-MS",  NO  },
	{ "gb2312",         "GB18030",    NULL,         NO  },
	{ "cn-gb",          "GB18030",    NULL,         NO  },
	{ "big5",           NULL,         "BIG5-HKSCS", NO  },
};

/*
 * Append "insz" bytes at "in" in the charset "cs" to "out" as UTF-8.
 * Return -1, leaving "out" as it was, if the charset is unknown.
 */
private int
charset_to_utf8(const char *cs, const char *in, size_t insz, struct dbuf *out)
{
	const char *name = cs, *retry = NULL;
	int i, r, subset = NO;
	enum sjis sjis = SJIS_NONE;

	for (i = 0; i < (int)nitems(rfc2047_charsets); i++) {
		if (strcasecmp(rfc2047_charsets[i].mime, cs) == 0) {
			if (rfc2047_charsets[i].iconv != NULL)
				name = rfc2047_charsets[i].iconv;
			retry = rfc2047_charsets[i].retry;
			subset = rfc2047_charsets[i].subset;
			break;
		}
	}
	/*
	 * Fall back on the charset itself if iconv cannot open the name
	 * given by the table, which other implementations may lack.
	 */
	if (name != cs && get_iconv_to_utf8(name) == (iconv_t)-1)
		name = cs;
	if (strcasecmp(cs, "UTF-16") == 0)
		name = utf16_by_bom(&in, &insz);
	/*
	 * A subset, which is only EUC-KR, is tried only if the bytes look
	 * like EUC-KR.  Otherwise the converter of glibc takes 0x80-0x9F for
	 * C1 controls, and that of macOS takes a trailing byte 0x21-0x7E for
	 * 0xA1-0xFE, and they succeed with other characters.
	 */
	if (subset == YES && looks_like_euc_kr(in, insz) == NO)
		retry = NULL;
	/*
	 * ISO-2022-JP and EUC-JP are rewritten into Shift_JIS as the last
	 * resort (see to_sjis()).
	 */
	if (strcasecmp(cs, "iso-2022-jp") == 0)
		sjis = SJIS_ISO2022;
	else if (strcasecmp(cs, "euc-jp") == 0)
		sjis = SJIS_EUC;
	/*
	 * Strictly, the charset, the retry and then through Shift_JIS; then
	 * keeping invalid bytes, the retry if it is a superset and then the
	 * charset.  If the charset was rejected only for leaking ASCII, its
	 * converter took every byte, so it is used without the retry and
	 * keeps its own characters, such as U+301C for the wave dash.
	 */
	if ((r = charset_to_utf8_strict(name, sjis, in, insz, out)) == 0)
		return 0;
	if (retry != NULL &&
	    charset_to_utf8_strict(retry, sjis, in, insz, out) == 0)
		return 0;
	if (sjis != SJIS_NONE && sjis_to_utf8(sjis, in, insz, out) == 0)
		return 0;
	if (retry != NULL && subset == NO && r != 1 &&
	    iconv_to_utf8_lenient(retry, in, insz, out) == 0)
		return 0;
	return iconv_to_utf8_lenient(name, in, insz, out);
}

/*
 * Append "insz" bytes at "in" in the charset "cs" to "out" as UTF-8, and
 * return -1 on an invalid or truncated sequence.  The converters of macOS
 * for ISO-2022-JP and CP50221 pass bytes that they cannot convert through
 * as ASCII and succeed, so for ISO-2022-JP ("how" is SJIS_ISO2022) such a
 * success counts as a failure and returns 1 (see leaks_ascii()).  "out"
 * is left as it was on a failure.
 */
private int
charset_to_utf8_strict(const char *cs, enum sjis how, const char *in,
    size_t insz, struct dbuf *out)
{
	size_t olen = out->len;

	if (iconv_to_utf8_strict(cs, in, insz, out) == -1)
		return -1;
	if (how == SJIS_ISO2022 &&
	    leaks_ascii(in, insz, out->buf + olen, out->len - olen) == YES) {
		out->len = olen;
		out->buf[out->len] = NUL;
		return 1;
	}
	return 0;
}

/*
 * Return the charset for UTF-16 at "*in", "*insz" bytes long, in the
 * byte order of its BOM, or big endian without one (RFC 2781), and
 * skip the BOM.  A converter of glibc for "UTF-16" keeps the order of
 * the first BOM it saw even after a reset, and takes the host order
 * without a BOM.  The BOM is skipped since the converters for an
 * explicit order keep it as U+FEFF.
 */
private const char *
utf16_by_bom(const char **in, size_t *insz)
{
	const unsigned char *p = (const unsigned char *)*in;

	if (*insz < 2)
		return "UTF-16BE";
	if (p[0] == 0xFF && p[1] == 0xFE) {
		*in += 2;
		*insz -= 2;
		return "UTF-16LE";
	}
	if (p[0] == 0xFE && p[1] == 0xFF) {
		*in += 2;
		*insz -= 2;
	}
	return "UTF-16BE";
}

/*
 * Return YES if every byte 0x80 or above of "insz" bytes at "in" is in
 * a pair of bytes 0xA1-0xFE, as in EUC-KR, or NO otherwise.
 */
private int
looks_like_euc_kr(const char *in, size_t insz)
{
	const unsigned char *p = (const unsigned char *)in, *lim = p + insz;

	while (p < lim) {
		if (*p < 0x80) {
			p++;
			continue;
		}
		if (lim - p < 2 || *p < 0xA1 || *p > 0xFE || p[1] < 0xA1 ||
		    p[1] > 0xFE)
			return NO;
		p += 2;
	}
	return YES;
}

/*
 * Return YES if "outsz" bytes at "out", converted from "insz" bytes at
 * "in" in ISO-2022-JP, have more ASCII than "in" has, or NO otherwise.
 * A byte 0x21-0x7E in another set than ASCII and JIS X 0201 Roman never
 * becomes ASCII.  But the converters of macOS pass such bytes that they
 * cannot convert, such as row 13 after a kanji, through, and that of
 * glibc passes ESC ( I and the half-width katakana after it; all of
 * them succeed.  Controls, space and DEL count in any set, since glibc
 * and macOS pass them through.  The yen sign and the overline of JIS X
 * 0201 Roman only make the ASCII fewer.
 */
private int
leaks_ascii(const char *in, size_t insz, const char *out, size_t outsz)
{
	const unsigned char *p = (const unsigned char *)in, *lim = p + insz;
	size_t n = 0;
	int ascii = YES;

	while (p < lim) {
		if (*p == ESC && lim - p >= 3) {
			ascii = p[1] == '(' && (p[2] == 'B' || p[2] == 'J');
			p += 3;
			continue;
		}
		if (*p < 0x80 && (ascii == YES || *p < 0x21 || *p == 0x7F))
			n++;
		p++;
	}
	for (p = (const unsigned char *)out, lim = p + outsz; p < lim; p++) {
		if (*p < 0x80 && n-- == 0)
			return YES;
	}
	return NO;
}

/*
 * Rewrite "insz" bytes at "in" in ISO-2022-JP or EUC-JP, as "how" says,
 * into Shift_JIS at "buf", which has room for "insz" bytes, and set
 * "*len" to its length.  A JIS X 0208 row maps to Shift_JIS by
 * arithmetic, which also places the NEC extensions (row 13) and the
 * NEC-selected IBM extensions (rows 89-92) where CP932 has them.
 * Return -1 if a byte has no place in Shift_JIS, such as JIS X 0212.
 */
private int
to_sjis(enum sjis how, const char *in, size_t insz, char *buf, size_t *len)
{
	const unsigned char *p = (const unsigned char *)in, *lim = p + insz;
	unsigned char *q = (unsigned char *)buf;
	int c1, c2, mode = 0; /* ISO-2022-JP: 0 ASCII, 1 kanji, 2 kana */

	while (p < lim) {
		if (how == SJIS_EUC) {
			if (*p < 0x80) {
				*q++ = *p++;
				continue;
			}
			if (*p == 0x8E && lim - p >= 2 && p[1] >= 0xA1 &&
			    p[1] <= 0xDF) {
				*q++ = p[1]; /* half-width katakana */
				p += 2;
				continue;
			}
			if (*p < 0xA1 || *p > 0xFE || lim - p < 2 ||
			    p[1] < 0xA1 || p[1] > 0xFE)
				return -1;
			c1 = p[0] - 0x80;
			c2 = p[1] - 0x80;
			p += 2;
		} else if (*p == ESC) {
			if (lim - p < 3)
				return -1;
			if (p[1] == '(' && (p[2] == 'B' || p[2] == 'J'))
				mode = 0;
			else if (p[1] == '$' && (p[2] == 'B' || p[2] == '@'))
				mode = 1;
			else if (p[1] == '(' && p[2] == 'I')
				mode = 2;
			else
				return -1;
			p += 3;
			continue;
		} else if (*p >= 0x80) {
			return -1;
		} else if (mode == 0 || *p < 0x21) {
			*q++ = *p++;
			continue;
		} else if (mode == 2) {
			if (*p > 0x5F)
				return -1;
			*q++ = *p++ + 0x80;
			continue;
		} else {
			if (*p > 0x7E || lim - p < 2 || p[1] < 0x21 ||
			    p[1] > 0x7E)
				return -1;
			c1 = p[0];
			c2 = p[1];
			p += 2;
		}
		/* JIS row c1 and cell c2, both 0x21-0x7E */
		*q++ = ((c1 + 1) >> 1) + (c1 <= 0x5E ? 0x70 : 0xB0);
		*q++ = c2 + ((c1 & 1) ? (c2 >= 0x60 ? 0x20 : 0x1F) : 0x7E);
	}
	*len = q - (unsigned char *)buf;
	return 0;
}

/* Append ISO-2022-JP or EUC-JP to "out" through Shift_JIS and CP932. */
private int
sjis_to_utf8(enum sjis how, const char *in, size_t insz, struct dbuf *out)
{
	char *buf;
	size_t len;
	int ret = -1;

	MALLOC(buf, insz + 1);
	if (to_sjis(how, in, insz, buf, &len) == 0)
		ret = iconv_to_utf8_strict("CP932", buf, len, out);
	free(buf);
	return ret;
}

private iconv_t
get_iconv_to_utf8(const char *cs)
{
	static char last[CHARSET_MAX];
	static iconv_t ic = (iconv_t)-1;

	if (strcmp(last, cs) == 0) { /* also remembers a failure */
		if (ic != (iconv_t)-1)
			iconv(ic, NULL, NULL, NULL, NULL); /* initial state */
		return ic;
	}
	if (ic != (iconv_t)-1)
		iconv_close(ic);
	ic = iconv_open("UTF-8", cs);
	STRCPY(last, cs);
	return ic;
}

/*
 * Write out what the converter still holds.  The converters of glibc
 * and GNU libiconv for CP1255 and CP1258 hold back the last base
 * letter, since a combining mark that follows could compose with it.
 */
private void
iconv_flush(iconv_t ic, struct dbuf *out)
{
	char *op;
	size_t outsz;

	for (;;) {
		op = out->buf + out->len;
		outsz = out->siz - out->len - 1; /* keep room for NUL */
		if (iconv(ic, NULL, NULL, &op, &outsz) != (size_t)-1) {
			out->len = op - out->buf;
			break;
		}
		out->len = op - out->buf;
		if (errno != E2BIG)
			break;
		dbuf_reserve(out, out->siz - out->len + 1); /* double */
	}
}

/*
 * Whether the converter of "cs" holds back a base letter (see
 * iconv_flush()).  Only these are flushed before an invalid byte,
 * since a flush also returns the converter to the initial state,
 * which loses the shift state of ISO-2022-JP or UTF-7.  TCVN holds
 * letters too, but has no invalid byte.
 */
private int
holds_letter(const char *cs)
{
	const char *names[] = {
		"CP1255",
		"windows-1255",
		"MS-HEBR",
		"CP1258",
		"windows-1258",
	};
	size_t i;

	for (i = 0; i < sizeof(names) / sizeof(names[0]); i++)
		if (strcasecmp(cs, names[i]) == 0)
			return YES;
	return NO;
}

private int
iconv_to_utf8(const char *cs, const char *in, size_t insz, struct dbuf *out,
    int keep_invalid)
{
	iconv_t ic;
	char *ip = (char *)in, *op, *prev;
	size_t outsz, olen = out->len, r;

	if ((ic = get_iconv_to_utf8(cs)) == (iconv_t)-1)
		return -1;
	dbuf_reserve(out, insz + 1); /* just a guess, grows on E2BIG */
	for (;;) {
		op = out->buf + out->len;
		outsz = out->siz - out->len - 1; /* keep room for NUL */
		prev = ip;
		/* void * absorbs char ** or const char ** of the prototype */
		r = iconv(ic, (void *)&ip, &insz, &op, &outsz);
		out->len = op - out->buf;
		if (r != (size_t)-1)
			break; /* all converted */
		if (errno == E2BIG) {
			dbuf_reserve(out, out->siz - out->len + 1); /* double */
			continue;
		}
		if (keep_invalid == NO || (errno != EILSEQ && errno != EINVAL))
			goto fail;
		if (errno == EINVAL)
			break; /* truncated at the end */
		/*
		 * EILSEQ.  If ip has moved, go on from there: the converter
		 * has converted the bytes before the invalid ones, or
		 * skipped the invalid ones as some converters of glibc,
		 * such as CP949, do.  Otherwise keep the invalid byte at ip.
		 */
		if (ip == prev) {
			if (holds_letter(cs)) /* the letter before it */
				iconv_flush(ic, out);
			dbuf_append(out, ip, 1);
			ip++;
			insz--;
		}
	}
	iconv_flush(ic, out);
	dbuf_append(out, ip, insz); /* the truncated bytes, if any */
	return 0;
fail:
	out->len = olen;
	out->buf[out->len] = NUL;
	return -1;
}

/* Fail on an invalid or truncated sequence. */
private int
iconv_to_utf8_strict(const char *cs, const char *in, size_t insz,
    struct dbuf *out)
{
	return iconv_to_utf8(cs, in, insz, out, NO);
}

/*
 * Keep invalid and truncated bytes as they are, as Mew does
 * (decode-coding-string keeps them as raw bytes).
 */
private int
iconv_to_utf8_lenient(const char *cs, const char *in, size_t insz,
    struct dbuf *out)
{
	return iconv_to_utf8(cs, in, insz, out, YES);
}
#endif /* HAVE_ICONV */

private int
b64_pton(const char *src, unsigned char *dst, size_t dstsiz)
{
	int i, j, k, pad = 0;
	unsigned int val3 = 0;
	const char b64_tbl[] =
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\x3e\xff\xff\xff\x3f"
	    "\x34\x35\x36\x37\x38\x39\x3a\x3b\x3c\x3d\xff\xff\xff\x00\xff\xff"
	    "\xff\x00\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0a\x0b\x0c\x0d\x0e"
	    "\x0f\x10\x11\x12\x13\x14\x15\x16\x17\x18\x19\xff\xff\xff\xff\xff"
	    "\xff\x1a\x1b\x1c\x1d\x1e\x1f\x20\x21\x22\x23\x24\x25\x26\x27\x28"
	    "\x29\x2a\x2b\x2c\x2d\x2e\x2f\x30\x31\x32\x33\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
	    "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff";

	for (i = j = k = 0; src[i] != NUL; i++) {
		if (b64_tbl[(unsigned char)src[i]] == (char)0xFF)
			return -1;
		if (src[i] == '=') {
			/* up to 2 paddings at the end of the last quantum */
			if (j % 4 < 2 || ++pad > 2)
				return -1;
		} else if (pad > 0)
			return -1;
		val3 |= b64_tbl[(unsigned char)src[i]];
		if (src[i] != '=') {
			if (dst != NULL && (size_t)k >= dstsiz)
				return -1;
			if (j % 4 == 1) {
				if (dst != NULL)
					dst[k] = val3 >> 4;
				k++;
			} else if (j % 4 == 2) {
				if (dst != NULL)
					dst[k] = val3 >> 2;
				k++;
			} else if (j % 4 == 3) {
				if (dst != NULL)
					dst[k] = val3;
				k++;
			}
		}
		val3 <<= 6;
		j++;
	}
	if (j % 4 != 0)
		return -1;

	return k;
}

/****************************************************************
 *
 * print functions
 *
 */

private int
print_for_scan(FILE *fp, char *fname, char *fld)
{
	int lim = read_header(fp);
	print_field(Buf_header, lim, fname, fld);
	return TRUE;
}

private int
print_for_sort(FILE *fp, char *fname, char *fld)
{
	int lim = read_header(fp);
	unsigned int len = strlen(Key_field);
	char *beg = NULL, *end = NULL;
	char *p = Buf_header, *limp = p + lim;

	(void)fld; /* a func_print, as print_for_pick() */
	for (;;) {
		if (field_is(Key_field, len, p, limp)) {
			beg = p + len;
			p = nextfield(p, limp, &end, NULL, YES);
			if (end != NULL)
				end--;
			else if (p == NULL) {
				end = limp - 1;
			} else
				end = p - 1;
			break;
		}
		p = nextfield(p, limp, &end, NULL, YES);
		if (p == NULL)
			break;
	}

	if (beg == NULL)
		printf("%s: \n", fname);
	else {
		printf("%s:", fname);
		p = beg;
		while (p < end)
			putchar(*p++);
		printf("\n");
	}

	return FALSE;
}

private int
print_for_pick(FILE *fp, char *fname, char *fld)
{
	int lim = read_header(fp);

	init_search(Buf_header, lim);
	if (pattern_match() == TRUE) {
		if (All_fields > 0) {
			print_field(Buf_header, lim, fname, fld);
			return TRUE;
		} else {
			printf("%s\n", fname);
			return FALSE;
		}
	}
	return FALSE;
}

/****************************************************************
 *
 * scan functions
 *
 */

private unsigned int Scan_ctx_folders;
private unsigned int Scan_ctx_messages;
private unsigned int Scan_ctx_buf_size;
private unsigned int *Scan_ctx_buf;

private int
scan_numfile(char *s, unsigned int first, unsigned int last, unsigned int *out)
{
	unsigned int num = 0, d;
	unsigned char c;

	while ((c = *s) != NUL && isdigit(c)) {
		d = c - '0';
		if (num > (UINT_MAX - d) / 10)
			return FALSE; /* too large to be a message number */
		num = num * 10 + d;
		s++;
	}

	if (num == 0)
		return FALSE;
	else if (*s == NUL)
		;
	else if (strncmp(s, Suffix, Suffix_len) == 0 && s[Suffix_len] == NUL)
		;
	else
		return FALSE;

	if (num >= first && (last == 0 || num <= last)) {
		*out = num;
		return TRUE;
	} else
		return FALSE;
}

private int
scan_intcompare(const void *a, const void *b)
{
	unsigned int i = *(const unsigned int *)a;
	unsigned int j = *(const unsigned int *)b;
	if (i > j)
		return 1;
	if (i < j)
		return -1;
	return 0;
}

/*
 * Detect errors when converting a string to a number.
 * Return 0 for an empty/non-numeric string (as atoi did), but bail out
 * on overflow or a negative value instead of silently wrapping.
 */
private unsigned int
str_to_uint(const char *s)
{
	char *end;
	unsigned long v;
	const char *p = s;

	while (isspace((unsigned char)*p)) /* as strtoul() skips */
		p++;
	if (*p == '-')
		warn_exit("negative number: %s", s);
	errno = 0;
	v = strtoul(p, &end, 10);
	if (end == p)
		return 0;
	if (errno == ERANGE || v > UINT_MAX)
		warn_exit("number out of range: %s", s);
	return (unsigned int)v;
}

private int
scan_folder(struct fld_rng *fr)
{
	unsigned int num = 0, msgnum;
	unsigned int first = fr->first, last = fr->last;
	DIR *dirp;
	struct dirent *dp;
	char *fname;
	unsigned int i;

	ch_folder(fr->folder);

	if ((dirp = opendir(".")) == NULL)
		warn_exit("can't open folder: %s.", fr->folder);

	while ((dp = readdir(dirp)) != NULL) {
		fname = dp->d_name;

		if (scan_numfile(fname, first, last, &msgnum)) {
			if (num == Scan_ctx_buf_size) {
				Scan_ctx_buf_size += NUMBER_OF_FILE;
				REALLOC(Scan_ctx_buf,
				    Scan_ctx_buf_size * sizeof(unsigned int));
			}
			*(Scan_ctx_buf + num) = msgnum;
			num++;
		}
	}
	closedir(dirp);

	qsort(Scan_ctx_buf, num, sizeof(unsigned int), scan_intcompare);

	if (fr->num > 0 && fr->num < num) {
		for (i = 0; i < fr->num; i++)
			Scan_ctx_buf[i] = Scan_ctx_buf[num - fr->num + i];
		num = fr->num;
	}

	if (PrintNumOfMsg == YES && num > 0 && Scan_ctx_folders == 1) {
		printf("NumOfMsg: %u\n", num);
		fflush(stdout);
	}
	return num;
}

private void
scan_init(unsigned int folders)
{
	Scan_ctx_folders = folders;
	Scan_ctx_messages = 0;
	Scan_ctx_buf_size = NUMBER_OF_FILE;
	MALLOC(Scan_ctx_buf, Scan_ctx_buf_size * sizeof(unsigned int));
}

/*
 * Open a message file without blocking.  A FIFO or a device opened with
 * the usual blocking semantics would hang open() until a writer (or the
 * hardware) is ready; O_NONBLOCK makes open() return immediately.  Such
 * non-regular files are filtered out afterwards by the fstat()/S_ISREG()
 * check in main(), unless -n turns it off.  O_NONBLOCK has no effect on
 * reads from regular files.
 */
private FILE *
open_message(const char *name)
{
#if defined(HAVE_FCNTL_H) && defined(O_NONBLOCK)
	int fd = open(name, O_RDONLY | O_NONBLOCK);
	FILE *fp;

	if (fd < 0)
		return NULL;
	if ((fp = fdopen(fd, FDREAD)) == NULL)
		close(fd);
	return fp;
#else
	return fopen(name, FDREAD);
#endif
}

private FILE *
scan_getfile(char **filename, char **foldername)
{
	static unsigned int i = 0, j = 0;
	FILE *fp;

again:
	if (i == Scan_ctx_messages) {
		if (j < Scan_ctx_folders) {
			Scan_ctx_messages = scan_folder(&Folders[j++]);
			i = 0;
		} else
			return NULL;
	}

	*foldername = Folders[j - 1].folder;

	while (i < Scan_ctx_messages) {
		snprintf(Buf_filenm, sizeof(Buf_filenm), "%u",
		    *(Scan_ctx_buf + i));
		snprintf(Buf_filenm2, sizeof(Buf_filenm2), "%u%s",
		    *(Scan_ctx_buf + i), Suffix);
		fp = open_message(Buf_filenm2);
		if (fp == NULL)
			fp = open_message(Buf_filenm);
		if (fp != NULL) {
			i++;
			*filename = Buf_filenm;
			return fp;
		}
		snprintf(Buf_filenm, sizeof(Buf_filenm), "0%u",
		    *(Scan_ctx_buf + i));
		snprintf(Buf_filenm2, sizeof(Buf_filenm2), "0%u%s",
		    *(Scan_ctx_buf + i), Suffix);
		fp = open_message(Buf_filenm2);
		if (fp == NULL)
			fp = open_message(Buf_filenm);
		if (fp != NULL) {
			i++;
			*filename = Buf_filenm;
			return fp;
		}
		i++;
	}
	goto again;
}

/****************************************************************
 *
 * exec functions
 *
 */

#ifdef HAVE_FORK
private int Exec_pid = 0; /* pid of the -e child, 0 if none */
private char *Argvec[MAX_ARGC];

private void
exec_init(unsigned int num) /* num == 0 */
{
	int childpid;
	int pipes[2];

	(void)num; /* a func_init, as scan_init() */
	if (strlen(Folders[0].folder) >= sizeof(Current_folder))
		warn_exit("folder name is too long.");
	STRCPY(Current_folder, Folders[0].folder);
	ch_folder(Current_folder);

	if (pipe(pipes) != 0)
		warn_exit("can't open pipe.");
	childpid = fork();
	if (childpid < 0)
		warn_exit("can't fork.");

	if (childpid == 0) { /* I'm the child. */
		int i = 0;
		int lim = MAX_ARGC - 2;
		char *p;

		if (dup2(pipes[WRITE], WRITE) < 0) {
			warning("can't redirect pipe.");
			_exit(EXIT_FAILURE);
		}
		if (pipes[WRITE] != WRITE)
			close(pipes[WRITE]); /* reachable as fd 1 now */
		close(pipes[READ]);

		Argvec[i++] = Exec_cmd;
		if (Exec_arg != NULL) {
			p = Exec_arg;
			Argvec[i++] = p;
			while (i < lim) {
				if ((p = strchr(p, SP)) == NULL)
					break;
				*p++ = NUL;
				Argvec[i++] = p;
			}
		}
		Argvec[i++] = Current_folder;
		Argvec[i++] = NULL;

		execvp(Exec_cmd, Argvec);
		/* _exit(): exit() would flush stdio buffers inherited from
		   the parent and run its atexit handlers in the child. */
		warning("'%s' command not found.", Exec_cmd);
		_exit(EXIT_FAILURE);
	}

	/* I'm the parent. */
	Exec_pid = childpid;
	if (dup2(pipes[READ], READ) < 0)
		warn_exit("can't redirect pipe.");
	if (pipes[READ] != READ)
		close(pipes[READ]); /* reachable as fd 0 now */
	close(pipes[WRITE]);
}

/*
 * Reap the -e child so it does not linger as a zombie, and report
 * whether it failed (non-zero exit or killed by a signal) so that
 * mewl's own exit status reflects it.
 */
private int
exec_wait(void)
{
	int status;

	if (Exec_pid <= 0)
		return 0;
	if (waitpid(Exec_pid, &status, 0) < 0)
		return 1;
	if (WIFEXITED(status))
		return WEXITSTATUS(status) != 0;
	return 1; /* terminated by a signal */
}
#else  /* HAVE_FORK */
private void
exec_init(unsigned int num) /* num == 0 */
{
	(void)num; /* a func_init, as scan_init() */
	if (strlen(Folders[0].folder) >= sizeof(Current_folder))
		warn_exit("folder name is too long.");
	STRCPY(Current_folder, Folders[0].folder);
	ch_folder(Current_folder);
}

private int
exec_wait(void)
{
	return 0; /* no child without fork() */
}
#endif /* HAVE_FORK */

/*
 * Read one newline-terminated line from stdin into buf, without the LF.
 * Unlike fgets()+strchr(LF), this consumes bytes up to the newline even
 * when the line contains an embedded NUL, so the following line is never
 * dropped.  An overlong line is truncated to the buffer and the
 * rest is consumed.  Returns NULL only at end of input with no data.
 */
private char *
read_filename_line(char *buf, size_t size)
{
	size_t n = 0;
	int c;

	while ((c = getc(stdin)) != EOF && c != LF)
		if (n < size - 1)
			buf[n++] = (char)c;
	if (c == EOF && n == 0)
		return NULL;
	buf[n] = NUL;
	return buf;
}

private FILE *
exec_getfile(char **filename, char **foldername)
{
	FILE *fp;
	char *p, *r;

	*foldername = Current_folder;
	while (
	    (p = read_filename_line(Buf_filenm, sizeof(Buf_filenm))) != NULL) {
		if (STRCMP(p, CHDIR) == 0) {
			no_fld_flag = 0;
			default_fld_error_flag = 0;
			p = p + strlen(CHDIR);
			while (*p == SP || *p == TAB)
				p++;
			if (strlen(p) >= sizeof(Current_folder))
				warn_exit("folder name is too long.");
			STRCPY(Current_folder, p);
			ch_folder(Current_folder);
			*foldername = Current_folder;
			continue;
		}
		if (default_fld_error_flag != 0)
			warn_exit("default folder is not exist.");
		while (*p == SP || *p == TAB)
			p++;
		*filename = p;
		if (ends_with(p, Suffix))
			r = p + strlen(p) - Suffix_len;
		else
			r = NULL;
		fp = open_message(*filename);
		if (r != NULL)
			*r = NUL; /* remove suffix */
		if (fp != NULL)
			return fp;
		fp = open_message(*filename); /* try again without suffix */
		if (fp != NULL)
			return fp;
	}
	return NULL;
}

/****************************************************************
 *
 * stdin functions
 *
 */

private void
stdin_init(unsigned int num) /* num == 0 */
{
	(void)num; /* a func_init, as scan_init() */
	if (strcmp(Input_file, STDINFILE) != 0)
		if (freopen(Input_file, FDREAD, stdin) == NULL)
			warn_exit("can't open %s.", Input_file);

	if (strlen(Folders[0].folder) >= sizeof(Current_folder))
		warn_exit("folder name is too long.");
	STRCPY(Current_folder, Folders[0].folder);
	ch_folder(Current_folder);
}

/****************************************************************
 *
 * parser for folder and range
 *
 */

private void
set_fld_rng(struct fld_rng *fr, char *arg1, char *arg2)
{
	char *folder = arg1;
	char *range = NULL, *last = NULL;
	char *p;

	if (arg1 != NULL)
		range = strchr(arg1, SP);
	if (range == NULL)
		range = arg2;
	else
		*range++ = NUL;
	if (range == NULL)
		fr->first = fr->last = fr->num = 0;
	else if (strncmp(range, "last:", 5) == 0) {
		range += 5;
		fr->first = fr->last = 0;
		fr->num = str_to_uint(range);
	} else if ((last = strchr(range, '-')) == NULL) {
		fr->first = fr->last = str_to_uint(range);
		fr->num = 0;
	} else {
		*last++ = NUL;
		fr->first = str_to_uint(range);
		fr->last = str_to_uint(last);
		fr->num = 0;
	}

	if (folder == NULL)
		folder = INBOX;
	STRDUP(fr->folder, folder);
	while ((p = strchr(fr->folder, FILE_SEPARATOR)) != NULL)
		*p = SP;
}

/****************************************************************
 *
 * main
 *
 */

/*
 * Emacs on Windows passes arguments through the ANSI code page, which
 * mangles UTF-8.  So Mew may send the pattern as hex digits instead.
 */
private int
hexval(int c)
{
	if (c >= '0' && c <= '9')
		return c - '0';
	if (c >= 'a' && c <= 'f')
		return c - 'a' + 10;
	if (c >= 'A' && c <= 'F')
		return c - 'A' + 10;
	return -1;
}

private char *
unhex(const char *hex)
{
	size_t len = strlen(hex), i;
	char *buf;

	if (len % 2 != 0)
		warn_exit("odd length of hex pattern.");
	MALLOC(buf, len / 2 + 1);
	for (i = 0; i < len; i += 2) {
		int hi = hexval(hex[i]), lo = hexval(hex[i + 1]);
		if (hi < 0 || lo < 0)
			warn_exit("invalid hex pattern.");
		buf[i / 2] = (char)(hi << 4 | lo);
	}
	buf[len / 2] = NUL;
	return buf;
}

int
main(int argc, char **argv)
{
	int optc, rest;
	int eflag = 0, nflag = 1, sflag = 0, wflag = 0;
	int wait;
	unsigned int lim = 0;
	struct stat st;
	int (*func_print)(FILE *, char *, char *);
	void (*func_init)(unsigned int);
	FILE *(*func_getfile)(char **, char **);
	FILE *fp, *sync = NULL;
	char *filename, *foldername, *fields = NULL, *pattern = NULL;
	char *progname = getprognm(argv[0]);
	char *fld_rng;

	warn_prog = progname;
	STRDUP(Mail_home, MAILHOME);

	while ((optc = Getopt(argc, argv, "ab:c:d:e:f:hi:l:m:np:P:s:vwx:")) !=
	    EOF) {
		switch (optc) {
		case 'a':
			All_fields++;
			break;
		case 'b':
			free(Mail_home);
			STRDUP(Mail_home, Optarg);
			break;
		case 'c':
			Body_len = str_to_uint(Optarg);
			break;
		case 'd':
			free(Key_field);
			STRDUP(Key_field, Optarg);
			break;
		case 'e':
			free(Exec_cmd);
			STRDUP(Exec_cmd, Optarg);
			eflag++;
			break;
		case 'f':
			free(fields);
			STRDUP(fields, Optarg);
			PrintNumOfMsg = YES;
			break;
		case 'h':
			help(progname);
			exit(EXIT_SUCCESS);
			break;
		case 'i':
			free(Input_file);
			STRDUP(Input_file, Optarg);
			break;
		case 'l':
			Field_len = str_to_uint(Optarg);
			break;
		case 'm':
			free(Exec_arg);
			STRDUP(Exec_arg, Optarg);
			break;
		case 'n':
			nflag = 0;
			break;
		case 'p':
			free(pattern);
			STRDUP(pattern, Optarg);
			break;
		case 'P':
			free(pattern);
			pattern = unhex(Optarg);
			break;
		case 's':
			if (lim >= MAX_FOLDER)
				warn_exit("too many folders.");
			STRDUP(fld_rng, Optarg);
			set_fld_rng(&Folders[lim++], fld_rng, NULL);
			free(fld_rng); /* set_fld_rng() copies the folder */
			sflag++;
			break;
		case 'v':
			version(progname);
			exit(EXIT_SUCCESS);
			break;
		case 'w':
			wflag++;
			break;
		case 'x':
			free(Suffix);
			STRDUP(Suffix, Optarg);
			break;
		default:
			usage(progname);
			exit(EXIT_FAILURE);
		}
	}

	rest = argc - Optind;

	/* Suffix */
	if (Suffix == NULL)
		STRDUP(Suffix, SUFFIX);
	Suffix_len = strlen(Suffix);

	if (sflag == 0)
		switch (rest) { /* lim == 0 */
		case 0:
			set_fld_rng(&Folders[lim++], NULL, NULL);
			no_fld_flag = 1;
			break;
		case 1:
			set_fld_rng(&Folders[lim++], argv[Optind], NULL);
			break;
		case 2:
			set_fld_rng(&Folders[lim++], argv[Optind],
			    argv[Optind + 1]);
			break;
		default:
			usage(progname);
			exit(EXIT_FAILURE);
		}
	else if (rest != 0)
		warn_exit("the 's' option can't co-exist with arguments.");

	if (Input_file != NULL) {
		func_init = stdin_init;
		func_getfile = exec_getfile;
	} else if (eflag > 0) {
		func_init = exec_init;
		func_getfile = exec_getfile;
	} else {
		func_init = scan_init;
		func_getfile = scan_getfile;
	}

	init_fields(fields); /* lengthy sometime */
	free(fields);        /* init_fields() copies the fields */

	if (pattern != NULL) {
		pattern_init(pattern);
		func_print = print_for_pick;
		PrintNumOfMsg = NO;
	} else if (Key_field != NULL)
		func_print = print_for_sort;
	else
		func_print = print_for_scan;

	if (dup2(READ, SYNC) < 0)
		warn_exit("can't duplicate stdin.");
#ifdef FD_CLOEXEC
	/* Keep the sync descriptor from leaking into the -e child. */
	if (fcntl(SYNC, F_SETFD, FD_CLOEXEC) < 0)
		warn_exit("can't set close-on-exec.");
#endif
	sync = fdopen(SYNC, FDREAD);
	(*func_init)(lim);
	while ((fp = (*func_getfile)(&filename, &foldername)) != NULL) {
		if (nflag != 0) {
			if (fstat(fileno(fp), &st) != 0 ||
			    !S_ISREG(st.st_mode)) {
				fclose(fp);
				continue;
			}
		}
		wait = (*func_print)(fp, filename, foldername);
		if (wait == TRUE && wflag > 0 && sync != NULL) {
			fflush(stdout);
			fgetc(sync);
		}
		fclose(fp);
	}

	exit(exec_wait() ? EXIT_FAILURE : EXIT_SUCCESS);
}

/*
 * Copyright (C) 2000-2005 Mew developing team.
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
 * mewl.c ends here
 */
