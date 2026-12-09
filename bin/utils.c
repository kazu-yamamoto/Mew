/*
 * utils.c
 *
 * Author:  Mew developing team
 * Created: Sep 29, 2000
 *
 * Code:
 */

#include "mew.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <stdarg.h>

/* memmove() is standard C (C89), so no fallback to bcopy() is needed. */

char *warn_prog;

public char *
getprognm(char *filename)
{
	char *p, *q;

	if ((p = strrchr(filename, FILESEP)) != NULL)
		p++;
	else
		p = filename;

	for (q = p; *q; q++) {
		*q = tolower(*q & 0xff);
	}
	return p;
}

public void
warning(const char *fmt, ...)
{
	va_list ap;

	if (warn_prog != NULL)
		fprintf(stderr, "%s: ", warn_prog);
	va_start(ap, fmt);
	if (fmt != NULL)
                vfprintf(stderr, fmt, ap);
	va_end(ap);
	fprintf(stderr, "\n");
}

public NORETURN void
warn_exit(const char *fmt, ...)
{
	va_list ap;

	/* Write out what is buffered first, so that the message comes
	   after it when stdout and stderr go to the same place. */
	fflush(stdout);
	if (warn_prog != NULL)
		fprintf(stderr, "%s: ", warn_prog);
	va_start(ap, fmt);
	if (fmt != NULL)
                vfprintf(stderr, fmt, ap);
	va_end(ap);
	fprintf(stderr, "\n");

	exit(EXIT_FAILURE);
}

#ifndef HAVE_FGETLN
/* As BSD's fgetln: *len bytes of a line, NULs and all, not terminated. */
private char*
fgetln(FILE *fp, size_t *len)
{
	static size_t bufsize = 0;
	static char *buf = NULL;
	int c;

	*len = 0;
	while ((c = getc(fp)) != EOF) {
		if (*len == bufsize) {
			bufsize += BUFSIZ;
			REALLOC(buf, bufsize);
		}
		buf[(*len)++] = c;
		if (c == '\n')
			break;
	}
	return *len > 0 ? buf : NULL;
}
#endif

char*
Getline(FILE* fp, size_t *lenp)
{
	char *s, *t;
	size_t len;
	if ((t = fgetln(fp, &len)) == NULL)
		return NULL;
	MALLOC(s, len+1);
	memmove(s, t, len);
	s[len] = '\0';
	*lenp = len;
	return s;
}

int  Optind = 1;
char *Optarg = NULL;

public int
Getopt(int argc, char *argv[], const char *fmt)
{
	char *p, c;
	const char *q;

	Optarg = NULL;
	if (Optind >= argc)
		return EOF;
	p = argv[Optind];

	if (*p++ != '-')
		return EOF;
	c = *p;
	if (c == NUL)
		return EOF;
	if (*(p + 1) != NUL)
		warn_exit("unknown long option '-%s'.", p);
	/* ':' marks an argument in fmt; it is never an option letter. */
	if (c == ':')
		warn_exit("unknown option '-%c'.", c);
	if ((q = strchr(fmt, c)) == NULL)
		warn_exit("unknown option '-%c'.", c);
	if (++q != NULL && *q == ':') {
		if (++Optind >= argc)
			warn_exit("no parameter for '-%c'.", c);
		Optarg = argv[Optind];
	}
	Optind++;
	return c;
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
 * utils.c ends here
 */
