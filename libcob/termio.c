/*
   Copyright (C) 2001-2012, 2014-2024, 2026 Free Software Foundation, Inc.
   Written by Keisuke Nishida, Roger While, Simon Sobisch, Edward Hart

   This file is part of GnuCOBOL.

   The GnuCOBOL runtime library is free software: you can redistribute it
   and/or modify it under the terms of the GNU Lesser General Public License
   as published by the Free Software Foundation, either version 3 of the
   License, or (at your option) any later version.

   GnuCOBOL is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU Lesser General Public License for more details.

   You should have received a copy of the GNU Lesser General Public License
   along with GnuCOBOL.  If not, see <https://www.gnu.org/licenses/>.
*/


#include "config.h"

#include <stdio.h>
#include <stdlib.h>
#include <stddef.h>
#include <string.h>
#include <stdarg.h>
#include <ctype.h>
#ifdef	HAVE_UNISTD_H
#include <unistd.h>
#endif
#include <time.h>

#ifdef	HAVE_SIGNAL_H
#include <signal.h>
#endif
#ifndef SIGINT
#define SIGINT 2
#endif

#ifdef _WIN32
#include <io.h>
#include <fcntl.h>
#endif

/* include internal and external libcob definitions, forcing exports */
#define	COB_LIB_EXPIMP
#include "coblocal.h"

/* Local variables */

static cob_global		*cobglobptr = NULL;
static cob_settings		*cobsetptr = NULL;

static char no_syspunch_error_raised = 0;
#define MAX_PREV 256

static const unsigned short	bin_digits[] =
	{ 1, 3, 5, 8, 10, 13, 15, 17, 20 };

static const cob_field_attr	const_alpha_attr =
				{COB_TYPE_ALPHANUMERIC, 0, 0, 0, NULL};

/* DISPLAY */

static void
display_numeric (cob_field *f, FILE *fp)
{
	const unsigned short	digits = COB_FIELD_DIGITS (f);
	const signed short	scale = COB_FIELD_SCALE (f);
	const int		has_sign = COB_FIELD_HAVE_SIGN (f) ? 1 : 0;
	const int		size
		= digits
		+ ((scale < 0) ? scale : 0)	/* subtract scale when negative */
		+ has_sign;

	/* minimal validation */
	if (size >= COB_MEDIUM_MAX) {
		fputs (_("(Not representable)"), fp);
		return;
	}

	/* conversion to internal USAGE DISPLAY with SIGN SEPERATE */
	{
		cob_field	field;
		cob_field_attr	attr;
		COB_ATTR_INIT (COB_TYPE_NUMERIC_DISPLAY, digits, COB_FIELD_SCALE (f), 0, NULL);
		if (has_sign) {
			attr.flags = COB_FLAG_HAVE_SIGN | COB_FLAG_SIGN_SEPARATE;
			if (COB_FIELD_SIGN_LEADING (f) ||
				COB_FIELD_TYPE (f) != COB_TYPE_NUMERIC_DISPLAY) {
				attr.flags |= COB_FLAG_SIGN_LEADING;
			}
		}
		COB_FIELD_INIT (size, COB_TERM_BUFF, &attr);

		cob_move (f, &field);
	}

	/* output of data to viewport */
	{
		register unsigned char *q = COB_TERM_BUFF;
		const unsigned char *end = q + size;
		for ( ; q < end; ++q) {
			if (putc (*q, fp) != *q) {
				break;
			}
		}
	}
}

static void
pretty_display_numeric (cob_field *f, FILE *fp)
{
	unsigned short		digits;
	signed short		scale = COB_FIELD_SCALE (f);
	const int		has_sign = COB_FIELD_HAVE_SIGN (f) ? 1 : 0;
	int			size;
	/* Note: while we only need one pair, the double one works around a bug in
	         old GCC versions https://gcc.gnu.org/bugzilla/show_bug.cgi?id=53119 */
	cob_pic_symbol	pic[6] = {{ 0 }};
	cob_pic_symbol	*p = pic;

	digits = COB_FIELD_DIGITS (f);
	if (scale == 0) {		/* PIC 999 */
		size = digits + has_sign;
	} else if (scale < 0) {	/* PIC P99 */
		size = digits + has_sign;
	} else {
		if (digits < scale) {
			digits = scale;	/* PIC PP9*/
		} else {
			/* PIC 9v99 */
		}
		size = digits + has_sign + 1;
	}

	if (size > COB_MEDIUM_MAX) {
		fputs (_("(Not representable)"), fp);
		return;
	}

	if (has_sign) {
		if (COB_FIELD_SIGN_SEPARATE (f)
		 && !COB_FIELD_SIGN_LEADING (f)) {
			/* done later */
		} else {
			p->symbol = '+';
			p->times_repeated = 1;
			++p;
		}
	}
	if (scale > 0) {
		if (digits - scale > 0) {
			p->symbol = '9';
			p->times_repeated = digits - scale;
			++p;
		}

		p->symbol = COB_MODULE_PTR->decimal_point;
		p->times_repeated = 1;
		++p;

		p->symbol = '9';
		p->times_repeated = scale;
		++p;
	} else {
		scale = 0;
		p->symbol = '9';
		p->times_repeated = digits;
		++p;
	}
	if (has_sign
	 && COB_FIELD_SIGN_SEPARATE (f)
	 && !COB_FIELD_SIGN_LEADING (f)) {
		p->symbol = '+';
		p->times_repeated = 1;
		++p;
	}
	p->symbol = '\0';

	{
		/* conversion to internal USAGE DISPLAY EDITED */
		{
			cob_field	field;
			cob_field_attr	attr;
			COB_FIELD_INIT (size, COB_TERM_BUFF, &attr);
			COB_ATTR_INIT (COB_TYPE_NUMERIC_EDITED, digits, scale,
				has_sign ? (COB_FLAG_HAVE_SIGN | COB_FLAG_SIGN_SEPARATE): 0,
				(const cob_pic_symbol*)pic);

			cob_move (f, &field);
		}

		/* output of data to viewport */
		{
			register unsigned char *q = COB_TERM_BUFF;
			const unsigned char *end = q + size;
			for ( ; q < end; ++q) {
				if (putc (*q, fp) != *q) {
					break;
				}
			}
		}
	}
}

static void
display_alnum (const cob_field *f, FILE *fp)
{
	const unsigned char *end = f->data + f->size;
	unsigned char *p = f->data;

	while (p != end) {
		const int chr = *p++;
		if (putc (chr, fp) != chr) {
			break;
		}
	}
}

/* Check for alternate styles of Not A Number and convert to just NaN
   and removes the leading zero from the Exponent
   note: not all environments provide display of negative /quiet NaN,
   some write data as 2.1212121E+37 while other use 2.1212121E+037 */
static void
clean_double (char *wrk)
{
	char *pos = strrchr (wrk, 'E');

	if (pos) {
		char *src;
		pos += 2; /* skip E+ */
		/* Skip leading zeroes */
		/* Note: each COBOL environment has a different output format for floats;
		   here we only check for internal consistency (support for other
		   formats might be considered for addition if widely requested) */
		for (src = pos; *src == '0'; ++src);
		if (src != pos) {
			memmove (pos, src, strlen (src) + 1);
		}
		return;
	}

	if (strcmp (wrk,"-NAN") == 0
	 || strcmp (wrk,"-NaNQ") == 0
	 || strcmp (wrk,"-NaN") == 0
	 || strcmp (wrk,"NAN") == 0
	 || strcmp (wrk,"NaNQ") == 0) {
		strcpy (wrk,"NaN");
	}
}

void
cob_display_common (const cob_field *f, FILE *fp)
{
	if (f->size == 0) {
		return;
	}

	switch (COB_FIELD_TYPE (f)) {
	case COB_TYPE_NUMERIC_L_DOUBLE: {
		char	wrk[48];
		long double		lval;
		memcpy (&lval, f->data, sizeof (long double));
		sprintf (wrk, "%-.32LG", lval);
		clean_double (wrk);
		fprintf (fp, "%s", wrk);
		return;
	}
	case COB_TYPE_NUMERIC_DOUBLE: {
		char	wrk[48];
		double		dval;
		memcpy (&dval, f->data, sizeof (double));
		sprintf (wrk, "%-.16G", dval);
		clean_double (wrk);
		fprintf (fp, "%s", wrk);
		return;
	}
	case COB_TYPE_NUMERIC_FLOAT: {
		char	wrk[48];
		float		fval;
		memcpy (&fval, f->data, sizeof (float));
		sprintf (wrk, "%-.8G", (double)fval);
		clean_double (wrk);
		fprintf (fp, "%s", wrk);
		return;
	}
	case COB_TYPE_NUMERIC_FP_DEC64:
	case COB_TYPE_NUMERIC_FP_DEC128:
		cob_print_ieeedec (f, fp);
		return;
	default:
		break;
	}
	if (COB_FIELD_IS_POINTER (f)) {
		unsigned char	*p;
		int		n;
		fprintf (fp, "0x");
#ifdef	WORDS_BIGENDIAN
		p = f->data;
		for (n = 0; n < sizeof(void *); ++n, ++p) {
#else
		p = f->data + sizeof(void *) - 1;
		for (n = sizeof(void *) - 1; n >= 0; --n, --p) {
#endif
			fprintf (fp, "%x%x", *p >> 4, *p & 0xF);
		}
		return;
	}
	if (COB_FIELD_IS_NUMERIC (f)) {
		/* CHECKME: consider to check for pretty-printing first */
		if (COB_FIELD_TYPE (f) == COB_TYPE_NUMERIC_COMP5) {
			cob_print_realbin (f, fp, f->attr->digits);
			return;
		}
		if ( COB_FIELD_REAL_BINARY (f)
		 || (COB_FIELD_TYPE(f) == COB_TYPE_NUMERIC_BINARY
		   && !COB_MODULE_PTR->flag_pretty_display)) {
			cob_print_realbin (f, fp, bin_digits[f->size]);
			return;
		}
		if (COB_MODULE_PTR->flag_pretty_display) {
			pretty_display_numeric ((cob_field *)f, fp);
			return;
		}
		display_numeric ((cob_field *)f, fp);
		return;
	}
	display_alnum (f, fp);
}

void
cob_display (const int to_device, const int newline, const int varcnt, ...)
{
	FILE		*fp;
	int		close_fp = 0;
	int		do_flush = 1;
	cob_u32_t	disp_redirect = 0;
	va_list		args;

	/* display to device ? */
	switch (to_device) {
	case 0:	/* general (SYSOUT) */
		fp = COB_STDOUT;
		if (cobglobptr->cob_screen_initialized) {
			if (!COB_DISP_TO_STDERR) {
				disp_redirect = 1;
			} else {
				fp = COB_STDERR;
			}
		}
		break;
	case 1:	/* SYSERR */
		fp = COB_STDERR;
		break;
	case 2:	/* PRINTER */
		/* display to external specified print file handle */
		if (cobsetptr->cob_display_print_file) {
			fp = cobsetptr->cob_display_print_file;
			if (cobsetptr->cob_display_print_filename
			 && cobsetptr->cob_display_print_filename[0] == '!') {
				do_flush = 0;
			 }
		/* display to configured print file */
		} else if (cobsetptr->cob_display_print_filename != NULL) {
			const char *mode = cobsetptr->cob_unix_lf ? "ab" : "a";
			const char *filename = cobsetptr->cob_display_print_filename;
			close_fp = 1;
			/* skip marker for unsafe / no flush */
			if (*filename == '!') {
				filename++;
				do_flush = 0;
			}
			/* note: always opened for append */
			fp = fopen (filename, mode);
			if (fp != NULL) {
				if (do_flush == 0) {
					cobsetptr->cob_display_print_file = fp;
				}
			} else {
				fp = COB_STDERR;
				close_fp = 0;
			}	
#ifdef HAVE_POPEN
		/* display to configured print command (piped) */
		} else if (cobsetptr->cob_display_print_pipe != NULL) {
			const char* mode;
			if (!cobsetptr->cob_unix_lf) {
				mode = "w";
			} else {
				/* Note: this doesn't seem to help with pipes :-( */
				mode = "wb";
			}
			fp = popen (cobsetptr->cob_display_print_pipe, mode);
			if (fp == NULL) {
				fp = COB_STDERR;
			} else {
				close_fp = 2;
			}
#endif
		/* fallback: display to the defined SYSOUT */
		} else {
			const char *fname;
			if (!cobglobptr->cob_screen_initialized) {
				fp = COB_STDOUT;
				fname = cobsetptr->cob_stdout_filename;
			} else if (!COB_DISP_TO_STDERR) {
				disp_redirect = 1;
				fname = NULL;
			} else {
				fp = COB_STDERR;
				fname = cobsetptr->cob_stderr_filename;
			}
			if (fname && *fname == '!') {
				do_flush = 0;
			}
		}
		break;
	case 3:	/* SYSPCH */
		/* open if not available but specified */
		if (!cobsetptr->cob_display_punch_file
		 && cobsetptr->cob_display_punch_filename != NULL) {
			fp = cob_open_logfile (cobsetptr->cob_display_punch_filename);
			if (fp == NULL) {
				cob_runtime_warning (_("cannot open %s (=%s)"),
					"COB_DISPLAY_PUNCH_FILE", cobsetptr->cob_display_punch_filename);
				cob_free (cobsetptr->cob_display_punch_filename);
				cobsetptr->cob_display_punch_filename = NULL;
			} else {
				cobsetptr->cob_display_punch_file = fp;
				do_flush = *cobsetptr->cob_display_punch_filename != '!';
			}
		}
		/* display to already opened punch file */
		if (cobsetptr->cob_display_punch_file) {
			fp = cobsetptr->cob_display_punch_file;
			do_flush = *cobsetptr->cob_display_punch_filename != '!';
		} else {
			cob_set_exception (COB_EC_IMP_DISPLAY);	/* come back to this later... */
			if (!no_syspunch_error_raised) {
				no_syspunch_error_raised = 1;
				cob_runtime_warning (_("COB_DISPLAY_PUNCH_FILE is invalid, output to SYSPUNCH skipped"));
			}
			return;
		}
		break;
	/* LCOV_EXCL_START */
	default:
		fp = COB_STDERR;
	}
	/* LCOV_EXCL_STOP */

	va_start (args, varcnt);
	if (disp_redirect) {
		const int nlattr = newline ? COB_SCREEN_EMULATE_NL : 0;
		int		i;
		for (i = 0; i < varcnt; ++i) {
			cob_field	*f = va_arg (args, cob_field *);
			cob_field_display (f, NULL, NULL, NULL, NULL,
					   NULL, NULL, nlattr);
		}
	} else {
		int		i;
		for (i = 0; i < varcnt; ++i) {
			cob_field	*f = va_arg (args, cob_field *);
			cob_display_common (f, fp);
		}
		if (newline) {
			putc ('\n', fp);
			if (do_flush) {
				fflush (fp);
			}
		}
	}
	va_end (args);

	if (close_fp && do_flush) {
#ifdef HAVE_POPEN
		if (close_fp == 2) {
			pclose (fp);
		} else {
			fclose (fp);
		}
#else
		fclose (fp);
#endif
	}
}

static int
is_field_display (cob_field *f)
{
	size_t	i;
	for (i = 0; i < f->size; i++) {
		if (f->data[i] < ' '
		 || f->data[i] > 0x7F)
			return 0;
	}
	return 1;
}

static void
display_alnum_dump (cob_field *f, FILE *fp, unsigned int indent, unsigned int max_width)
{
	const unsigned int fsize = (unsigned int)f->size;
	unsigned int	i, j, pos, len, colsize, bgn, duplen;
	size_t	lowv, highv, spacev, zerov, printv, delv;
	char	wrk[200], prev[MAX_PREV];

	lowv = highv = spacev = zerov = printv = delv = 0;
	colsize = max_width - indent - 2;
	for (i = 0; i < fsize; i++) {
		if (f->data[i] == 0x00) {
			lowv++;
			delv++;
		} else if (f->data[i] == 0xFF) {
			highv++;
		} else if (f->data[i] == ' ') {
			spacev++;
			printv++;
		} else if (f->data[i] == '0') {
			zerov++;
			printv++;
		} else
		if (f->data[i] == '\b'
		 || f->data[i] == '\f'
		 || f->data[i] == '\n'
		 || f->data[i] == '\r'
		 || f->data[i] == '\t') {
			delv++;
		} else
		if (f->data[i] >= ' '
		 && isprint(f->data[i])) {
			printv++;
		}
	}

	if (spacev == fsize) {
		fprintf (fp, "ALL SPACES");
		return;
	}
	if (zerov == fsize) {
		fprintf (fp, "ALL ZEROES");
		return;
	}

	if (lowv == fsize) {
		fprintf (fp, "ALL LOW-VALUES");
		return;
	}
	if (highv == fsize) {
		fprintf (fp, "ALL HIGH-VALUES");
		return;
	}

	/* remove trailing LOW-VALUES with note */
	if (lowv != 0
	 && (lowv + printv) == fsize) {
		for (len = fsize; len != 0 && f->data[len-1] == 0x00; len--);
		if (len + lowv == fsize) {
			for (i = 0; len > colsize; i += colsize, len -= colsize) {
				fprintf (fp, "'%.*s'\n%*s", colsize, &f->data[i], indent, " ");
			}
			if (len <= colsize) {
				fprintf (fp, "'%.*s'", len, &f->data[i]);
			}
			fprintf (fp, "\n%*s trailing LOW-VALUES", indent -8 ," ");
			return;
		}
	}

	/* always _ignore_ trailing SPACES */
	for (len = fsize; len != 0 && f->data[len-1] == ' '; len--);

	if (printv == fsize) {
		duplen = bgn = 0;
		for (i = 0; len > colsize; i += colsize, len -= colsize) {
			if (colsize < MAX_PREV) {
				if (i == 0) {
					memcpy (prev, f->data, colsize);
				} else if (memcmp (prev, &f->data[i], colsize) == 0) {
					duplen = 0;
					bgn = i + 1;
					while (memcmp (prev, &f->data[i], colsize) == 0
						&& len > colsize) {
						duplen += colsize;
						i += colsize;
						len -= colsize;
					}
					if (colsize > i) {
						i -= colsize;
					} else {
						i = 0;	/* safe-guard, fixing analyzer warning */
					}
					len += colsize;
					fprintf (fp, "%5u thru %u same as above\n%*s",
								bgn, bgn+duplen, indent-6, " ");
					memcpy (prev, &f->data[i], colsize);
					continue;
				}
				memcpy (prev, &f->data[i], colsize);
			}
			if (i != 0) {
				fprintf (fp, "%5u:", i);
			}
			fprintf (fp, "'%.*s'\n%*s", colsize, &f->data[i], indent-6, " ");
		}
		if (i != 0) {
			fprintf (fp, "%5u:", i);
		}
		if (len <= colsize) {
			fprintf (fp, "'%.*s'", len, &f->data[i]);
			return;
		}
	}

	if ((delv + printv) == fsize) {
		for (i = 0; i < fsize; ) {
			for (j = 0; j < colsize && i < fsize; j++, i++) {
				switch (f->data[i]) {
				case '\0':
					fprintf (fp, "\\0"), j++; break;
				case '\\':
					fprintf (fp, "\\\\"), j++; break;
				case '\r':
					fprintf (fp, "\\r"), j++; break;
				case '\n':
					fprintf (fp, "\\n"), j++; break;
				case '\t':
					fprintf (fp, "\\t"), j++; break;
				case '\b':
					fprintf (fp, "\\b"), j++; break;
				case '\f':
					fprintf (fp, "\\f"), j++; break;
				default:
					fprintf (fp, "%c", f->data[i]);
				}
			}
			if (i < fsize) {
				fprintf (fp, "\n%*s%5u : ", indent - 8, " ", i + 1);
			}
		}
		return;
	}

	if (colsize > sizeof (wrk) - 1) {
		colsize = sizeof (wrk) - 1;
	}
	if (colsize > 9) {
		colsize = (colsize / 9) * 9;
	}

	colsize = (colsize / 4) * 4;
	for (i = 0; i < fsize; ) {
		if (colsize < MAX_PREV
		 && i < (fsize - colsize)) {
			if (i != 0
			 && memcmp (prev, &f->data[i], colsize/2) == 0) {
				duplen = 0;
				bgn = i;
				while (memcmp (prev, &f->data[i], colsize/2) == 0
				    && i < (fsize - colsize/2)) {
					duplen += colsize/2;
					i += colsize/2;
				}
				fprintf (fp, "--- %u thru %u same as above ---", bgn+1, bgn+duplen);
				if (i < fsize) {
					fprintf (fp, "\n%*s", indent, " ");
				}
			}
			if (colsize < (fsize - i)) {
				memcpy (prev, &f->data[i], colsize);
			} else {
				memcpy (prev, &f->data[i], fsize - i);
			}
		}
		wrk[0] = 0;
		pos = i + 1;
		for (j = 0; j < colsize && i < fsize; j += 2, i++) {
			if (f->data[i] >= ' '
			 && f->data[i] <= 0x7F) {
				fprintf (fp, " %c", f->data[i]);
				sprintf (&wrk[j], "%02X", f->data[i]);
			} else {
				fprintf (fp, "  ");
				sprintf (&wrk[j], "%02X", f->data[i]);
			}
			if ((j+2) < colsize
			 && ((i+1) % 4) == 0
			 && (i+1) < fsize) {
				fprintf (fp," ");
				j++;
				wrk[j+1] = ' ';
				wrk[j+2] = 0;
			}
		}
		fprintf (fp, "\n%*s%5u x %s", indent - 8, " ", pos, wrk);
		if (i < fsize) {
			fprintf (fp, "\n%*s", indent, " ");
		}
	}
}


/* Output for DUMP purposes */
static int	dump_null_adrs = 0;
static void dump_pending_output (FILE*);

void
cob_dump_output (const char *str)
{
	FILE	*fp = cob_get_dump_file ();

	/* explicit disabled dump */
	if (fp == NULL) {
		return;
	}

	dump_pending_output (fp);

	fprintf (fp, "\n%s\n**********************\n", str);
}

/* Output file header for DUMP purposes */
void
cob_dump_file (const char *name, cob_file *fl)
{
	FILE	*fp = cob_get_dump_file ();
	const char *mode;

	/* explicit disabled dump */
	if (fp == NULL) {
		return;
	}

	dump_pending_output (fp);

	switch (fl->open_mode) {
	case COB_OPEN_CLOSED:
		mode = "CLOSED";
		break;
	case COB_OPEN_LOCKED:
		mode = "LOCKED";
		break;
	default:
		mode = "OPEN";
		break;
	}
	/* check only included for 3.1rc1 - compat */
	if (name) {
		fprintf (fp, "\n%s\n**********************\n", name);
	}
	fprintf (fp, "   File is %s\n", mode);
	fprintf (fp, "   FILE STATUS  '%.2s'\n", fl->file_status);
}

#define IDX_HINT_MAX	3 + COB_MAX_SUBSCRIPTS * (7 + 1)
#define VNAME_MAX	COB_MAX_WORDLEN + IDX_HINT_MAX + 1
#define LVL_SIZE	16


/* storing dump name into provided buffer (minimal size: VNAME_MAX),
   returns written length */
static size_t
setup_varname_with_indices (char *buffer, cob_u32_t	*subscript,
	const cob_u32_t indexes, const char* name, const int closing_paren)
{
	if (indexes != 0) {
		cob_u32_t c_idx;
		int pos = 0;
		pos = sprintf (&buffer[0], "%s (%u", name, subscript[0]);
		for (c_idx = 1; c_idx < indexes; c_idx++) {
			pos += sprintf (&buffer[pos], ",%u", subscript[c_idx]);
		}
		if (closing_paren) {
			buffer[pos++] = ')';
		}
		buffer[pos--] = 0;
		return pos;
	} else {
		size_t len = strlen (name);
		memcpy (buffer, name, len + 1);
		return len;
	}
}

static void
setup_lvlwrk_and_dump_null_adrs (char *lvlwrk, const int level,
		const void *data_ptr)
{
	if (level == 77
	 || level == 1) {
		sprintf(lvlwrk, "%02d", level);
		if (data_ptr != NULL) {
			dump_null_adrs = 0;
		} else {
			dump_null_adrs = 1;
		}
	} else if (dump_null_adrs) {
		return;
	} else if (level == 0) {
		sprintf (lvlwrk, "   INDEX");
	} else {
		/* TODO: try to find a better algorithm for indent
			(with level 1, 10, 15 + ... we have one at 5 and all others on 7),
			maybe use a configuration here?	*/
		int 	indent = level / 2;
		if (indent > 7)
			indent = 7;
		sprintf (lvlwrk, "%*s%02d", indent, " ", level);
	}
}

static const unsigned char *dump_prev_data[COB_MAX_SUBSCRIPTS + 1];
static unsigned int	dump_index = 0;

static unsigned int	dump_idx[COB_MAX_SUBSCRIPTS + 1];
static unsigned int	dump_idx_first[COB_MAX_SUBSCRIPTS + 1];
static unsigned int	dump_idx_last[COB_MAX_SUBSCRIPTS + 1];
static unsigned int	dump_skip[COB_MAX_SUBSCRIPTS + 1];

static char	pending_dump_name[VNAME_MAX + LVL_SIZE + 1] = "";
static int	dump_compat = 0;

static void
dump_pending_output (FILE* fp)
{
	if (pending_dump_name[0] == 0) {
		return;
	}
	fprintf (fp, "%s", pending_dump_name);
	if (dump_idx_last[dump_index] != dump_idx_first[dump_index]) {
		fprintf (fp, "..%u", dump_idx_last[dump_index]);
	}
	fprintf (fp, ") same as (%u)\n", dump_idx[dump_index]);
	pending_dump_name[0] = 0;
}

/* Output field for DUMP purposes */
static void
dump_field_internal (const int level, const char *name,
		cob_field *f_addr, const size_t field_offset,
		const unsigned int indexes, va_list	ap)
{
	size_t 	adjust = field_offset;
	size_t	name_length;
	char	lvlwrk[LVL_SIZE];
	/* fieldname and additional for subscripts: " ()"
	    + indexes (max-size 7 + ",") */
	char	vname[VNAME_MAX + 1];
	cob_field	f[1];
	FILE	*fp = cob_get_dump_file ();

	cob_u32_t	subscript[COB_MAX_SUBSCRIPTS + 1];

	/* copy over indexes to local array and calculate size offset */
	if (indexes != 0) {
		cob_uli_t size;
		cob_u32_t cob_idx;
		for (cob_idx = 1; cob_idx <= indexes; cob_idx++) {
			cob_u32_t c_subscript = va_arg (ap, cob_u32_t);
			cob_u32_t cob_subscript = c_subscript + 1;
			/* skip complete processing if we already know that the current
			   index is to be skipped as because of identical data to the
			   last one (would have been resolved on the parent field here) */
			if (!dump_compat
			 && dump_skip[cob_idx] == 0
			 && dump_skip[cob_idx - 1] == cob_subscript) {
				return;
			}
			size = va_arg (ap, cob_uli_t);
			adjust += (size_t)size * c_subscript;
			subscript[cob_idx - 1] = cob_subscript;
		}
		while (cob_idx < COB_MAX_SUBSCRIPTS) {
			subscript[cob_idx++] = 0;
		}
	} else {
		subscript[0] = 0;
	}

	/* copy field pointer to allow access to its data pointer and size
	   and for the actual dump also its attributes */
	memcpy (f, f_addr, sizeof (cob_field));

	if (!dump_compat) {
		unsigned int calc_dump_index = indexes;
		if (calc_dump_index != 0) {
			calc_dump_index--;
		}
		/* reset comparision fields if new amount of indexes or the index itself
		   is less than in the last run */
		if (calc_dump_index < dump_index
		 || dump_idx[calc_dump_index] > subscript[calc_dump_index]) {
			dump_pending_output (fp);
			for (;;) {
				dump_idx[dump_index] = 0;
				dump_prev_data[dump_index] = NULL;
				dump_skip[dump_index] = 0;
#ifdef _DEBUG
				/* reset only for clarity, not necessary */
				dump_idx_first[dump_index] = 0;
				dump_idx_last[dump_index] = 0;
#endif
				if (dump_index <= indexes) {
					break;
				}
				dump_prev_data[dump_index] = NULL;
				dump_index--;
			}
		}
		dump_index = calc_dump_index;
		dump_idx_last[dump_index] = subscript[dump_index];

		if (indexes != 0) {
			/* if we see new indexed data then compare against last one ... */
			if (dump_idx[dump_index] != subscript[dump_index]) {
				const unsigned char *data = f->data + adjust;

				if (dump_prev_data[dump_index] != NULL
				 && memcmp (dump_prev_data[dump_index], data, f->size) == 0) {
					/* ... either skipping identical content */
					unsigned int subs;
					size_t pos;
					dump_skip[dump_index] = subscript[dump_index];
					if (pending_dump_name[0]) {
						return;
					}

					setup_lvlwrk_and_dump_null_adrs (lvlwrk, level, data);
					pos = sprintf (pending_dump_name, "%-10s", lvlwrk);
					setup_varname_with_indices (pending_dump_name + pos,
						subscript, indexes, name, 0);
					for (subs = 0; subs <= dump_index; subs++) {
						dump_idx_first[subs] = subscript[subs];
					}
					return;
				}
				/* ... or handle possibly last output (special case with off by one)...*/
				if (pending_dump_name[0]) {
					dump_idx_last[dump_index]--;
					dump_pending_output (fp);
					dump_idx_last[dump_index]++;
				}
				/* ... and reset data for next comparision */
				dump_idx[dump_index] = subscript[dump_index];
				dump_skip[dump_index] = 0;
				dump_prev_data[dump_index] = data;
			}
		}
	}

	setup_lvlwrk_and_dump_null_adrs (lvlwrk, level, f->data);
	name_length = setup_varname_with_indices (vname, subscript, indexes, name, 1);

	if (dump_null_adrs) {
		if (level == 1 || level == 77) {
			if (COB_FIELD_TYPE (f) == COB_TYPE_GROUP) {
				vname[name_length++] = '.';
				vname[name_length] = 0;
			}
			fprintf (fp, "%-10s%-30s <NULL> address\n", lvlwrk, vname);
		}
		/* skip printing as (previous) group had no address */
		return;
	}
	if (f->attr->type == COB_TYPE_GROUP) {
		fprintf (fp, "%-10s%s.\n", lvlwrk, vname);
	} else {
		unsigned char *sav_data = f->data;
		fprintf (fp, "%-10s%-30s ", lvlwrk, vname);
		if (name_length > 30) {
			fprintf (fp, "\n%-*s", 41, " ");
		}
		if (f->data == NULL) {
			fprintf (fp, "<CODEGEN ERROR, PLEASE REPORT THIS!>\n");
			return;
		}
		if (f->data) {
			f->data += adjust;
		}
		if (  (COB_FIELD_TYPE (f) == COB_TYPE_NUMERIC_EDITED
			|| COB_FIELD_TYPE (f) == COB_TYPE_NUMERIC_DISPLAY)
		 && !is_field_display (f)) {
			display_alnum_dump (f, fp, 41, cobsetptr->cob_dump_width);
		} else
		if (COB_FIELD_TYPE (f) == COB_TYPE_ALPHANUMERIC
		 || COB_FIELD_TYPE (f) == COB_TYPE_ALPHANUMERIC_EDITED
		 || f->size > 39) {
			display_alnum_dump (f, fp, 41, cobsetptr->cob_dump_width);
		} else {
			fprintf (fp, " ");
			cob_display_common (f, fp);
		}
		fprintf (fp, "\n");
		f->data = sav_data;
	}
}

/* Arguments of dump_field_internal, for cob_dump_protected */
struct dump_field_args {
	int		level;
	const char	*name;
	cob_field	*f_addr;
	size_t		field_offset;
	unsigned int	indexes;
	va_list		*ap;
};

static void
dump_field_call (void *p)
{
	struct dump_field_args	*a = p;

	dump_field_internal (a->level, a->name, a->f_addr, a->field_offset,
		a->indexes, *a->ap);
}

/* Output field for DUMP purposes, skipping the rest of the record
   (01/77 level item and its subordinates) if the dump of a field faults */
static void
dump_field_protected (const int level, const char *name,
		cob_field *f_addr, const size_t field_offset,
		const unsigned int indexes, va_list *ap)
{
	static const char	*record_name = NULL;
	static int		record_aborted = 0;
	struct dump_field_args	args;
	char			msg[COB_MINI_BUFF];

	if (level == 1
	 || level == 77) {
		record_name = name;
		record_aborted = 0;
	} else if (record_aborted) {
		return;
	}
	args.level = level;
	args.name = name;
	args.f_addr = f_addr;
	args.field_offset = field_offset;
	args.indexes = indexes;
	args.ap = ap;
	if (cob_dump_protected (dump_field_call, &args)) {
		record_aborted = 1;
		sprintf (msg, " >>>> Dump of %s aborted! <<<< !!",
			record_name ? record_name : name);
		cob_dump_output (msg);
	}
}

/* 3.1 - compat function */
void
cob_dump_field (const int level, const char *name, cob_field *f_addr,
		const int offset_ext, const int indexes_ext, ...)
{
	size_t	field_offset = offset_ext;
	unsigned int indexes = indexes_ext;
	va_list	ap;

	/* check for explicit disabled dump */
	if (cob_get_dump_file() == NULL) {
		return;
	}

	if (level < 0) {	/* Special directive, only included for 3.1rc1 - compat */
		if (level == -1) {
			cob_dump_output (name);
		} else
		if (level == -2) {
			cob_dump_file (NULL, (cob_file*)name);
		}
		return;
	}

	dump_compat = 1;
	va_start (ap, indexes_ext);
	dump_field_protected (level, name, f_addr, field_offset, indexes, &ap);
	dump_compat = 0;
	va_end (ap);
}

void
cob_dump_field_ext (const int level, const char *name, cob_field *f_addr,
		const cob_uli_t field_offset, const cob_u32_t indexes, ...)
{
	va_list	ap;

	/* check for explicit disabled dump */
	if (cob_get_dump_file () == NULL) {
		return;
	}
	va_start (ap, indexes);
	dump_field_protected (level, name, f_addr, field_offset, indexes, &ap);
	va_end (ap);
}

/* ACCEPT */

void
cob_accept (cob_field *f)
{
	unsigned char	*p;
	size_t		size;
	int		ipchr;
	cob_field	temp;

	if (cobglobptr->cob_screen_initialized) {
		cob_field_accept (f, NULL, NULL, NULL, NULL,
				  NULL, NULL, NULL, NULL,
				  COB_SCREEN_PROMPT);
		return;
	}
	if (COB_MODULE_PTR->crt_status) {
		if (COB_FIELD_IS_NUMERIC (COB_MODULE_PTR->crt_status)) {
			cob_set_int (COB_MODULE_PTR->crt_status, 0);
		} else if (COB_MODULE_PTR->crt_status->size == 3) {
			memcpy (COB_MODULE_PTR->crt_status->data, "0\0\0", (size_t)3);
		} else {
			memset (COB_MODULE_PTR->crt_status->data, '0', (size_t)4);
		}
	}

	/* always flush to ensure buffered output is seen */
	fflush (COB_STDOUT);

	/* extension: ACCEPT OMITTED */
	if (unlikely (!f)) {
		for (; ; ) {
			ipchr = getc (COB_STDIN);
			if (ipchr == '\n' || ipchr == EOF) {
				break;
			} else if (ipchr == 03) {
				cob_raise (SIGINT);
			}
		}
		return;
	}
	p = COB_TERM_BUFF;
	temp.data = p;
	temp.attr = &const_alpha_attr;
	size = 0;
	/* Read a line */
	for (; size < COB_MEDIUM_MAX; ) {
		ipchr = getc (COB_STDIN);
		if (unlikely (ipchr == EOF)) {
			cob_set_exception (COB_EC_IMP_ACCEPT);
			if (!size) {
				size = 1;
				p[0] = ' ';
				p[1] = 0;
			}
			break;
		} else if (ipchr == 03) {
			cob_raise (SIGINT);
		} else if (ipchr == '\n') {
			break;
		}
		p[size++] = (char) ipchr;
	}
	temp.size = size;
	if (COB_FIELD_TYPE(f) == COB_TYPE_NUMERIC_DISPLAY) {
		if (temp.size > f->size) {
			temp.size = f->size;
		}
	}
	cob_move (&temp, f);
}

static void
cob_stdin_termio (void)
{
	if (cobsetptr->cob_stdin_filename) {
		FILE *stdin_f = NULL;
		if (cobsetptr->cob_stdin_filename_set
		 && strcmp (cobsetptr->cob_stdin_filename,
		            cobsetptr->cob_stdin_filename_set) == 0) {
			return;
		}

		if (!cobsetptr->cob_unix_lf) {
			stdin_f = fopen (cobsetptr->cob_stdin_filename, "r");
		} else {
			stdin_f = fopen (cobsetptr->cob_stdin_filename, "rb");
		}

		if (stdin_f) {
			if (cobsetptr->cob_stdin_filename_set) {
				cob_free (cobsetptr->cob_stdin_filename_set);
				cobsetptr->cob_stdin_filename_set = NULL;
				fclose (COB_STDIN);
			}
			COB_STDIN = stdin_f;
			cobsetptr->cob_stdin_filename_set =
				cob_strdup (cobsetptr->cob_stdin_filename);
		} else {
			cob_free (cobsetptr->cob_stdin_filename);
			cobsetptr->cob_stdin_filename = NULL;
		}
	}

	if (!COB_STDIN) {
		COB_STDIN = stdin;
	}

#ifdef _WIN32
	if (cobsetptr->cob_unix_lf) {
		(void)_setmode (_fileno (COB_STDIN), _O_BINARY);
	}
#endif
}

static void
cob_stdout_termio (void)
{
	if (cobsetptr->cob_stdout_filename) {
		FILE *stdout_f = NULL;
		if (cobsetptr->cob_stdout_filename_set &&
		    strcmp (cobsetptr->cob_stdout_filename,
		    cobsetptr->cob_stdout_filename_set) == 0) {
			return;
		}

		stdout_f = cob_open_logfile (cobsetptr->cob_stdout_filename);

		if (stdout_f) {
			if (cobsetptr->cob_stdout_filename_set) {
				fclose (COB_STDOUT);
				cob_free (cobsetptr->cob_stdout_filename_set);
				cobsetptr->cob_stdout_filename_set = NULL;
			}
			COB_STDOUT = stdout_f;
			cobsetptr->cob_stdout_filename_set =
				cob_strdup (cobsetptr->cob_stdout_filename);
		} else {
			cob_free (cobsetptr->cob_stdout_filename);
			cobsetptr->cob_stdout_filename = NULL;
		}
	}

	if (!COB_STDOUT) {
		COB_STDOUT = stdout;
	}

#ifdef _WIN32
	if (cobsetptr->cob_unix_lf) {
		(void)_setmode (_fileno (COB_STDOUT), _O_BINARY);
	}
#endif
}

static void
cob_stderr_termio (void)
{
	if (cobsetptr->cob_stderr_filename) {
		FILE *stderr_f = NULL;
		if (cobsetptr->cob_stderr_filename_set &&
		    strcmp (cobsetptr->cob_stderr_filename,
		    cobsetptr->cob_stderr_filename_set) == 0) {
			return;
		}

		stderr_f = cob_open_logfile (cobsetptr->cob_stderr_filename);

		if (stderr_f) {
			if (cobsetptr->cob_stderr_filename_set) {
				fclose (COB_STDERR);
				cob_free (cobsetptr->cob_stderr_filename_set);
				cobsetptr->cob_stderr_filename_set = NULL;
			}
			COB_STDERR = stderr_f;
			cobsetptr->cob_stderr_filename_set =
				cob_strdup (cobsetptr->cob_stderr_filename);
		} else {
			cob_free (cobsetptr->cob_stderr_filename);
			cobsetptr->cob_stderr_filename = NULL;
		}
	}

	if (!COB_STDERR) {
		COB_STDERR = stderr;
	}

#ifdef _WIN32
	if (cobsetptr->cob_unix_lf) {
		(void)_setmode (_fileno (COB_STDERR), _O_BINARY);
	}
#endif

	cob_settings_fileio();
}

void
cob_settings_termio (void)
{
	/* Initialization of cob_stdin/cob_stdout/cob_stderr:
	   If a filename is provided, it is preferred. If there was a previous file
	   opened with a different filename, it is flushed and closed.
	   If the filename is invalid, it is ignored. For the other cases, the
	   previous file is not owned by libcob, so it is not closed. Handling them
	   is the responsibility of the programmer.
	   Additionally, on Windows the mode of the file is set to binary. */
	/* not initialized yet: done later by cob_init_termio */
	if (cobsetptr == NULL) {
		return;
	}
	cob_stdin_termio ();
	cob_stdout_termio ();
	cob_stderr_termio ();
}

void
cob_init_termio (cob_global *lptr, cob_settings *sptr)
{
	cobglobptr = lptr;
	cobsetptr  = sptr;

	cob_settings_termio ();
}
