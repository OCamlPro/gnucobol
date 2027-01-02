/*
   Copyright (C) 2027 Free Software Foundation, Inc.
   Written by Fabrice Le Fessant

   This file is part of GnuCOBOL.

   The GnuCOBOL compiler is free software: you can redistribute it
   and/or modify it under the terms of the GNU General Public License
   as published by the Free Software Foundation, either version 3 of the
   License, or (at your option) any later version.

   GnuCOBOL is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with GnuCOBOL.  If not, see <https://www.gnu.org/licenses/>.
*/

/* Option -fdebug-info=<file>: the COBOL debugging information of a
   compilation unit in a side file, for debuggers and editors that do
   not read the generated C, in the format described in
   doc/debug-info-format.txt (version 1.0: JSON Lines, ASCII only).

   The parser calls this file at each PROGRAM-ID; codegen.c at the start
   and the end of the generation of a source, for each program, label
   and statement, and where it groups WORKING-STORAGE items
   (align-record). Nothing else of cobc changes, and the generated C is
   the same with or without the option.

   The facts come from the tree of cobc. The records are kept in memory
   until the end of the source: the "src" records, which must come
   first, are only known then. */

#include "config.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "cobc.h"
#include "tree.h"

#define DEBUG_INFO_VERSION	"1.0"

/* A growing text buffer */

#define buffer_lit(b,s)	buffer_add (b, s, sizeof (s) - 1)

static void *
debug_info_realloc (void *p, const size_t size)
{
	void	*q = realloc (p, size);
	if (!q) {
		cobc_err_msg (_("cannot allocate %d bytes of memory"), (int)size);
		cobc_abort_terminate (0);
	}
	return q;
}

struct buffer {
	char	*text;
	size_t	len;
	size_t	cap;
};

static void
buffer_add (struct buffer *b, const char *s, const size_t n)
{
	if (b->len + n + 1 > b->cap) {
		size_t	cap = b->cap ? b->cap * 2 : 4096;
		while (cap < b->len + n + 1) {
			cap *= 2;
		}
		b->text = debug_info_realloc (b->text, cap);
		b->cap = cap;
	}
	memcpy (b->text + b->len, s, n);
	b->len += n;
	b->text[b->len] = 0;
}

static void
buffer_printf (struct buffer *b, const char *fmt, ...)
{
	char	small[256];
	int	n;
	va_list	ap;

	va_start (ap, fmt);
	n = vsnprintf (small, sizeof (small), fmt, ap);
	va_end (ap);
	if (n < 0) {
		return;
	}
	if ((size_t)n < sizeof (small)) {
		buffer_add (b, small, (size_t)n);
	} else {
		char	*big = debug_info_realloc (NULL, (size_t)n + 1);
		va_start (ap, fmt);
		vsnprintf (big, (size_t)n + 1, fmt, ap);
		va_end (ap);
		buffer_add (b, big, (size_t)n);
		free (big);
	}
}

/* a JSON string of bytes (format 3.2): printable ASCII as is, '"' and
   '\' escaped, every other byte as \u00XX */
static void
buffer_string (struct buffer *b, const unsigned char *s, const size_t n)
{
	size_t	i;
	char	esc[8];

	buffer_lit (b, "\"");
	for (i = 0; i < n; i++) {
		const unsigned char	c = s[i];
		if (c == '"' || c == '\\') {
			esc[0] = '\\';
			esc[1] = (char)c;
			buffer_add (b, esc, 2);
		} else if (c >= 0x20 && c <= 0x7E) {
			buffer_add (b, (const char *)&c, 1);
		} else {
			snprintf (esc, sizeof (esc), "\\u%04x", (unsigned int)c);
			buffer_add (b, esc, 6);
		}
	}
	buffer_lit (b, "\"");
}

static void
buffer_cstring (struct buffer *b, const char *s)
{
	buffer_string (b, (const unsigned char *)s, strlen (s));
}

/* ,"key":"value" */
static void
key_string (struct buffer *b, const char *key, const char *value)
{
	buffer_printf (b, ",\"%s\":", key);
	buffer_cstring (b, value);
}

/* The state of one source */

struct source {
	struct source	*next;
	const char	*path;
	int		id;
};

struct program {
	struct program		*next;
	const struct cb_program	*prog;
	int			id;
	int			parent;		/* 0: top level */
	struct buffer		head;		/* prog */
	struct buffer		data;		/* fd, data, cond */
	struct buffer		proc;		/* label, stmt */
	int			para;		/* current label id */
};

/* the place of the PROGRAM-ID paragraph of a program, from the parser */
struct program_id {
	struct program_id	*next;
	const struct cb_program	*prog;
	const char		*file;
	int			line;
	int			column;
};

/* WORKING-STORAGE items grouped in one array (align-record) */
struct ws_group {
	struct ws_group	*next;
	int		field_id;
	int		group_id;
	long		offset;
};

static int		active = 0;
static int		num_units = 0;		/* sources already described */
static const char	*main_source = NULL;
static const char	*c_file = NULL;
static struct source	*sources = NULL;
static int		num_sources = 0;
static struct program	*programs = NULL;
static struct program	*last_program = NULL;
static int		num_programs = 0;
static int		num_fds = 0;
static struct ws_group	*ws_groups = NULL;
static struct program_id	*program_ids = NULL;

static int
source_id (const char *path)
{
	struct source	*s, *last = NULL;

	if (!path) {
		path = main_source;
	}
	for (s = sources; s; s = s->next) {
		if (!strcmp (s->path, path)) {
			return s->id;
		}
		last = s;
	}
	s = cobc_main_malloc (sizeof (struct source));
	s->path = cobc_main_strdup (path);
	s->id = ++num_sources;
	s->next = NULL;
	if (last) {
		last->next = s;
	} else {
		sources = s;
	}
	return s->id;
}

/* ,"src":N,"line":N[,"col":N] */
static void
position (struct buffer *b, const struct cb_tree_common *x, const int col)
{
	buffer_printf (b, ",\"src\":%d,\"line\":%d",
		source_id (x->source_file), x->source_line);
	if (col && x->source_column > 0) {
		buffer_printf (b, ",\"col\":%d", x->source_column);
	}
}

static struct program *
program_of (const struct cb_program *prog)
{
	struct program	*p;

	for (p = programs; p; p = p->next) {
		if (p->prog == prog) {
			return p;
		}
	}
	p = cobc_main_malloc (sizeof (struct program));
	memset (p, 0, sizeof (struct program));
	p->prog = prog;
	p->id = ++num_programs;
	if (last_program) {
		last_program->next = p;
	} else {
		programs = p;
	}
	last_program = p;
	return p;
}

void
cb_debug_info_program_id (const struct cb_program *prog,
	const struct cb_tree_common *name)
{
	struct program_id	*pid;

	if (!cb_debug_info_file || !prog || !name) {
		return;
	}
	pid = cobc_main_malloc (sizeof (struct program_id));
	pid->prog = prog;
	pid->file = name->source_file;
	pid->line = name->source_line;
	pid->column = name->source_column;
	pid->next = program_ids;
	program_ids = pid;
}

void
cb_debug_info_begin (const struct cb_program *prog, const char *translate_name)
{
	active = cb_debug_info_file != NULL;
	if (!active) {
		return;
	}
	/* the file describes one source */
	if (num_units++) {
		cb_perror (0, "cobc: %s",
			_("-fdebug-info: only one COBOL source file per compilation"));
		active = 0;
		return;
	}
	main_source = prog && prog->common.source_file
		? prog->common.source_file : cb_source_file;
	c_file = translate_name;
	sources = NULL;
	num_sources = 0;
	programs = last_program = NULL;
	num_programs = 0;
	num_fds = 0;
	ws_groups = NULL;
	/* the main file first */
	(void)source_id (main_source);
}

void
cb_debug_info_ws_group (const struct cb_field *f, const int group_id,
	const long offset)
{
	struct ws_group	*g;

	if (!active) {
		return;
	}
	g = cobc_main_malloc (sizeof (struct ws_group));
	g->field_id = f->id;
	g->group_id = group_id;
	g->offset = offset;
	g->next = ws_groups;
	ws_groups = g;
}

/* Data items */

static const struct cb_field *
root_of (const struct cb_field *f)
{
	while (f->parent) {
		f = f->parent;
	}
	return f;
}

/* the item whose storage holds a root: itself, or the item that it
   redefines (a record of a file: the record of the file) */
static const struct cb_field *
founder_of (const struct cb_field *f)
{
	f = root_of (f);
	if (f->redefines) {
		f = f->redefines;
	}
	return f;
}

/* ,"loc":{...} of a root, from where codegen.c puts its data (see
   output_base); nothing when the item has no storage that the
   generated code names */
static void
location (struct buffer *b, const struct cb_field *f,
	const struct cb_program *prog)
{
	const struct cb_field	*base = founder_of (f);
	const int		ptrsize = (int)sizeof (void *);
	struct ws_group		*g;

	if (base->flag_is_typedef) {
		return;
	}
	if (f->flag_indexed_by || base->index_type != CB_NORMAL_INDEX) {
		switch (base->index_type) {
		case CB_INT_INDEX:
			buffer_printf (b, ",\"loc\":{\"local\":\"%s%d\"}",
				CB_PREFIX_BASE, base->id);
			break;
		case CB_STATIC_INT_INDEX:
		case CB_NORMAL_INDEX:
			buffer_printf (b, ",\"loc\":{\"sym\":\"%s%d\"}",
				CB_PREFIX_BASE, base->id);
			break;
		default:
			break;
		}
		return;
	}
	if (base->flag_local_storage) {
		buffer_printf (b, ",\"loc\":{\"local\":\"cob_local_ptr\","
			"\"ind\":[0],\"add\":%d}", base->mem_offset);
		return;
	}
	if (base->flag_external || base->flag_item_based) {
		buffer_printf (b, ",\"loc\":{\"sym\":\"%s%d\",\"ind\":[0]}",
			CB_PREFIX_BASE, base->id);
		return;
	}
	if (base->flag_data_set
	 || (base->storage == CB_STORAGE_LINKAGE
	  && base->flag_internal_register)) {
		/* the field of the item: automatic in a RECURSIVE program
		   (output_local_field_cache) */
		buffer_printf (b, ",\"loc\":{\"%s\":\"%s%d\",\"ind\":[%d]}",
			prog->flag_recursive
			&& (base->flag_local || base->flag_external)
			? "local" : "sym", CB_PREFIX_FIELD, base->id, ptrsize);
		return;
	}
	if (!base->flag_base) {
		/* no storage in the generated code (never referenced) */
		return;
	}
	if (base->storage == CB_STORAGE_LINKAGE) {
		/* a pointer of the function of the program */
		buffer_printf (b, ",\"loc\":{\"%s\":\"%s%d\",\"ind\":[0]}",
			base->flag_local && !base->flag_is_global
			? "local" : "sym", CB_PREFIX_BASE, base->id);
		return;
	}
	for (g = ws_groups; g; g = g->next) {
		if (g->field_id == base->id) {
			buffer_printf (b, ",\"loc\":{\"sym\":\"%s%d\",\"add\":%ld}",
				CB_PREFIX_WS_GROUP, g->group_id, g->offset);
			return;
		}
	}
	buffer_printf (b, ",\"loc\":{\"sym\":\"%s%d\"}", CB_PREFIX_BASE,
		base->id);
}

/* the keys of a number; with_digits: 1 digits, scale and sign, 2 scale
   and sign (no PICTURE), 0 none (floating point) */
static void
numeric (struct buffer *b, const char *enc, const struct cb_field *f,
	const int with_digits)
{
	buffer_printf (b, ",\"cat\":\"numeric\",\"enc\":\"%s\"", enc);
	if (!f->pic) {
		return;
	}
	if (with_digits == 1 && f->pic->digits) {
		int	digits = (int)f->pic->digits;
		/* the P of a PICTURE are not digit positions */
		if (f->pic->scale < 0) {
			digits += f->pic->scale;
		} else if ((int)f->pic->digits < f->pic->scale) {
			digits = (int)f->pic->digits;
		}
		if (digits > 0) {
			buffer_printf (b, ",\"digits\":%d", digits);
		}
	}
	if (with_digits && f->pic->scale) {
		buffer_printf (b, ",\"scale\":%d", f->pic->scale);
	}
	if (with_digits && f->pic->have_sign) {
		buffer_lit (b, ",\"signed\":true");
	}
}

/* the PICTURE as written: cobc makes one up for the items without
   PICTURE clause (BINARY-LONG, COMP-1...), which is not written */
static int
written_picture (const struct cb_field *f)
{
	const char	*s;

	if (!f->pic || !f->pic->orig || !*f->pic->orig) {
		return 0;
	}
	switch (f->usage) {
	case CB_USAGE_FLOAT:
	case CB_USAGE_DOUBLE:
	case CB_USAGE_LONG_DOUBLE:
	case CB_USAGE_FP_BIN32:
	case CB_USAGE_FP_BIN64:
	case CB_USAGE_FP_BIN128:
	case CB_USAGE_FP_DEC64:
	case CB_USAGE_FP_DEC128:
	case CB_USAGE_SIGNED_CHAR:
	case CB_USAGE_UNSIGNED_CHAR:
	case CB_USAGE_SIGNED_SHORT:
	case CB_USAGE_UNSIGNED_SHORT:
	case CB_USAGE_SIGNED_INT:
	case CB_USAGE_UNSIGNED_INT:
	case CB_USAGE_SIGNED_LONG:
	case CB_USAGE_UNSIGNED_LONG:
		return 0;
	default:
		break;
	}
	/* a name of a usage (BINARY-LONG) has letters that a PICTURE
	   has not */
	for (s = f->pic->orig; *s; s++) {
		if (strchr ("FHIJKMOQTWY", *s)) {
			return 0;
		}
	}
	return 1;
}

/* the type keys of an elementary item (format 5.7.4) */
static void
type_keys (struct buffer *b, const struct cb_field *f)
{
	int	type;

	if (f->children) {
		buffer_lit (b, ",\"cat\":\"group\"");
		return;
	}
	if (f->flag_indexed_by) {
		buffer_lit (b, ",\"cat\":\"index\",\"signed\":true");
		return;
	}
	switch (f->usage) {
	case CB_USAGE_INDEX:
		buffer_lit (b, ",\"cat\":\"index\",\"signed\":true");
		return;
	case CB_USAGE_POINTER:
		buffer_lit (b, ",\"cat\":\"pointer\"");
		return;
	case CB_USAGE_PROGRAM_POINTER:
		buffer_lit (b, ",\"cat\":\"program-pointer\"");
		return;
	case CB_USAGE_OBJECT:
		buffer_lit (b, ",\"cat\":\"object-reference\"");
		return;
	default:
		break;
	}
	if (!f->pic) {
		buffer_lit (b, ",\"cat\":\"opaque\"");
		return;
	}
	type = cb_tree_type (cb_build_field_reference ((struct cb_field *)f,
		NULL), (struct cb_field *)f);
	switch (type) {
	case COB_TYPE_NUMERIC_DISPLAY:
		numeric (b, "display", f, 1);
		if (f->pic->have_sign) {
			if (f->flag_sign_separate) {
				key_string (b, "sign", f->flag_sign_leading
					? "leading-separate" : "trailing-separate");
			} else if (f->flag_sign_leading) {
				key_string (b, "sign", "leading");
			}
		}
		break;
	case COB_TYPE_NUMERIC_BINARY:
		/* no PICTURE (BINARY-LONG...): the full range of the integer */
		numeric (b, "binary", f, written_picture (f) ? 1 : 2);
#ifndef WORDS_BIGENDIAN
		if (f->flag_binary_swap) {
			key_string (b, "order", "big");
		}
#endif
		break;
	case COB_TYPE_NUMERIC_COMP5:
		numeric (b, "binary", f, written_picture (f) ? 1 : 2);
		break;
	case COB_TYPE_NUMERIC_PACKED:
		numeric (b, f->usage == CB_USAGE_COMP_6
			? "packed-nosign" : "packed", f, 1);
		break;
	case COB_TYPE_NUMERIC_FLOAT:
	case COB_TYPE_NUMERIC_FP_BIN32:
		numeric (b, "float-bin32", f, 0);
		break;
	case COB_TYPE_NUMERIC_DOUBLE:
	case COB_TYPE_NUMERIC_FP_BIN64:
		numeric (b, "float-bin64", f, 0);
		break;
	case COB_TYPE_NUMERIC_FP_BIN128:
		numeric (b, "float-bin128", f, 0);
		break;
	case COB_TYPE_NUMERIC_FP_DEC64:
		numeric (b, "float-dec64", f, 0);
		break;
	case COB_TYPE_NUMERIC_FP_DEC128:
		numeric (b, "float-dec128", f, 0);
		break;
	case COB_TYPE_NUMERIC_L_DOUBLE:
#if defined (__x86_64__) || defined (__i386__)
		numeric (b, "float-ext80", f, 0);
#else
		buffer_lit (b, ",\"cat\":\"opaque\"");
#endif
		break;
	case COB_TYPE_NUMERIC_EDITED:
		buffer_lit (b, ",\"cat\":\"numeric-edited\"");
		break;
	case COB_TYPE_ALPHANUMERIC_EDITED:
		buffer_lit (b, ",\"cat\":\"alphanumeric-edited\"");
		break;
	case COB_TYPE_NATIONAL:
		buffer_lit (b, ",\"cat\":\"national\"");
		break;
	case COB_TYPE_NATIONAL_EDITED:
		buffer_lit (b, ",\"cat\":\"national-edited\"");
		break;
	case COB_TYPE_ALPHANUMERIC:
		if (f->pic->category == CB_CATEGORY_ALPHABETIC) {
			buffer_lit (b, ",\"cat\":\"alphabetic\"");
		} else if (f->pic->category == CB_CATEGORY_BOOLEAN) {
			buffer_lit (b, ",\"cat\":\"boolean\"");
		} else {
			buffer_lit (b, ",\"cat\":\"alphanumeric\"");
		}
		break;
	default:
		if (f->pic->category == CB_CATEGORY_BOOLEAN) {
			buffer_lit (b, ",\"cat\":\"boolean\"");
		} else {
			buffer_lit (b, ",\"cat\":\"opaque\"");
		}
		break;
	}
	if (written_picture (f)) {
		key_string (b, "pic", f->pic->orig);
	}
	if (f->usage != CB_USAGE_DISPLAY) {
		const char	*u = cb_get_usage_string (f->usage);
		if (u && *u) {
			key_string (b, "usage", u);
		}
	}
	if (f->flag_justified) {
		buffer_lit (b, ",\"just\":true");
	}
	if (f->flag_blank_zero) {
		buffer_lit (b, ",\"bwz\":true");
	}
}

/* a value of a condition name (format 5.8), or 0 if it is none of
   the forms of the format */
static int
cond_value (struct buffer *b, cb_tree x)
{
	const char	*fig = NULL;

	if (x == cb_space) {
		fig = "SPACE";
	} else if (x == cb_zero) {
		fig = "ZERO";
	} else if (x == cb_high || x == cb_norm_high) {
		fig = "HIGH-VALUE";
	} else if (x == cb_low || x == cb_norm_low) {
		fig = "LOW-VALUE";
	} else if (x == cb_quote) {
		fig = "QUOTE";
	} else if (x == cb_null) {
		fig = "NULL";
	}
	if (fig) {
		buffer_printf (b, "{\"fig\":\"%s\"}", fig);
		return 1;
	}
	if (CB_LITERAL_P (x)) {
		const struct cb_literal	*l = CB_LITERAL (x);
		if (CB_TREE_CATEGORY (x) == CB_CATEGORY_NUMERIC) {
			/* digits, the scale: the last ones after the point */
			const int	size = (int)l->size;
			const int	scale = l->scale > 0 ? l->scale : 0;
			int		i;
			buffer_lit (b, "{\"n\":\"");
			if (l->sign < 0) {
				buffer_lit (b, "-");
			}
			if (size <= scale) {
				buffer_lit (b, "0");
			} else {
				buffer_add (b, (const char *)l->data,
					(size_t)(size - scale));
			}
			if (scale) {
				buffer_lit (b, ".");
				for (i = size; i < scale; i++) {
					buffer_lit (b, "0");
				}
				buffer_add (b, (const char *)l->data
					+ (size > scale ? size - scale : 0),
					(size_t)(size < scale ? size : scale));
			}
			buffer_lit (b, "\"}");
		} else {
			buffer_lit (b, "{\"s\":");
			buffer_string (b, l->data, l->size);
			if (CB_TREE_CATEGORY (x) == CB_CATEGORY_NATIONAL) {
				buffer_lit (b, ",\"nat\":true");
			}
			if (l->all) {
				buffer_lit (b, ",\"all\":true");
			}
			buffer_lit (b, "}");
		}
		return 1;
	}
	return 0;
}

static void
write_cond (struct program *p, const struct cb_field *f,
	const struct cb_field *parent)
{
	struct buffer	*b = &p->data;
	struct buffer	values = { NULL, 0, 0 };
	cb_tree		l;
	int		n = 0;

	for (l = f->values; l; l = CB_CHAIN (l)) {
		cb_tree	x = CB_VALUE (l);
		if (n) {
			buffer_lit (&values, ",");
		}
		if (CB_PAIR_P (x)) {
			buffer_lit (&values, "{\"from\":");
			if (!cond_value (&values, CB_PAIR_X (x))) {
				break;
			}
			buffer_lit (&values, ",\"thru\":");
			if (!cond_value (&values, CB_PAIR_Y (x))) {
				break;
			}
			buffer_lit (&values, "}");
		} else if (!cond_value (&values, x)) {
			break;
		}
		n++;
	}
	/* a value that the format cannot say: no record */
	if (n == 0 || l) {
		if (values.text) {
			free (values.text);
		}
		return;
	}
	buffer_printf (b, "{\"k\":\"cond\",\"id\":%d,\"prog\":%d", f->id, p->id);
	key_string (b, "name", f->name);
	buffer_printf (b, ",\"parent\":%d", parent->id);
	position (b, &f->common, 0);
	buffer_printf (b, ",\"values\":[%s]", values.text);
	free (values.text);
	if (f->false_88) {
		cb_tree	x = CB_LIST_P (f->false_88)
			? CB_VALUE (f->false_88) : f->false_88;
		struct buffer	fv = { NULL, 0, 0 };
		if (cond_value (&fv, x)) {
			buffer_printf (b, ",\"false\":%s", fv.text);
		}
		if (fv.text) {
			free (fv.text);
		}
	}
	buffer_lit (b, "}\n");
}

static void write_fields (struct program *, const struct cb_field *,
	const char *, const int);

/* an index-name of a table (INDEXED BY) */
static void
write_index (struct program *p, const struct cb_field *ix,
	const struct cb_field *table)
{
	struct buffer	*b = &p->data;

	buffer_printf (b, "{\"k\":\"data\",\"id\":%d,\"prog\":%d", ix->id, p->id);
	key_string (b, "name", ix->name);
	/* not part of a record: as WORKING-STORAGE, but for LOCAL-STORAGE
	   and LINKAGE */
	key_string (b, "storage", ix->storage == CB_STORAGE_LOCAL ? "local"
		: ix->storage == CB_STORAGE_LINKAGE ? "linkage" : "working");
	position (b, &ix->common, 0);
	buffer_printf (b, ",\"offset\":0,\"size\":%d",
		ix->size > 0 ? ix->size : (int)sizeof (int));
	type_keys (b, ix);
	buffer_printf (b, ",\"indexof\":%d", table->id);
	location (b, ix, p->prog);
	buffer_lit (b, "}\n");
}

/* one item, its condition names, its index-names, its subordinates */
static void
write_field (struct program *p, const struct cb_field *f,
	const char *storage, const int fd)
{
	struct buffer		*b = &p->data;
	const struct cb_field	*root = root_of (f);
	const struct cb_field	*c;
	cb_tree			l;

	/* items that cobc adds, constants, level 66 (optional in 1.0) */
	if (f->common.source_line == 0
	 || f->flag_internal_register
	 || f->flag_item_78
	 || f->level == 78
	 || f->level == 66
	 || f->level == 88
	 || f->level < 1) {
		return;
	}

	buffer_printf (b, "{\"k\":\"data\",\"id\":%d,\"prog\":%d", f->id, p->id);
	if (f->flag_filler || !f->name || !strncmp (f->name, "FILLER", 6)) {
		buffer_lit (b, ",\"filler\":true");
	} else {
		key_string (b, "name", f->name);
	}
	buffer_printf (b, ",\"level\":%d", f->level);
	if (f->parent && f->parent->level >= 1) {
		buffer_printf (b, ",\"parent\":%d", f->parent->id);
	}
	key_string (b, "storage", storage);
	if (fd && f == root) {
		buffer_printf (b, ",\"fd\":%d", fd);
	}
	position (b, &f->common, 1);
	buffer_printf (b, ",\"offset\":%d,\"size\":%d",
		f == root ? 0 : f->offset - root->offset, f->size);
	if (f == root) {
		location (b, f, p->prog);
	}
	if (f != root && cb_odoslide
	 && chk_field_variable_address ((struct cb_field *)f)) {
		buffer_lit (b, ",\"odorel\":true");
	}
	type_keys (b, f);
	if (f->flag_occurs && f->occurs_max > 0) {
		buffer_printf (b, ",\"occurs\":{\"min\":%d,\"max\":%d",
			f->occurs_min, f->occurs_max);
		if (f->depending) {
			const struct cb_field	*d = cb_code_field (f->depending);
			if (d) {
				buffer_printf (b, ",\"dep\":%d", d->id);
			}
		}
		if (f->flag_unbounded) {
			buffer_lit (b, ",\"unbounded\":true");
		}
		buffer_lit (b, "}");
	}
	if (f->index_list) {
		int	n = 0;
		buffer_lit (b, ",\"index\":[");
		for (l = f->index_list; l; l = CB_CHAIN (l)) {
			buffer_printf (b, "%s%d", n++ ? "," : "",
				CB_FIELD_PTR (CB_VALUE (l))->id);
		}
		buffer_lit (b, "]");
	}
	/* the records of a file all start at its record area: no
	   REDEFINES between them */
	if (f->redefines && !fd) {
		buffer_printf (b, ",\"redefines\":%d", f->redefines->id);
	}
	if (f->flag_is_global) {
		buffer_lit (b, ",\"global\":true");
	}
	if (f->flag_external) {
		buffer_lit (b, ",\"external\":true");
	}
	if (f->flag_item_based) {
		buffer_lit (b, ",\"based\":true");
	}
	if (f->flag_is_typedef) {
		buffer_lit (b, ",\"typedef\":true");
	}
	if (f->flag_any_length) {
		buffer_lit (b, ",\"anylen\":true");
	}
	if (f->flag_synchronized) {
		buffer_lit (b, ",\"sync\":true");
	}
	buffer_lit (b, "}\n");

	for (c = f->validation; c; c = c->sister) {
		if (c->level == 88) {
			write_cond (p, c, f);
		}
	}
	for (l = f->index_list; l; l = CB_CHAIN (l)) {
		write_index (p, CB_FIELD_PTR (CB_VALUE (l)), f);
	}
	write_fields (p, f->children, storage, 0);
}

static void
write_fields (struct program *p, const struct cb_field *f,
	const char *storage, const int fd)
{
	for (; f; f = f->sister) {
		write_field (p, f, storage, fd);
	}
}

static const char *
organization_name (const int org)
{
	switch (org) {
	case COB_ORG_SEQUENTIAL:	return "sequential";
	case COB_ORG_LINE_SEQUENTIAL:	return "line-sequential";
	case COB_ORG_RELATIVE:		return "relative";
	case COB_ORG_INDEXED:		return "indexed";
	default:			return NULL;
	}
}

static void
write_files (struct program *p, const struct cb_program *prog)
{
	struct buffer	*b = &p->data;
	cb_tree		l;

	for (l = prog->file_list; l; l = CB_CHAIN (l)) {
		const struct cb_file	*fl = CB_FILE (CB_VALUE (l));
		const struct cb_field	*r;
		const char		*org = organization_name (fl->organization);
		const int		id = ++num_fds;

		buffer_printf (b, "{\"k\":\"fd\",\"id\":%d,\"prog\":%d", id, p->id);
		key_string (b, "name", fl->name);
		if (fl->organization == COB_ORG_SORT) {
			key_string (b, "kind", "SD");
		} else if (org) {
			key_string (b, "org", org);
		}
		if (fl->common.source_line) {
			position (b, &fl->common, 0);
		}
		if (fl->cname) {
			buffer_printf (b, ",\"sym\":\"%s%s\"", CB_PREFIX_FILE,
				fl->cname);
		}
		if (fl->file_status) {
			const struct cb_field	*s = cb_code_field (fl->file_status);
			if (s) {
				buffer_printf (b, ",\"status\":%d", s->id);
			}
		}
		buffer_lit (b, "}\n");
		if (!fl->record) {
			continue;
		}
		/* the record of the file that cobc makes, then the records
		   of its description */
		r = fl->record;
		if (r->common.source_line == 0 || r->level < 1) {
			r = r->sister;
		}
		for (; r; r = r->sister) {
			write_field (p, r, "file", id);
		}
	}
}

void
cb_debug_info_program (const struct cb_program *prog)
{
	struct program	*p;

	if (!active || !prog) {
		return;
	}
	p = program_of (prog);
	write_files (p, prog);
	write_fields (p, prog->working_storage, "working", 0);
	write_fields (p, prog->local_storage, "local", 0);
	write_fields (p, prog->linkage_storage, "linkage", 0);
}

/* Procedure division */

void
cb_debug_info_label (const struct cb_program *prog,
	const struct cb_label *lp)
{
	struct program	*p;
	struct buffer	*b;
	const char	*kind;

	if (!active || !prog
	 /* the entry of the PROCEDURE DIVISION is the program itself */
	 || (lp->flag_entry && lp->orig_name && prog->orig_program_id
	  && !strcmp (lp->orig_name, prog->orig_program_id))
	 || lp->flag_dummy_section || lp->flag_dummy_paragraph
	 || lp->flag_dummy_exit || lp->flag_next_sentence
	 || lp->flag_default_handler || lp->flag_entry_for_goto
	 || !lp->common.source_line) {
		return;
	}
	p = program_of (prog);
	b = &p->proc;
	kind = lp->flag_section ? "section"
		: lp->flag_entry ? "entry" : "paragraph";
	buffer_printf (b, "{\"k\":\"label\",\"id\":%d,\"prog\":%d", lp->id,
		p->id);
	key_string (b, "kind", kind);
	key_string (b, "name", lp->flag_entry && lp->orig_name
		? lp->orig_name : lp->name);
	if (!lp->flag_section && !lp->flag_entry && lp->section
	 && !lp->section->flag_dummy_section) {
		buffer_printf (b, ",\"section\":%d", lp->section->id);
	}
	position (b, &lp->common, 1);
	/* a label of the generated C (output_label, output_label_as_c) */
	if (lp->flag_begin) {
		buffer_printf (b, ",\"clabel\":\"%s%d\"", CB_PREFIX_LABEL, lp->id);
	} else if (cb_flag_c_labels && lp->orig_name) {
		unsigned char	buff[COB_MINI_BUFF];
		unsigned char	*ptr = buff;
		cob_encode_program_id ((const unsigned char *)lp->orig_name, ptr,
			COB_MINI_MAX, COB_FOLD_UPPER);
		if (*ptr == '_') {
			ptr++;
		}
		if (lp->flag_section) {
			buffer_printf (b, ",\"clabel\":\"SECTION_%s\"", ptr);
		} else if (lp->flag_entry) {
			buffer_printf (b, ",\"clabel\":\"ENTRY_%s\"", ptr);
		} else {
			buffer_printf (b, ",\"clabel\":\"PARAGRAPH_%s_l_%d\"",
				ptr, lp->id);
		}
	}
	if (lp->flag_declaratives) {
		buffer_lit (b, ",\"declarative\":true");
	}
	buffer_lit (b, "}\n");
	if (!lp->flag_entry) {
		p->para = lp->id;
	}
}

void
cb_debug_info_statement (const struct cb_program *prog, cb_tree x,
	const char *verb, const unsigned int c_line)
{
	struct program	*p;
	struct buffer	*b;

	if (!active || !prog || !x->source_line) {
		return;
	}
	p = program_of (prog);
	b = &p->proc;
	buffer_printf (b, "{\"k\":\"stmt\",\"prog\":%d", p->id);
	position (b, x, 1);
	if (verb && *verb) {
		key_string (b, "verb", verb);
	}
	if (p->para) {
		buffer_printf (b, ",\"para\":%d", p->para);
	}
	if (c_line) {
		buffer_printf (b, ",\"cline\":%u", c_line);
	}
	buffer_lit (b, "}\n");
}

/* The file */

static void
program_record (struct program *p)
{
	const struct cb_program	*prog = p->prog;
	struct buffer		b = { NULL, 0, 0 };
	cb_tree			l;
	int			n = 0;

	buffer_printf (&b, "{\"k\":\"prog\",\"id\":%d", p->id);
	key_string (&b, "name", prog->orig_program_id
		? prog->orig_program_id : prog->program_id);
	if (prog->prog_type == COB_MODULE_TYPE_FUNCTION) {
		key_string (&b, "kind", "function");
	}
	if (p->parent) {
		buffer_printf (&b, ",\"parent\":%d", p->parent);
	}
	{
		struct program_id	*pid;
		struct cb_tree_common	where = prog->common;
		for (pid = program_ids; pid; pid = pid->next) {
			if (pid->prog == prog) {
				where.source_file = pid->file;
				where.source_line = pid->line;
				break;
			}
		}
		position (&b, &where, 0);
	}
	if (prog->last_source_line > prog->common.source_line) {
		buffer_printf (&b, ",\"endline\":%d", prog->last_source_line);
	}
	/* the functions of the generated code (output_internal_function,
	   output_entry_function) */
	if (prog->prog_type == COB_MODULE_TYPE_FUNCTION
	 || !prog->nested_level) {
		buffer_printf (&b, ",\"func\":\"%s_\"", prog->program_id);
	} else {
		buffer_printf (&b, ",\"func\":\"%s_%d_\"", prog->program_id,
			prog->toplev_count);
	}
	buffer_lit (&b, ",\"entries\":[");
	for (l = prog->entry_list; l; l = CB_CHAIN (l)) {
		const struct cb_label	*e = CB_LABEL (CB_PURPOSE (l));
		if (n++) {
			buffer_lit (&b, ",");
		}
		buffer_lit (&b, "{\"name\":");
		buffer_cstring (&b, e->orig_name ? e->orig_name : e->name);
		if (prog->nested_level
		 && prog->prog_type != COB_MODULE_TYPE_FUNCTION) {
			buffer_printf (&b, ",\"sym\":\"%s_%d__\"}", e->name,
				prog->toplev_count);
		} else {
			buffer_printf (&b, ",\"sym\":\"%s\"}", e->name);
		}
	}
	buffer_lit (&b, "]");
	if (prog->flag_recursive) {
		buffer_lit (&b, ",\"recursive\":true");
	}
	if (prog->flag_initial) {
		buffer_lit (&b, ",\"initial\":true");
	}
	if (prog->flag_common) {
		buffer_lit (&b, ",\"common\":true");
	}
	if (prog->decimal_point == ',') {
		buffer_lit (&b, ",\"dp\":\",\"");
	}
	if (cb_ebcdic_sign) {
		buffer_lit (&b, ",\"zsign\":\"ebcdic\"");
	}
	buffer_lit (&b, "}\n");
	p->head = b;
}

/* the records of a buffer, counted */
static void
write_buffer (FILE *fp, struct buffer *b, unsigned long *count)
{
	const char	*s;

	if (!b->text) {
		return;
	}
	for (s = b->text; *s; s++) {
		if (*s == '\n') {
			(*count)++;
		}
	}
	fputs (b->text, fp);
	free (b->text);
	b->text = NULL;
	b->len = b->cap = 0;
}

void
cb_debug_info_end (void)
{
	FILE		*fp;
	struct program	*p;
	struct source	*s;
	struct buffer	b = { NULL, 0, 0 };
	unsigned long	count = 0;
	int		stack[64];
	int		levels[64];
	int		depth = 0;
	int		big_endian;

	if (!active) {
		return;
	}
	active = 0;

	/* the parent of a nested program: the last program of a lower
	   level before it */
	for (p = programs; p; p = p->next) {
		const int	level = p->prog->nested_level;
		while (depth > 0 && levels[depth - 1] >= level) {
			depth--;
		}
		p->parent = level > 0 && depth > 0 ? stack[depth - 1] : 0;
		if (depth < 64) {
			stack[depth] = p->id;
			levels[depth] = level;
			depth++;
		}
	}

	/* every position is known: the "src" records are complete */
	for (p = programs; p; p = p->next) {
		program_record (p);
	}

	fp = fopen (cb_debug_info_file, "w");
	if (!fp) {
		cb_perror (0, "cobc: %s: %s", cb_debug_info_file, cb_get_strerror ());
		return;
	}
#ifdef WORDS_BIGENDIAN
	big_endian = 1;
#else
	big_endian = 0;
#endif
	buffer_printf (&b, "{\"k\":\"cdi\",\"version\":\"%s\"",
		DEBUG_INFO_VERSION);
	buffer_printf (&b, ",\"producer\":\"cobc %s%s.%d\"", PKGVERSION,
		PACKAGE_VERSION, PATCH_LEVEL);
	key_string (&b, "source", main_source);
	if (c_file) {
		key_string (&b, "cfile", c_file);
	}
	buffer_printf (&b, ",\"endian\":\"%s\",\"ptrsize\":%d}\n",
		big_endian ? "big" : "little", (int)sizeof (void *));
	for (s = sources; s; s = s->next) {
		buffer_printf (&b, "{\"k\":\"src\",\"id\":%d", s->id);
		key_string (&b, "path", s->path);
		if (s->id == 1) {
			buffer_lit (&b, ",\"main\":true");
		}
		buffer_lit (&b, "}\n");
		count++;
	}
	fputs (b.text, fp);
	free (b.text);
	for (p = programs; p; p = p->next) {
		write_buffer (fp, &p->head, &count);
		write_buffer (fp, &p->data, &count);
		write_buffer (fp, &p->proc, &count);
	}
	fprintf (fp, "{\"k\":\"end\",\"count\":%lu}\n", count);
	fclose (fp);
	program_ids = NULL;
}
