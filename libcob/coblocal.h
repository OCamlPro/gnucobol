/*
   Copyright (C) 2007-2012, 2014-2026 Free Software Foundation, Inc.
   Written by Roger While, Simon Sobisch, Ron Norman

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


#ifndef COB_LOCAL_H
#define COB_LOCAL_H

#pragma once

/* config inclusion for LSPs with file-only context;
   should otherwise be included up-front */
#ifndef COB_CONFIG_DIR
#include "config.h"
#endif

/* We use this file to define/prototype things that should not be
   exported to user space
*/

#ifdef	HAVE_STRINGS_H
#include <strings.h>
#endif

#ifdef HAVE_ISFINITE
#define ISFINITE isfinite
#elif	defined(_MSC_VER) || defined(__BORLANDC__) || defined(__WATCOMC__)
#include <float.h>
#define	ISFINITE		_finite
#else
#define ISFINITE finite
#endif


#ifdef ENABLE_NLS
#include "../lib/gettext.h"
#define _(s)		gettext(s)
#define N_(s)		gettext_noop(s)
#else
#define _(s)		s
#define N_(s)		s
#endif

#include "common.h"	/* located next to coblocal.h */
#include <stdio.h>

#if	defined(_WIN32) || defined(__CYGWIN__) || defined(COB_NO_VISIBILITY_ATTRIBUTE)
#define COB_HIDDEN	extern
#elif	defined(__GNUC__) && \
	(__GNUC__ > 4 ||  /* note: this check should be moved to configure... */ \
	 (__GNUC__ == 4 && __GNUC_MINOR__ > 2))
/* Also OK for icc which defines __GNUC__ */
#define COB_HIDDEN	extern __attribute__ ((visibility("hidden")))
#elif	defined(__SUNPRO_C) && (__SUNPRO_C >= 0x550)
/* Note - >= 0x590 supports gcc syntax */
#define COB_HIDDEN	extern __hidden
#else
#define COB_HIDDEN	extern
#endif

/* Readable compiler version defines */

#if defined(_MSC_VER)

/*
_MSC_VER == 1400 (Visual Studio 2005, VS8 , MSVC 8) since OS-Version 2000
_MSC_VER == 1500 (Visual Studio 2008, VS9 , MSVC 9) since OS-Version XP / 2003
_MSC_VER == 1600 (Visual Studio 2010, VS10, MSVC10) since OS-Version XP / 2003
_MSC_VER == 1700 (Visual Studio 2012, VS11, MSVC11) since OS-Version 7(XP) / 2008 R2(2003)
_MSC_VER == 1800 (Visual Studio 2013, VS12, MSVC12) since OS-Version 7(XP) / 2008 R2(2003)
_MSC_VER == 1900 (Visual Studio 2015, VS14, MSVC14) since OS-Version 7(XP) / 2008 R2(2003)
_MSC_VER == 1910 (Visual Studio 2017, VS15, MSVC14.1) since OS-Version 7 / 2012 R2
_MSC_VER == 1920 (Visual Studio 2019, VS16, MSVC14.2) since OS-Version 7 / 2012 R2

Note: also defined together with __clang__ in both frontends:
   __llvm__ Clang LLVM frontend for Visual Studio by LLVM Project (via clang-cl.exe [cl build options])
   __c2__   Clang C2 frontend with MS CodeGen (via clang.exe [original clang build options])
*/

#if _MSC_VER >= 1500
#define COB_USE_VC2008_OR_GREATER 1
#else
#define COB_USE_VC2008_OR_GREATER 0
#if _MSC_VER < 1400
#error Support for Visual Studio 2003 and older Visual C++ compilers dropped with GnuCOBOL 2.0
#endif
#endif

#if _MSC_VER >= 1700
#define COB_USE_VC2012_OR_GREATER 1
#else
#define COB_USE_VC2012_OR_GREATER 0
#endif

#if _MSC_VER >= 1800
#define COB_USE_VC2013_OR_GREATER 1
#else
#define COB_USE_VC2013_OR_GREATER 0
#endif

#if _MSC_VER >= 1900
#define COB_USE_VC2015_OR_GREATER 1
#else
#define COB_USE_VC2015_OR_GREATER 0
#endif

#endif /* _MSC_VER */

#ifndef	F_OK
#define	F_OK		0
#endif

#ifndef	X_OK
#define	X_OK		1
#endif

#ifndef	W_OK
#define	W_OK		2
#endif

#ifndef	R_OK
#define	R_OK		4
#endif

/* Stacked field depth */
#define COB_DEPTH_LEVEL		32U

/* GMP decimal default */
#define COB_MPZ_DEF		1024UL

/* GMP floating precision */
#define COB_MPF_PREC		2048UL

/* Complex calculation cutoff value */
/* This MUST be <= COB_MPF_PREC
   and should be a multiple of 8 */
#define COB_MPF_CUTOFF		1024UL


/* Floating-decimal */
#ifdef	WORDS_BIGENDIAN
#define	COB_128_MSW(x)		x[0]
#define	COB_128_LSW(x)		x[1]
#define	COB_MPZ_ENDIAN		1
#else
#define	COB_128_MSW(x)		x[1]
#define	COB_128_LSW(x)		x[0]
#define	COB_MPZ_ENDIAN		-1
#endif

/* Mask for inf/nan */
#define	COB_DEC_SPECIAL		COB_U64_C(0x7800000000000000)
/* Mask for extended */
#define	COB_DEC_EXTEND		COB_U64_C(0x6000000000000000)
/* Mask for sign */
#define	COB_DEC_SIGN		COB_U64_C(0x8000000000000000)

#define	COB_64_IS_SPECIAL(x)	((x & COB_DEC_SPECIAL) == COB_DEC_SPECIAL)
#define	COB_128_IS_SPECIAL(x)	\
	((COB_128_MSW(x) & COB_DEC_SPECIAL) == COB_DEC_SPECIAL)
#define	COB_64_IS_EXTEND(x)	((x & COB_DEC_EXTEND) == COB_DEC_EXTEND)
#define	COB_128_IS_EXTEND(x)	\
	((COB_128_MSW(x) & COB_DEC_EXTEND) == COB_DEC_EXTEND)

/* Exponent 1 - 10 bits after sign bit */
#define	COB_64_EXPO_1		COB_U64_C(0x7FE0000000000000)
/* Significand 1 */
#define	COB_64_SIGF_1		COB_U64_C(0x001FFFFFFFFFFFFF)
/* Exponent 2 - 10 bits after (sign bit + 2) */
#define	COB_64_EXPO_2		COB_U64_C(0x1FF8000000000000)
/* Significand 2 */
#define	COB_64_SIGF_2		COB_U64_C(0x0007FFFFFFFFFFFF)
/* Extended or bit */
#define	COB_64_OR_EXTEND	COB_U64_C(0x0020000000000000)

/* Exponent 1 - 14 bits after sign bit */
#define	COB_128_EXPO_1		COB_U64_C(0x7FFE000000000000)
/* Significand 1 */
#define	COB_128_SIGF_1		COB_U64_C(0x0001FFFFFFFFFFFF)
/* Exponent 2 - 14 bits after (sign bit + 2) */
#define	COB_128_EXPO_2		COB_U64_C(0x1FFF800000000000)
/* Significand 2 */
#define	COB_128_SIGF_2		COB_U64_C(0x00007FFFFFFFFFFF)
/* Extended or bit */
#define	COB_128_OR_EXTEND	COB_U64_C(0x0002000000000000)

/* Field/attribute initializers */
#define COB_FIELD_INIT_F(field,x,y,z)	do { \
	field.size = x; \
	field.data = y; \
	field.attr = z; \
	} ONCE_COB
#define COB_FIELD_INIT(x,y,z)	\
	COB_FIELD_INIT_F(field,x,y,z)

#define COB_ATTR_INIT_A(attr,u,v,x,y,z)	do { \
	attr.type = u; \
	attr.digits = v; \
	attr.scale = x; \
	attr.flags = y; \
	attr.pic = z; \
	} ONCE_COB
#define COB_ATTR_INIT(u,v,x,y,z) \
	COB_ATTR_INIT_A(attr,u,v,x,y,z)

#define COB_PUT_SIGN(f,s)	\
	do { if (COB_FIELD_HAVE_SIGN (f)) cob_real_put_sign (f, s); } ONCE_COB
/* get the sign of a field, which is left unchanged: if its sign byte reads
   differently without the sign, 'sign_pos' is set to that byte and
   'sign_byte' to what must be read instead of it, otherwise 'sign_pos'
   is set to NULL; use the ADJUST variant if the bytes are only read
   with COB_D2I */
#define COB_READ_SIGN(f,sign_pos,sign_byte)	\
	cob_read_sign (f, 0, COB_MODULE_PTR, sign_pos, sign_byte)
#define COB_READ_SIGN_ADJUST(f,sign_pos,sign_byte)	\
	cob_read_sign (f, 1, COB_MODULE_PTR, sign_pos, sign_byte)
/* byte at 'p' of a field read with COB_READ_SIGN */
#define COB_UNSIGNED_BYTE(p,sign_pos,sign_byte)	\
	((p) == (sign_pos) ? (sign_byte) : *(p))

#ifdef	COB_PARAM_CHECK
#define	COB_CHK_PARMS(x,z)	\
	cob_parameter_check (#x, z)
#else
#define	COB_CHK_PARMS(x,z)
#endif

/* byte offset to structure member */
#if !defined(_OFFSET_OF_) && !defined(offsetof)
#define _OFFSET_OF_
#define offsetof(s_name,m_name) (int)(long)&(((s_name*)0))->m_name
#endif

/* Convert between a digit and an integer (e.g., '0' <-> 0) */
#define COB_D2I(x)		((x) & 0x0F)
#define COB_I2D(x)		(char) ('0' + (x))

#define	COB_MODULE_PTR		cobglobptr->cob_current_module
#define	COB_TERM_BUFF		cobglobptr->cob_term_buff
#define	COB_ACCEPT_STATUS	cobglobptr->cob_accept_status
#define	COB_MAX_Y_COORD		cobglobptr->cob_max_y
#define	COB_MAX_X_COORD		cobglobptr->cob_max_x

#define	COB_DISP_TO_STDERR	cobsetptr->cob_disp_to_stderr
#define	COB_BEEP_VALUE		cobsetptr->cob_beep_value
#define	COB_TIMEOUT_SCALE	cobsetptr->cob_timeout_scale
#define	COB_INSERT_MODE		cobsetptr->cob_insert_mode
#define	COB_HIDE_CURSOR		cobsetptr->cob_hide_cursor
#define	COB_EXTENDED_STATUS	cobsetptr->cob_extended_status
#define	COB_MOUSE_FLAGS		cobsetptr->cob_mouse_flags
#define	COB_MOUSE_INTERVAL	cobsetptr->cob_mouse_interval
#define	COB_USE_ESC		cobsetptr->cob_use_esc
#define	COB_STDIN		cobsetptr->cob_stdin
#define	COB_STDOUT		cobsetptr->cob_stdout
#define	COB_STDERR		cobsetptr->cob_stderr
#define	COB_STDERR_OR_DEFAULT	cobsetptr && cobsetptr->cob_stderr ? \
	cobsetptr->cob_stderr : stderr
#define	COB_STDOUT_OR_DEFAULT	cobsetptr && cobsetptr->cob_stdout ? \
	cobsetptr->cob_stdout : stdout

#if defined(COB_TLS)
    /* already defined, for example as static to explicit disable TLS */
#elif defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L && \
      (!defined(__GNUC__) || __GNUC__ >= 5)
    #define COB_TLS	_Thread_local
#elif defined(__GNUC__) && (__GNUC__ >= 4) || defined(__clang__) || \
      defined(__hpux) || defined(_AIX) || defined(__sun)
    #define COB_TLS	static __thread
#elif defined(_WIN32)
    #define COB_TLS	__declspec(thread)
#else
    #define COB_TLS	static	/* fallback definition */
#endif

/* Dynamic linker symbol visibility policy */
enum cob_load_visibility {
	COB_LOAD_VISIBILITY_LOCAL_PREFERRED = 0,
	COB_LOAD_VISIBILITY_GLOBAL = 1,
	COB_LOAD_VISIBILITY_LOCAL_ONLY = 2
};

/* Global settings structure */

typedef struct __cob_settings {
	unsigned int	cob_display_warn;	/* Display warnings */
	unsigned int	cob_env_mangle;		/* Mangle env names */
	unsigned int	cob_debugging_mode;		/* Activate USE ON DEBUGGING procedures */
	unsigned int	cob_line_trace;		/* Activate tracing for routines compiled with trace flag */
	unsigned int	cob_config_cur;		/* Current runtime.cfg file being processed */
	unsigned int	cob_config_num;		/* Number of different runtime.cfg files read */
	char		**cob_config_file;	/* Keep all file names for later reporting */

	char		*cob_trace_filename;	/* File to write TRACE[ALL] information to */
	char		*cob_trace_format;	/* Format of trace line */
	char		*cob_user_name;
	char		*cob_sys_lang;		/* LANG setting from env */
	char		*cob_sys_term;		/* TERM setting from env */
	char		*cob_sys_type;		/* OSTYPE setting from env */
	char		*cob_debug_log;
	char		*cob_date;		/* Date override for testing purposes / UTC hint */
	unsigned int		cob_stacktrace;		/* generate a stack trace on abort */
	struct cob_time	cob_time_constant;		/* prepared time from COB_CURRENT_DATE */
	unsigned int	cob_time_constant_is_calculated;	/* constant contains full date vars */

	/* call.c */
	int	cob_physical_cancel;	/* 0 "= "logical only" (default), 1 "also unload", -1 "never unload" */
	enum cob_load_visibility	cob_load_visibility; /* Dynamic linker symbol visibility policy */
	unsigned int	name_convert;
	char		*cob_preload_str;
	char		*cob_library_path;
	char		*cob_preload_str_set;

	size_t		*resolve_size;	/* Array size of resolve_path*/
	char		*cob_preload_resolved;
	char		*cob_preload_env;

	/* fileio.c */
	unsigned int	cob_unix_lf;		/* Use POSIX LF */
	unsigned int	cob_do_sync;
	unsigned int	cob_ls_uses_cr;		/* Line Sequential uses CR LF */
	unsigned int	cob_ls_fixed;		/* Line Sequential is fixed length */
	unsigned int	cob_ls_validate;	/* Validate data in Line Sequential */
	unsigned int	cob_ls_nulls;		/* NUL insert to Line Sequential */
	unsigned int	cob_ls_split;		/* Split 'too long' record into parts (Default is truncate) */
	unsigned int	cob_varseq_type;
	unsigned int	cob_concat_name;	/* Concatenated sequential input file names */
	unsigned char	cob_concat_sep[4];	/* Concatenated sequential file name separator (+)*/
	char 		*cob_file_path;
	char		*bdb_home;
	size_t		cob_heap_memory;		/* Memory segment for VFILE    */
	size_t		cob_heap_memory_64;		/* Memory segment for VFILE 64 */
	size_t		cob_sort_memory;
	size_t		cob_sort_chunk;

	/* move.c */
	unsigned int	cob_local_edit;

	/* screenio.c */
	unsigned int 	cob_legacy;
	unsigned int	cob_disp_to_stderr;	/* Redirect to stderr */
	unsigned int	cob_beep_value;		/* Bell disposition */
	unsigned int	cob_extended_status;	/* Extended status */
	unsigned int	cob_mouse_flags;	/* Mouse flags to mask to COBOL, values according to ACUCOBOL */
	unsigned int	cob_mouse_interval;		/* time to recognize a click, 0 = click resolution disabled */
	unsigned int	cob_use_esc;		/* Check ESC key */
	unsigned int	cob_timeout_scale;	/* timeout scale */
	unsigned int	cob_insert_mode;	/* insert toggle, 0=off, 1=on */
	unsigned int	cob_hide_cursor;	/* hide cursor, 0=visible, 1=hidden */
	unsigned int	cob_exit_wait;		/* wait on program exit if no ACCEPT came after last DISPLAY */
	const char		*cob_exit_msg;		/* message for cob_exit_wait */

	/* reportio.c */
	unsigned int 	cob_col_just_lrc;	/* Justify data in column LEFT/RIGHT/CENTER */

	/* termio.c */
	char 		*cob_display_print_pipe;		/* DISPLAY UPON PRINTER destination */
	char		*cob_display_print_filename;	/* File name for DISPLAY UPON PRINTER */

	char		*cob_display_punch_filename;	/* File name for DISPLAY UPON SYSPUNCH/SYSPCH */
	FILE		*cob_display_punch_file;	/* possibly external FILE* to write DISPLAY UPON SYSPUNCH information to
											   cob_display_punch_filename is used to open the file
											   on first DISPLAY UPON SYSPCH statement and closed
											   on runtime exit */

	/* common.c */
	char		external_trace_file;	/* use external FILE * for TRACE[ALL] */
	FILE		*cob_trace_file;		/* FILE* to write TRACE[ALL] information to */
	FILE		*cob_display_print_file;	/* external FILE* to write DISPLAY UPON PRINTER information to 
											   if not external cob_display_print_filename is always opened
											   before each DISPLAY UPON PRINTER and closed afterwards */
	FILE		*cob_dump_file;		/* FILE* to write DUMP information to */

	char		*cob_dump_filename;	/* Place to write dump of variables */
	char		*cob_prof_filename;	/* Place to write profiling data */
	int		cob_prof_enable;	/* Whether profiling is enabled */
	int		cob_prof_max_depth;	/* Max stack depth during profiling (255 by default) */
	char		*cob_prof_format;	/* Format of prof CSV line */
	int		cob_dump_width;		/* Max line width for dump */
	unsigned int	cob_signal_regime;		/* signal handler registration strategy
											   not directly used by the runtime instead read directly with getenv
											   because it is required before the initialization of cob_settings
											   captured here extra for runtime information purposes */
	unsigned int	cob_core_on_error;		/* signal handling and possible raise of SIGABRT
											   / creation of coredumps on runtime errors */
	char		*cob_core_filename;	/* filename for coredump creation */

	char 		*cob_stdin_filename;		/* Filename to redirect reads to stdin */
	char		*cob_stdout_filename;		/* Filename to redirect writes to stdout */
	char		*cob_stderr_filename;		/* Filename to redirect writes to stderr */
	char		*cob_stdin_filename_set;	/* Current filename which is replacing stdin */
	char 		*cob_stdout_filename_set;	/* Current filename which is replacing stdout */
	char 		*cob_stderr_filename_set;	/* Current filename which is replacing stderr */
	FILE		*cob_stdin;					/* FILE* to redirect reads to stdin */
	FILE		*cob_stdout; 				/* FILE* to redirect writes to stdout */
	FILE		*cob_stderr; 				/* FILE* to redirect writes to stderr */
} cob_settings;


struct config_enum {
	const char	*match;			/* Alternate word that could be used */
	const char	*value;			/* Internal value for this 'word' */
};

/* Format of table for capturing run-time config information */
struct config_tbl {
	const char	*env_name;		/* Env Var name */
	const char	*conf_name;		/* Name used in run-time config file */
	const char	*default_val;		/* Default value */
	struct config_enum *enums;		/* Table of Alternate values */
	int		env_group;		/* Grouping for display of run-time options */
	int		data_type;		/* Data type */
	int		data_loc;		/* Location within structure */
	int		data_len;		/* Length of referenced field */
	int		config_num;		/* Set by which runtime.cfg file */
	int		set_by;			/* value set by a different keyword */
	long	min_value;		/* Minimum accepted value */
	unsigned long	max_value;		/* Maximum accepted value */
};

#define ENV_NOT		(1 << 1)		/* Negate True/False value setting */
#define ENV_UINT	(1 << 2)		/* an 'unsigned int' */
#define ENV_SINT	(1 << 3)		/* a 'signed int' */
#define ENV_SIZE	(1 << 4)		/* size; number with K - kb, M - mb, G - GB */
#define ENV_BOOL	(1 << 5)		/* int boolean; Yes, True, 1, No, False, 0, ... */
#define ENV_CHAR	(1 << 6)		/* inline 'char[]' field */
#define ENV_STR		(1 << 7)		/* a pointer to a string */
#define ENV_PATH	(1 << 8)		/* a pointer to one or more file system paths [fp1:fp2:fp3] */
#define ENV_ENUM	(1 << 9)		/* Value must in 'enum' list as match */
#define ENV_ENUMVAL	(1 << 10)		/* Value must in 'enum' list as match or value */
#define ENV_FILE 	(1 << 11)		/* a pointer to a directory/file [single path] */

/* reserved for future use ENV_SOMETHING 	(1 << 14) */

#define STS_ENVSET	(1 << 15)		/* value set via Env Var */
#define STS_CNFSET	(1 << 16)		/* value set via config file */
#define STS_ENVCLR	(1 << 17)		/* value removed from Env Var */
#define STS_RESET	(1 << 18)		/* value was reset back to default */
#define STS_FNCSET	(1 << 19)		/* value set via function call */

#define GRP_HIDE	0
#define GRP_CALL	1
#define GRP_FILE	2
#define GRP_SCREEN	3
#define GRP_MISC	4
#define GRP_SYSENV	5
#define GRP_MAX 	6

#define SETPOS(member)	offsetof(cob_settings,member),sizeof(cobsetptr->member),0,0

/* max sizes */

/* Maximum bytes in a single/group field and for OCCURS,
   which doesn't contain UNBOUNDED items,
   along with maximum number of OCCURS;
   TODO: add compiler configuration for limiting this */
#ifndef COB_64_BIT_POINTER
#define	COB_MAX_FIELD_SIZE	268435456
#else
#define	COB_MAX_FIELD_SIZE	2147483646
#endif
#define	COB_MAX_FIELD_SIZE_LINKAGE	(INT_MAX - 1)

/* Maximum bytes in an unbounded table entry
   (IBM: old 999999998, current 999999999) */
#ifndef COB_64_BIT_POINTER
#define	COB_MAX_UNBOUNDED_SIZE	999999999
#else
#define	COB_MAX_UNBOUNDED_SIZE	2147483646
#endif

/* number of digits used when converting from
  internal float to internal decimal */
#define COB_MAX_INTERMEDIATE_FLOATING_SIZE 96

/* Local function prototypes */
COB_HIDDEN void		cob_init_numeric	(cob_global *);
COB_HIDDEN unsigned char	*cob_param_low_byte	(const int, const void *);
COB_HIDDEN void		cob_init_cconv		(cob_global *);
COB_HIDDEN void		cob_init_termio		(cob_global *, cob_settings *);
COB_HIDDEN void		cob_init_fileio		(cob_global *, cob_settings *);
COB_HIDDEN void		cob_settings_fileio (void);
COB_HIDDEN void		cob_settings_termio (void);
COB_HIDDEN char		*cob_get_filename_print	(cob_file *, const int);
COB_HIDDEN char		*cob_setup_filename		(const cob_field *);
COB_HIDDEN void		cob_init_reportio	(cob_global *, cob_settings *);
COB_HIDDEN void		cob_init_call		(cob_global *, cob_settings *, const int);
COB_HIDDEN void		cob_init_intrinsic	(cob_global *);
COB_HIDDEN void		cob_init_strings	(cob_global *);
COB_HIDDEN void		cob_init_move		(cob_global *, cob_settings *);
COB_HIDDEN void		cob_init_prof		(cob_global *, cob_settings *);
COB_HIDDEN void		cob_init_screenio	(cob_global *, cob_settings *);
COB_HIDDEN void		cob_init_mlio		(cob_global * const);

COB_HIDDEN const char *cob_statement_name[STMT_MAX_ENTRY];

COB_HIDDEN void		cob_exit_screen		(void);
COB_HIDDEN void		cob_exit_screen_from_signal	(int);
COB_HIDDEN void		cob_exit_numeric	(void);
COB_HIDDEN void		cob_exit_fileio_msg_only	(void);
COB_HIDDEN void		cob_exit_fileio		(void);
COB_HIDDEN void		cob_exit_reportio	(void);
COB_HIDDEN void		cob_exit_call		(void);
COB_HIDDEN void		cob_exit_intrinsic	(void);
COB_HIDDEN void		cob_exit_strings	(void);
COB_HIDDEN void		cob_exit_mlio		(void);

COB_HIDDEN FILE		*cob_create_tmpfile	(const char *);
COB_HIDDEN int		cob_check_numval_f	(const cob_field *);

COB_HIDDEN int		cob_real_get_sign	(cob_field *, const int);
COB_HIDDEN int		cob_decode_sign	(unsigned char *, const int);
COB_HIDDEN void		cob_real_put_sign	(cob_field *, const int);

#ifndef COB_WITHOUT_DECIMAL
COB_HIDDEN void		cob_decimal_init2	(cob_decimal *, const cob_uli_t);
#ifndef COB_WITHOUT_MPF
COB_HIDDEN void		cob_decimal_set_mpf (cob_decimal *, const mpf_t);
COB_HIDDEN void		cob_decimal_get_mpf (mpf_t, const cob_decimal *);
#endif
#endif
COB_HIDDEN void		cob_decimal_setget_fld	(cob_field *, cob_field *,
						 const int);
COB_HIDDEN void		cob_decimal_move_temp	(cob_field *, cob_field *);
COB_HIDDEN void		cob_move_display_to_packed (cob_field *, cob_field *);
COB_HIDDEN void		cob_move_packed_to_display (cob_field *, cob_field *);

COB_HIDDEN void		cob_display_common	(const cob_field *, FILE *);
COB_HIDDEN void		cob_print_ieeedec	(const cob_field *, FILE *);
COB_HIDDEN void		cob_print_realbin	(const cob_field *, FILE *,
						 const int);

COB_HIDDEN void		cob_screen_set_mode	(const cob_u32_t);
COB_HIDDEN void		cob_settings_screenio	(void);
COB_HIDDEN int		cob_get_last_exception_code	(void);
COB_HIDDEN void		cob_add_exception (const int);
COB_HIDDEN int		cob_check_env_true	(char*);
COB_HIDDEN int		cob_check_env_false	(char*);
COB_HIDDEN const char	*cob_get_last_exception_name	(void);
COB_HIDDEN void		cob_parameter_check	(const char *, const int);
COB_HIDDEN char*        cob_get_strerror (void);

COB_HIDDEN int		cob_cmp_strings (unsigned char*, unsigned char*,
						 size_t, size_t, const unsigned char*);

enum cob_case_modifier {
	CCM_NONE,
	CCM_LOWER,
	CCM_UPPER,
	CCM_LOWER_LOCALE,
	CCM_UPPER_LOCALE
};
COB_HIDDEN unsigned char	cob_toupper (const unsigned char);
COB_HIDDEN unsigned char	cob_tolower (const unsigned char);
COB_HIDDEN int		cob_field_to_string	(const cob_field *, void *,
						 const size_t, const enum cob_case_modifier target_case);

COB_HIDDEN cob_settings *cob_get_settings_ptr	(void);
COB_HIDDEN char	*cob_strndup		(const char *, const size_t);

/* Function called by the runtime at the end of execution to save the
 * profiling information in a file. */
COB_HIDDEN void cob_prof_end (void);

enum cob_datetime_res {
	DTR_DATE,
	DTR_TIME_NO_NANO,
	DTR_FULL
};

/* internal function with specified internal resolution, used in nearly all places 
   where the exported cob_get_current_date_and_time was used before */
COB_EXPIMP struct cob_time cob_get_current_datetime (const enum cob_datetime_res);

/* COB_DEBUG_LOG Macros and routines found in common.c */
#ifdef COB_DEBUG_LOG
COB_HIDDEN int	cob_debug_logit		(int level, char *module);
COB_HIDDEN int	cob_debug_logger	(const char *fmt, ... );
COB_HIDDEN int	cob_debug_dump		(void *mem, int len);
#define DEBUG_TRACE(module, arglist)		cob_debug_logit(3, (char*)module) ? 0 : cob_debug_logger arglist
#define DEBUG_WARN(module, arglist)			cob_debug_logit(2, (char*)module) ? 0 : cob_debug_logger arglist
#define DEBUG_LOG(module, arglist)			cob_debug_logit(0, (char*)module) ? 0 : cob_debug_logger arglist
#define DEBUG_DUMP_TRACE(module, mem, len)	cob_debug_logit(3, (char*)module) ? 0 : cob_debug_dump(mem, len)
#define DEBUG_DUMP_WARN(module, mem, len)	cob_debug_logit(2, (char*)module) ? 0 : cob_debug_dump(mem, len)
#define DEBUG_DUMP(module, mem, len)		cob_debug_logit(0, (char*)module) ? 0 : cob_debug_dump(mem, len)
#define DEBUG_ISON_TRACE(module)			!cob_debug_logit(3, (char*)module)
#define DEBUG_ISON_WARN(module)				!cob_debug_logit(2, (char*)module)
#define DEBUG_ISON(module)					!cob_debug_logit(0, (char*)module)
#else
#define DEBUG_TRACE(module, arglist)
#define DEBUG_WARN(module, arglist)
#define DEBUG_LOG(module, arglist)
#define DEBUG_DUMP_TRACE(module, mem, len)
#define DEBUG_DUMP_WARN(module, mem, len)
#define DEBUG_DUMP(module, mem, len)
/* Note: no definition for DEBUG_ISON_TRACE, DEBUG_ISON_WARN, DEBUG_ISON
         as these parts should be surrounded by #ifdef COB_DEBUG_LOG */
#endif
COB_HIDDEN FILE			*cob_get_dump_file	(void);
COB_HIDDEN int			cob_dump_protected	(void (*) (void *), void *);


#if 0 /* currently not used */
COB_HIDDEN char		*cob_int_to_string		(int, char*);
COB_HIDDEN char		*cob_int_to_formatted_bytestring	(int, char*);
#endif

COB_HIDDEN int		cob_runtime_warning_ss (const char *, const char *);


DECLNORET COB_HIDDEN void	cob_hard_failure (void) COB_A_NORETURN;

/* static inline of smaller helpers */

/* get sign of a field that is only read, see COB_READ_SIGN */
static COB_INLINE COB_A_INLINE int
cob_read_sign (cob_field *f, const int adjust_ebcdic, const cob_module *module,
	       const unsigned char **sign_pos, unsigned char *sign_byte)
{
	*sign_pos = NULL;
	if (!COB_FIELD_HAVE_SIGN (f)) {
		return 0;
	}
	if (COB_FIELD_TYPE (f) == COB_TYPE_NUMERIC_DISPLAY
	 && !COB_FIELD_SIGN_SEPARATE (f)
	 && f->size != 0) {
		const unsigned char	*p = COB_FIELD_SIGN_LEADING (f)
					   ? f->data : f->data + f->size - 1;
		int	sign;
		/* common cases, nothing to remove */
		if ((*p >= '0' && *p <= '9') || *p == ' ') {
			return 1;
		}
#ifndef	COB_EBCDIC_MACHINE
		if (adjust_ebcdic && !module->ebcdic_sign) {
			return ((*p & 0xF0) == 0x70) ? -1 : 1;
		}
#endif
		/* remove the sign from a copy of the sign byte */
		*sign_byte = *p;
		sign = cob_decode_sign (sign_byte, adjust_ebcdic);
		if (*sign_byte != *p) {
			*sign_pos = p;
		}
		return sign;
	}
	/* other cases don't change the field */
	return cob_real_get_sign (f, adjust_ebcdic);
}

static COB_INLINE COB_A_INLINE int
cob_min_int (const int x, const int y)
{
	if (x < y) return x;
	return y;
}

static COB_INLINE COB_A_INLINE int
cob_max_int (const int x, const int y)
{
	if (x > y) return x;
	return y;
}

COB_HIDDEN int		cob_cmps	(const unsigned char *, const unsigned char *,
					 const size_t, const unsigned char *);

COB_HIDDEN FILE *	cob_open_logfile (const char *);
COB_HIDDEN void		cob_flush_if_not_disabled (FILE *, const char *);

/* Whether we are in testsuite mode */
COB_HIDDEN int cob_is_test;

#undef	COB_HIDDEN

#endif	/* COB_LOCAL_H */
