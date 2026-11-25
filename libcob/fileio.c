/*
   Copyright (C) 2002-2012, 2014-2025 Free Software Foundation, Inc.
   Written by Keisuke Nishida, Roger While, Simon Sobisch, Ron Norman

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

#define _LFS64_LARGEFILE		1
#define _LFS64_STDIO			1
#define _FILE_OFFSET_BITS		64
#define _LARGEFILE64_SOURCE		1
#ifdef	_AIX
#define _LARGE_FILES			1
#endif	/* _AIX */
#if defined(__hpux__) && !defined(__LP64__)
#define _APP32_64BIT_OFF_T		1
#endif

#include <stdio.h>
#include <stdlib.h>
#include <stddef.h>
#include <stdarg.h>
#include <string.h>
#include <ctype.h>
#include <errno.h>
#include <time.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <limits.h>

#ifdef	HAVE_UNISTD_H
#include <unistd.h>
#endif

#ifdef	HAVE_FCNTL_H
#include <fcntl.h>
#endif

#ifdef	_WIN32

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <direct.h>
#include <io.h>
#if defined (__WATCOMC__) || defined (__ORANGEC__)
#define	fdcobsync	fsync
#else
#define	fdcobsync	_commit
#endif
#if !defined(__BORLANDC__) && !defined(__WATCOMC__) && !defined(__ORANGEC__)
#define	getcwd		_getcwd
#define	chdir		_chdir
#define	mkdir(path,mode)		_mkdir(path)
#define	rmdir		_rmdir
#define	open		_open
#define	close		_close
#define	unlink		_unlink
#define	fdopen		_fdopen
#ifndef lseek
#define lseek		_lseeki64
#endif
#endif

#ifndef	_O_TEMPORARY
#define	_O_TEMPORARY	0
#endif

#else	/* _WIN32 */

#if	defined(HAVE_FDATASYNC)
#if defined(HAVE_DECL_FDATASYNC) && HAVE_DECL_FDATASYNC == 0
/* function available and working, declaration missing on MacOS... */
int fdatasync(int fd);
#endif
#define	fdcobsync	fdatasync
#else
#define	fdcobsync	fsync
#endif

#ifndef	O_BINARY
#define	O_BINARY	0
#endif
#ifndef	O_TEXT
#define	O_TEXT		0
#endif

#endif	/* _WIN32 */

#if defined (COB_EXPERIMENTAL) && defined (HAVE_LOCALE_H)
#include <locale.h>
#endif

#if !defined (EDEADLK) && defined (EDEADLOCK)
#define EDEADLK EDEADLOCK
#endif

#ifdef	WITH_DB

#include <db.h>

#elif	defined(WITH_CISAM) || defined(WITH_DISAM) || defined(WITH_VBISAM)

#define	WITH_ANY_ISAM
#include <signal.h>

#define	COB_WITH_STATUS_02

#ifdef	WITH_CISAM
#include <isam.h>
#define	isfullclose(x)	isclose (x)
#define ISRECNUM isrecnum
#define ISERRNO  iserrno
#define ISRECLEN isreclen
#endif

#ifdef	WITH_DISAM
#ifndef DISAM_NO_ISCONFIG
#include <isconfig.h>
#ifndef ISCOBOL_STATS
#undef	COB_WITH_STATUS_02
#endif
#endif
#include <disam.h>
#define	isfullclose(x)	isclose (x)
#define ISRECNUM isrecnum
#define ISERRNO  iserrno
#define ISRECLEN isreclen
#endif

#ifdef	WITH_VBISAM
#include <vbisam.h>
/* VB-ISAM does not set dup key status */
#undef	COB_WITH_STATUS_02
#if defined(VB_RTD)
/* Since VBISAM 2.1.1: access to isrecnum iserrno etc is no longer global */
static	vb_rtd_t *vbisam_rtd = NULL;

#define ISRECNUM vbisam_rtd->isrecnum
#define ISERRNO  vbisam_rtd->iserrno
#define ISRECLEN vbisam_rtd->isreclen
#else
#define ISRECNUM isrecnum
#define ISERRNO  iserrno
#define ISRECLEN isreclen
#endif
#endif

#endif

/* include internal and external libcob definitions, forcing exports */
#define	COB_LIB_EXPIMP
#include "coblocal.h"

/*  heap definitions  */


/* heap error codes	*/

#define MAX_HEAPS_EXCEEDED				41
#define INSUFFICIENT_MEMORY				42
#define ERROR_OUT_OF_DATA_RANGE			44	/* Note: we may drop this as it isn't compatible to MF/Fuji */
#define HEAP_OUT_BOUNDS					45

/* note that the _SEG_HDR structure is actually just the header of the segment,
   the segment data is located after the header, is addressed via a void pointer */

   #define EYE_BALL_SIZE					8

   typedef struct _SEG_HDR
   {
	   #ifdef _DEBUG
	   char				eye_ball[EYE_BALL_SIZE];
	   #endif
	   struct _SEG_HDR		*ptr_prev_seg;
		struct _SEG_HDR		*ptr_next_seg;
		cob_u32_t			seg_data_size;
		cob_u64_t			seg_data_rel_start;
		cob_u64_t			seg_data_rel_end;
	}SEG_HDR,		*PSEG_HDR;

	typedef struct _HEAP_ENTRY
	{
		#ifdef _DEBUG
		char				eye_ball[EYE_BALL_SIZE];
		#endif
		unsigned int	alloc_size;
		cob_u16_t		heap_id;
		PSEG_HDR		ptr_seg_first;
		PSEG_HDR		ptr_seg_last;
		cob_u32_t		seg_count;
		cob_u64_t		total_alloc;
		cob_u64_t		total_data_alloc;
	}HEAP_ENTRY,	*PHEAP_ENTRY;

	/* TODO: make heap_array dynamic */
	#define MAX_HEAP		512
	/* list of available heaps for VFILE routines,
	   note that these are explicit not thread-local
	   but static over all threads */
	static HEAP_ENTRY		heap_array[MAX_HEAP] = {{ 0 }};

	#ifdef	WITH_ANY_ISAM

	/* Isam File handler packet */

	struct indexfile {
		char		*filename;	/* ISAM data file name */
		char		*savekey;	/* Area to save last primary key read */
	char		*recwrk;	/* Record work/save area */
	size_t		nkeys;		/* Actual keys in file */
	int		isfd;		/* ISAM file number */
	long		recnum;		/* Last record number read */
	long		saverecnum;	/* isrecnum of next record to process */
	int		saveerrno;	/* savefileposition errno */
	int		lmode;		/* File lock mode for 'isread' */
	int		startcond;	/* Previous 'start' condition value */
	int		readdir;	/* Read direction: ISPREV or ISNEXT */
	int		lenkey;		/* Length of savekey area */
	int		eofpending;	/* End of file pending */
	int		readdone;	/* A 'read' has been successfully done */
	int		startiscur;	/* The 'start' record is current */
	int		wrkhasrec;	/* 'recwrk' holds the next|prev record */
	int		partial_key_length;	/* new field for partial key on START verb */
	struct keydesc	key[1];		/* Table of key information */
					/* keydesc is defined in (d|c|vb)isam.h */
};

/* Return total length of the key */
static int
indexed_keylen (const struct keydesc *key)
{
	int totlen, part;
	totlen = 0;
	for (part = 0; part < key->k_nparts; part++) {
		totlen += key->k_part[part].kp_leng;
	}
	return totlen;
}

/* Save key for given index into 'savekey'
   Return total length of the key */
static int
indexed_savekey (struct indexfile *fh, unsigned char *data, int idx)
{
	const struct keydesc *key = &fh->key[idx];
	int totlen = 0;
	int part;
	if (data == NULL) {
		data = (unsigned char*)fh->recwrk;
	}
	for (part = 0; part < key->k_nparts; part++) {
		const struct keypart *k_part = &key->k_part[part];
		memcpy (fh->savekey + totlen, data + k_part->kp_start, k_part->kp_leng);
		totlen += k_part->kp_leng;
	}
	return totlen;
}

/* Copy key for given index from 'savekey' back to recwrk
   Return total length of the key */
static int
indexed_restorekey (struct indexfile *fh, unsigned char *data, int idx)
{
	const struct keydesc *key = &fh->key[idx];
	int totlen, part;
	totlen = 0;
	if (data == NULL) {
		data = (unsigned char*)fh->recwrk;
	}
	for (part = 0; part < key->k_nparts; part++) {
		const struct keypart *k_part = &key->k_part[part];
		memcpy (data + k_part->kp_start, fh->savekey + totlen, k_part->kp_leng);
		totlen += k_part->kp_leng;
	}
	return totlen;
}

/* Compare key for given index 'savekey' to recwrk
   Return compare status */
static int
indexed_cmpkey (struct indexfile *fh, unsigned char *data, int idx, int partlen)
{
	const struct keydesc *key = &fh->key[idx];
	int sts, part, totlen;
	totlen = sts = 0;
	if (partlen <= 0) {
		partlen = indexed_keylen (key);
	}
	for (part = 0; part < key->k_nparts && partlen > 0; part++) {
		const struct keypart *k_part = &key->k_part[part];
		const int cl = partlen > k_part->kp_leng ? k_part->kp_leng : partlen;
		sts = memcmp (data + k_part->kp_start, fh->savekey + totlen, cl);
		if (sts != 0) {
			return sts;
		}
		totlen += k_part->kp_leng;
		partlen -= k_part->kp_leng;
	}
	return sts;
}

/* Build 'keydesc' from 'cob_file_key'
   Return total length of the key */
static int
indexed_keydesc (cob_file *f, struct keydesc *kd, cob_file_key *key)
{
	int	keylen, part;
	memset (kd,0,sizeof (struct keydesc));
	kd->k_flags = key->tf_duplicates ? ISDUPS : ISNODUPS;
	if (key->count_components < 1) {
		/* backward compatibility for not generated components (pre 3.0) */
		kd->k_nparts = 1;
		kd->k_start = key->offset;
		kd->k_leng = key->field->size;
		kd->k_type = CHARTYPE;
		if (key->tf_suppress) {
#ifdef NULLKEY
			kd->k_flags |= NULLKEY;
			kd->k_type = CHARTYPE | (key->char_suppress << 8);
#else
#if 0	/* TODO: SUPPRESS string not merged yet */
			f->flag_write_chk_dups = 1;
#endif
			kd->k_flags = ISDUPS;
#endif
		}
		keylen = kd->k_leng;
	} else {
		/* multi- and single field key as component */
		/* LCOV_EXCL_START */
		if (key->count_components > COB_MAX_KEYCOMP) {
			/* not translated as this is safety guard unlikely to be ever triggered */
			cob_runtime_warning ("module specifies %d key components, "
				"this runtime ignores all parts greater than %d",
				key->count_components, COB_MAX_KEYCOMP);
			key->count_components = COB_MAX_KEYCOMP;
		}
		/* LCOV_EXCL_STOP */
		keylen = 0;
		for (part = 0; part < key->count_components; part++) {
			struct keypart *k_part = &kd->k_part[part];
			k_part->kp_start = key->component[part]->data - f->record->data;
			k_part->kp_leng = key->component[part]->size;
			keylen += k_part->kp_leng;
			k_part->kp_type = CHARTYPE;
			if (key->tf_suppress) {
#ifdef NULLKEY
				kd->k_flags |= NULLKEY;
				k_part->kp_type = CHARTYPE | (key->char_suppress << 8);
#else
#if 0	/* TODO: SUPPRESS string not merged yet */
				f->flag_write_chk_dups = 1;
#endif
				kd->k_flags = ISDUPS;
#endif
			}
		}
		kd->k_nparts = part;
	}
#if defined(WITH_DISAM) || defined(WITH_VBISAM)
	kd->k_len = keylen;		/* Total length of this key */
#endif
	return keylen;
}

/* Compare 'keydesc' to 'keydesc'
   Return 0 if equal, else 1 */
static int
indexed_keycmp (struct keydesc *k1, struct keydesc *k2)
{
	int	part;
	if (k1->k_flags  != k2->k_flags
	 || k1->k_nparts != k2->k_nparts) {
		return 1;
	}
	for (part = 0; part < k1->k_nparts; part++) {
		const struct keypart *k_part1 = &k1->k_part[part];
		const struct keypart *k_part2 = &k2->k_part[part];
		if (k_part1->kp_start != k_part2->kp_start
		 || k_part1->kp_leng  != k_part2->kp_leng
		 || k_part1->kp_type  != k_part2->kp_type) {
			return 1;
		}
	}
	return 0;
}

#endif

/* Return index number for given key and set length attributes */
static int
cob_findkey_attr (cob_file *f, cob_field *kf, int *fullkeylen, int *partlen)
{
	int 	k,part;
	*fullkeylen = *partlen = 0;

	for (k = 0; k < f->nkeys; ++k) {
		cob_field *key = f->keys[k].field;
		if (key
		 && key->data == kf->data
		 && f->keys[k].count_components <= 1) {
			*fullkeylen = key->size;
			*partlen = kf->size;
			return k;
		}
	}
	for (k = 0; k < f->nkeys; ++k) {
		if (f->keys[k].count_components > 1) {
			cob_field *key = f->keys[k].field;
			if ((key
			  && key->data == kf->data
			  && key->size == kf->size)
			 || (f->keys[k].component[0]->data == kf->data)) {
				for (part = 0; part < f->keys[k].count_components; part++) {
					*fullkeylen += f->keys[k].component[part]->size;
				}
				if (key
				 && key->data == kf->data) {
					*partlen = key->size;
				} else {
					*partlen = *fullkeylen;
				}
				return k;
			}
		}
	}
	return -1;
}

/* Define some characters for checking LINE SEQUENTIAL data content */
#define COB_CHAR_CR	'\r'
#define COB_CHAR_FF	'\f'
#define COB_CHAR_LF	'\n'
#define COB_CHAR_SPC	' '
#define COB_CHAR_TAB	'\t'
#ifdef COB_EBCDIC_MACHINE
#define COB_CHAR_BS	0x16
#define COB_CHAR_ESC	0x27
#define COB_CHAR_SI	0x0F
#else
#define COB_CHAR_BS	0x08
#define COB_CHAR_ESC	0x1B
#define COB_CHAR_SI	0x0F
#endif

struct file_list {
	struct file_list	*next;
	cob_file		*file;
};

#ifdef	WORDS_BIGENDIAN
#define	COB_MAYSWAP_16(x)	((unsigned short)(x))
#define	COB_MAYSWAP_32(x)	((unsigned int)(x))
#else
#define	COB_MAYSWAP_16(x)	(COB_BSWAP_16((unsigned short)(x)))
#define	COB_MAYSWAP_32(x)	(COB_BSWAP_32((unsigned int)(x)))
#endif

/* SORT definitions */

#define COBSORTEND		1
#define COBSORTABORT		2
#define COBSORTFILEERR		3
#define COBSORTNOTOPEN		4


/* Sort item */
struct cobitem {
	struct cobitem		*next;
	unsigned char		end_of_block;
	unsigned char		block_byte;
	unsigned char		unique[sizeof (size_t)];
	unsigned char		item[1];
};
/* note: "unique" is actually a size_t, but we fread
   this together with the item data, so we memcpy
   this unaligned data where we need it */

/* Sort memory chunk */
struct sort_mem_struct {
	struct sort_mem_struct	*next;
	unsigned char		*mem_ptr;
};

/* Sort queue structure */
struct queue_struct {
	struct cobitem		*first;
	struct cobitem		*last;
	size_t			count;
};

/* Sort temporary file structure */
struct file_struct {
	FILE			*fp;
	size_t			count;	/* Count of blocks in temporary files */
};

/* Sort base structure */
struct cobsort {
	void			*pointer;
	struct cobitem		*empty;
	void			*sort_return;
	cob_field		*fnstatus;
	struct sort_mem_struct	*mem_base;
	size_t			unique;
	size_t			size;
	size_t			alloc_size;
	size_t			mem_size;
	size_t			mem_used;
	size_t			mem_total;
	size_t			chunk_size;
	size_t			r_size;
	size_t			w_size;
	size_t			switch_to_file;
	unsigned int		retrieving;
	unsigned int		files_used;
	int			destination_file;
	int			retrieval_queue;
	struct queue_struct	queue[4];
	struct file_struct	file[4];
	int			flag_merge;
};

/* End SORT definitions */


/* Local variables */

static cob_global	*cobglobptr = NULL;
static cob_settings	*cobsetptr = NULL;

static unsigned int	eop_status = 0;
static unsigned int	check_eop_status = 0;
static int		cob_vsq_len = 0;

static struct file_list	*file_cache = NULL;

static char		*file_open_env = NULL;
static char		*file_open_name = NULL;
static char		*file_open_buff = NULL;

static char		*runtime_buffer = NULL;

static const int	status_exception[] = {
	0,				/* 0x */
	COB_EC_I_O_AT_END,		/* 1x */
	COB_EC_I_O_INVALID_KEY,		/* 2x */
	COB_EC_I_O_PERMANENT_ERROR,	/* 3x */
	COB_EC_I_O_LOGIC_ERROR,		/* 4x */
	COB_EC_I_O_RECORD_OPERATION,	/* 5x */
	COB_EC_I_O_FILE_SHARING,	/* 6x */
	COB_EC_I_O_RECORD_CONTENT,	/* 7x, currently unused */
	COB_EC_I_O,			/* Unused */
	COB_EC_I_O_IMP			/* 9x */
};

static const char	* const prefix[] = { "DD_", "dd_", "" };
#define NUM_PREFIX	sizeof (prefix) / sizeof (char *)

static int dummy_delete		(cob_file *);
#if 0	/* not needed any more */
static int dummy_rnxt_rewrite	(cob_file *, const int);
#endif
static int dummy_read		(cob_file *, cob_field *, const int);
static int dummy_start		(cob_file *, const int, cob_field *);

static int cob_file_open	(cob_file *, char *, const enum cob_open_mode, const int);
static int cob_file_close	(cob_file *, const enum cob_close_mode);
static int cob_savekey (cob_file *f, int idx, unsigned char *data);
static int cob_file_write_opt	(cob_file *, const int);

static int sequential_read	(cob_file *, const int);
static int set_sequential_variable_length (cob_file *);
static int sequential_write	(cob_file *, const int);
static int sequential_rewrite	(cob_file *, const int);
static int lineseq_read		(cob_file *, const int);
static int lineseq_write	(cob_file *, const int);
static int lineseq_rewrite	(cob_file *, const int);
static int relative_start	(cob_file *, const int, cob_field *);
static int relative_read	(cob_file *, cob_field *, const int);
static int relative_read_next	(cob_file *, const int);
static int relative_write	(cob_file *, const int);
static int relative_rewrite	(cob_file *, const int);
static int relative_delete	(cob_file *);

static int indexed_open		(cob_file *, char *, const enum cob_open_mode, const int);
static int indexed_close	(cob_file *, const enum cob_close_mode);
static int indexed_open_internal	(cob_file *, char *, const enum cob_open_mode, const int);
static int indexed_close_internal	(cob_file *, const enum cob_close_mode);
static int indexed_start	(cob_file *, const int, cob_field *);
static int indexed_read		(cob_file *, cob_field *, const int);
static int indexed_read_next	(cob_file *, const int);
static int indexed_write	(cob_file *, const int);
static int indexed_delete	(cob_file *);
static int indexed_rewrite	(cob_file *, const int);

/* File I/O function pointer structure (left here as it needs to be "external" for GC 4.x) */
struct cob_fileio_funcs {
	int	(*open)		(cob_file *, char *, const enum cob_open_mode, const int);
	int	(*close)	(cob_file *, const enum cob_close_mode);
	int	(*start)	(cob_file *, const int, cob_field *);
	int	(*read)		(cob_file *, cob_field *, const int);
	int	(*read_next)	(cob_file *, const int);
	int	(*write)	(cob_file *, const int);
	int	(*rewrite)	(cob_file *, const int);
	int	(*fdelete)	(cob_file *);
};

static const struct cob_fileio_funcs indexed_funcs = {
	indexed_open,
	indexed_close,
	indexed_start,
	indexed_read,
	indexed_read_next,
	indexed_write,
	indexed_rewrite,
	indexed_delete
};

static const struct cob_fileio_funcs sequential_funcs = {
	cob_file_open,
	cob_file_close,
	dummy_start,
	dummy_read,
	sequential_read,
	sequential_write,
	sequential_rewrite,
	dummy_delete
};

static const struct cob_fileio_funcs lineseq_funcs = {
	cob_file_open,
	cob_file_close,
	dummy_start,
	dummy_read,
	lineseq_read,
	lineseq_write,
	lineseq_rewrite,
	dummy_delete
};

static const struct cob_fileio_funcs relative_funcs = {
	cob_file_open,
	cob_file_close,
	relative_start,
	relative_read,
	relative_read_next,
	relative_write,
	relative_rewrite,
	relative_delete
};

static const struct cob_fileio_funcs	*fileio_funcs[COB_ORG_MAX] = {
	&sequential_funcs,
	&lineseq_funcs,
	&relative_funcs,
	&indexed_funcs,
	NULL
};

#if	defined(WITH_INDEX_EXTFH) || defined(WITH_SEQRA_EXTFH)
extern void	extfh_cob_init_fileio	(const struct cob_fileio_funcs *,
					const struct cob_fileio_funcs *,
					const struct cob_fileio_funcs *,
					int (*)(cob_file *, const int));
extern void	extfh_cob_exit_fileio	(void);
#endif

#ifdef	WITH_INDEX_EXTFH
extern void extfh_indexed_unlock	(cob_file *);
extern int extfh_indexed_locate		(cob_file *, char *);
extern int extfh_indexed_open		(cob_file *, char *, const int, const int);
extern int extfh_indexed_close		(cob_file *, const int);
extern int extfh_indexed_start		(cob_file *, const int, cob_field *);
extern int extfh_indexed_read		(cob_file *, cob_field *, const int);
extern int extfh_indexed_read_next	(cob_file *, const int);
extern int extfh_indexed_write		(cob_file *, const int);
extern int extfh_indexed_delete		(cob_file *);
extern int extfh_indexed_rewrite	(cob_file *, const int);
#endif

#ifdef	WITH_SEQRA_EXTFH
extern void extfh_seqra_unlock		(cob_file *);
extern int extfh_seqra_locate		(cob_file *, char *);
extern int extfh_cob_file_open		(cob_file *, char *, const int, const int);
extern int extfh_cob_file_close		(cob_file *, const int);
extern int extfh_sequential_read	(cob_file *, const int);
extern int extfh_sequential_write	(cob_file *, const int);
extern int extfh_sequential_rewrite	(cob_file *, const int);
extern int extfh_relative_start		(cob_file *, const int, cob_field *);
extern int extfh_relative_read		(cob_file *, cob_field *, const int);
extern int extfh_relative_read_next	(cob_file *, const int);
extern int extfh_relative_write		(cob_file *, const int);
extern int extfh_relative_rewrite	(cob_file *, const int);
extern int extfh_relative_delete	(cob_file *);
#endif

static void		cob_file_fcd_sync	(cob_file *);
static void		cob_fcd_file_sync	(cob_file *, char *);
static void		free_extfh_fcd (void);

#ifdef	WITH_DB

static DB_ENV		*bdb_env = NULL;
static char		*bdb_buff = NULL;
static const char	**bdb_data_dir = NULL;
static void		*record_lock_object = NULL;
static size_t		rlo_size = 0;
static unsigned int	bdb_lock_id = 0;

#define DB_PUT(db,key,data,flags)	db->put (db, NULL, key, data, flags)
#define DB_GET(db,key,data,flags)	db->get (db, NULL, key, data, flags)
#if (DB_VERSION_MAJOR > 4) || ((DB_VERSION_MAJOR == 4) && (DB_VERSION_MINOR > 6))
#define DB_SEQ(db,key,data,flags)	db->get (db, key, data, flags)
#define DB_CPUT(db,key,data,flags)	db->put (db, key, data, flags)
#define DB_CDEL(db,flags)	db->del (db, flags)
#else
#define DB_SEQ(db,key,data,flags)	db->c_get (db, key, data, flags)
#define DB_CPUT(db,key,data,flags)	db->c_put (db, key, data, flags)
#define DB_CDEL(db,flags)	db->c_del (db, flags)
#endif
#define DB_DEL(db,key,flags)	db->del (db, NULL, key, flags)
#define DB_CLOSE(db)		db->close (db, 0)
#define DB_SYNC(db)		db->sync (db, 0)
#define	cob_dbtsize_t		u_int32_t

#if	defined(WORDS_BIGENDIAN)
/* Big Endian then leave 'int' alone */
#define	COB_DUPSWAP(x)		((unsigned int)(x))

#elif	defined(COB_BDB_BAD_DUPNO) || 1 /* FIXME: may be added to a file specific flag */
/* Want to retain incorrect storing of Little Endian value backwards */
#define	COB_DUPSWAP(x)		((unsigned int)(x))

#else
/* Little Endian so swap byte around to have dupno value stored in bigendian sequence */
#define	COB_DUPSWAP(x)		(COB_BSWAP_32((unsigned int)(x)))
#endif

#define DBT_SET(key,fld)			\
	key.data = fld->data;			\
	key.size = (cob_dbtsize_t) fld->size

#if 0 /* while the fields are part of DBT since 4.1, and were made part of the
         public API with 6.0 (DB_VERSION_FAMILY 12) this field is not always
         copied when passed to custom compare functions, see bug 1032 */
#define DBT_SET_APP_DATA(key,data)	((key)->app_data = (data))
#define DBT_GET_APP_DATA(key)		((key)->app_data)
#else
/* Used to save the collating sequence function */
COB_TLS void		*bdb_app_data = NULL;
#define DBT_SET_APP_DATA(key,data)	((void)(key), bdb_app_data = (data))
#define DBT_GET_APP_DATA(key)		((void)(key), bdb_app_data)
#endif

struct indexed_file {
	DB		**db;		/* Database handlers */
	DBC		**cursor;
	char		*filename;	/* Needed for record locks */
	unsigned char	*last_key;	/* The last key written */
	unsigned char	*temp_key;	/* Used for temporary storage */
	unsigned char	**last_readkey;	/* The last key read */
	unsigned int	*last_dupno;	/* The last number of duplicates read */
	int		*rewrite_sec_key;
	int		maxkeylen;
	int		primekeylen;
	unsigned char	*savekey;	/* Work area for saving key value */
	unsigned char	*suppkey;	/* Work area for saving key value */
	unsigned char	*saverec;	/* For saving copy of record */
	int			key_index;
	unsigned int	bdb_lock_id;
	int		write_cursor_open;
	int		record_locked;
	int		filenamelen;
	int		file_lock_set;
	DBT		key;
	DBT		data;
	DB_LOCK		bdb_file_lock;
	DB_LOCK		bdb_record_lock;
};

/* collation aware key comparision,
   currently only used for BDB, likely used in general later */
static int
indexed_key_compare (const unsigned char *k1, const unsigned char *k2,
		     size_t sz, const unsigned char *col)
{
	if (col) {
		return cob_cmps (k1, k2, sz, col);
	}
	return memcmp (k1, k2, sz);
}

/* Return total length of the key */
static int
bdb_keylen (cob_file *f, int idx)
{
	int totlen, part;
	cob_file_key key;

	if (idx < 0 || idx > f->nkeys) {
		return -1;
	}
	key = f->keys[idx];
	if (key.count_components > 0) {
		totlen = 0;
		for (part = 0; part < key.count_components; part++) {
			totlen += key.component[part]->size;
		}
		return totlen;
	}
	return key.field->size;
}

/* Save key for given index from 'record' into 'keyarea',
   returns total length of the key */
static int
bdb_savekey (cob_file *f, unsigned char *keyarea, unsigned char *record, int idx)
{
	int totlen, part;

	if (f->keys[idx].count_components > 0) {
		totlen = 0;
		for (part = 0; part < f->keys[idx].count_components; part++) {
			memcpy (keyarea + totlen,
				record + (f->keys[idx].component[part]->data - f->record->data),
				f->keys[idx].component[part]->size);
			totlen += f->keys[idx].component[part]->size;
		}
		return totlen;
	}
	memcpy (keyarea, record + f->keys[idx].offset, f->keys[idx].field->size);
	return (int)f->keys[idx].field->size;
}

static COB_INLINE void
bdb_setkeycol (cob_file *f, int idx)
{
	struct indexed_file	*p = f->file;
	DBT_SET_APP_DATA(&p->key, (void *)f->keys[idx].collating_sequence);
}

static void
bdb_setkey (cob_file *f, int idx)
{
	struct indexed_file	*p = f->file;
	int	len;

	len = bdb_savekey (f, p->savekey, f->record->data, idx);
	p->key.data = p->savekey;
	p->key.size = (cob_dbtsize_t) len;
	bdb_setkeycol (f, idx);
}

/* Compare key for given index 'keyarea' to 'record'.
   returns compare status */
static int
bdb_cmpkey (cob_file *f, unsigned char *keyarea, unsigned char *record, int idx, int partlen)
{
	int sts, part, totlen;
	size_t	cl;

	if (partlen <= 0) {
		partlen = bdb_keylen(f, idx);
		/* LCOV_EXCL_START */
		if (partlen <= 0) {
			cob_runtime_error (_("invalid internal call of %s"), "bdb_cmpkey");
			cob_hard_failure_internal ("libcob");
		}
		/* LCOV_EXCL_STOP */
	}
	if (f->keys[idx].count_components > 0) {
		totlen = 0;
		for (part = 0; part < f->keys[idx].count_components && partlen > 0; part++) {
			cl = partlen > f->keys[idx].component[part]->size ? f->keys[idx].component[part]->size : partlen;
			sts = memcmp (keyarea + totlen,
					record + (f->keys[idx].component[part]->data - f->record->data),
					cl);
			if (sts != 0) {
				return sts;
			}
			totlen += f->keys[idx].component[part]->size;
			partlen -= f->keys[idx].component[part]->size;
		}
		return 0;
	}
	cl = partlen > f->keys[idx].field->size ? f->keys[idx].field->size : partlen;
	return memcmp (keyarea, record  + f->keys[idx].offset, cl);
}

/* Is given key data all SUPPRESS char,
   returns 1 if key has all SUPPRESS char */
static int
bdb_suppresskey (cob_file *f, int idx)
{
	unsigned char ch_sprs;
	int 	i,len;
	struct indexed_file	*p = f->file;

	if (!f->keys[idx].tf_suppress) {
		return 0;
	}
	ch_sprs = f->keys[idx].char_suppress & 0xFF;
	len = bdb_savekey(f, p->suppkey, f->record->data, idx);
	for (i = 0; i < len; i++) {
		if (p->suppkey[i] != ch_sprs)
			return 0;
	}
	return 1;
}

/* Open the 'write cursor' if needed and return 0 is already open */
static int
bdb_open_cursor (cob_file *f, int for_write)
{
	struct indexed_file *p = f->file;
	int		flags;

	if (p->write_cursor_open) {
		return 0;		/* It is already open */
	}
	if (bdb_env && for_write) {
		flags = DB_WRITECURSOR;
	} else {
		flags = 0;
	}
	p->db[0]->cursor (p->db[0], NULL, &p->cursor[0], flags);
	p->write_cursor_open = 1;
	return 1;
}

/* Close the 'write cursor' if needed and return 0 is already closed */
static int
bdb_close_cursor (cob_file *f)
{
	struct indexed_file *p = f->file;

	p->write_cursor_open = 0;
	if (p->cursor[0] == NULL) {
		return 0;		/* It is already closed */
	}
#if (DB_VERSION_MAJOR > 4) || ((DB_VERSION_MAJOR == 4) && (DB_VERSION_MINOR > 6))
	p->cursor[0]->close (p->cursor[0]);
#else
	p->cursor[0]->c_close (p->cursor[0]);
#endif
	p->cursor[0] = NULL;
	return 1;
}

/* Close the 'cursor' on a specific index */
static int
bdb_close_index (cob_file *f, int index)
{
	struct indexed_file *p = f->file;

	if (p->cursor[index] == NULL) {
		return 0;		/* It is already closed */
	}
#if (DB_VERSION_MAJOR > 4) || ((DB_VERSION_MAJOR == 4) && (DB_VERSION_MINOR > 6))
	p->cursor[index]->close (p->cursor[index]);
#else
	p->cursor[index]->c_close (p->cursor[index]);
#endif
	p->cursor[index] = NULL;
	return 1;
}

static int
bdb_bt_compare (DB *db, const DBT *k1, const DBT *k2
#if DB_VERSION_MAJOR >= 6 /* ABI break in DB_VERSION_FAMILY 12 ... */
		, size_t *locp
#endif
)
{
	const unsigned char *col = (unsigned char *)DBT_GET_APP_DATA (k1);
	COB_UNUSED (db);
#if DB_VERSION_MAJOR >= 6
	locp = NULL;	/* docs: must be set to NULL or corruption can occur ... */
#endif
#ifdef USE_BDB_KEYDIFF /* flag passed with CPPFLAGS */
	return cob_cmp_strings (k1->data, k2->data, (size_t)k1->size, (size_t)k2->size, col);
#else
	/* LCOV_EXCL_START */
	if (col == NULL) {
		cob_runtime_error ("bdb_bt_compare was set but no collating sequence was stored in DBT");
		cob_hard_failure ();
	}
	if (k1->size != k2->size) {
		cob_runtime_error ("bdb_bt_compare was given keys of different length");
		cob_hard_failure ();
	}
	/* LCOV_EXCL_STOP */
	return indexed_key_compare (k1->data, k2->data, k2->size, col);
#endif /* USE_BDB_KEYDIFF */
}

#endif	/* WITH_DB */


/* Local functions */

static int
dummy_delete (cob_file *f)
{
	COB_UNUSED (f);

	return COB_STATUS_91_NOT_AVAILABLE;
}

#if 0	/* not needed any more */
static int
dummy_rnxt_rewrite (cob_file *f, const int opt)
{
	COB_UNUSED (f);
	COB_UNUSED (opt);

	return COB_STATUS_91_NOT_AVAILABLE;
}
#endif

static int
dummy_read (cob_file *f, cob_field *key, const int read_opts)
{
	COB_UNUSED (f);
	COB_UNUSED (key);
	COB_UNUSED (read_opts);

	return COB_STATUS_91_NOT_AVAILABLE;
}

static int
dummy_start (cob_file *f, const int cond, cob_field *key)
{
	COB_UNUSED (f);
	COB_UNUSED (cond);
	COB_UNUSED (key);

	return COB_STATUS_91_NOT_AVAILABLE;
}

/* Check for DD_xx, dd_xx, xx environment variables for a filename
   or a part specified with 'src';
   returns either the value or NULL if not found in the environment
   Note: MF only checks for xx if the variable started with a $,
	 ACUCOBOL only checks for xx in general ... */
static char *
cob_chk_file_env (const char *src)
{
	char		*p;
	char		*q;
	char		*s;
	size_t		i;

	/* GC-sanity rule: no environment handling if src starts with period */
	if (*src == '.') {
		return NULL;
	}

	/* no mapping if filename begins with a slash [externally checked], hyphen or digits
	   (taken from "Programmer's Guide to File Handling, Chapter 2: File Naming") */
	switch (*file_open_name) {
	case '-':
	case '0':
	case '1':
	case '2':
	case '3':
	case '4':
	case '5':
	case '6':
	case '7':
	case '8':
	case '9':
		return NULL;
	default:
		break;
	}

	q = cob_strdup (src);
	s = q;

	if (unlikely (cobsetptr->cob_env_mangle)) {
		for (i = 0; i < strlen (s); ++i) {
			if (!isalnum ((int)s[i])) {
				s[i] = '_';
			}
		}
	} else {
		for (i = 0; i < strlen (s); ++i) {
			if (s[i] == '.') {
				s[i] = '_';
			}
		}
	}
	p = NULL;
	for (i = 0; i < NUM_PREFIX; ++i) {
		snprintf (file_open_env, (size_t)COB_FILE_MAX, "%s%s",
			  prefix[i], s);
		file_open_env[COB_FILE_MAX] = 0;
		p = getenv (file_open_env);
		if (p && *p) {
			/* Drop surrounding quotes, some implementations need those to
			   support filename with embedded spaces (like MF),
			   while others (like GC before 3.2) don't like them */
			if (p[0] == '"'
			 || p[0] == '\'') {
				const size_t len = strlen (p) - 1;
				if (len
				 && p[len] == p[0]) {
					p[len] = 0;
					p++;
				}
			}
			break;
		}
		p = NULL;
	}
	cob_free (q);
	return p;
}

/* checks if 'src' containes a / or \ */
static int
has_directory_separator (char *src)
{
	for (; *src; src++) {
		if (*src == '/' || *src == '\\') {
			return 1;
		}
	}
	return 0;
}

/* checks if 'src' looks like starting with name */
static int
looks_absolute (char *src)
{
	/* Ignore surrounding quotes, some implementations need those to
	   support filename with embedded spaces (like MF),
	   while others (like GC before 3.2) don't like them */
	if (src[0] == '"' || src[0] == '\'') {
		src++;
	}

	/* no file path adjustment if filename is absolute
	   because it begins with a slash (or win-disk-drive) */
	if (src[0] == '/'
	 || src[0] == '\\'
#ifdef _WIN32
	 || src[1] == ':'
#endif
		) {
		return 1;
	}
	return 0;
}

/* checks for special ACUCOBOL-case: file that start with hyphen [note: -P not supported]
   no translation at all, name starts after first non-space */
static int
has_acu_hyphen (char *src)
{
	if ( src[0] == '-'
	 && (src[1] == 'F' || src[1] == 'D' || src[1] == 'f' || src[1] == 'd')
	 && isspace((cob_u8_t)src[2])) {
		return 1;
	}
	return 0;
}

/* do acu translation, 'src' may not be file_open_buff! */
static void
do_acu_hyphen_translation (char *src)
{
	size_t len;
	/* maybe store device type to "adjust locking rules" */
	/* find first non-space and return it in the original storage  */
	for (src = src + 3; *src && isspace ((cob_u8_t)*src); src++);

	len = strlen (src);
	if (len >= COB_FILE_MAX) {
		len = COB_FILE_MAX;
	}

	/* Drop surrounding quotes, some implementations need those to
	   support filename with embedded spaces (like MF),
	   while others (like GC before 3.2) don't like them */
	if ((src[0] == '"' || src[0] == '\'')
	 && (src[0] == src[len - 1])) {
		src++;
		len -= 2;
	}
	memcpy (file_open_buff, src, len);
	file_open_buff[len + 1] = 0;

	strncpy (file_open_name, file_open_buff, (size_t)COB_FILE_MAX);
}

/* adjust static buffer file_open_name per applicable mapping rules */
static void
cob_chk_file_mapping (void)
{
	char		*p;
	char		*src;
	char		*dst;
	char		*saveptr;
	char		*orig;
	unsigned int	dollar;

	/* no mapping at all if explicit disabled on compile-time (dialect configuration)*/
	if (unlikely (!COB_MODULE_PTR->flag_filename_mapping)) {
		return;
	}

	/* Special ACUCOBOL-case: file that start with hyphen [note: -P not supported]
	   no translation at all, name starts after first non-space */
	if (has_acu_hyphen (file_open_name)) {
		do_acu_hyphen_translation (file_open_name);
		return ;
	}

	src = file_open_name;

	/* Simple case - No separators [note: this is also the ACU and Fujitsu way] */
	if (!looks_absolute (src)
	 && !has_directory_separator (src)) {

		/* Drop surrounding quotes, some implementations need those to
		   support filename with embedded spaces (like MF),
		   while others (like GC before 3.2) don't like them */
		if (src[0] == '"'
		 || src[0] == '\'') {
			const size_t len = strlen (src) - 1;
			if (src[len] == src[0]) {
				src[len] = 0;
				src++;
			}
		}

		/* Ignore leading dollar */
		if (src[0] == '$') {
			src++;
		}
		/* Check for DD_xx, dd_xx, xx environment variables */
		/* Note: ACU and Fujitsu would only check for xx */
		/* If not found, use as is, possibly including the dollar character */
		if ((p = cob_chk_file_env (src)) != NULL) {
			strncpy (file_open_name, p, (size_t)COB_FILE_MAX);
			/* Note: ACU specifies: "repeated until variable can't be resolved"
			   we don't apply this and will not in the future
			   [recursion is only one of the problems] */
			if (looks_absolute (file_open_name)) {
				return;
			}
			if (has_acu_hyphen (file_open_name)) {
				do_acu_hyphen_translation (file_open_name);
				return;
			}
		}
		src = file_open_name;	/* ensure it points to the beginning */

		/* apply COB_FILE_PATH if set (similar to ACUCOBOL's FILE-PREFIX)
		   MF and Fujitsu simply don't have that - not set by default,
		   so no compatilibity issue here */
		if (cobsetptr->cob_file_path) {
			snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s%c%s",
				  cobsetptr->cob_file_path, SLASH_CHAR, src);
			file_open_buff[COB_FILE_MAX] = 0;
			strncpy (file_open_name, file_open_buff,
				 (size_t)COB_FILE_MAX);
		}
		return;
	}

	/* Complex */

	/* Note: ACU and Fujitsu would return the value back and stop here */

	/* Isolate first element (everything before the slash) */
	/* If it starts with a $, mark and skip over the $ */
	/* Try mapping on resultant string - DD_xx, dd_xx, xx */
	/* If successful, use the mapping */
	/* If not, use original element EXCEPT if we started */
	/* with a $, in which case we ignore the element AND */
	/* the following slash */

	dst = file_open_buff;
	*dst = 0;

	/* Drop surrounding quotes, some implementations need those to
	   support filename with embedded spaces (like MF),
	   while others (like GC before 3.2) don't like them */
	if (src[0] == '"'
	 || src[0] == '\'') {
		const size_t len = strlen (src) - 1;
		if (src[len] == src[0]) {
			src[len] = 0;
			src++;
		}
	}

	if (src[0] != '$') {
		dollar = 0;
	} else {
		dollar = 1;
		src++;
	}

	orig = cob_strdup (src);
	saveptr = orig;

	/* strtok strips leading delimiters */
	if (*src == '/' || *src == '\\') {
		strcpy (file_open_buff, SLASH_STR);
	} else {
		file_open_buff[COB_FILE_MAX] = 0;
		p = strtok (orig, "/\\");
		orig = NULL;
		if ((src = cob_chk_file_env (p)) != NULL) {
			strncpy (file_open_buff, src, (size_t)COB_FILE_MAX);
			dollar = 0;
		} else if (!dollar) {
			strncpy (file_open_buff, p, (size_t)COB_FILE_MAX);
		}
	}
	file_open_buff[COB_FILE_MAX] = 0;
	/* First element completed, loop through remaining */
	/* elements delimited by slash */
	/* Check only for $ from now on; includes the DD_xx/dd_xx/xx mapping */
	src = NULL;
	for (; ;) {
		p = strtok (orig, "/\\");
		if (!p) {
			break;
		}
		if (!orig) {
			if (!dollar) {
				strcat (file_open_buff, SLASH_STR);
			}
		} else {
			orig = NULL;
		}
		if (*p != '$') {
			dollar = 0;
		} else {
			dollar = 1;
			p++;
		}
		if (dollar && (src = cob_chk_file_env (p)) != NULL) {
			strncat (file_open_buff, src, (size_t)COB_FILE_MAX);
			src = NULL;
		} else if (!dollar) {
			strncat (file_open_buff, p, (size_t)COB_FILE_MAX);
			src = NULL;
		} else {
			src = p - 1;
		}
	}
	/* if we have a final $something that cannot be resolved - use as plain name */
	if (src) {
		strncat (file_open_buff, src, (size_t)COB_FILE_MAX);
	}
	strcpy (file_open_name, file_open_buff);
	cob_free (saveptr);

	if (looks_absolute (file_open_name)) {
		return;
	}
	/* apply COB_FILE_PATH if set (similar to ACUCOBOL's FILE-PREFIX) */
	if (cobsetptr->cob_file_path) {
		snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s%c%s",
			cobsetptr->cob_file_path, SLASH_CHAR, file_open_name);
		file_open_buff[COB_FILE_MAX] = 0;
		strncpy (file_open_name, file_open_buff,
			(size_t)COB_FILE_MAX);
	}

}

static void
cob_sync (cob_file *f)
{
#ifdef	WITH_DB
	struct indexed_file	*p;
	size_t			i;
#elif	defined(WITH_ANY_ISAM)
	struct indexfile	*fh;
#endif

	if (f->organization == COB_ORG_INDEXED) {
#ifdef	WITH_DB
		p = f->file;
		if (p) {
			for (i = 0; i < f->nkeys; ++i) {
				if (p->db[i]) {
					DB_SYNC (p->db[i]);
				}
			}
		}
#elif	defined(WITH_ANY_ISAM)
		fh = f->file;
		if (fh) {
			isflush (fh->isfd);
		}
#endif
		return;
	}
	if (f->organization != COB_ORG_SORT && f->open_mode != COB_OPEN_INPUT) {
		/* Note: we don't include COB_LAST_DELETE in the condition
		   below, as f->file is only defined for LINE EQUENTIAL files,
		   which don't allow DELETE */
		if (f->file
		 && (f->last_operation == COB_LAST_WRITE
		  || f->last_operation == COB_LAST_REWRITE)) {
			fflush ((FILE *)f->file);
		}
		if (f->fd >= 0) {
			fdcobsync (f->fd);
		}
	}
}


typedef struct __cob_file_key_pre3 {
	cob_field	*field;	/* Key field */
	int		flag;	/* WITH DUPLICATES (for RELATIVE/INDEXED) */
					/* ASCENDING/DESCENDING (for SORT) */
	unsigned int	offset;			/* Offset of field */
} cob_file_key_pre3;

static void
cob_cache_file (cob_file *f)
{
	struct file_list	*l;

	for (l = file_cache; l; l = l->next) {
		if (f == l->file) {
			return;
		}
	}
	l = cob_malloc (sizeof (struct file_list));
	l->file = f;
	l->next = file_cache;
	file_cache = l;

	/* reset bad file_key attributes, 3.0 had split "flags" and added fields
	   before the offset; since 2.2 the memory is allocated in libcob via
	   (cob_file_malloc), but the module is the one that needs to (and does)
	   set the file and key attributes. If the module is older than 3.0 it has
	   set those "at the wrong place" - reset here; only possible because we
	   know that the full memory is allocated and because each module has its
	   own cob_file pointer that only itself set the cob_file_key attributes */
	if (COB_MODULE_PTR->gc_version && COB_MODULE_PTR->gc_version[0] == '2') {
		int 	k;
		/* copy over "old view" into local fields */
		cob_file_key_pre3 * old_view = (cob_file_key_pre3 *)f->keys;
		cob_file_key_pre3 * old_keys = cob_malloc (sizeof (cob_file_key_pre3) * f->nkeys);
		for (k = 0; k < f->nkeys; ++k) {
			old_keys[k].field = old_view[k].field;
			old_keys[k].flag = old_view[k].flag;
			old_keys[k].offset = old_view[k].offset;
		}
		/* copy local fields into actual data */
		for (k = 0; k < f->nkeys; ++k) {
			memset(&f->keys[k], 0, sizeof (cob_file_key));
			f->keys[k].field = old_keys[k].field;
			if (f->organization == COB_ORG_SORT) {
				f->keys[k].flag = old_keys[k].flag;	/* tf_ascending not used in 3.x... */
			} else {
				f->keys[k].tf_duplicates = old_keys[k].flag;
			}
			f->keys[k].offset = old_keys[k].offset;
		}
		cob_free (old_keys);
	}

}

static void
save_status (cob_file *f, cob_field *fnstatus, const int status)
{
	/* TODO: internally let status be an enum (also in internal storage);
	   and then map here to an i-o status "per dialect",
	   inluding alphanumeric 0x and 9/123 status values */
	cobglobptr->cob_error_file = f;
	if (status == 0) {
		memset (f->file_status, '0', (size_t)2);
#ifdef COB_EXPERIMENTAL
	} else if (status == COB_STATUS_0P_NOT_PRINTABLE) {
		memcpy (f->file_status, "0P", (size_t)2);
#endif
	} else {
		f->file_status[0] = (unsigned char)COB_I2D (status / 10);
		f->file_status[1] = (unsigned char)COB_I2D (status % 10);
	}
	if (fnstatus) {
		memcpy (fnstatus->data, f->file_status, (size_t)2);
	}
	if (f->file_status[0] == '0') {
		/* EOP is non-fatal therefore 00 status but needs exception */
		if (eop_status == 0) {
			cobglobptr->cob_exception_code = 0;
		} else {
#if 0 /* correct thing to do, but then also needs to have codegen adjusted
	 --> module-incompatibility --> 4.x */
			cob_set_exception (eop_status);
#else
			cob_set_exception (COB_EC_I_O_EOP);
#endif
			eop_status = 0;
		}
		if (cobsetptr->cob_do_sync
		 && f->last_operation != COB_LAST_OPEN
		 && f->open_mode != COB_OPEN_CLOSED) {
			cob_sync (f);
		}
	} else {
		cob_set_exception (status_exception[status / 10]);
	}
	if (f->fcd) {
		cob_file_fcd_sync (f);			/* Copy cob_file to app's FCD */
	}
	f->last_operation = COB_LAST_NONE;
}

/* Regular file */

/* Translate errno status to COBOL status,
   Note: always sets either an error or the given default value */
static int
errno_cob_sts (const int default_status)
{
	switch (errno) {
#ifdef EDQUOT
	case EDQUOT:
#endif
	case ENOSPC:
		return COB_STATUS_34_BOUNDARY_VIOLATION;
	case EPERM:
	case EACCES:
	case EISDIR:
		return COB_STATUS_37_PERMISSION_DENIED;
	case ENOENT:
		return COB_STATUS_35_NOT_EXISTS;
	default:
		return default_status;
	}
}

#define COB_CHECKED_FPUTC(char_to_write,fstream)	do { \
		const int character = (int)(char_to_write); \
		if (unlikely (putc (character, fstream) != character)) { \
			return errno_cob_sts (COB_STATUS_30_PERMANENT_ERROR); \
		} \
	} ONCE_COB /* LCOV_EXCL_LINE */

#define COB_CHECKED_WRITE(fd,string,length_to_write)	do { \
		const size_t length = (size_t)(length_to_write); \
		if (unlikely (write (fd, string, length) != length)) { \
			return errno_cob_sts (COB_STATUS_30_PERMANENT_ERROR); \
		} \
	} ONCE_COB /* LCOV_EXCL_LINE */

#define COB_CHECKED_FWRITE(fstream,string,length_to_write)	do { \
		const size_t length = (size_t)(length_to_write); \
		if (unlikely (fwrite (string, 1, length, fstream) != length)) { \
			return errno_cob_sts (COB_STATUS_30_PERMANENT_ERROR); \
		} \
	} ONCE_COB /* LCOV_EXCL_LINE */

static size_t
file_linage_check (cob_file *f)
{
	cob_linage	*lingptr;

	lingptr = f->linorkeyptr;
	lingptr->lin_lines = cob_get_int (lingptr->linage);
	if (lingptr->lin_lines < 1) {
		goto linerr;
	}
	if (lingptr->latfoot) {
		lingptr->lin_foot = cob_get_int (lingptr->latfoot);
		if (lingptr->lin_foot < 1 ||
		    lingptr->lin_foot > lingptr->lin_lines) {
			goto linerr;
		}
	} else {
		lingptr->lin_foot = 0;
	}
	if (lingptr->lattop) {
		lingptr->lin_top = cob_get_int (lingptr->lattop);
		if (lingptr->lin_top < 0) {
			goto linerr;
		}
	} else {
		lingptr->lin_top = 0;
	}
	if (lingptr->latbot) {
		lingptr->lin_bot = cob_get_int (lingptr->latbot);
		if (lingptr->lin_bot < 0) {
			goto linerr;
		}
	} else {
		lingptr->lin_bot = 0;
	}
	return 0;
linerr:
	cob_set_int (lingptr->linage_ctr, 0);
	return 1;
}

static int
cob_linage_write_opt (cob_file *f, const int opt)
{
	cob_linage		*lingptr;
	FILE		*fp = (FILE *)f->file;
	int			i;
	int			n;

	lingptr = f->linorkeyptr;
	if (unlikely (opt & COB_WRITE_PAGE)) {
		i = cob_get_int (lingptr->linage_ctr);
		if (i == 0) {
			return COB_STATUS_57_I_O_LINAGE;
		}
		n = lingptr->lin_lines;
		for (; i < n; ++i) {
			COB_CHECKED_FPUTC ('\n', fp);
		}
		for (i = 0; i < lingptr->lin_bot; ++i) {
			COB_CHECKED_FPUTC ('\n', fp);
		}
		if (file_linage_check (f)) {
			return COB_STATUS_57_I_O_LINAGE;
		}
		for (i = 0; i < lingptr->lin_top; ++i) {
			COB_CHECKED_FPUTC ('\n', fp);
		}
		cob_set_int (lingptr->linage_ctr, 1);
	} else if (opt & COB_WRITE_LINES) {
		n = cob_get_int (lingptr->linage_ctr);
		if (n == 0) {
			return COB_STATUS_57_I_O_LINAGE;
		}
		cob_add_int (lingptr->linage_ctr, opt & COB_WRITE_MASK, 0);
		i = cob_get_int (lingptr->linage_ctr);
		/* Set EOP status if requested */
		if (check_eop_status && lingptr->lin_foot) {
			if (i >= lingptr->lin_foot) {
				eop_status = COB_EC_I_O_EOP;
			}
		}
		if (i > lingptr->lin_lines) {
			/* Set EOP status if requested */
			if (check_eop_status) {
				eop_status = COB_EC_I_O_EOP_OVERFLOW;
			}
			for (; n < lingptr->lin_lines; ++n) {
				COB_CHECKED_FPUTC ('\n', fp);
			}
			for (i = 0; i < lingptr->lin_bot; ++i) {
				COB_CHECKED_FPUTC ('\n', fp);
			}
			if (file_linage_check (f)) {
				return COB_STATUS_57_I_O_LINAGE;
			}
			cob_set_int (lingptr->linage_ctr, 1);
			for (i = 0; i < lingptr->lin_top; ++i) {
				COB_CHECKED_FPUTC ('\n', fp);
			}
		} else {
			for (i = (opt & COB_WRITE_MASK) - 1; i > 0; --i) {
				COB_CHECKED_FPUTC ('\n', fp);
			}
		}
	}
	return 0;
}

static unsigned int
cob_seq_write_opt (cob_file *f, const int opt)
{
	int	i;

	if (opt & COB_WRITE_LINES) {
		i = opt & COB_WRITE_MASK;
		if (!i) {
			/* AFTER/BEFORE 0 */
			COB_CHECKED_WRITE (f->fd, "\r", 1);
		} else {
			for (i = opt & COB_WRITE_MASK; i > 0; --i) {
				COB_CHECKED_WRITE (f->fd, "\n", 1);
			}
		}
	} else if (opt & COB_WRITE_PAGE) {
		COB_CHECKED_WRITE (f->fd, "\f", 1);
	}
	return 0;
}

static int
cob_file_write_opt (cob_file *f, const int opt)
{
	FILE	*fp = (FILE *)f->file;
	int		i;

	if (unlikely (f->flag_select_features & COB_SELECT_LINAGE)) {
		return cob_linage_write_opt (f, opt);
	}
	if (opt & COB_WRITE_LINES) {
		i = opt & COB_WRITE_MASK;
		if (!i) {
			/* AFTER/BEFORE 0 */
			COB_CHECKED_FPUTC ('\r', fp);
		} else {
			for (; i > 0; --i) {
				COB_CHECKED_FPUTC ('\n', fp);
			}
		}
	} else if (opt & COB_WRITE_PAGE) {
		COB_CHECKED_FPUTC ('\f', fp);
	}
	return 0;
}

/* File sharing on OPEN

   A single lock on the whole file can only tell "shared" from "exclusive",
   which is not enough for three sharing modes and four open modes. So each
   file connector locks a few single bytes located far beyond the data
   (at COB_SHARE_BASE), each one having its own meaning:

     COB_SHARE_ANY          the file is open
     COB_SHARE_UPDATE       in a mode other than INPUT
     COB_SHARE_DENY_UPDATE  others may only open it INPUT
     COB_SHARE_DENY_ALL     nobody else may open it

   An OPEN is refused (status 61) when the locks it needs conflict with
   those of the other file connectors.

   We follow ISO 2023, and Micro Focus (MF) where the standard leaves the
   choice to the implementor:
   - OUTPUT with SHARING WITH ALL OTHER lets others open the file INPUT,
     I-O or EXTEND (ISO); with output-sharing-all-exclusive (MF dialect),
     cobc passes SHARING WITH NO OTHER instead
   - OPEN OUTPUT SHARING WITH READ ONLY is refused on a file in use
     (ISO; MF accepts it and empties the file, which is a bug)
   - INPUT without SHARING is shared READ ONLY, but accepts a file already
     open for update (MF)
   - LOCK MODE MANUAL / AUTOMATIC without SHARING only shares INDEXED files
     not opened OUTPUT, as the other organizations have no record locks yet
     (MF shares them all, OUTPUT being exclusive).
     WARNING: Berkeley DB has none either unless DB_HOME is set; the file
     is still shared (as before), so concurrent updates are unprotected.

   Note: with fcntl, locks belong to the process: we find its other file
   connectors in file_cache, and set their locks again after a close (which
   drops all the locks of the process on that file). With LockFileEx, locks
   can only be tested by setting them, hence the COB_SHARE_MUTEX byte.

   INDEXED files are opened by the ISAM library, so we lock our own
   descriptor on the data file, before and after calling the library. */

#define COB_SHARE_ANY		(1U << 0)	/* file is open */
#define COB_SHARE_UPDATE	(1U << 1)	/* open mode other than INPUT */
#define COB_SHARE_DENY_UPDATE	(1U << 2)	/* others may only read */
#define COB_SHARE_DENY_ALL	(1U << 3)	/* no other allowed */
#define COB_SHARE_NUM_LOCKS	4
#define COB_SHARE_MUTEX		COB_SHARE_NUM_LOCKS
#define COB_SHARE_ACTIVE	0x80U		/* in share_mode: locks are set */
#define COB_SHARE_DEFAULT	0x40U		/* in share_mode: no SHARING given */
#define COB_SHARE_MODES		\
	(COB_SHARE_READ_ONLY | COB_SHARE_ALL_OTHER | COB_SHARE_NO_OTHER)

static unsigned int
share_locks (const unsigned int share_mode, const int open_mode)
{
	unsigned int	locks = COB_SHARE_ANY;

	if (open_mode != COB_OPEN_INPUT) {
		locks |= COB_SHARE_UPDATE;
	}
	if (share_mode & COB_SHARE_READ_ONLY) {
		locks |= COB_SHARE_DENY_UPDATE;
	}
	if (share_mode & COB_SHARE_NO_OTHER) {
		locks |= COB_SHARE_DENY_ALL;
	}
	return locks;
}

/* Check the wanted locks against those of the other file connectors */
static int
share_conflict (const unsigned int locks, const int open_mode,
		const unsigned int others)
{
	if (!(others & COB_SHARE_ANY)) {
		return 0;
	}
	return (others & COB_SHARE_DENY_ALL)
	    || (locks & COB_SHARE_DENY_ALL)
	    || open_mode == COB_OPEN_OUTPUT
	    || ((locks & COB_SHARE_UPDATE) && (others & COB_SHARE_DENY_UPDATE))
	    || ((locks & COB_SHARE_DENY_UPDATE) && (others & COB_SHARE_UPDATE));
}

#ifdef	HAVE_FCNTL

#define COB_SHARE_BASE	\
	((off_t)(sizeof (off_t) > 4 ? (cob_s64_t)1 << 62 : (cob_s64_t)0x7FFFFF00))

static int
share_set_locks (const int fd, const unsigned int locks)
{
	struct flock	lock;
	unsigned int	i;

	for (i = 0; i < COB_SHARE_NUM_LOCKS; i++) {
		if (!(locks & (1U << i))) {
			continue;
		}
		memset ((void *)&lock, 0, sizeof (struct flock));
		/* Note: a write lock is also seen by older versions */
		lock.l_type = (1U << i) == COB_SHARE_DENY_ALL ? F_WRLCK : F_RDLCK;
		lock.l_whence = SEEK_SET;
		lock.l_start = COB_SHARE_BASE + i;
		lock.l_len = 1;
		if (fcntl (fd, F_SETLK, &lock) < 0) {
			/* The lock type must match the access mode */
			if (errno != EBADF) {
				return errno;
			}
			lock.l_type = lock.l_type == F_WRLCK ? F_RDLCK : F_WRLCK;
			if (fcntl (fd, F_SETLK, &lock) < 0) {
				return errno;
			}
		}
	}
	return 0;
}

/* Get the locks set by other processes */
static unsigned int
share_get_locks (const int fd)
{
	struct flock	lock;
	unsigned int	locks = 0;
	unsigned int	i;

	for (i = 0; i < COB_SHARE_NUM_LOCKS; i++) {
		memset ((void *)&lock, 0, sizeof (struct flock));
		lock.l_type = F_WRLCK;
		lock.l_whence = SEEK_SET;
		lock.l_start = COB_SHARE_BASE + i;
		lock.l_len = 1;
		if (fcntl (fd, F_GETLK, &lock) == 0
		 && lock.l_type != F_UNLCK) {
			locks |= 1U << i;
		}
	}
	return locks;
}

/* Get the next file connector of this process on the same file, if any */
static cob_file *
share_next_local (struct file_list **l, const cob_file *f,
		  const struct stat *st)
{
	struct stat	ost;

	for (; *l; *l = (*l)->next) {
		cob_file	*o = (*l)->file;
		if (o && o != f
		 && (o->share_mode & COB_SHARE_ACTIVE)
		 && o->fd >= 0
		 && fstat (o->fd, &ost) == 0
		 && ost.st_dev == st->st_dev
		 && ost.st_ino == st->st_ino) {
			*l = (*l)->next;
			return o;
		}
	}
	return NULL;
}

#elif defined _WIN32

#define COB_SHARE_BASE	((cob_u64_t)1 << 62)

static void
share_set_pos (OVERLAPPED *pos, const unsigned int i)
{
	memset (pos, 0, sizeof (OVERLAPPED));
	pos->Offset = (DWORD)((COB_SHARE_BASE + i) & 0xFFFFFFFFU);
	pos->OffsetHigh = (DWORD)((COB_SHARE_BASE + i) >> 32);
}

static int
share_lock (HANDLE h, const unsigned int i, const int exclusive)
{
	OVERLAPPED	pos;
	DWORD		flags = LOCKFILE_FAIL_IMMEDIATELY;

	if (exclusive) {
		flags |= LOCKFILE_EXCLUSIVE_LOCK;
	}
	share_set_pos (&pos, i);
	return LockFileEx (h, flags, 0, 1, 0, &pos) != 0;
}

static void
share_unlock (HANDLE h, const unsigned int i)
{
	OVERLAPPED	pos;

	share_set_pos (&pos, i);
	UnlockFileEx (h, 0, 1, 0, &pos);
}

#endif

/* Get the sharing mode of the file, or its default if not specified */
static unsigned int
default_share_mode (const cob_file *f, const int open_mode)
{
	const unsigned int	share_mode
		= f->share_mode & (COB_SHARE_MODES | COB_SHARE_DEFAULT);

	if (f->lock_mode & COB_FILE_EXCLUSIVE) {
		return COB_SHARE_NO_OTHER;
	}
	if (share_mode != 0) {
		return share_mode;
	}
	/* As per MF, files with record locks are shared.
	   WARNING: BDB has no record locks unless DB_HOME is set,
	   concurrent updates are then unprotected */
	if (f->organization == COB_ORG_INDEXED
	 && (f->lock_mode & (COB_LOCK_MANUAL | COB_LOCK_AUTOMATIC))
	 && open_mode != COB_OPEN_OUTPUT) {
		return COB_SHARE_ALL_OTHER;
	}
	if (open_mode == COB_OPEN_INPUT) {
		return COB_SHARE_READ_ONLY | COB_SHARE_DEFAULT;
	}
	return COB_SHARE_NO_OTHER;
}

/* Set the file sharing locks, depending on sharing and open mode */
static int
set_file_lock (cob_file *f, const char *filename, const int open_mode)
{
	const unsigned int	share_mode = default_share_mode (f, open_mode);
	unsigned int	locks, wanted;

	f->share_mode = 0;
	if (memcmp (filename, "/dev/", (size_t)5) == 0) {
		return 0;
	}
	locks = share_locks (share_mode, open_mode);
	/* As per MF, INPUT without SHARING accepts a file already open
	   for update, then only lets others read it */
	wanted = locks;
	if (share_mode & COB_SHARE_DEFAULT) {
		wanted &= ~COB_SHARE_DENY_UPDATE;
	}

#ifdef	HAVE_FCNTL
	{
		struct file_list	*l = file_cache;
		struct stat	st;
		cob_file	*o;
		unsigned int	others = 0;
		int		ret;

		if (fstat (f->fd, &st) != 0) {
			return COB_STATUS_30_PERMANENT_ERROR;
		}
		/* Locks are per process: check its other file connectors */
		while ((o = share_next_local (&l, f, &st)) != NULL) {
			others |= share_locks (o->share_mode, o->open_mode);
		}
		if (share_conflict (wanted, open_mode, others)
		 || share_conflict (wanted, open_mode, share_get_locks (f->fd))) {
			return COB_STATUS_61_FILE_SHARING;
		}
		/* Set the locks, then check again (concurrent OPEN) */
		ret = share_set_locks (f->fd, locks);
		if (ret == 0
		 && share_conflict (wanted, open_mode, share_get_locks (f->fd))) {
			ret = EAGAIN;
		}
		switch (ret) {
		case 0:
			break;
		case EACCES:
		case EAGAIN:
			return COB_STATUS_61_FILE_SHARING;
		default:
			return COB_STATUS_30_PERMANENT_ERROR;
		}
	}
#elif defined _WIN32
	{
		HANDLE		h = (HANDLE)_get_osfhandle (f->fd);
		unsigned int	others = 0;
		unsigned int	i;

		if (h == INVALID_HANDLE_VALUE) {
			return 0;
		}
		/* Locks are tested by setting them: one OPEN at a time */
		for (i = 0; !share_lock (h, COB_SHARE_MUTEX, 1); i++) {
			/* Work around call errors happening on MSYS */
			if (GetLastError () == ERROR_INVALID_FUNCTION) {
				return 0;
			}
			if (i == 100) {
				return COB_STATUS_61_FILE_SHARING;
			}
			Sleep (5);
		}
		for (i = 0; i < COB_SHARE_NUM_LOCKS; i++) {
			if (share_lock (h, i, 1)) {
				share_unlock (h, i);
			} else {
				others |= 1U << i;
			}
		}
		if (!share_conflict (wanted, open_mode, others)) {
			for (i = 0; i < COB_SHARE_NUM_LOCKS; i++) {
				if (locks & (1U << i)) {
					share_lock (h, i, 0);
				}
			}
			others = 0;
		}
		share_unlock (h, COB_SHARE_MUTEX);
		if (others) {
			return COB_STATUS_61_FILE_SHARING;
		}
	}
#endif
	f->share_mode = (unsigned char)(share_mode | COB_SHARE_ACTIVE);
	return 0;
}

#ifdef	HAVE_FCNTL
/* Set the locks of the other file connectors on that file again, as
   closing one of its descriptors dropped all the locks of the process */
static void
share_restore_locks (const cob_file *f, const struct stat *st)
{
	struct file_list	*l = file_cache;
	cob_file	*o;

	while ((o = share_next_local (&l, f, st)) != NULL) {
		share_set_locks (o->fd,
			share_locks (o->share_mode, o->open_mode));
	}
}
#endif

/* Close the file, releasing its file sharing locks */
static void
close_file (cob_file *f, FILE *fp, const int fd)
{
#ifdef	HAVE_FCNTL
	struct stat	st;
	const int	has_stat = fd >= 0 && fstat (fd, &st) == 0;
#endif

	f->share_mode = 0;
	if (fp) {
		fclose (fp);
	} else if (fd >= 0) {
		close (fd);
	}
#ifdef	HAVE_FCNTL
	if (has_stat) {
		share_restore_locks (f, &st);
	}
#endif
}

/* Empty the file (OPEN OUTPUT), once the file sharing locks are set */
static void
truncate_file (const int fd)
{
#ifdef	_WIN32
	(void)_chsize (fd, 0);
#else
	if (ftruncate (fd, 0) != 0) {
		/* Not a regular file */
	}
#endif
}

/* Check whether OPEN OUTPUT may get read access (needed for shared locks) */
static int
is_regular_or_new (const char *filename)
{
	struct stat	st;

	if (stat (filename, &st) != 0) {
		return errno == ENOENT;
	}
	return S_ISREG (st.st_mode);
}

/*
 * Open (record) Sequential and Relative files
 *  with just an 'fd' (No FILE *)
 */
static int
cob_fd_file_open (cob_file *f, char *filename,
		const enum cob_open_mode mode, const int sharing,
		unsigned int	nonexistent)
{
	int		fd;
	int		fdmode;
	int		fperms;

	COB_UNUSED (sharing);	/* used in 4.x */

	fdmode = O_BINARY;
	fperms = 0;
	switch (mode) {
	case COB_OPEN_INPUT:
		fdmode |= O_RDONLY;
		break;
	case COB_OPEN_OUTPUT:
		nonexistent = 0;
		/* Truncated later, once the file sharing locks are set */
		fdmode |= O_CREAT;
		if (f->organization == COB_ORG_RELATIVE
		 || is_regular_or_new (filename)) {
			fdmode |= O_RDWR;
		} else {
			fdmode |= O_WRONLY;
		}
#ifdef	_WIN32
		fperms = _S_IREAD | _S_IWRITE ;
#else
		fperms = COB_FILE_MODE;
#endif
		break;
	case COB_OPEN_I_O:
		if (nonexistent) {
			fdmode |= O_CREAT | O_RDWR;
#ifdef	_WIN32
			fperms = _S_IREAD | _S_IWRITE ;
#else
			fperms = COB_FILE_MODE;
#endif
		} else {
			fdmode |= O_RDWR;
		}
		break;
	case COB_OPEN_EXTEND:
		fdmode |= O_CREAT | O_RDWR | O_APPEND;
#ifdef	_WIN32
		fperms = _S_IREAD | _S_IWRITE ;
#else
		fperms = COB_FILE_MODE;
#endif
		break;
	/* LCOV_EXCL_START */
	default:
		cob_runtime_error (_("invalid internal call of %s"), "cob_fd_file_open");
		cob_fatal_error (COB_FERROR_CODEGEN);
	/* LCOV_EXCL_STOP */
	}

	fd = open (filename, fdmode, fperms);
	if (fd == -1
	 && errno == EACCES
	 && mode == COB_OPEN_OUTPUT
	 && f->organization != COB_ORG_RELATIVE) {
		/* No read access */
		fd = open (filename, (fdmode & ~O_RDWR) | O_WRONLY, fperms);
	}
	if (fd != -1) {
		errno = 0;
	}

	switch (errno) {
	case 0:
		if (mode != COB_OPEN_OUTPUT
		 && nonexistent != 1
		 && f->organization == COB_ORG_SEQUENTIAL
		 && f->record_min != f->record_max) {
			int ret;
			f->fd = fd;
			ret = set_sequential_variable_length (f);
			f->fd = -1;
			if (ret == COB_STATUS_10_END_OF_FILE) {
				/* empty file, just go on */
			} else if (ret != 0) {
				return ret;
			}
#if 1 /* an hard error seems more useful, the standard is very explicit
		 that on READ this is a status 04 which is unlikely to happen,
		 only "when the operating environment does not check either
		 the minimum or maximum record length as a fixed file attribute
		 during OPEN processing" - which we do here on the first record */
			if (f->record->size < f->record_min
			 || f->record->size > f->record_max) {
				close_file (f, NULL, fd);
				return COB_STATUS_39_CONFLICT_ATTRIBUTE;
			}
#else
			/* we _may_ want a configuration to specify "no check" (as before),
			   "simple check" (as done above) or "full check" (iterating over the
			   complete file in a "read lenght" + "fseek (length,cur)" loop */
#endif
			lseek (fd, 0, SEEK_SET);	/* reposition to record length */
		}
		if (mode == COB_OPEN_EXTEND && fd >= 0) {
			lseek (fd, 0, SEEK_END);
		}
		f->open_mode = mode;
		break;
	case ENOENT:
		if (mode == COB_OPEN_EXTEND || mode == COB_OPEN_OUTPUT) {
			return COB_STATUS_30_PERMANENT_ERROR;
		}
		if (f->flag_optional) {
			f->fd = fd;
			f->open_mode = mode;
			f->flag_nonexistent = 1;
			f->flag_end_of_file = 1;
			f->flag_begin_of_file = 1;
			return COB_STATUS_05_SUCCESS_OPTIONAL;
		}
		return COB_STATUS_35_NOT_EXISTS;
	case EACCES:
	case EISDIR:
	case EROFS:
		return COB_STATUS_37_PERMISSION_DENIED;
	case EAGAIN:
		return COB_STATUS_61_FILE_SHARING;
	default:
		return COB_STATUS_30_PERMANENT_ERROR;
	}

	f->fd = fd;
	{
		const int	ret = set_file_lock (f, filename, mode);
		if (ret) {
			f->open_mode = COB_OPEN_CLOSED;
			close_file (f, NULL, fd);
			f->fd = -1;
			return ret;
		}
	}
	if (mode == COB_OPEN_OUTPUT) {
		truncate_file (fd);
	}
	f->record_off = -1;
#if 0	/* Simon: disabled, this function is expected to not use a FILE* */
	{
		const char *fopen_flags;
		if (mode == COB_OPEN_INPUT) {
			fopen_flags = "r";
		} else if (mode == COB_OPEN_I_O) {
			if (nonexistent)
				fopen_flags = "w+";
			else
				fopen_flags = "r+";
		} else if (mode == COB_OPEN_EXTEND) {
			fopen_flags = "";
		} else {
			fopen_flags = "w";
		}
		/* note: _if_ this is activated (which likely needs adjustments in
		         other places) then also handle cobsetptr->cob_unix_lf */
		f->file = (void*)fdopen(f->fd, fopen_flags);
	}
#endif
	if (f->flag_optional && nonexistent) {
		return COB_STATUS_05_SUCCESS_OPTIONAL;
	}
	return 0;
}

static int
cob_file_open (cob_file *f, char *filename,
		const enum cob_open_mode mode, const int sharing)
{
	/* Note filename points to file_open_name */
	/* cob_chk_file_mapping manipulates file_open_name directly */

#ifdef	WITH_SEQRA_EXTFH
	int		ret;

	ret = extfh_seqra_locate (f, filename);
	switch (ret) {
	case COB_NOT_CONFIGURED:
		cob_chk_file_mapping ();
		errno = 0;
		if (access (filename, F_OK) && errno == ENOENT) {
			if (mode != COB_OPEN_OUTPUT && f->flag_optional == 0) {
				return COB_STATUS_35_NOT_EXISTS;
			}
		}
		break;
	case COB_STATUS_00_SUCCESS:
		break;
	default:
		return ret;
	}
	ret = extfh_cob_file_open (f, filename, mode, sharing);
	switch (ret) {
	case COB_STATUS_00_SUCCESS:
		f->open_mode = mode;
		break;
	case COB_STATUS_35_NOT_EXISTS:
		if (f->flag_optional) {
			f->open_mode = mode;
			f->flag_nonexistent = 1;
			f->flag_end_of_file = 1;
			f->flag_begin_of_file = 1;
			return COB_STATUS_05_SUCCESS_OPTIONAL;
		}
		break;
	}
	return ret;

#else

	FILE			*fp;
	const char		*fmode;
	cob_linage		*lingptr;
	unsigned int		nonexistent;

	/* Note filename points to file_open_name */
	/* cob_chk_file_mapping manipulates file_open_name directly */

	cob_chk_file_mapping ();

	nonexistent = 0;
	errno = 0;
	if (access (filename, F_OK)) {
		if (errno == ENOENT) {
			if (mode != COB_OPEN_OUTPUT && f->flag_optional == 0) {
				return COB_STATUS_35_NOT_EXISTS;
			}
			nonexistent = 1;
#if 0 /* CHECKME: how to handle stuff like ENOTDIR here ?*/
		} else if (errno == ENOTDIR) {
				return COB_STATUS_30_PERMANENT_ERROR;
		} else {
			...
#endif
		}
	}

	f->file = NULL;
	f->fd = -1;

	if (f->organization != COB_ORG_LINE_SEQUENTIAL) {
		return cob_fd_file_open (f, filename, mode, sharing, nonexistent);
	}

	/* Open the file */
	switch (mode) {
	case COB_OPEN_INPUT:
		if (!cobsetptr->cob_unix_lf) {
			fmode = "r";
		} else {
			fmode = "rb";
		}
		break;
	case COB_OPEN_OUTPUT:
		if (!cobsetptr->cob_unix_lf) {
			fmode = "w";
		} else {
			fmode = "wb";
		}
		break;
	case COB_OPEN_I_O:
		if (!cobsetptr->cob_unix_lf) {
			fmode = "r+";
		} else {
			fmode = "rb+";
		}
		break;
	case COB_OPEN_EXTEND:
		/* Problem on WIN32 (tested _MSC_VER 1500 and GCC build) if file isn't there: */
		/* Both modes create the file and return a bad pointer */
		/* Mode "a+"  sets EINVAL, further actions on the file do work */
		/* Mode "ab+" doesn't set errno, but we don't want a binary file */
		/* Possible Solutions: */
		/* a) Create the file and reopen it with a+ */
		/* b) Check this stuff in EINVAL and just go on */
		if (!cobsetptr->cob_unix_lf) {
			fmode = "a+";
		} else {
			fmode = "ab+";
		}
		break;
	/* LCOV_EXCL_START */
	default:
		fmode = NULL;
		cob_runtime_error (_("invalid internal call of %s"), "cob_file_open");
		cob_fatal_error (COB_FERROR_CODEGEN);
	/* LCOV_EXCL_STOP */
	}

	if (mode == COB_OPEN_OUTPUT
	 && is_regular_or_new (filename)) {
		/* Truncated later, once the file sharing locks are set */
		int	fdmode = O_CREAT | O_RDWR;
		int	fd;
#ifdef	_WIN32
		const int	fperms = _S_IREAD | _S_IWRITE;
#else
		const int	fperms = COB_FILE_MODE;
#endif
		fdmode |= cobsetptr->cob_unix_lf ? O_BINARY : O_TEXT;
		errno = 0;
		fd = open (filename, fdmode, fperms);
		if (fd == -1
		 && errno == EACCES) {
			/* No read access */
			errno = 0;
			fd = open (filename, (fdmode & ~O_RDWR) | O_WRONLY, fperms);
		}
		fp = NULL;
		if (fd != -1) {
			fp = fdopen (fd, fmode);
			if (fp) {
				errno = 0;
			} else {
				close (fd);
			}
		}
	} else {
		errno = 0;
		fp = fopen (filename, fmode);
	}
	switch (errno) {
	case 0:
		f->open_mode = mode;
		break;
	case EINVAL:
		if (f->flag_optional && nonexistent) {
			f->open_mode = mode;
		} else {
			return COB_STATUS_30_PERMANENT_ERROR;
		}
		break;
	case ENOENT:
		if (mode == COB_OPEN_EXTEND || mode == COB_OPEN_OUTPUT) {
			return COB_STATUS_30_PERMANENT_ERROR;
		}
		if (f->flag_optional) {
			f->file = NULL;
			f->fd = -1;
			f->open_mode = mode;
			f->flag_nonexistent = 1;
			f->flag_end_of_file = 1;
			f->flag_begin_of_file = 1;
			return COB_STATUS_05_SUCCESS_OPTIONAL;
		}
		return COB_STATUS_35_NOT_EXISTS;
	case EACCES:
	case EISDIR:
	case EROFS:
		return COB_STATUS_37_PERMISSION_DENIED;
	/* CHECKME: Where does this happen?
	   Linux manpages and MSVC docs don't list that for fopen.
	   Possibly that means "out of [lock] memory" or "out of file handles"
	   for system/process/user? */
	case EAGAIN:
		return COB_STATUS_61_FILE_SHARING;
	default:
		return COB_STATUS_30_PERMANENT_ERROR;
	}

	if (unlikely (f->flag_select_features & COB_SELECT_LINAGE)) {
		if (file_linage_check (f)) {
			if (fp) {
				close_file (f, fp, -1);
			}
			return COB_STATUS_57_I_O_LINAGE;
		}
		f->flag_needs_top = 1;
		lingptr = f->linorkeyptr;
		cob_set_int (lingptr->linage_ctr, 1);
	}

	if (fp) {
		f->fd = fileno (fp);
	} else {
		f->fd = -1;
	}

	if (fp) {
		const int	ret = set_file_lock (f, filename, mode);
		if (ret) {
			f->open_mode = COB_OPEN_CLOSED;
			close_file (f, fp, -1);
			f->fd = -1;
			return ret;
		}
		if (mode == COB_OPEN_OUTPUT) {
			truncate_file (f->fd);
		}
	}
	f->file = fp;
	if (f->flag_optional && nonexistent) {
		return COB_STATUS_05_SUCCESS_OPTIONAL;
	}
	return 0;

#endif
}

static int
cob_file_close (cob_file *f, const enum cob_close_mode opt)
{
#ifdef	WITH_SEQRA_EXTFH
	return extfh_cob_file_close (f, opt);
#else

	switch (opt) {
	case COB_CLOSE_LOCK:
		/* meaning (not file-sharing related):
		   file may not be opened in *this runtime unit* again */
		/* TODO: set flag here */
		/* Fall through */
	case COB_CLOSE_NORMAL:
	case COB_CLOSE_NO_REWIND:
		if (f->organization == COB_ORG_LINE_SEQUENTIAL) {
			if (f->flag_needs_nl
			 && f->file
			 && !(f->flag_select_features & COB_SELECT_LINAGE)) {
				f->flag_needs_nl = 0;
				putc ('\n', (FILE *)f->file);
			}
		} else if (f->flag_needs_nl) {
			f->flag_needs_nl = 0;
			if (f->fd >= 0) {
				COB_CHECKED_WRITE (f->fd, "\n", 1);
			}
		}
		/* Close the file */
		close_file (f, (FILE *)f->file, f->fd);
		f->file = NULL;
		f->fd = -1;
		if (opt == COB_CLOSE_NO_REWIND) {
			f->open_mode = COB_OPEN_CLOSED;
			return COB_STATUS_07_SUCCESS_NO_UNIT;
		}
		return COB_STATUS_00_SUCCESS;
	default:
		if (f->fd >= 0 && f->open_mode != COB_OPEN_INPUT) {
			fdcobsync (f->fd);
		}
		return COB_STATUS_07_SUCCESS_NO_UNIT;
	}
#endif
}

static int
open_next (cob_file *f)
{
	if (f->flag_is_concat
	 && *f->nxt_filename != 0) {
#if 0 /* Note: file specific features are 4.x only .... */
		char	*nx = strchr (f->nxt_filename,file_setptr->cob_concat_sep[0]);
#else
		char	*nx = strchr (f->nxt_filename,cobsetptr->cob_concat_sep[0]);
#endif
		int fmode = O_BINARY;	/* without this ftell does not work on some systems */

		close_file (f, (FILE *)f->file, f->fd);
		if (f->open_mode == COB_OPEN_I_O) {
			fmode |= O_RDWR;
		} else {
			fmode |= O_RDONLY;
		}
		if (nx) {
			*nx = 0;
			f->fd = open (f->nxt_filename, fmode);
			f->nxt_filename = nx + 1;
		} else {
			f->fd = open (f->nxt_filename, fmode);
			f->flag_is_concat = 0;
			if (f->org_filename) {
				cob_free (f->org_filename);
				f->org_filename = NULL;
			}
		}
		if (f->fd == -1) {
			f->file = NULL;
		} else {
			const char *fopen_flags;
			if (cobsetptr->cob_unix_lf) {
				if (f->open_mode == COB_OPEN_INPUT) {
					fopen_flags = "rb";
				} else {
					fopen_flags = "rb+";
				}
			} else {
				if (f->open_mode == COB_OPEN_INPUT) {
					fopen_flags = "r";
				} else {
					fopen_flags = "r+";
				}
			}
			f->file = (void*)fdopen(f->fd, fopen_flags);
			return 1;
		}
	}
	return 0;
}


/* SEQUENTIAL */


/* Read record size into f->record->size
   returns -1 if no data was read, zero for success and
   and an io status otherwise */
static int set_sequential_variable_length (cob_file *f)
{
	int	bytesread;
	union {
		unsigned char	sbuff[4];
		unsigned short	sshort[2];
		unsigned int	sint;
	} recsize;
	bytesread = read (f->fd, recsize.sbuff, cob_vsq_len);
	if (unlikely (bytesread != cob_vsq_len)) {
		if (bytesread == 0) {
			return COB_STATUS_10_END_OF_FILE;
		} else {
			return COB_STATUS_39_CONFLICT_ATTRIBUTE;
		}
	}
	switch (cobsetptr->cob_varseq_type) {
	case 0:
		if (recsize.sbuff[2] || recsize.sbuff[3]) {
			/* we expect this to be 2 NULLs */
			return COB_STATUS_39_CONFLICT_ATTRIBUTE;
		}
		f->record->size = COB_MAYSWAP_16 (recsize.sshort[0]);
		break;
	case 1:
		f->record->size = COB_MAYSWAP_32 (recsize.sint);
		break;
	case 2:
		f->record->size = recsize.sint;
		break;
	default:
		f->record->size = COB_MAYSWAP_16 (recsize.sshort[0]);
		break;
	}
	return 0;
}

static int
sequential_read (cob_file *f, const int read_opts)
{
	int	bytesread;
	int bytes_to_skip = 0;
	int ret = COB_STATUS_00_SUCCESS;

#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_sequential_read (f, read_opts);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#else
	COB_UNUSED (read_opts);
#endif

again:
	if (unlikely (f->flag_operation != 0)) {
		f->flag_operation = 0;
		/* Get current file position */
		f->record_off = lseek (f->fd, (off_t)0, SEEK_CUR);
	}

	if (unlikely (f->record_min != f->record_max)) {
		int retloc = set_sequential_variable_length (f);
		if (retloc == COB_STATUS_10_END_OF_FILE
		 && open_next (f)) {
			goto again;
		}
		if (retloc != 0) {
			return retloc;
		}
		if (f->record->size < f->record_min) {
			bytes_to_skip = f->record->size - f->record_min;
			/* we'll read less data than the user expected,
			   but that's what he gets a status 04 for */
			ret = COB_STATUS_04_SUCCESS_INCOMPLETE;
		}
		if (f->record->size > f->record_max) {
			/* we need to skip the data to get to the next
			   position of the record length later and return
			   a status 04, and in any case we should not
			   read more than then max record size */
			bytes_to_skip = f->record->size - f->record_max;
			f->record->size = f->record_max;
			ret = COB_STATUS_04_SUCCESS_INCOMPLETE;
		}
	}

	/* Read record */
	bytesread = read (f->fd, f->record->data, f->record->size);
	if (bytesread == 0
	 && f->record_min == f->record_max /* otherwise checked above */
	 && open_next (f)) {
		goto again;
	}

	/* CODE-SET conversion */
	if (f->sort_collating) {
		const unsigned char *rec_end = f->record->data + bytesread;
		if (f->nconvert_fields) {
			/* CODE-SET FOR - convert specific area only */
			size_t ic;
			for (ic = 0; ic < f->nconvert_fields; ic++) {
				const cob_field to_conv = f->convert_field[ic];
				const unsigned char* to_conv_end = to_conv.data + to_conv.size;
				const unsigned char* conv_end = rec_end < to_conv_end ? rec_end : to_conv_end;
				unsigned char* p;
				for (p = to_conv.data; p < conv_end; p++) {
					*p = f->code_set_read[*p];
				}
			}
		} else {
			/* CODE-SET conversion for complete record */
			unsigned char* p;
			for (p = f->record->data; p < rec_end; p++) {
				*p = f->code_set_read[*p];
			}
		}
	}
	if (unlikely (bytesread != (int)f->record->size)) {
		if (bytesread == 0) {
			if (f->record_min != f->record_max) {
				/* in the case of variable size we got a defined size
				   from the record start first, but then could not read it
				   "completely" (we only have the record size set */
				f->record->size = 0;	/* passed on to variable_record field */
				return COB_STATUS_04_SUCCESS_INCOMPLETE;
			}
			/* in the case of fixed-lenth file we just have no data */
			return COB_STATUS_10_END_OF_FILE;
		/* LCOV_EXCL_START */
		} else if (bytesread < 0) {
			return COB_STATUS_30_PERMANENT_ERROR;
		/* LCOV_EXCL_STOP */
		}
		f->record->size = bytesread;	/* passed on to variable_record field */
	}

	if (bytes_to_skip == 0) {
		/* no record indicator to go to, so just go on */
	} else if (bytes_to_skip > 0) {
		/* we truncated the record, on to the next length indicator
			(a follow-on rewrite will use the stored offset,
			a follow-on read will get an end of file if this is too far */
		lseek (f->fd, bytes_to_skip, SEEK_CUR);
	} else {
		/* note: we leave the data not read as-is = undefined, we _may_
				    add a setting to set it to binary zero/space [or even
					do an implicit init of the rest) */
	}

	return ret;
}

static int
sequential_write (cob_file *f, const int opt)
{
	union {
		unsigned char	sbuff[4];
		unsigned short	sshort[2];
		unsigned int	sint;
	} recsize;

#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_sequential_write (f, opt);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#endif

	if (unlikely (f->flag_operation == 0)) {
		f->flag_operation = 1;
		/* Get current file position */
		f->record_off = lseek (f->fd, (off_t)0, SEEK_CUR);
	}

	/* WRITE AFTER */
	if (unlikely (opt & COB_WRITE_AFTER)) {
		if (cob_seq_write_opt (f, opt)) {
			return COB_STATUS_30_PERMANENT_ERROR;
		}
		f->flag_needs_nl = 1;
	}

	if (unlikely (f->record_min != f->record_max)) {
		/* Write record size */

		switch (cobsetptr->cob_varseq_type) {
		case 1:
			recsize.sint = COB_MAYSWAP_32 (f->record->size);
			break;
		case 2:
			recsize.sint = f->record->size;
			break;
		default:
			recsize.sint = 0;	/* Note: "3" has vsq_len as "2" */
			recsize.sshort[0] = COB_MAYSWAP_16 (f->record->size);
			break;
		}
		COB_CHECKED_WRITE (f->fd, recsize.sbuff, cob_vsq_len);
	}

	/* Write record */
	COB_CHECKED_WRITE (f->fd, f->record->data, f->record->size);

	/* WRITE BEFORE */
	if (unlikely (opt & COB_WRITE_BEFORE)) {
		if (cob_seq_write_opt (f, opt)) {
			return COB_STATUS_30_PERMANENT_ERROR;
		}
		f->flag_needs_nl = 0;
	}

	return COB_STATUS_00_SUCCESS;
}

static int
sequential_rewrite (cob_file *f, const int opt)
{
#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_sequential_rewrite (f, opt);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#else
	COB_UNUSED (opt);
#endif
	f->flag_operation = 1;
#if 1 /* old operation, going backwards */
	if (lseek (f->fd, -(off_t) f->record->size, SEEK_CUR) == (off_t)-1) {
#else /* new one 4x, from the known file position */
	if (lseek (f->fd, f->record_off, SEEK_CUR) == (off_t)-1) {
#endif
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	/* note: we checked for correct rcord->size in the caller */
	COB_CHECKED_WRITE (f->fd, f->record->data, f->record->size);
	return COB_STATUS_00_SUCCESS;
}

/* LINE SEQUENTIAL */

#define IS_BAD_CHAR(x) (x < ' ' && x != COB_CHAR_BS && x != COB_CHAR_ESC \
					 && x != COB_CHAR_FF && x != COB_CHAR_SI && x != COB_CHAR_TAB)

#if defined (COB_EXPERIMENTAL)
#ifdef COB_EBCDIC_MACHINE
#define IS_NOT_PRINTABLE(x)	(x > 0x40 && !isprint (x))
#else
#define IS_NOT_PRINTABLE(x)	(x > 0x7E && !isprint (x))
#endif
#endif

static int
lineseq_read (cob_file *f, const int read_opts)
{
	FILE	*fp;
	unsigned char	*dataptr;
	size_t		i = 0;
	int		n;
	int		sts = COB_STATUS_00_SUCCESS;

#ifdef	WITH_SEQRA_EXTFH
	int		extfh_ret;
#endif

#if defined (COB_EXPERIMENTAL) && defined (HAVE_SETLOCALE)
	char	*previous_locale = NULL;

	if (cobsetptr->cob_ls_validate
	 && cobglobptr->cob_locale_ctype) {
		previous_locale = setlocale (LC_CTYPE, NULL);
		setlocale (LC_CTYPE, cobglobptr->cob_locale_ctype);
	}
#endif

#ifdef	WITH_SEQRA_EXTFH
	extfh_ret = extfh_sequential_read (f, read_opts);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		sts = extfh_ret;
		goto End;
	}
#else
	COB_UNUSED (read_opts);
#endif

	dataptr = f->record->data;
again:
	fp = (FILE *)f->file;
	/* save last position at start of line; needed for REWRITE (I-O only) */
	if (f->open_mode == COB_OPEN_I_O) {
		f->record_off = ftell (fp);
		/* Note: at least on Win32 the offset resolved does only return the right values
		   when file was opened in binary mode -> cob_unix_lf; as an alternative
		   we could increment the record_off field on each read/write; this would
		   possibly improve performance, too */
	}
	for (; ;) {
		n = getc (fp);
		if (unlikely (n == EOF)) {
			if (!i) {
				if (open_next (f)) {
					goto again;
				}
				sts = COB_STATUS_10_END_OF_FILE;
				goto End;
			} else {
				break;
			}
		}
		if (n == '\r') {
			int next = getc (fp);
			if (next == '\n') {
				/* next is LF -> so ignore CR */
				n = '\n';
			} else {
				/* looks like \r was part of the data,
				   re-position and pass to COBOL data
				   after validation */
				fseek (fp, -1, SEEK_CUR);
			}
		}
		if (n == '\n') {
			break;
		}
		/* CODE-SET conversion for complete record */
		if (n < UCHAR_MAX && f->sort_collating && !f->nconvert_fields) {
			n = f->code_set_read[(unsigned char)n];
		}
#if 0 /* Note: file specific features are 4.x only ... */
		if (f->file_features & COB_FILE_LS_VALIDATE) {
#else
		if (cobsetptr->cob_ls_validate
		 && !f->flag_line_adv
		 && !f->nconvert_fields) {
#endif
			if (IS_BAD_CHAR (n)) {
				sts = COB_STATUS_09_READ_DATA_BAD;
#if defined (COB_EXPERIMENTAL)
			} else if (cobsetptr->cob_ls_validate > 1
			        && IS_NOT_PRINTABLE (n)) {
				sts = COB_STATUS_0P_NOT_PRINTABLE;
#endif
			}
		} else
		if (cobsetptr->cob_ls_nulls) {
			if (n == 0) {
				n = getc (fp);
				/* NULL-Encoded -> should be less than a space */
				if (n == EOF || (unsigned char)n >= ' ') {
					sts = COB_STATUS_71_BAD_CHAR;
					goto End;
				}
			/* Not NULL-Encoded, may not be less than a space */
			} else if (!f->nconvert_fields && (unsigned char)n < ' ') {
				sts = COB_STATUS_71_BAD_CHAR;
				goto End;
			}
		}
#if 0	/* From trunk - CHECKME: When should this be done?
	   Only for LS_VALIDATE / LS_NULLS? */
		/* Skip NEW PAGE on reading */
		if (n == '\f') {
			continue;
		}
#endif
		if (i < f->record_max) {
			*dataptr++ = (unsigned char)n;
			i++;
			if (i == f->record_max
			 && (cobsetptr->cob_ls_split)) {
				/* If record is too long, then simulate end
				 * so balance becomes the next record read */
				long	k;
				n = getc (fp);
				if (n == '\r') {
					n = getc (fp);
					k = -2;
				} else {
					k = -1;
				}
				if (n != '\n') {
					fseek (fp, k, SEEK_CUR);
					sts = COB_STATUS_06_READ_TRUNCATE;
				}
				break;
			}
		} else
		if (i == f->record_max) {
			sts = COB_STATUS_04_SUCCESS_INCOMPLETE;
		}
	}
	/* CODE-SET FOR - convert specific area only */
	if (f->sort_collating && f->nconvert_fields) {
		const unsigned char *rec_end = f->record->data + i;
		size_t ic;
		for (ic = 0; ic < f->nconvert_fields; ic++) {
			const cob_field to_conv = f->convert_field[ic];
			const unsigned char *to_conv_end = to_conv.data + to_conv.size;
			const unsigned char *conv_end = rec_end < to_conv_end ? rec_end : to_conv_end;
			unsigned char *p;
			for (p = to_conv.data; p < conv_end; p++) {
				n = *p = f->code_set_read[*p];
#if 0 /* Note: file specific features are 4.x only ... */
				if (f->file_features & COB_FILE_LS_VALIDATE) {
#else
				if (cobsetptr->cob_ls_validate
				 && !f->flag_line_adv) {
#endif
					if (IS_BAD_CHAR (n)) {
						sts = COB_STATUS_09_READ_DATA_BAD;
#if defined (COB_EXPERIMENTAL) && defined (HAVE_SETLOCALE)
					} else if (cobsetptr->cob_ls_validate > 1
							&& IS_NOT_PRINTABLE (n)) {
						sts = COB_STATUS_0P_NOT_PRINTABLE;
#endif
					}
				}
			}
		}
	}
	if (i < f->record_max) {
		/* Fill the record with spaces */
		memset ((unsigned char *)f->record->data + i, ' ',
			f->record_max - i);
	}
	f->record->size = i;
#ifdef READ_WRITE_NEEDS_FLUSH
	if (f->open_mode == COB_OPEN_I_O) {	/* Required on some systems */
		fflush (fp);
	}
#endif
End:
#if defined (COB_EXPERIMENTAL) && defined (HAVE_SETLOCALE)
	if (previous_locale) {
		setlocale (LC_CTYPE, previous_locale);
	}
#endif
	return sts;
}

/* Determine the size to be written */
static size_t
lineseq_size (cob_file *f)
{
	size_t size,i;
#if 0 /* Note: file specific features are 4.x only ... */
	if ((f->file_features & COB_FILE_LS_FIXED)) {
#else
	if (unlikely (cobsetptr->cob_ls_fixed != 0)) {
#endif
		return f->record->size;
	}
	if (f->variable_record) {
		f->record->size = (size_t)cob_get_int (f->variable_record);
		if (f->record->size > f->record_max) {
			/* CHECKME: doing this silently without any feedback (io status)
			   seems wrong */
			f->record->size = f->record_max;
		}
	}
	if (f->record->size < f->record_min) {
		f->record->size = f->record_min;
	}
	if (f->record->size == 0) {
		return 0;
	}
	for (i = f->record->size - 1; ; --i) {
		if (f->record->data[i] != ' ') {
			i++;
			break;
		}
		if (i == 0) break;
	}
	size = i;
	return size;
}

static int
lineseq_write (cob_file *f, const int opt)
{
	FILE	*fp = (FILE *)f->file;
	const size_t		size = f->record->size;
	int			ret;

#ifdef	WITH_SEQRA_EXTFH
	int		extfh_ret;

	extfh_ret = extfh_sequential_write (f, opt);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#endif

	if (unlikely (f->flag_select_features & COB_SELECT_LINAGE)) {
		if (f->flag_needs_top) {
			const cob_linage		*lingptr = f->linorkeyptr;
			register int i = lingptr->lin_top;
			f->flag_needs_top = 0;
			while (i-- > 0) {
				COB_CHECKED_FPUTC ('\n', fp);
			}
		}
	}
	/* WRITE AFTER */
	if (opt & COB_WRITE_AFTER) {
		ret = cob_file_write_opt (f, opt);
		if (ret) {
			return ret;
		}
		f->flag_needs_nl = 1;
	}

	/* save last position at start of line; needed for REWRITE (I-O only) */
	if (f->open_mode == COB_OPEN_I_O) {
		f->record_off = ftell (fp);
		/* Note: at least on Win32 the offset resolved does only return the right values
		   when file was opened in binary mode -> cob_unix_lf; as an alternative
		   we could increment the record_off field on each read/write; this would
		   possibly improve performance, too */
	}

	/* Write to the file */
	if (size) {
		errno = 0;
#if 0 /* Note: file specific features are 4.x only ... */
		if ((f->file_features & COB_FILE_LS_VALIDATE)) {
#else
		if (cobsetptr->cob_ls_validate
		 && !f->flag_line_adv
		 && !f->sort_collating /* pre-validated */) {
#endif
			register unsigned char	*p = f->record->data;
			const unsigned char *p_max = p + size;
			while (p < p_max) {
				if (IS_BAD_CHAR (*p)) {
					return COB_STATUS_71_BAD_CHAR;
				}
				p++;
			}
			COB_CHECKED_FWRITE (fp, f->record->data, size);
		} else if (cobsetptr->cob_ls_nulls) {
			register unsigned char	*p = f->record->data;
			const unsigned char *p_max = p + size;
			while (p < p_max) {
				if (*p < ' ') {
					COB_CHECKED_FPUTC (0, fp);
				}
				COB_CHECKED_FPUTC (*p++, fp);
			}
		} else {
			COB_CHECKED_FWRITE (fp, f->record->data, size);
		}
	}

	if (unlikely (f->flag_select_features & COB_SELECT_LINAGE)) {
		COB_CHECKED_FPUTC ('\n', fp);
	} else if (cobsetptr->cob_ls_uses_cr) {
		if ((opt & COB_WRITE_PAGE)
		 || (opt & COB_WRITE_BEFORE && f->flag_needs_nl)) {
			COB_CHECKED_FPUTC ('\r', fp);
		} else if ((opt == 0) ) {
			COB_CHECKED_FPUTC ('\r', fp);
		}
	}

	if ((opt == 0)
	&& !(f->flag_select_features & COB_SELECT_LINAGE)
#if 0 /* TODO: activate on merge of file_features from trunk */
	&& ((f->file_features & COB_FILE_LS_LF)
	 || (f->file_features & COB_FILE_LS_CRLF))
#endif
	){
		/* At least add 1 LF */
		COB_CHECKED_FPUTC ('\n', fp);
		f->flag_needs_nl = 0;
	}

	/* WRITE BEFORE */
	if (opt & COB_WRITE_BEFORE) {
		ret = cob_file_write_opt (f, opt);
		if (ret) {
			return ret;
		}
		f->flag_needs_nl = 0;
	}
#ifdef READ_WRITE_NEEDS_FLUSH
	if (f->open_mode == COB_OPEN_I_O)	/* Required on some systems */
		fflush (fp);
#endif

	return COB_STATUS_00_SUCCESS;
}

static int
lineseq_rewrite (cob_file *f, const int opt)
{
	FILE	*fp = (FILE *)f->file;
	const size_t		size = f->record->size;
	size_t		psize, slotlen;
	off_t		curroff;

	COB_UNUSED (opt);
#if 0 /* pipes are GC4+ only feature */
	if (f->flag_is_pipe)
		return COB_STATUS_30_PERMANENT_ERROR;
#endif

	curroff = ftell (fp);	/* Current file position */

	psize = size;
	slotlen = curroff - f->record_off - 1;
#if 0 /* Note: file specific features are 4.x only ... */
	if ((f->file_features & COB_FILE_LS_CRLF)) {
		slotlen--;
	}
	if ((f->file_features & COB_FILE_LS_NULLS)) {
#else
	if (cobsetptr->cob_ls_uses_cr) {
		/* CHECKME: likely also needed if not opened with unix-lf */
		slotlen--;
	}
	if (cobsetptr->cob_ls_nulls) {
#endif
		register unsigned char	*p = f->record->data;
		const unsigned char *p_max = p + size;
		while (p < p_max) {
			if (*p++ < ' ') {
				psize++;
			}
		}
	}

	if (psize > slotlen) {
		return COB_STATUS_44_RECORD_OVERFLOW;
	}

	if (fseek (fp, (off_t)f->record_off, SEEK_SET) != 0) {
		return COB_STATUS_30_PERMANENT_ERROR;
	}

	/* Write to the file */
	if (size > 0) {
#if 0 /* Note: file specific features are 4.x only ... */
		if ((f->file_features & COB_FILE_LS_VALIDATE)) {
#else
		if (cobsetptr->cob_ls_validate
		 && !f->flag_line_adv) {
#endif
			register unsigned char	*p = f->record->data;
			const unsigned char *p_max = p + size;
			while (p < p_max) {
				if (IS_BAD_CHAR (*p)) {
					return COB_STATUS_71_BAD_CHAR;
				}
				p++;
			}
			COB_CHECKED_FWRITE (fp, f->record->data, size);
		} else
#if 0 /* Note: file specific features are 4.x only ... */
		if ((f->file_features & COB_FILE_LS_NULLS)) {
#else
		if (cobsetptr->cob_ls_nulls) {
#endif
			register unsigned char	*p = f->record->data;
			const unsigned char *p_max = p + size;
			unsigned char *last_p = p;
			while (p < p_max) {
				if (*p < ' ') {
					if (p > last_p) {
						COB_CHECKED_FWRITE (fp, last_p, p_max - last_p);
					}
					COB_CHECKED_FPUTC (0x00, fp);
					COB_CHECKED_FPUTC (*p++, fp);
					last_p = p;
				} else {
					p++;
				}
			}
			if (last_p < p_max) {
				COB_CHECKED_FWRITE (fp, last_p, p_max - last_p);
			}
		} else {
			COB_CHECKED_FWRITE (fp, f->record->data, size);
		}
		if (psize < slotlen) {
			/* In case new record was shorter, pad with spaces */
			register size_t i;
			for (i = psize; i < slotlen; i++) {
				COB_CHECKED_FPUTC (' ', fp);
			}
		}
	}

	if (fseek (fp, curroff, SEEK_SET) != 0) {
		return COB_STATUS_30_PERMANENT_ERROR;
	}
#ifdef READ_WRITE_NEEDS_FLUSH
	if (f->open_mode == COB_OPEN_I_O)	/* Required on some systems */
		fflush (fp);
#endif

	return COB_STATUS_00_SUCCESS;
}

/* RELATIVE */

static int
relative_start (cob_file *f, const int cond, cob_field *k)
{
	off_t		off;
	size_t		relsize;
	int		kindex;
	int		ksindex;
	int		kcond;
	struct stat	st;

#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_relative_start (f, cond, k);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#endif

	if (fstat (f->fd, &st) != 0 || st.st_size == 0) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}

	relsize = f->record_max + sizeof (f->record->size);

	/* Get the index */
	switch (cond) {
	case COB_FI:
		kcond = COB_GE;
		kindex = 0;
		break;
	case COB_LA:
		kcond = COB_LE;
		kindex = st.st_size / relsize;
		kindex--;
		break;
	case COB_LT:
	case COB_LE:
		kcond = cond;
		kindex = cob_get_int (k) - 1;
		/* Check against current file size */
		ksindex = st.st_size / relsize;
		ksindex--;
		if (kindex > ksindex) {
			kindex = ksindex;
			if (cond == COB_LT) {
				/* Cater for decrement below */
				kindex++;
			}
		}
		break;
	default:
		kcond = cond;
		kindex = cob_get_int (k) - 1;
		break;
	}

	if (kindex < 0) {
		/* Only valid ops are GE and GT in this case */
		switch (kcond) {
		case COB_GE:
			kindex = 0;
			break;
		case COB_GT:
			/* Set to cater for increment below */
			kindex = -1;
			break;
		default:
			return COB_STATUS_23_KEY_NOT_EXISTS;
		}
	}

	if (kcond == COB_LT) {
		kindex--;
		if (kindex < 0) {
			return COB_STATUS_23_KEY_NOT_EXISTS;
		}
	} else if (kcond == COB_GT) {
		kindex++;
	}

	f->flag_operation = 0;

	/* Seek index */
	for (;;) {
		if (kindex < 0) {
			break;
		}
		off = (off_t)kindex * relsize;
		if (off >= st.st_size) {
			if (kcond == COB_LT || kcond == COB_LE) {
				kindex--;
				continue;
			}
			break;
		}
		if (lseek (f->fd, off, SEEK_SET) == (off_t)-1) {
			break;
		}

		/* Check if a valid record */
		if (read (f->fd, &f->record->size, sizeof (f->record->size))
		    == sizeof (f->record->size) && f->record->size > 0) {
#if	0	/* RXWRXW - Set key - COBOL standards */
			cob_set_int (k, kindex + 1);
#endif
			lseek (f->fd, off, SEEK_SET);
			return COB_STATUS_00_SUCCESS;
		}

		switch (kcond) {
		case COB_EQ:
			return COB_STATUS_23_KEY_NOT_EXISTS;
		case COB_LT:
		case COB_LE:
			kindex--;
			break;
		case COB_GT:
		case COB_GE:
			kindex++;
			break;
		}
	}
	return COB_STATUS_23_KEY_NOT_EXISTS;
}

static int
relative_read (cob_file *f, cob_field *k, const int read_opts)
{
	off_t	off;
	size_t	relsize;
	int	relnum;
#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_relative_read (f, k, read_opts);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#else
	COB_UNUSED (read_opts);
#endif

	if (unlikely (f->flag_operation != 0)) {
		f->flag_operation = 0;
		lseek (f->fd, (off_t)0, SEEK_CUR);
	}

	relnum = cob_get_int (k) - 1;
	if (relnum < 0) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	relsize = f->record_max + sizeof (f->record->size);
	off = (off_t)relnum * relsize;
	if (lseek (f->fd, off, SEEK_SET) == (off_t)-1 ||
	    read (f->fd, &f->record->size, sizeof (f->record->size))
		   != sizeof (f->record->size)) {
			return COB_STATUS_23_KEY_NOT_EXISTS;
	}

	if (f->record->size == 0) {
		lseek (f->fd, off, SEEK_SET);
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}

	if (read (f->fd, f->record->data, f->record_max) != (int)f->record_max) {
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	return COB_STATUS_00_SUCCESS;
}

static int
relative_read_next (cob_file *f, const int read_opts)
{
	off_t	curroff;
	off_t	relsize;
	int		relnum;
	int		bytesread;
	cob_u32_t	moveback;
	struct stat	st;

#ifdef	WITH_SEQRA_EXTFH
	int		extfh_ret;

	extfh_ret = extfh_relative_read_next (f, read_opts);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#endif

	if (unlikely (f->flag_operation != 0)) {
		f->flag_operation = 0;
		lseek (f->fd, (off_t)0, SEEK_CUR);
	}

	relsize = ((off_t) f->record_max) + sizeof (f->record->size);
	if (fstat (f->fd, &st) != 0 || st.st_size == 0) {
		return COB_STATUS_10_END_OF_FILE;
	}
	/* LCOV_EXCL_START */
	if (st.st_size < relsize) {
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	/* LCOV_EXCL_STOP */

	curroff = lseek (f->fd, (off_t)0, SEEK_CUR);
	moveback = 0;

	switch (read_opts & COB_READ_MASK) {
	case COB_READ_FIRST:
		curroff = lseek (f->fd, (off_t)0, SEEK_SET);
		break;
	case COB_READ_LAST:
		curroff = st.st_size - relsize;
		curroff = lseek (f->fd, curroff, SEEK_SET);
		moveback = 1;
		break;
	case COB_READ_PREVIOUS:
		if (f->flag_first_read) {
			break;
		} else if (curroff > relsize) {
			curroff -= (relsize * 2);
			curroff = lseek (f->fd, curroff, SEEK_SET);
		} else {
			return COB_STATUS_10_END_OF_FILE;
		}
		moveback = 1;
		break;
	case COB_READ_NEXT:
	default:
		break;
	}

	for (;;) {
		bytesread = read (f->fd, &f->record->size, sizeof (f->record->size));
		if (bytesread != sizeof (f->record->size)) {
			if (bytesread != 0) {
				return COB_STATUS_30_PERMANENT_ERROR;
			} else {
				break;
			}
		}

		if (f->record->size > 0) {
			if (read (f->fd, f->record->data, f->record_max) != (int)f->record_max) {
				return COB_STATUS_30_PERMANENT_ERROR;
			}
			if (f->keys[0].field) {
				relnum = (int)((curroff / relsize) + 1);
				cob_set_int (f->keys[0].field, 0);
				if (cob_add_int (f->keys[0].field, relnum,
						 COB_STORE_KEEP_ON_OVERFLOW) != 0) {
					/* reset position after read */
					(void) lseek (f->fd, curroff, SEEK_SET);
					return COB_STATUS_14_OUT_OF_KEY_RANGE;
				}
			}
			if (moveback) {
				curroff -= relsize;
				curroff = lseek (f->fd, curroff, SEEK_SET);
			}
			return COB_STATUS_00_SUCCESS;
		}
		if (moveback) {
			if (curroff > relsize) {
				curroff -= (relsize * 2);
				curroff = lseek (f->fd, curroff, SEEK_SET);
			} else {
				break;
			}
		} else {
			curroff = lseek (f->fd, (off_t) f->record_max, SEEK_CUR);
		}
	}
	return COB_STATUS_10_END_OF_FILE;
}

static int
relative_write (cob_file *f, const int opt)
{
	off_t	off;
	size_t	size;
	size_t	relsize;
	int	i;
	int	kindex;
#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_relative_write (f, opt);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#else
	COB_UNUSED (opt);
#endif

	if (unlikely (f->flag_operation == 0)) {
		f->flag_operation = 1;
		lseek (f->fd, (off_t)0, SEEK_CUR);
	}

	relsize = f->record_max + sizeof (f->record->size);
	if (f->access_mode != COB_ACCESS_SEQUENTIAL) {
		kindex = cob_get_int (f->keys[0].field) - 1;
		if (kindex < 0) {
			return COB_STATUS_24_KEY_BOUNDARY;
		}
		off = ((off_t)relsize * kindex);
		if (lseek (f->fd, off, SEEK_SET) == (off_t)-1) {
			return COB_STATUS_24_KEY_BOUNDARY;
		}
		if (read (f->fd, &size, sizeof (size)) > 0) {
			if (size > 0) {
				return COB_STATUS_22_KEY_EXISTS;
			}
		}
	} else {
		off = lseek (f->fd, (off_t)0, SEEK_CUR);
	}
	/* reset position after read;
	   TODO: add a test case (when disabled: internal tests pass,
	   NIST IX fail) */
	(void)lseek (f->fd, off, SEEK_SET);

	COB_CHECKED_WRITE (f->fd, &f->record->size, sizeof (f->record->size));
	COB_CHECKED_WRITE (f->fd, f->record->data, f->record_max);

	/* Update RELATIVE KEY */
	if (f->access_mode == COB_ACCESS_SEQUENTIAL) {
		if (f->keys[0].field) {
			off += relsize;
			i = (int)(off / relsize);
			cob_set_int (f->keys[0].field, i);
		}
	}

	return COB_STATUS_00_SUCCESS;
}

static int
relative_rewrite (cob_file *f, const int opt)
{
	off_t	off;
	size_t	relsize;
	int	relnum;
#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_relative_rewrite (f, opt);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#else
	COB_UNUSED (opt);
#endif

	f->flag_operation = 1;
	if (f->access_mode == COB_ACCESS_SEQUENTIAL) {
		lseek (f->fd, -(off_t) f->record_max, SEEK_CUR);
	} else {
		relsize = f->record_max + sizeof (f->record->size);
		relnum = cob_get_int (f->keys[0].field) - 1;
		if (relnum < 0) {
			return COB_STATUS_24_KEY_BOUNDARY;
		}
		off = (off_t)relnum * relsize;
		if (lseek (f->fd, off, SEEK_SET) == (off_t)-1 ||
		    read (f->fd, &f->record->size, sizeof (f->record->size))
			   != sizeof (f->record->size)) {
				return COB_STATUS_23_KEY_NOT_EXISTS;
		}
		lseek (f->fd, (off_t)0, SEEK_CUR);
	}

	COB_CHECKED_WRITE (f->fd, f->record->data, f->record_max);
	return COB_STATUS_00_SUCCESS;
}

static int
relative_delete (cob_file *f)
{
	off_t	off;
	size_t	relsize;
	int	relnum;
#ifdef	WITH_SEQRA_EXTFH
	int	extfh_ret;

	extfh_ret = extfh_relative_delete (f);
	if (extfh_ret != COB_NOT_CONFIGURED) {
		return extfh_ret;
	}
#endif

	f->flag_operation = 1;
	relnum = cob_get_int (f->keys[0].field) - 1;
	if (relnum < 0) {
		return COB_STATUS_24_KEY_BOUNDARY;
	}
	relsize = f->record_max + sizeof (f->record->size);
	off = (off_t)relnum * relsize;
	if (lseek (f->fd, off, SEEK_SET) == (off_t)-1
	 || read (f->fd, &f->record->size, sizeof (f->record->size))
		 != sizeof (f->record->size)) {
			return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	/* reset position after read;
	   TODO: add a test case (when disabled: internal tests pass,
	   NIST IX fail) */
	(void)lseek (f->fd, off, SEEK_SET);

	f->record->size = 0;
	COB_CHECKED_WRITE (f->fd, &f->record->size, sizeof (f->record->size));
	lseek (f->fd, (off_t) f->record_max, SEEK_CUR);
	return COB_STATUS_00_SUCCESS;
}

/* INDEXED */

#ifdef	WITH_ANY_ISAM

/* Translate ISAM status to COBOL status */
static int
fisretsts (const int default_status)
{
	switch (ISERRNO) {
	case 0:
		return COB_STATUS_00_SUCCESS;
	case ENOREC:
		return COB_STATUS_23_KEY_NOT_EXISTS;
	case EENDFILE:
		if (default_status != COB_STATUS_23_KEY_NOT_EXISTS) {
			return COB_STATUS_10_END_OF_FILE;
		}
		break;
	case EDUPL:
	case EKEXISTS:
		return COB_STATUS_22_KEY_EXISTS;
	case EPERM:
	case EACCES:
	case EISDIR:
		return COB_STATUS_37_PERMISSION_DENIED;
	case ENOENT:
		return COB_STATUS_35_NOT_EXISTS;
	case EBADFILE:
		return COB_STATUS_30_PERMANENT_ERROR;
	case ELOCKED:
		return COB_STATUS_51_RECORD_LOCKED;
	case EDEADLK:
		return COB_STATUS_52_DEAD_LOCK;
	case EFLOCKED:
		return COB_STATUS_61_FILE_SHARING;
	case ENOCURR:
		if (default_status != COB_STATUS_10_END_OF_FILE) {
			return COB_STATUS_21_KEY_INVALID;
		}
		break;
	default:
		break;
	}
	return default_status;
}

/* Free memory for indexfile packet */

static void
freefh (struct indexfile *fh)
{
	if (fh == NULL) {
		return;
	}
	if (fh->filename) {
		cob_free ((void *)fh->filename);
	}
	if (fh->savekey) {
		cob_free ((void *)fh->savekey);
	}
	if (fh->recwrk) {
		cob_free ((void *)fh->recwrk);
	}
	cob_free ((void *)fh);
}

/* Restore ISAM file positioning */
static void
restorefileposition (cob_file *f)
{
	struct indexfile	*fh = f->file;

	if (fh->saverecnum >= 0) {
		struct keydesc	*key = &fh->key[f->curkey];
		struct keydesc	k0 = { 0 };
		/* Switch back to index */
		ISRECNUM = fh->saverecnum;
		/* Switch to recnum mode */
		isstart (fh->isfd, &k0, 0, (void *)fh->recwrk, ISEQUAL);
		/* Read by record number */
		isread (fh->isfd, (void *)fh->recwrk, ISEQUAL);
		/* Read by current key value */
		isstart (fh->isfd, key, 0, (void *)fh->recwrk, ISGTEQ);
		isread (fh->isfd, (void *)fh->recwrk, ISGTEQ);
		while (ISRECNUM != fh->saverecnum) {
			/* Read back into position */
			if (isread (fh->isfd, (void *)fh->recwrk, ISNEXT)) {
				break;
			}
		}
		if (ISRECNUM == fh->saverecnum) {
			if (fh->readdir == ISNEXT) {
				/* Back off by one so next read gets this */
				isread (fh->isfd, (void *)fh->recwrk, ISPREV);
			} else {
				isread (fh->isfd, (void *)fh->recwrk, ISNEXT);
			}
		}
	} else if (fh->readdone && f->curkey == 0) {
		struct keydesc *key = &fh->key[0];
		indexed_restorekey(fh, NULL, 0);
		isstart (fh->isfd, key, 0, (void *)fh->recwrk, ISGTEQ);
	}
}

/* Save ISAM file positioning information for later 'restorefileposition' */

static void
savefileposition (cob_file *f)
{
	struct indexfile	*fh;

	fh = f->file;
	if (f->curkey >= 0 && fh->readdir != -1) {
		/* Switch back to index */
		if (fh->wrkhasrec != fh->readdir) {
			fh->eofpending = 0;
			fh->wrkhasrec = 0;
			/* Read next record in file */
			if (isread (fh->isfd, (void *)fh->recwrk, fh->readdir)) {
				fh->saverecnum = -1;
				fh->saveerrno = ISERRNO;
				if (fh->saveerrno == EENDFILE ||
				    fh->saveerrno == ENOREC)  {
					fh->eofpending = fh->readdir;
				}
			} else {
				fh->saverecnum = ISRECNUM;
				fh->saveerrno = 0;
			}
			/* Restore saved record data */
			memcpy (fh->recwrk, f->record->data, f->record_max);
		}
	} else {
		fh->saverecnum = -1;
	}
}
#endif	/* WITH_ANY_ISAM */

#ifdef	WITH_DB

#if	0	/* RXWRXW - BDB msg */
static void
bdb_msgcall_set (DB_ENV *dbe, const char *err)
{
	COB_UNUSED (dbe);

	cob_runtime_error (_("BDB error: %s"), err);
	/* FIXME: check if possible to be passed to original caller returning status 39 */
	cob_hard_failure ()
}

static void
bdb_errcall_set (DB_ENV *dbe, const char *prefix, const char *err)
{
	COB_UNUSED (dbe);

	cob_runtime_error (_("BDB error: %s %s"), prefix, err);
	/* FIXME: check if possible to be passed to original caller returning status 39 */
	cob_hard_failure ()
}
#endif

static int
join_environment (void)
{
	cob_u32_t	flags;
	int		ret;

	ret = db_env_create (&bdb_env, 0);
	if (ret) {
		cob_runtime_error (_("cannot join BDB environment (%s), error: %d %s"),
				   "env_create", ret, db_strerror (ret));
		return ret;
	}
	cob_settings_fileio ();
	bdb_env->set_cachesize (bdb_env, 0, 2*1024*1024, 0);
	bdb_env->set_alloc (bdb_env, cob_malloc, realloc, cob_free);
	flags = DB_CREATE | DB_INIT_MPOOL | DB_INIT_CDB;
	ret = bdb_env->open (bdb_env, cobsetptr->bdb_home, flags, 0);
	if (ret) {
		cob_runtime_error (_("cannot join BDB environment (%s), error: %d %s"),
				   "env->open", ret, db_strerror (ret));
		bdb_env->close (bdb_env, 0);
		bdb_env = NULL;
		return ret;
	}
#if (DB_VERSION_MAJOR > 4) || ((DB_VERSION_MAJOR == 4) && (DB_VERSION_MINOR > 1))
	bdb_env->get_data_dirs (bdb_env, &bdb_data_dir);
#endif
	bdb_env->lock_id (bdb_env, &bdb_lock_id);
	bdb_env->set_lk_detect (bdb_env, DB_LOCK_DEFAULT);
	return 0;
}

static void
set_dbt (struct indexed_file *p, DBT *dbt, const char *key, const unsigned int keylen)
{
	size_t	len = keylen + p->filenamelen + 1;
	if (len > rlo_size) {
		record_lock_object = cob_realloc (record_lock_object, rlo_size, len);
		rlo_size = len;
	}
	memcpy ((char *)record_lock_object, p->filename,
		(size_t)(p->filenamelen + 1));
	memcpy ((char *)record_lock_object + p->filenamelen + 1, key,
		(size_t)keylen);
	memset (dbt, 0, sizeof (DBT));
	dbt->size = (cob_dbtsize_t) len;
	dbt->data = record_lock_object;
}

/* Impose lock on 'file' using BDB locking */
static int
lock_file (cob_file *f, char *filename, int lock_mode)
{
	struct indexed_file *p = f->file;
	int			ret;
	DBT			dbt;

	p->file_lock_set = 0;
	memset (&dbt, 0, sizeof (dbt));
	dbt.size = (cob_dbtsize_t)strlen (filename);
	dbt.data = filename;
	ret = bdb_env->lock_get (bdb_env, bdb_lock_id, DB_LOCK_NOWAIT,
		&dbt, lock_mode, &p->bdb_file_lock);

	switch (ret) {
	case 0:
		p->file_lock_set = 1;
		break;
	case DB_LOCK_DEADLOCK:
		return COB_STATUS_52_DEAD_LOCK;
	case DB_LOCK_NOTGRANTED:
		return COB_STATUS_61_FILE_SHARING;
	default:
		cob_runtime_error (_("BDB (%s), error: %d %s"),
			"file lock_get", ret, db_strerror (ret));
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	return ret;
}

/* Impose lock on record */
static int
lock_record (cob_file *f, const char *key, const unsigned int keylen)
{
	struct indexed_file	*p = f->file;
	DBT			dbt;
	int			ret;

	set_dbt (p, &dbt, key, keylen);
	ret = bdb_env->lock_get (bdb_env, p->bdb_lock_id, DB_LOCK_NOWAIT,
				&dbt, DB_LOCK_WRITE, &p->bdb_record_lock);
	if (!ret) {
		p->record_locked = 1;
	}
	if (ret == DB_LOCK_NOTGRANTED) {
		return COB_STATUS_51_RECORD_LOCKED;
	}
	if (ret) {
		cob_runtime_error (_("BDB (%s), error: %d %s"),
			"lock_get", ret, db_strerror (ret));
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	return ret;
}

static int
test_record_lock (cob_file *f, const char *key, const unsigned int keylen)
{
	struct indexed_file	*p = f->file;
	DBT			dbt;
	DB_LOCK			test_lock;
	int			ret;

	set_dbt (p, &dbt, key, keylen);
	ret = bdb_env->lock_get (bdb_env, p->bdb_lock_id, DB_LOCK_NOWAIT,
				&dbt, DB_LOCK_WRITE, &test_lock);
	if (!ret) {
		/* Release lock just acquired */
		ret = bdb_env->lock_put (bdb_env, &test_lock);
	}
	if (ret == DB_LOCK_NOTGRANTED) {
		return COB_STATUS_51_RECORD_LOCKED;
	}
	if (ret) {
		cob_runtime_error (_ ("BDB (%s), error: %d %s"),
			"lock_get", ret, db_strerror (ret));
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	return ret;
}

static int
unlock_record (cob_file *f)
{
	struct indexed_file	*p = f->file;
	int ret;

	if (p->record_locked == 0) {
		return 0;
	}
	p->record_locked = 0;
	ret = bdb_env->lock_put (bdb_env, &p->bdb_record_lock);
	if (ret) {
		cob_runtime_error (_ ("BDB (%s), error: %d %s"),
			"lock_put", ret, db_strerror (ret));
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	return ret;
}

static int
unlock_file (cob_file *f)
{
	struct indexed_file *p = f->file;

	if (p->file_lock_set) {
		int ret = bdb_env->lock_put (bdb_env, &p->bdb_file_lock);
		p->file_lock_set = 0;
		return ret;
	}
	return 0;
}

/* Get the next number in a set of duplicates */
static unsigned int
get_dupno (cob_file *f, const cob_u32_t i)
{
	struct indexed_file	*p = f->file;
	int			ret;
	unsigned int		dupno;

	dupno = 0;
	bdb_setkey(f, i);
	memcpy (p->temp_key, p->key.data, (size_t)p->maxkeylen);
	p->db[i]->cursor (p->db[i], NULL, &p->cursor[i], 0);
	ret = DB_SEQ (p->cursor[i], &p->key, &p->data, DB_SET_RANGE);
	while (ret == 0 && memcmp (p->key.data, p->temp_key, (size_t)p->key.size) == 0) {
		memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
		ret = DB_SEQ (p->cursor[i], &p->key, &p->data, DB_NEXT);
	}
	bdb_close_index (f, i);
	dupno = COB_DUPSWAP(dupno);
	return ++dupno;
}

/* read file with all alternate keys that don't allow duplicates
   to check if records exist already, returns 1 if true */
static int
check_alt_keys (cob_file *f, const int rewrite)
{
	struct indexed_file	*p = f->file;
	size_t			i;

	for (i = 1; i < f->nkeys; ++i) {
		if (!f->keys[i].tf_duplicates) {
			bdb_setkey (f, i);
			if (DB_GET (p->db[i], &p->key, &p->data, 0) == 0) {
				if (rewrite) {
					if (bdb_cmpkey (f, p->data.data, f->record->data, 0, 0)) {
						return 1;
					}
				} else {
					return 1;
				}
			}
		}
	}
	return 0;
}

static int
indexed_write_internal (cob_file *f, const int rewrite, const int opt)
{
	struct indexed_file	*p = f->file;
	const int		close_cursor = bdb_open_cursor (f, 1);
	cob_u32_t		i;

	/* Check duplicate alternate keys */
	if (f->nkeys > 1 && !rewrite) {
		if (check_alt_keys (f, 0)) {
#if 0	/* CHECKME: RW-Branch 1324 dropped that check */
			if (close_cursor) {
				bdb_close_cursor (f);
			}
#else
			bdb_close_cursor (f);
#endif
			return COB_STATUS_22_KEY_EXISTS;
		}
		bdb_setkey (f, 0);
	}

	/* Write data */
	if (DB_SEQ (p->cursor[0], &p->key, &p->data, DB_SET) == 0) {
		bdb_close_cursor (f);
		return COB_STATUS_22_KEY_EXISTS;
	}
	p->data.data = f->record->data;
	p->data.size = (cob_dbtsize_t) f->record->size;
	DB_CPUT (p->cursor[0], &p->key, &p->data, DB_KEYFIRST);

	/* Write secondary keys */
	p->data = p->key;
	for (i = 1; i < f->nkeys; ++i) {
		cob_u32_t		flags, len;
		int		ret;
		if (rewrite && ! p->rewrite_sec_key[i]) {
			continue;
		}
		if (bdb_suppresskey (f, i)) {
			continue;
		}
		bdb_setkey (f, i);
		memset ((void*)&p->data, 0, sizeof (DBT));
		if (f->keys[i].tf_duplicates) {
			unsigned int	dupno = get_dupno (f, i);
			flags =  0;
			if (dupno > 1) {
				ret = COB_STATUS_02_SUCCESS_DUPLICATE;
			}
			dupno = COB_DUPSWAP (dupno);
			len = bdb_savekey (f, p->temp_key, f->record->data, 0);
			p->data.data = p->temp_key;
			p->data.size = (cob_dbtsize_t)len;
			memcpy (((char*)(p->data.data)) + p->data.size, &dupno, sizeof (unsigned int));
			p->data.size += sizeof (unsigned int);
		} else {
			len = bdb_savekey (f, p->temp_key, f->record->data, 0);
			p->data.data = p->temp_key;
			p->data.size = (cob_dbtsize_t)len;
			flags = DB_NOOVERWRITE;
		}
		bdb_setkey (f, i);

		ret = DB_PUT (p->db[i], &p->key, &p->data, flags);
#if (DB_VERSION_MAJOR < 6)
		if (ret == ENOENT) {	/* This is strange, but BDB 5.3 was returning ENOENT sometimes */
			ret = DB_PUT (p->db[i], &p->key, &p->data, 0);
		}
#endif
		if (ret) {
#if 0	/* CHECKME: RW-Branch 1324 dropped that check */
			if (close_cursor) {
				bdb_close_cursor (f);
			}
#else
			bdb_close_cursor (f);
#endif
			return COB_STATUS_22_KEY_EXISTS;
		}
	}

	if (close_cursor) {
		bdb_close_cursor (f);
	}
	if ((opt & COB_WRITE_LOCK)
	 && bdb_env != NULL) {
		bdb_setkey (f, 0);
		if (lock_record (f, p->key.data, p->key.size)) {
			bdb_close_cursor (f);
			return COB_STATUS_51_RECORD_LOCKED;
		}
	}
	return COB_STATUS_00_SUCCESS;
}

static int
indexed_start_internal (cob_file *f, const int cond, cob_field *key,
			const int read_opts, const int test_lock)
{
	struct indexed_file	*p = f->file;
	int			ret, len, fullkeylen, partlen;
	unsigned int		dupno;
	int			key_index;

	dupno = 0;
	ret = 0;
	/* Look up for the key */
	key_index = f->mapkey = cob_findkey_attr (f, key, &fullkeylen, &partlen);
	if (key_index < 0) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	p->key_index = key_index;
	f->curkey = (short)key_index;

	/* Search */
	bdb_setkey (f, p->key_index);
	if (partlen < fullkeylen) {
		memset((char *)p->key.data + partlen, 0, fullkeylen - partlen);
	}

	/* The open cursor makes this function atomic */
	if (p->key_index != 0) {
		p->db[0]->cursor (p->db[0], NULL, &p->cursor[0], 0);
	}
	p->db[p->key_index]->cursor (p->db[p->key_index], NULL, &p->cursor[p->key_index], 0);
	if (cond == COB_FI) {
		ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_FIRST);
	} else if (cond == COB_LA) {
		ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_LAST);
	} else {
		ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_SET_RANGE);
	}
	switch (cond) {
	case COB_EQ:
		if (ret == 0) {
			ret = bdb_cmpkey (f, p->key.data, f->record->data, p->key_index, partlen);
		}
		break;
	case COB_LT:
		if (ret != 0) {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_LAST);
		} else {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_PREV);
		}
		break;
	case COB_LE:
		if (ret != 0) {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_LAST);
		} else if (bdb_cmpkey (f, p->key.data, f->record->data, p->key_index, partlen) != 0) {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_PREV);
		} else if (f->keys[p->key_index].tf_duplicates) {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_NEXT_NODUP);
			if (ret != 0) {
				ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_LAST);
			} else {
				ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_PREV);
			}
		}
		break;
	case COB_GT:
		while (ret == 0 && bdb_cmpkey (f, p->key.data, f->record->data, p->key_index, partlen) == 0) {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_NEXT);
		}
		break;
	case COB_GE:
		/* nothing */
		break;
	case COB_FI:
		/* nothing */
		break;
	case COB_LA:
		/* nothing */
		break;
	}

	if (ret == 0 && p->key_index > 0) {
		/* Temporarily save alternate key */
		len = p->key.size;
		memcpy (p->temp_key, p->key.data, len);
		if (f->keys[p->key_index].tf_duplicates) {
			memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
			dupno = COB_DUPSWAP (dupno);
		}
		p->key.data = p->data.data;
		p->key.size = p->primekeylen;
		bdb_setkeycol (f, 0);
		ret = DB_GET (p->db[0], &p->key, &p->data, 0);
	}

	if (ret == 0 && test_lock) {
		if (!(read_opts & COB_READ_IGNORE_LOCK)) {
			ret = test_record_lock (f, p->key.data, p->key.size);
			if (ret) {
				bdb_close_index (f, p->key_index);
				bdb_close_cursor (f);
				return COB_STATUS_51_RECORD_LOCKED;
			}
		}
		if (read_opts & COB_READ_LOCK) {
			ret = lock_record (f, p->key.data, p->key.size);
			if (ret) {
				bdb_close_index (f, p->key_index);
				bdb_close_cursor (f);
				return COB_STATUS_51_RECORD_LOCKED;
			}
		}
	}

	if (ret == 0) {
		if (p->key_index == 0) {
			memcpy (p->last_readkey[0], p->key.data, p->primekeylen);
		} else {
			int keylen = bdb_keylen (f, p->key_index);
			/* LCOV_EXCL_START */
			if (partlen <= 0) {
				cob_runtime_error (_("invalid internal call of %s"),
					"indexed_start_internal/bdb_keylen");
				cob_hard_failure_internal ("libcob");
			}
			/* LCOV_EXCL_STOP */
			memcpy (p->last_readkey[p->key_index],
				    p->temp_key, keylen);
			memcpy (p->last_readkey[p->key_index + f->nkeys],
				    p->key.data, p->primekeylen);
			if (f->keys[p->key_index].tf_duplicates) {
				p->last_dupno[p->key_index] = dupno;
			}
		}
	}

	bdb_close_index (f, p->key_index);
	if (p->key_index != 0) {
		bdb_close_cursor (f);
	}

	return (ret == 0) ? COB_STATUS_00_SUCCESS : COB_STATUS_23_KEY_NOT_EXISTS;
}

static int
indexed_delete_internal (cob_file *f, const int rewrite)
{
	struct indexed_file	*p = f->file;
	int			i, len, ret;
	DBT			prim_key;
	cob_u32_t		flags;
	int			close_cursor;

	if (bdb_env != NULL) {
		unlock_record (f);
	}
	/* Find the primary key */
	if (f->access_mode != COB_ACCESS_SEQUENTIAL) {
		bdb_setkey(f, 0);
	}
	if (bdb_env != NULL) {
		ret = test_record_lock (f, p->key.data, p->key.size);
		if (ret) {
			bdb_close_cursor (f);
			return COB_STATUS_51_RECORD_LOCKED;
		}
		flags = DB_WRITECURSOR;
	} else {
		flags = 0;
	}
	if (p->write_cursor_open) {
		close_cursor = 0;
	} else {
		p->db[0]->cursor (p->db[0], NULL, &p->cursor[0], flags);
		p->write_cursor_open = 1;
		close_cursor = 1;
	}
	if (DB_SEQ (p->cursor[0], &p->key, &p->data, DB_SET) != 0
	 && f->access_mode != COB_ACCESS_SEQUENTIAL) {
		if (close_cursor) {
			bdb_close_cursor (f);
		}
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	prim_key = p->key;
	memcpy (p->saverec, p->data.data, p->data.size);		/* Save old record image */
	memcpy (p->temp_key,prim_key.data,prim_key.size);	/* Save primary key value */
	prim_key.data = p->temp_key;

	/* Delete the secondary keys */
	for (i = 1; i < f->nkeys; ++i) {
		len = bdb_savekey(f, p->savekey, p->saverec, i);
		p->key.data = p->savekey;
		p->key.size = (cob_dbtsize_t) len;
		bdb_setkeycol (f, i);
		/* rewrite: no delete if secondary key is unchanged */
		if (rewrite) {
			bdb_savekey (f, p->suppkey, p->saverec, i);
			p->rewrite_sec_key[i] = bdb_cmpkey(f, p->suppkey, f->record->data, i, 0);
			if (!p->rewrite_sec_key[i]) {
				continue;
			}
		}
		if (!f->keys[i].tf_duplicates) {
			DB_DEL (p->db[i], &p->key, 0);
		} else {
			DBT	sec_key = p->key;

			p->db[i]->cursor (p->db[i], NULL, &p->cursor[i], flags);
			if (DB_SEQ (p->cursor[i], &p->key, &p->data, DB_SET_RANGE) == 0) {
				while (sec_key.size == p->key.size
				&& memcmp (p->key.data, sec_key.data, (size_t)sec_key.size) == 0) {
					if (memcmp (p->data.data, prim_key.data, (size_t)prim_key.size) == 0) {
						ret = DB_CDEL(p->cursor[i], 0);
					}
					if (DB_SEQ (p->cursor[i], &p->key, &p->data, DB_NEXT) != 0) {
						break;
					}
				}
			}
			bdb_close_index (f, i);
		}
	}

	/* Delete the record */
	ret = DB_CDEL(p->cursor[0], 0);

	if (close_cursor) {
		bdb_close_cursor (f);
	}
	return COB_STATUS_00_SUCCESS;
}

/* Check if a file exists in bdb data dirs */

static int
is_absolute (const char *filename)
{
#ifdef	_WIN32
	if (filename[0] == '/' || filename[0] == '\\') {
		return 1;
	} else {
		if (isalpha (filename[0]) && filename[1] == ':' &&
		  (filename[2] == '/' || filename[2] == '\\')) {
			return 1;
		} else {
			return 0;
		}
	}
#else
	if (filename[0] == '/') {
		return 1;
	} else {
		return 0;
	}
#endif
}

static int
bdb_nofile (const char *filename)
{
	cob_u32_t	i;

	if (!bdb_env || is_absolute (filename)) {
		errno = 0;
		if (access (filename, F_OK) && errno == ENOENT) {
			return 1;
		}
		return 0;
	}

	for (i = 0; bdb_data_dir && bdb_data_dir[i]; ++i) {
		if (is_absolute (bdb_data_dir[i])) {
			snprintf (bdb_buff, (size_t)COB_SMALL_MAX, "%s%c%s",
				  bdb_data_dir[i], SLASH_CHAR, filename);
		} else {
			snprintf (bdb_buff, (size_t)COB_SMALL_MAX, "%s%c%s%c%s",
				  cobsetptr->bdb_home, SLASH_CHAR, bdb_data_dir[i], SLASH_CHAR, filename);
		}
		bdb_buff[COB_SMALL_MAX] = 0;	/* silence analyzer */
		errno = 0;
		if (access (bdb_buff, F_OK) == 0 || errno != ENOENT) {
			return 0;
		}
	}
	if (i == 0) {
		snprintf (bdb_buff, (size_t)COB_SMALL_MAX, "%s%c%s",
			  cobsetptr->bdb_home, SLASH_CHAR, filename);
		bdb_buff[COB_SMALL_MAX] = 0; /* silence analyzer */
		errno = 0;
		if (access (bdb_buff, F_OK) == 0 || errno != ENOENT) {
			return 0;
		}
	}
	return 1;
}

#endif	/* WITH_DB */

/* Delete file */

static void
indexed_file_delete (cob_file *f, const char *filename)
{
#ifdef	WITH_ANY_ISAM
	COB_UNUSED (f);

	snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s.idx", filename);
	file_open_buff[COB_FILE_MAX] = 0;
	unlink (file_open_buff);
	snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s.dat", filename);
	file_open_buff[COB_FILE_MAX] = 0;
	unlink (file_open_buff);
#elif	defined(WITH_DB)
	size_t	i;

	for (i = 0; i < f->nkeys; ++i) {
		if (i == 0) {
			snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s",
				  filename);
		} else {
			snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s.%d",
				  filename, (int)i);
		}
		file_open_buff[COB_FILE_MAX] = 0;
		errno = 0;
		unlink (file_open_buff);
	}
#else
	COB_UNUSED (f);
	COB_UNUSED (filename);
#endif
}


/* OPEN INDEXED file */

static int
indexed_open_internal (cob_file *f, char *filename,
		const enum cob_open_mode mode, const int sharing)
{
	/* Note filename points to file_open_name */
	/* cob_chk_file_mapping manipulates file_open_name directly */

#ifdef	WITH_INDEX_EXTFH
	int		ret;

	ret = extfh_indexed_locate (f, filename);
	switch (ret) {
	case COB_NOT_CONFIGURED:
		cob_chk_file_mapping ();
		errno = 0;
		if (access (filename, F_OK) && errno == ENOENT) {
			if (mode != COB_OPEN_OUTPUT && f->flag_optional == 0) {
				return COB_STATUS_35_NOT_EXISTS;
			}
		}
		break;
	case COB_STATUS_00_SUCCESS:
		break;
	default:
		return ret;
	}
	ret = extfh_indexed_open (f, filename, mode, sharing);
	switch (ret) {
	case COB_STATUS_00_SUCCESS:
		f->open_mode = mode;
		break;
	case COB_STATUS_35_NOT_EXISTS:
		if (f->flag_optional) {
			f->open_mode = mode;
			f->flag_nonexistent = 1;
			f->flag_end_of_file = 1;
			f->flag_begin_of_file = 1;
			return COB_STATUS_05_SUCCESS_OPTIONAL;
		}
		break;
	}
	return ret;

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh;
	size_t			k;
	int			ret, len;
	int			omode;
	int			lmode;
	int			vmode;
	int			dobld;
	int			isfd;
	int			checkvalue;

	COB_UNUSED (sharing);

	if (mode == COB_OPEN_INPUT) {
		checkvalue = R_OK;
	} else {
		checkvalue = R_OK | W_OK;
	}

	snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s.idx", filename);
	file_open_buff[COB_FILE_MAX] = 0;
	errno = 0;
	if (access (file_open_buff, checkvalue)) {
		if (!(errno == ENOENT &&
		      (mode == COB_OPEN_OUTPUT || f->flag_optional == 1))) {
			switch (errno) {
			case ENOENT:
				return COB_STATUS_35_NOT_EXISTS;
			case EACCES:
				return COB_STATUS_37_PERMISSION_DENIED;
			default:
				return COB_STATUS_30_PERMANENT_ERROR;
			}
		}
	}

	snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s.dat", filename);
	file_open_buff[COB_FILE_MAX] = 0;
	errno = 0;
	if (access (file_open_buff, checkvalue)) {
		if (!(errno == ENOENT &&
		      (mode == COB_OPEN_OUTPUT || f->flag_optional == 1))) {
			switch (errno) {
			case ENOENT:
				return COB_STATUS_35_NOT_EXISTS;
			case EACCES:
				return COB_STATUS_37_PERMISSION_DENIED;
			default:
				return COB_STATUS_30_PERMANENT_ERROR;
			}
		}
	}

	ret = COB_STATUS_00_SUCCESS;
	omode = 0;
	lmode = 0;
	vmode = 0;
	dobld = 0;
	isfd = -1;
#ifdef	ISVARLEN
	if (f->record_min != f->record_max) {
		vmode = ISVARLEN;
		ISRECLEN = f->record_min;
	}
#endif
	if ((f->share_mode & COB_SHARE_NO_OTHER)) {
		lmode = ISEXCLLOCK;
	} else if ((f->lock_mode & COB_LOCK_AUTOMATIC) && mode != COB_OPEN_INPUT) {
		lmode = ISAUTOLOCK;
	} else {
		lmode = ISMANULOCK;
	}
	switch (mode) {
	case COB_OPEN_INPUT:
		omode = ISINPUT;
		break;
	case COB_OPEN_OUTPUT:
		omode = ISOUTPUT;
		ISERRNO = 0;
		isfd = isopen ((void *)filename, ISINPUT | ISEXCLLOCK | vmode);
		if (ISERRNO == EFLOCKED) {
			return COB_STATUS_61_FILE_SHARING;
		} else {
			if (isfd >= 0) {
				isfullclose (isfd);
			}
			iserase ((void *)filename);
			ISERRNO = 0;
		}
		dobld = 1;
		break;
	case COB_OPEN_I_O:
		omode = ISINOUT;
		break;
	case COB_OPEN_EXTEND:
		omode = ISINOUT;
		break;
	default:
		/* CLOSED / LOCKED-CLOSED */
		break;
	}
	fh = cob_malloc (sizeof (struct indexfile) +
			 ((sizeof (struct keydesc)) * (f->nkeys + 1)));
	ISERRNO = 0;
	fh->lmode = 0;
	if (lmode == ISAUTOLOCK) {
		fh->lmode = ISLOCK;
		lmode = ISMANULOCK;
	}
	if (dobld) {
dobuild:
		/* copy index information cob_file_key -> keydesc */
		for (k = 0; k < f->nkeys; ++k) {
			len = indexed_keydesc (f, &fh->key[k], &f->keys[k]);
			if (fh->lenkey < len) {
				fh->lenkey = len;
			}
		}
		isfd = isbuild ((void *)filename, (int)f->record_max, &fh->key[0],
				vmode | ISINOUT | lmode);

		if (isfd < 0) {
			if (ISERRNO == EFLOCKED) {
				return COB_STATUS_61_FILE_SHARING;
			}
			if ((ISERRNO == EEXIST || ISERRNO == EBADARG)
#if 1 /* CHECKME: guard added by Simon, needed ? */
			 && omode == ISOUTPUT
#endif
			) {
				/* Erase file and redo the 'isbuild' */
#if 0 /* TODO: activate on later merge of delete enhancements */
				isam_file_delete (a, f, filename);
#else
				iserase ((void *)filename);
#endif
#ifdef	ISVARLEN
				if (f->record_min != f->record_max) {
					ISRECLEN = f->record_min;
				}
#endif
				ISERRNO = 0;
				isfd = isbuild ((void *)filename, (int)f->record_max, &fh->key[0], vmode);
#if 0 /* TODO: activate on later merge of locking enhancements */
				f->flag_file_lock = 1;
#endif
			}
			/* TODO: more checks in case isfd < 0,
			   allowing better io status than 30 */
#if 0 /* TODO: activate on later merge of locking enhancements */
		} else {
			f->flag_file_lock = 1;
#endif
		}
	} else {
		isfd = isopen ((void *)filename, omode | lmode | vmode);
		if (isfd >= 0) {
			struct dictinfo		di = { 0 };		/* Defined in (c|d|vb)isam.h */
			isindexinfo (isfd, (void *)&di, 0);
			/* Mask off ISVARLEN */
			fh->nkeys = di.di_nkeys & 0x7F;
			if (fh->nkeys != f->nkeys
			 || f->record_max != di.di_recsize) {
				ret = COB_STATUS_39_CONFLICT_ATTRIBUTE;
			}
			for (k = 0; k < fh->nkeys && !ret; ++k) {
				struct keydesc	kd = { 0 };
				/* get key info from ISAM */
				struct keydesc	key = { 0 }; /* init to prevent analyzer warning */
				int len_key;
				isindexinfo (isfd, &key, (int)(k + 1));
				len = indexed_keylen (&key);
				if (fh->lenkey < len) {
					fh->lenkey = len;
				}
				/* get key info from cob_key */
				len_key = indexed_keydesc (f, &kd, &f->keys[k]);
				/* verify that COBOL keys match exactly to real ISAM keys */
				if (len_key != len
				 || indexed_keycmp (&kd, &key) != 0) {
					ret = COB_STATUS_39_CONFLICT_ATTRIBUTE;
					break;
				}
				/* store ISAM key definition */
				memcpy (&fh->key[k], &key, sizeof (struct keydesc));
			}
		} else {	/* opening the file is not possible */
			if (ISERRNO == EFLOCKED) {
				freefh (fh);
				return COB_STATUS_61_FILE_SHARING;
			}
			if (f->flag_optional
			 && ISERRNO == ENOENT) {
				if (mode == COB_OPEN_EXTEND
				 || mode == COB_OPEN_I_O) {
					dobld = 1;
					ret = COB_STATUS_05_SUCCESS_OPTIONAL;
					goto dobuild;
				}
				freefh (fh);
				f->open_mode = mode;
				f->flag_end_of_file = 1;
				f->flag_begin_of_file = 1;
				if (f->flag_nonexistent) {
					return COB_STATUS_00_SUCCESS;
				}
				f->flag_nonexistent = 1;
				return COB_STATUS_05_SUCCESS_OPTIONAL;
			}
		}
	}
	if (isfd < 0) {
		ret = fisretsts (COB_STATUS_30_PERMANENT_ERROR);
		freefh (fh);
		return ret;
	}
	if (ret > 9) {
		isfullclose (isfd);
		freefh (fh);
		return ret;
	}
	if (dobld) {
		for (k = 1; k < f->nkeys; ++k) {
			ISERRNO = 0;
			if (isaddindex (isfd, &fh->key[k])) {
				ret = COB_STATUS_39_CONFLICT_ATTRIBUTE;
			}
		}
		if (ret > 9) {
			isfullclose (isfd);
			iserase ((void *)filename);
			freefh (fh);
			return ret;
		}
	}
	f->file = fh;
	f->open_mode = mode;
	fh->isfd = isfd;
	fh->filename = cob_strdup (filename);
	fh->savekey = cob_malloc ((size_t)(fh->lenkey + 1));
	fh->recwrk = cob_malloc ((size_t)(f->record_max + 1));
	/* Active index is unknown at this time */
	f->curkey = -1;
	f->flag_nonexistent = 0;
	f->flag_end_of_file = 0;
	f->flag_begin_of_file = 0;
	return ret;

#elif	defined(WITH_DB)

	struct indexed_file	*p;
	size_t			i;
	size_t			j;
	size_t			maxsize;
	db_lockmode_t		lock_mode;
	int			handle_created;
	cob_u32_t		flags = 0;
	int			ret = 0;
	int			nonexistent;
#if	0	/* RXWRXW - Access check BDB Human */
	int			checkvalue;
#endif
	struct stat	st;

	COB_UNUSED (sharing);

#if	0	/* RXWRXW - Access check BDB Human */
	if (mode == COB_OPEN_INPUT) {
		checkvalue = R_OK;
	} else {
		checkvalue = R_OK | W_OK;
	}
#endif

	nonexistent = 0;
	if (stat(filename, &st) != -1
	 && S_ISDIR(st.st_mode)) {	/* Filename is a directory */
#if 0	/* not merged yet */
		return COB_XSTATUS_IS_DIR;
#else
		return COB_STATUS_30_PERMANENT_ERROR;
#endif
	}
	if (bdb_nofile (filename)) {
		nonexistent = 1;
		if (mode != COB_OPEN_OUTPUT && f->flag_optional == 0) {
			return COB_STATUS_35_NOT_EXISTS;
		}
	}

	/* broken definition, may happen with EXTFH */
	if (f->nkeys == 0) {
		return COB_STATUS_30_PERMANENT_ERROR;
	}

	p = cob_malloc (sizeof (struct indexed_file));
	f->file = p;
	f->curkey = -1;
	if (bdb_env != NULL) {
		if ((f->share_mode & COB_SHARE_NO_OTHER)) {
			lock_mode = DB_LOCK_WRITE;
		} else {
			lock_mode = DB_LOCK_READ;
		}
		ret = lock_file (f, filename, lock_mode);
		if (ret) {
			cob_free (p);
			f->file = NULL;
			return ret;
		} else {
			p->file_lock_set = 1;
		}
	}

	switch (mode) {
	case COB_OPEN_INPUT:
		flags |= DB_RDONLY;
		break;
	case COB_OPEN_OUTPUT:
		flags |= DB_CREATE;
		break;
	case COB_OPEN_I_O:
	case COB_OPEN_EXTEND:
		flags |= DB_CREATE;
		break;
	/* LCOV_EXCL_START */
	default:
		cob_runtime_error (_("invalid internal call of %s"), "indexed_open");
		cob_fatal_error (COB_FERROR_CODEGEN);
	/* LCOV_EXCL_STOP */
	}

	p->db = cob_malloc (sizeof (DB *) * f->nkeys);
	p->cursor = cob_malloc (sizeof (DBC *) * f->nkeys);
	p->filenamelen = (int) strlen (filename);
	p->last_readkey = cob_malloc (sizeof (unsigned char *) * 2 * f->nkeys);
	p->last_dupno = cob_malloc (sizeof (unsigned int) * f->nkeys);
	p->rewrite_sec_key = cob_malloc (sizeof (int) * f->nkeys);
	maxsize = p->primekeylen = bdb_keylen(f, 0);
	for (i = 1; i < f->nkeys; ++i) {
		j = bdb_keylen(f, i);
		if (j > maxsize)
			maxsize = j;
	}
	p->maxkeylen = maxsize;

	for (i = 0; i < f->nkeys; ++i) {
		/* File name */
		runtime_buffer[COB_FILE_MAX] = 0;
		if (i == 0) {
			snprintf (runtime_buffer, (size_t)COB_FILE_MAX, "%s",
				  filename);
		} else {
			snprintf (runtime_buffer, (size_t)COB_FILE_MAX, "%s.%d",
				 filename, (int)i);
		}
#if	0	/* RXWRXW - Access check BDB Human */
		ret = access (runtime_buffer, checkvalue);
		if (ret != 0) {
			if (errno == ENOENT
			 && (mode == COB_OPEN_OUTPUT || f->flag_optional == 1)) {
				ret = 0;
				/* Check here if the directory exists ? */
#if	0	/* RXWRXW - Check dir */
				if (!directory exists) {
					ret = ENOENT;
				} else {
					ret = 0;
				}
#endif
			} else {
				ret = errno;
			}
			if (ret != 0) {
				switch (ret) {
				case ENOENT:
					ret = COB_STATUS_35_NOT_EXISTS;
					break;
				case EACCES:
					ret = COB_STATUS_37_PERMISSION_DENIED;
					break;
				default:
					ret = COB_STATUS_30_PERMANENT_ERROR;
					break;
				}
				/* Note: BDB cleanup done below */
			}
		}
#endif

		/* btree info */
		if (!ret) {
			ret = db_create (&p->db[i], bdb_env, 0);
		}
		if (!ret) {
			handle_created = 1;
			if (mode == COB_OPEN_OUTPUT) {
				if (bdb_env) {
					ret = bdb_env->dbremove (bdb_env, NULL, runtime_buffer, NULL, 0);
					if (ret == ENOENT) {
						ret = 0;
					}
				} else {
					/* FIXME: test "First READ on empty SEQUENTIAL INDEXED file ..."
					   on OPEN-OUTPUT results with MinGW & BDB 6 in
					   BDB1565 DB->pget: method not permitted before handle's open method
					*/
					/* CHECKME: the following only "works" if the file is an actual BDB database,
					   otherwise a message may be returned, like BDB 5.3.21:
					   BDB0004 fop_read_meta: /path/to/file: unexpected file type or format */
					p->db[i]->remove (p->db[i], runtime_buffer, NULL, 0);
					/* consider to use   unlink(runtime_buffer);   instead */
					ret = db_create (&p->db[i], bdb_env, 0);
				}
			}
			if (!ret) {
				if (f->keys[i].tf_duplicates) {
					p->db[i]->set_flags (p->db[i], DB_DUP);
				}
				/* TODO: add national compare function later */
#ifdef USE_BDB_KEYDIFF
				p->db[i]->set_bt_compare(p->db[i], bdb_bt_compare);
#else
				if (f->keys[i].collating_sequence) {
					p->db[i]->set_bt_compare(p->db[i], bdb_bt_compare);
				}
#endif
			}
		} else {
			handle_created = 0;
		}
		/* Open db */
		if (!ret) {
			/* FIXME: test "First READ on empty SEQUENTIAL INDEXED file ..."
			   on OPEN-OUTPUT results with MinGW & BDB 6 in
			   BDB0588 At least one secondary cursor must be specified to DB->join
			*/
			ret = p->db[i]->open (p->db[i], NULL, runtime_buffer, NULL,
						DB_BTREE, flags, COB_FILE_MODE);
		}
		if (ret) {
			for (j = 0; j < i; ++j) {
				DB_CLOSE (p->db[j]);
			}
			if (handle_created) {
				DB_CLOSE (p->db[i]);
			}
			cob_free (p->db);
			cob_free (p->last_readkey);
			cob_free (p->last_dupno);
			cob_free (p->rewrite_sec_key);
			cob_free (p->cursor);
			if (bdb_env != NULL) {
				unlock_file (f);
			}
			cob_free (p);
			switch (ret) {
			case DB_LOCK_NOTGRANTED:
				return COB_STATUS_61_FILE_SHARING;
			case ENOENT:
			case ENOTDIR:
				if (mode == COB_OPEN_EXTEND
				 || mode == COB_OPEN_OUTPUT) {
					return COB_STATUS_35_NOT_EXISTS;
				}
				if (f->flag_optional) {
					if (mode == COB_OPEN_I_O) {
						return COB_STATUS_35_NOT_EXISTS;
					}
					f->open_mode = mode;
					f->flag_nonexistent = 1;
					f->flag_end_of_file = 1;
					f->flag_begin_of_file = 1;
					/* RXWRXW - Check directory exists? */
					return COB_STATUS_05_SUCCESS_OPTIONAL;
				}
				return COB_STATUS_35_NOT_EXISTS;
			default:
				return COB_STATUS_30_PERMANENT_ERROR;
			}

		}

		p->last_readkey[i] = cob_malloc (maxsize);
		p->last_readkey[f->nkeys + i] = cob_malloc (maxsize);
	}

	p->temp_key = cob_malloc (maxsize + sizeof (unsigned long));
	p->savekey  = cob_malloc (maxsize + sizeof (unsigned long));
	p->suppkey  = cob_malloc (maxsize + sizeof (unsigned long));
	p->saverec  = cob_malloc (f->record_max + sizeof (unsigned long));
	f->file = p;
	p->key_index = 0;
	p->last_key = NULL;

	memset ((void *)&p->key, 0, sizeof (DBT));
	memset ((void *)&p->data, 0, sizeof (DBT));
	p->filename = cob_malloc (strlen (filename) + 1);
	strcpy (p->filename, filename);
	p->write_cursor_open = 0;
	p->record_locked = 0;
	if (bdb_env != NULL) {
		bdb_env->lock_id (bdb_env, &p->bdb_lock_id);
	}

	bdb_setkey (f, 0);
	p->db[0]->cursor (p->db[0], NULL, &p->cursor[0], 0);
	ret = DB_SEQ (p->cursor[0], &p->key, &p->data, DB_FIRST);
	bdb_close_cursor (f);
	if (!ret) {
		memcpy (p->last_readkey[0], p->key.data, (size_t)p->key.size);
		if (p->data.data != NULL
		 && p->data.size > 0
		 && p->data.size > f->record_max) {
			indexed_close_internal (f, 0);
			return COB_STATUS_39_CONFLICT_ATTRIBUTE;
		}
	} else {
		p->data.data = NULL;
	}

	f->open_mode = mode;
	if (f->flag_optional
	 && nonexistent
	 && mode != COB_OPEN_OUTPUT) {
		return COB_STATUS_05_SUCCESS_OPTIONAL;
	}
	return 0;

#else
	static int first_idx_open = 1;

	COB_UNUSED (f);
	COB_UNUSED (filename);
	COB_UNUSED (sharing);
	COB_UNUSED (mode);

	if (first_idx_open) {
		first_idx_open = 0;
		cob_runtime_warning (_("runtime is not configured to support %s"),
			"ORGANIZATION INDEXED");
	}
	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}

/* Close the INDEXED file */

static int
indexed_close_internal (cob_file *f, const enum cob_close_mode opt)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_close (f, opt);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh = f->file;

	COB_UNUSED (opt);

	if (fh == NULL) {
		/* should we raise COB_STATUS_42_NOT_OPEN ? */
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	if (fh->isfd >= 0) {
		isfullclose (fh->isfd);
	}
	freefh (fh);
	f->file = NULL;
	return COB_STATUS_00_SUCCESS;

#elif	defined(WITH_DB)

	struct indexed_file	*p = f->file;
	int			i;

	COB_UNUSED (opt);

	/* Close DB's */
	if (p == NULL) {
		/* should we raise COB_STATUS_42_NOT_OPEN ? */
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	for (i = 0; i < (int)f->nkeys; ++i) {
		if (p->cursor[i]) {
			bdb_close_index (f, i);
		}
	}
	for (i = (int)f->nkeys - 1; i >= 0; --i) {
		if (p->db[i]) {
			DB_CLOSE (p->db[i]);
		}
		cob_free (p->last_readkey[i]);
		cob_free (p->last_readkey[f->nkeys + i]);
	}

	if (p->last_key) {
		cob_free (p->last_key);
	}
	cob_free (p->temp_key);
	cob_free (p->savekey);
	cob_free (p->suppkey);
	cob_free (p->saverec);
	cob_free (p->db);
	cob_free (p->last_readkey);
	cob_free (p->last_dupno);
	cob_free (p->rewrite_sec_key);
	cob_free (p->filename);
	cob_free (p->cursor);
	if (bdb_env != NULL) {
#if 1	/* CHECMKE: removed in RW-Branch with r1313 */
		unlock_record (f);
		unlock_file (f);
#endif
		bdb_env->lock_id_free (bdb_env, p->bdb_lock_id);
	}
	cob_free (p);
	f->file = NULL;

	return COB_STATUS_00_SUCCESS;

#else
	COB_UNUSED (f);
	COB_UNUSED (opt);

	return COB_STATUS_91_NOT_AVAILABLE;

#endif
}

#if	!defined (WITH_INDEX_EXTFH) && (defined (WITH_ANY_ISAM) || defined (WITH_DB))

/* Set the file sharing locks of an INDEXED file, using our own descriptor
   on the data file (which the ISAM library does not lock) */
static int
indexed_set_file_lock (cob_file *f, const char *filename, const int mode)
{
	const unsigned int	share_mode = f->share_mode & ~COB_SHARE_ACTIVE;
	int		ret;

#ifdef	WITH_ANY_ISAM
	snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s.dat", filename);
#else
	/* Note: bdb_nofile leaves the actual file name in bdb_buff */
	if (bdb_nofile (filename)) {
		return 0;
	}
	snprintf (file_open_buff, (size_t)COB_FILE_MAX, "%s",
		  bdb_env && !is_absolute (filename) ? bdb_buff : filename);
#endif
	file_open_buff[COB_FILE_MAX] = 0;
	if (f->fd < 0) {
		f->fd = open (file_open_buff, O_RDWR | O_BINARY);
		if (f->fd < 0) {
			f->fd = open (file_open_buff, O_RDONLY | O_BINARY);
		}
		if (f->fd < 0) {
			/* No file yet (or the library reports the error) */
			return 0;
		}
	}
	ret = set_file_lock (f, file_open_buff, mode);
	if (ret) {
		close_file (f, NULL, f->fd);
		f->fd = -1;
		f->share_mode = (unsigned char)share_mode;
	}
#ifdef	HAVE_FCNTL
	else {
		struct stat	st;
		if (fstat (f->fd, &st) == 0) {
			share_restore_locks (f, &st);
		}
	}
#endif
	return ret;
}

/* OPEN INDEXED file, with file sharing */
static int
indexed_open (cob_file *f, char *filename,
		const enum cob_open_mode mode, const int sharing)
{
	int		ret;

#ifndef	WITH_ANY_ISAM
	if (cobsetptr->bdb_home != NULL
	 && bdb_env == NULL) {		/* Join BDB, on first OPEN of INDEXED file */
		if (join_environment ()) {
#if 0	/* better return a permanent or sharing error */
			cob_hard_failure ();
#else
			return COB_STATUS_61_FILE_SHARING;
#endif
		}
	}
#endif
	cob_chk_file_mapping ();

	f->fd = -1;
	f->share_mode = (unsigned char)default_share_mode (f, mode);
	/* Refuse the OPEN before the library touches the file */
	ret = indexed_set_file_lock (f, filename, mode);
	if (ret) {
		return ret;
	}
	if (mode == COB_OPEN_OUTPUT
	 && f->fd >= 0) {
		/* The file is replaced by a new one, which is locked below */
		const unsigned int	share_mode = f->share_mode & ~COB_SHARE_ACTIVE;
		close_file (f, NULL, f->fd);
		f->fd = -1;
		f->share_mode = (unsigned char)share_mode;
	}

	ret = indexed_open_internal (f, filename, mode, sharing);
	if (ret > 9
	 || f->flag_nonexistent) {
		if (f->fd >= 0) {
			close_file (f, NULL, f->fd);
			f->fd = -1;
		}
		return ret;
	}

#ifndef	HAVE_FCNTL
	if (f->fd < 0)
#endif
	{
		/* The library may have dropped the locks of the process
		   on that file, so we set them again */
		const int	sts = indexed_set_file_lock (f, filename, mode);
		if (sts) {
			indexed_close_internal (f, COB_CLOSE_NORMAL);
			f->open_mode = COB_OPEN_CLOSED;
			return sts;
		}
	}
	return ret;
}

/* Close the INDEXED file, releasing its file sharing locks */
static int
indexed_close (cob_file *f, const enum cob_close_mode opt)
{
	const int	ret = indexed_close_internal (f, opt);

	if (f->fd >= 0) {
		close_file (f, NULL, f->fd);
		f->fd = -1;
	}
	return ret;
}

#else

static int
indexed_open (cob_file *f, char *filename,
		const enum cob_open_mode mode, const int sharing)
{
	return indexed_open_internal (f, filename, mode, sharing);
}

static int
indexed_close (cob_file *f, const enum cob_close_mode opt)
{
	return indexed_close_internal (f, opt);
}

#endif


/* START INDEXED file with positioning */

static int
indexed_start (cob_file *f, const int cond, cob_field *key)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_start (f, cond, key);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh = f->file;
	int			k;
	int			mode;
	int			klen,fullkeylen,partlen;
	int			savecond;
	struct keydesc *keyd;

	f->flag_read_done = 0;
	f->flag_first_read = 0;
	fh->readdone = 0;
	fh->eofpending = 0;
	fh->startiscur = 0;
	fh->wrkhasrec = 0;
	if (f->flag_nonexistent) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	k = cob_findkey_attr (f, key, &fullkeylen, &partlen);

	 /************************************************************/
	 /*                                                          */
	 /*  here we are storing the partial key length in the       */
	 /*  indexfile structure so that the indexed read next       */
	 /*  functions can position the file based on the partial    */
	 /*  key length.                                             */
	 /*                                                          */
	 /*  note the indexed_cmpkey function expects a partial key  */
	 /*  length of zero if it is to use the full key length.     */
	 /*                                                          */
	 /************************************************************/

	if (fullkeylen == partlen) {
			fh->partial_key_length  = 0;
	} else {
			fh->partial_key_length  = partlen;
	}

	if (k < 0) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	f->mapkey = k;
	keyd = &fh->key[k];
	/* Use size of data field; This may indicate a partial key */
	klen = partlen;
	if (klen < 1 || klen > fullkeylen) {
		/* Max key length for this index */
		klen = fullkeylen;
	}
	mode = ISGTEQ;
	fh->startiscur = 1;
	savecond = cond;
	switch (cond) {
	case COB_EQ:
		mode = ISEQUAL;
		fh->readdir = ISNEXT;
		break;
	case COB_GE:
		mode = ISGTEQ;
		fh->readdir = ISNEXT;
		break;
	case COB_GT:
		mode = ISGREAT;
		fh->readdir = ISNEXT;
		break;
	case COB_LE:
		mode = ISGTEQ;
		fh->readdir = ISPREV;
		break;
	case COB_LT:
		mode = ISGTEQ;
		fh->readdir = ISPREV;
		break;
	case COB_FI:
		mode = ISFIRST;
		fh->readdir = ISNEXT;
		break;
	case COB_LA:
		mode = ISLAST;
		fh->readdir = ISPREV;
		break;
	default:
		return COB_STATUS_21_KEY_INVALID;
	}
	if (isstart (fh->isfd, keyd, klen, (void *)f->record->data, mode)) {
		if (cond == COB_LE || cond == COB_LT) {
			if (isstart (fh->isfd, keyd, klen, (void *)f->record->data, ISLAST)) {
				f->curkey = -1;
				f->mapkey = -1;
				fh->startcond = -1;
				fh->readdir = -1;
				fh->startiscur = 0;
				return fisretsts (COB_STATUS_23_KEY_NOT_EXISTS);
			} else {
				savecond = COB_LA;
			}
		} else {
			/* workaround for V(B)ISAM bug: ISEQUAL on an empty file
			   gives EBADFILE instead of ENOREC */
			if (cond == COB_EQ && ISERRNO == EBADFILE) {
				ISERRNO = ENOREC;
			}
			f->curkey = -1;
			f->mapkey = -1;
			fh->startcond = -1;
			fh->readdir = -1;
			fh->startiscur = 0;
			return fisretsts (COB_STATUS_23_KEY_NOT_EXISTS);
		}
	}
	if ((cond == COB_LE || cond == COB_LT)
	 && savecond != COB_LA) {
		/* logic bug fix: for <= and <, check that a record is
		   before the first one >= key */
		indexed_savekey (fh, f->record->data, k);
		if (isread (fh->isfd, fh->recwrk, ISCURR) == 0
		 && (cond == COB_LT
		  || indexed_cmpkey (fh, fh->recwrk, k, fh->partial_key_length) != 0)) {
			if (isread (fh->isfd, fh->recwrk, ISPREV) != 0) {
				f->curkey = -1;
				f->mapkey = -1;
				fh->startcond = -1;
				fh->readdir = -1;
				fh->startiscur = 0;
				return fisretsts (COB_STATUS_23_KEY_NOT_EXISTS);
			}
			/* back to the record found */
			isstart (fh->isfd, keyd, klen, (void *)f->record->data, ISGTEQ);
		}
	}
	fh->startcond = savecond;
	indexed_savekey (fh, f->record->data, k);
	f->curkey = k;
	f->flag_end_of_file = 0;
	f->flag_begin_of_file = 0;
	f->flag_first_read = 1;
	return COB_STATUS_00_SUCCESS;

#elif	defined(WITH_DB)

	return indexed_start_internal (f, cond, key, 0, 0);

#else
	COB_UNUSED (f);
	COB_UNUSED (cond);
	COB_UNUSED (key);

	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}

/* Random READ of the INDEXED file  */

static int
indexed_read (cob_file *f, cob_field *key, const int read_opts)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_read (f, key, read_opts);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh;
	int			k,fullkeylen,partlen;
	int			ret;
	int			lmode;

	fh = f->file;
	fh->eofpending = 0;
	fh->startiscur = 0;
	fh->wrkhasrec = 0;
	if (f->flag_nonexistent) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	k = cob_findkey_attr (f, key, &fullkeylen, &partlen);
	if (k < 0) {
		return COB_STATUS_23_KEY_NOT_EXISTS;
	}
	f->mapkey = k;
	if (f->curkey != (int)k) {
		/* Switch to this index */
		isstart (fh->isfd, &fh->key[k], 0,
			 (void *)f->record->data, ISEQUAL);
		f->curkey = k;
		fh->wrkhasrec = 0;
	}
	fh->startcond = -1;
	lmode = 0;
	if (read_opts & COB_READ_LOCK) {
		lmode = ISLOCK;
	} else if (read_opts & COB_READ_WAIT_LOCK) {
		lmode = ISLCKW;
	} else if ((f->lock_mode & COB_LOCK_AUTOMATIC)) {
		if (f->open_mode != COB_OPEN_INPUT) {
			if (!(read_opts & COB_READ_IGNORE_LOCK)) {
				lmode = ISLOCK;
			}
		}
	}
#ifdef	ISSKIPLOCK
	if (read_opts & COB_READ_IGNORE_LOCK) {
		lmode = ISSKIPLOCK;
	}
#endif
	if ((fh->lmode & ISLOCK) && !(f->lock_mode & COB_LOCK_MULTIPLE)) {
		isrelease (fh->isfd);
	}
	ISERRNO = 0;
	fh->readdir = -1;
	ret = COB_STATUS_00_SUCCESS;
	if (isread (fh->isfd, (void *)f->record->data, ISEQUAL | lmode)) {
		ret = fisretsts (COB_STATUS_21_KEY_INVALID);
	}
	if (unlikely (ret != 0)) {
		memset (fh->savekey, 0, fh->lenkey);
		fh->recnum = 0;
		fh->readdone = 0;
		return ret;
	}
	f->flag_first_read = 0;
	f->flag_read_done = 1;
	fh->readdone = 1;
	f->flag_end_of_file = 0;
	f->flag_begin_of_file = 0;
	indexed_savekey (fh, f->record->data, 0);
	fh->recnum = ISRECNUM;
#ifdef	ISVARLEN
	if (f->record_min != f->record_max) {
		f->record->size = ISRECLEN;
	}
#endif
	return 0;

#elif	defined(WITH_DB)

	struct indexed_file	*p = f->file;
	int			ret;
	int			bdb_opts;
	int			test_lock;

	test_lock = 0;
	bdb_opts = read_opts;
	if (bdb_env != NULL) {
		if (f->open_mode != COB_OPEN_I_O
		 ||(f->lock_mode & COB_FILE_EXCLUSIVE)) {
			bdb_opts &= ~COB_READ_LOCK;
		} else
		if ((f->lock_mode & COB_LOCK_AUTOMATIC)
		 && !(bdb_opts & COB_READ_NO_LOCK)) {
			bdb_opts |= COB_READ_LOCK;
		}
		unlock_record (f);
		test_lock = 1;
	} else {
		bdb_opts &= ~COB_READ_LOCK;
	}

	ret = indexed_start_internal (f, COB_EQ, key, bdb_opts, test_lock);
	if (ret != COB_STATUS_00_SUCCESS) {
		return ret;
	}

	f->record->size = p->data.size;
	if (f->record->size > f->record_max) {
		f->record->size = f->record_max;
		ret = COB_STATUS_43_READ_NOT_DONE;
	} else {
		ret = COB_STATUS_00_SUCCESS;
	}
	memcpy (f->record->data, p->data.data, f->record->size);

	return ret;

#else
	COB_UNUSED (f);
	COB_UNUSED (key);
	COB_UNUSED (read_opts);

	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}

/* Sequential READ of the INDEXED file */

static int
indexed_read_next (cob_file *f, const int read_opts)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_read_next (f, read_opts);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh;
	int			ret;
	int			lmode;
	int			domoveback;

	fh = f->file;
	ret = COB_STATUS_00_SUCCESS;
	lmode = 0;

	if (f->curkey == -1) {
		/* Switch to primary index */
		isstart (fh->isfd, &fh->key[0], 0, NULL, ISFIRST);
		f->curkey = 0;
		fh->readdir = ISNEXT;
		fh->startcond = -1;
		fh->startiscur = 0;
		fh->wrkhasrec = 0;
	}
	if (read_opts & COB_READ_LOCK) {
		lmode = ISLOCK;
	} else if (read_opts & COB_READ_WAIT_LOCK) {
		lmode = ISLCKW;
	} else
	if ((f->lock_mode & COB_LOCK_AUTOMATIC)
	 && f->open_mode != COB_OPEN_INPUT) {
		if (!(read_opts & COB_READ_IGNORE_LOCK)) {
			lmode = ISLOCK;
		}
	}
#ifdef	ISSKIPLOCK
	if (read_opts & COB_READ_IGNORE_LOCK) {
		lmode |= ISSKIPLOCK;
	}
#endif
	if ((fh->lmode & ISLOCK) && !(f->lock_mode & COB_LOCK_MULTIPLE)) {
		isrelease (fh->isfd);
	}
	ISERRNO = 0;
	ret = COB_STATUS_00_SUCCESS;
	switch (read_opts & COB_READ_MASK) {
	case COB_READ_NEXT:
		fh->readdir = ISNEXT;
		if (fh->eofpending == ISNEXT) {
			fh->eofpending = 0;
			fh->wrkhasrec = 0;
			return COB_STATUS_10_END_OF_FILE;
		}
		if (fh->startiscur) {
			if (fh->startcond == COB_LA) {
				if (isread (fh->isfd, (void *)f->record->data, ISLAST | lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			} else if (fh->startcond == COB_FI) {
				if (isread (fh->isfd, (void *)f->record->data, ISFIRST | lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			} else if (isread (fh->isfd, (void *)f->record->data, ISCURR)) {
				ret = fisretsts (COB_STATUS_10_END_OF_FILE);
			} else {
				switch (fh->startcond) {
				case COB_GE:
					domoveback = 0;
					/* wrong libcob assumption: a failed ISNEXT or ISPREV does not
					   move the position, so no walk if no duplicates */
					while (ISERRNO == 0
					 && (fh->key[f->curkey].k_flags & ISDUPS)
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) == 0) {
						isread (fh->isfd, (void *)f->record->data, ISPREV);
						domoveback = 1;
					}
					if (domoveback) {
						isread (fh->isfd, (void *)f->record->data, ISERRNO == 0 ? ISNEXT : ISFIRST);
					}
					break;
				case COB_LE:
					/* logic bug fix: go back if the record found is after the key */
					domoveback = indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) > 0;
					while (ISERRNO == 0
					 && (fh->key[f->curkey].k_flags & ISDUPS)
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) == 0) {
						isread (fh->isfd, (void *)f->record->data, ISNEXT);
						domoveback = 1;
					}
					if (domoveback) {
						isread (fh->isfd, (void *)f->record->data, ISERRNO == 0 ? ISPREV : ISLAST);
						if (ISERRNO == ENOCURR) {
							/* workaround for V(B)ISAM bug: ISPREV fails (ENOCURR)
							   after ISNEXT reached the last record */
							isread (fh->isfd, (void *)f->record->data, ISLAST);
							isread (fh->isfd, (void *)f->record->data, ISPREV);
						}
					}
					break;
				case COB_LT:
#if 0	/* CHECKME, not in GC4 */
					isread (fh->isfd, (void *)f->record->data, ISPREV);
#endif
					while (ISERRNO == 0
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) >= 0) {
						isread (fh->isfd, (void *)f->record->data, ISPREV);
					}
					break;
				case COB_GT:
					while (ISERRNO == 0
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) <= 0) {
						isread (fh->isfd, (void *)f->record->data, ISNEXT);
					}
					break;
				}
				/* workaround for V(B)ISAM bug: ISCURR fails (ENOCURR)
				   after ISNEXT reached the last record */
				if (isread (fh->isfd, (void *)f->record->data, ISCURR | lmode)
				 && (ISERRNO != ENOCURR
				  || isread (fh->isfd, (void *)f->record->data, ISLAST | lmode))) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			}
			fh->startcond = -1;
			fh->startiscur = 0;
		} else if (fh->wrkhasrec == ISNEXT) {
			memcpy (f->record->data, fh->recwrk, f->record_max);
			if (fh->lmode & ISLOCK) {
				/* Now lock 'peek ahead' record */
				if (isread (fh->isfd, (void *)f->record->data, ISCURR | fh->lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			}
		} else {
			if (fh->wrkhasrec == ISPREV) {
				isread (fh->isfd, (void *)f->record->data, ISNEXT);
				fh->wrkhasrec = 0;
			}
			if (isread (fh->isfd, (void *)f->record->data, ISNEXT | lmode)) {
				ret = fisretsts (COB_STATUS_10_END_OF_FILE);
			}
		}
		break;
	case COB_READ_PREVIOUS:
		fh->readdir = ISPREV;
		if (fh->eofpending == ISPREV) {
			fh->eofpending = 0;
			fh->wrkhasrec = 0;
			return COB_STATUS_10_END_OF_FILE;
		}
		if (fh->startiscur) {
			if (fh->startcond == COB_FI) {
				if (isread (fh->isfd, (void *)f->record->data, ISFIRST | lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			} else if (fh->startcond == COB_LA) {
				if (isread (fh->isfd, (void *)f->record->data, ISLAST | lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			} else if (isread (fh->isfd, (void *)f->record->data, ISCURR | lmode)) {
				ret = fisretsts (COB_STATUS_10_END_OF_FILE);
			} else {
				switch (fh->startcond) {
				case COB_LE:
					if (indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) > 0)
						domoveback = 1;
					else
						domoveback = 0;
					while (ISERRNO == 0
					 && (fh->key[f->curkey].k_flags & ISDUPS)
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) == 0) {
						isread (fh->isfd, (void *)f->record->data, ISNEXT);
						domoveback = 1;
					}
					if (domoveback) {
						/* wrong libcob assumption: a failed ISNEXT does not move
						   the position, stay on the last record */
						isread (fh->isfd, (void *)f->record->data, ISERRNO == 0 ? ISPREV : ISLAST);
						if (ISERRNO == ENOCURR) {
							/* workaround for V(B)ISAM bug: ISPREV fails (ENOCURR)
							   after ISNEXT reached the last record */
							isread (fh->isfd, (void *)f->record->data, ISLAST);
							isread (fh->isfd, (void *)f->record->data, ISPREV);
						}
					}
					break;
				case COB_LT:
					while (ISERRNO == 0
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) >= 0) {
						isread (fh->isfd, (void *)f->record->data, ISPREV);
					}
					break;
				case COB_GT:
					while (ISERRNO == 0
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) <= 0) {
						isread (fh->isfd, (void *)f->record->data, ISNEXT);
					}
					break;
				case COB_GE:
					while (ISERRNO == 0
					 && indexed_cmpkey(fh, f->record->data, f->curkey, fh->partial_key_length) < 0) {
						isread (fh->isfd, (void *)f->record->data, ISNEXT);
					}
					break;
				}
				if (isread (fh->isfd, (void *)f->record->data, ISCURR | lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			}
			fh->startcond = -1;
			fh->startiscur = 0;
		} else if (fh->wrkhasrec == ISPREV) {
			memcpy (f->record->data, fh->recwrk, f->record_max);
			if (fh->lmode & ISLOCK) {
				/* Now lock 'peek ahead' record */
				if (isread (fh->isfd, (void *)f->record->data,
				    ISCURR | fh->lmode)) {
					ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				}
			}
		} else {
			if (fh->wrkhasrec == ISNEXT) {
				isread (fh->isfd, (void *)f->record->data, ISPREV);
				fh->wrkhasrec = 0;
			}
			if (isread (fh->isfd, (void *)f->record->data, ISPREV | lmode)) {
				const int	lost = (ISERRNO == ENOCURR);
				ret = fisretsts (COB_STATUS_10_END_OF_FILE);
				/* workaround for V(B)ISAM bug: ISPREV fails (ENOCURR)
				   after ISNEXT reached the last record */
				if (lost
				 && !isread (fh->isfd, (void *)f->record->data, ISLAST)
				 && ISRECNUM == fh->recnum
				 && !isread (fh->isfd, (void *)f->record->data, ISPREV | lmode)) {
					ret = COB_STATUS_00_SUCCESS;
				}
			}
		}
		break;
	case COB_READ_FIRST:
		fh->readdir = ISNEXT;
		if (isread (fh->isfd, (void *)f->record->data, ISFIRST | lmode)) {
			ret = fisretsts (COB_STATUS_10_END_OF_FILE);
		}
		break;
	case COB_READ_LAST:
		fh->readdir = ISPREV;
		if (isread (fh->isfd, (void *)f->record->data, ISLAST | lmode)) {
			ret = fisretsts (COB_STATUS_10_END_OF_FILE);
		}
		break;
	default:
		fh->readdir = ISNEXT;
		if (isread (fh->isfd, (void *)f->record->data, ISNEXT | lmode)) {
			ret = fisretsts (COB_STATUS_10_END_OF_FILE);
		}
		break;
	}
	if (unlikely (ret != 0)) {
		memset (fh->savekey, 0, fh->lenkey);
		fh->recnum = 0;
		fh->readdone = 0;
		fh->wrkhasrec = 0;
		return ret;
	}
	fh->eofpending = 0;
	f->flag_first_read = 0;
	f->flag_read_done = 1;
	fh->readdone = 1;
	f->flag_end_of_file = 0;
	f->flag_begin_of_file = 0;
	indexed_savekey (fh, f->record->data, 0);
	fh->recnum = ISRECNUM;
#ifdef	ISVARLEN
	if (f->record_min != f->record_max) {
		f->record->size = ISRECLEN;
	}
#endif

#ifdef	COB_WITH_STATUS_02
	if (isstat1 == '0'
	 && isstat2 == '2') {
		return COB_STATUS_02_SUCCESS_DUPLICATE;
	}
#endif
	return COB_STATUS_00_SUCCESS;

#elif	defined(WITH_DB)

	struct indexed_file	*p = f->file;
	int			ret;
	int			read_nextprev;
	cob_u32_t		nextprev;
	int			file_changed;
	int			bdb_opts;
	unsigned int		dupno;

	nextprev = DB_NEXT;
	dupno = 0;
	file_changed = 0;

	bdb_opts = read_opts;
	if (bdb_env != NULL) {
		if (f->open_mode != COB_OPEN_I_O
		 || (f->lock_mode & COB_FILE_EXCLUSIVE)) {
			bdb_opts &= ~COB_READ_LOCK;
		} else
		if ((f->lock_mode & COB_LOCK_AUTOMATIC)
		 && !(bdb_opts & COB_READ_NO_LOCK)) {
			bdb_opts |= COB_READ_LOCK;
		}
		unlock_record (f);
	} else {
		bdb_opts &= ~COB_READ_LOCK;
	}

	if (unlikely (bdb_opts & COB_READ_PREVIOUS)) {
		if (f->flag_end_of_file) {
			nextprev = DB_LAST;
		} else {
			nextprev = DB_PREV;
		}
	} else if (f->flag_begin_of_file) {
		nextprev = DB_FIRST;
	}
	/* The open cursor makes this function atomic */
	if (p->key_index != 0) {
		p->db[0]->cursor (p->db[0], NULL, &p->cursor[0], 0);
	}
	p->db[p->key_index]->cursor (p->db[p->key_index], NULL, &p->cursor[p->key_index], 0);

	if (f->flag_first_read) {
		/* Data is read in indexed_open or indexed_start */
		if (p->data.data == NULL
		 || (f->flag_first_read == 2 && nextprev == DB_PREV)) {
			bdb_close_index (f, p->key_index);
			if (p->key_index != 0) {
				bdb_close_cursor (f);
			}
			return COB_STATUS_10_END_OF_FILE;
		}
		/* Check if previously read data still exists */
		p->key.size = (cob_dbtsize_t) bdb_keylen(f,p->key_index);
		p->key.data = p->last_readkey[p->key_index];
		bdb_setkeycol (f, p->key_index);
		ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_SET);
		if (!ret && p->key_index > 0) {
			if (f->keys[p->key_index].tf_duplicates) {
				memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
				dupno = COB_DUPSWAP (dupno);
				while (ret == 0
				   && memcmp (p->key.data, p->last_readkey[p->key_index], (size_t)p->key.size) == 0
				   && dupno < p->last_dupno[p->key_index]) {
					ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_NEXT);
					memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
					dupno = COB_DUPSWAP (dupno);
				}
				if (ret == 0
				 && memcmp (p->key.data, p->last_readkey[p->key_index], (size_t)p->key.size) == 0
				 && dupno == p->last_dupno[p->key_index]) {
					ret = memcmp (p->last_readkey[p->key_index + f->nkeys], p->data.data, p->primekeylen);
				} else {
					ret = 1;
				}
			} else {
				ret = memcmp (p->last_readkey[p->key_index + f->nkeys], p->data.data, p->primekeylen);
			}
			if (!ret) {
				p->key.size = (cob_dbtsize_t) p->primekeylen;
				p->key.data = p->last_readkey[p->key_index + f->nkeys];
				bdb_setkeycol (f, 0);
				ret = DB_GET (p->db[0], &p->key, &p->data, 0);
			}
		}
		file_changed = ret;
		if (bdb_env != NULL && !file_changed) {
			ret = 0;
			if (!(bdb_opts & COB_READ_IGNORE_LOCK)) {
				ret = test_record_lock (f, p->key.data, p->key.size);
			} else
			if (bdb_opts & COB_READ_LOCK) {	/* only set when bdb_env != NULL */
				ret = lock_record (f, p->key.data, p->key.size);
			}
			if (ret) {
				bdb_close_index (f, p->key_index);
				bdb_close_cursor (f);
				return COB_STATUS_51_RECORD_LOCKED;
			}
		}
	}
	if (!f->flag_first_read || file_changed) {
		if (nextprev == DB_FIRST || nextprev == DB_LAST) {
			read_nextprev = 1;
		} else {
			p->key.size = (cob_dbtsize_t) bdb_keylen (f, p->key_index);
			p->key.data = p->last_readkey[p->key_index];
			bdb_setkeycol (f, p->key_index);
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_SET_RANGE);
			/* ret != 0 possible, records may be deleted since last read */
			if (ret != 0) {
				if (nextprev == DB_PREV) {
					nextprev = DB_LAST;
					read_nextprev = 1;
				} else {
					bdb_close_index (f, p->key_index);
					if (p->key_index != 0) {
						bdb_close_cursor (f);
					}
					return COB_STATUS_10_END_OF_FILE;
				}
			} else {
				if (memcmp (p->key.data, p->last_readkey[p->key_index], (size_t)p->key.size) == 0) {
					if (p->key_index > 0
					 && f->keys[p->key_index].tf_duplicates) {
						memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
						dupno = COB_DUPSWAP (dupno);
						while (ret == 0
						 && memcmp (p->key.data, p->last_readkey[p->key_index], (size_t)p->key.size) == 0
						 && dupno < p->last_dupno[p->key_index]) {
							ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, DB_NEXT);
							memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
							dupno = COB_DUPSWAP (dupno);
						}
						if (ret != 0) {
							if (nextprev == DB_PREV) {
								nextprev = DB_LAST;
								read_nextprev = 1;
							} else {
								bdb_close_index (f, p->key_index);
								if (p->key_index != 0) {
									bdb_close_cursor (f);
								}
								return COB_STATUS_10_END_OF_FILE;
							}
						} else {
							if (memcmp (p->key.data, p->last_readkey[p->key_index], (size_t)p->key.size) == 0
							 && dupno == p->last_dupno[p->key_index]) {
								read_nextprev = 1;
							} else {
								if (nextprev == DB_PREV) {
									read_nextprev = 1;
								} else {
									read_nextprev = 0;
								}
							}
						}
					} else {
						read_nextprev = 1;
					}
				} else {
					if (nextprev == DB_PREV) {
						read_nextprev = 1;
					} else {
						read_nextprev = 0;
					}
				}
			}
		}
		if (read_nextprev) {
			ret = DB_SEQ (p->cursor[p->key_index], &p->key, &p->data, nextprev);
			if (ret != 0) {
				bdb_close_index (f, p->key_index);
				if (p->key_index != 0) {
					bdb_close_cursor (f);
				}
				return COB_STATUS_10_END_OF_FILE;
			}
		}

		if (p->key_index > 0) {
			/* Temporarily save alternate key */
			memcpy (p->temp_key, p->key.data, (size_t)p->key.size);
			if (f->keys[p->key_index].tf_duplicates) {
				memcpy (&dupno, (cob_u8_ptr)p->data.data + p->primekeylen, sizeof (unsigned int));
				dupno = COB_DUPSWAP (dupno);
			}
			p->key.data = p->data.data;
			p->key.size = p->primekeylen;
			bdb_setkeycol (f, 0);
			ret = DB_GET (p->db[0], &p->key, &p->data, 0);
			if (ret != 0) {
				bdb_close_index (f, p->key_index);
				bdb_close_cursor (f);
				return COB_STATUS_23_KEY_NOT_EXISTS;
			}
		}
		if (bdb_env != NULL) {
			ret = 0;
			if (!(bdb_opts & COB_READ_IGNORE_LOCK)) {
				ret = test_record_lock (f, p->key.data, p->key.size);
			} else
			if (bdb_opts & COB_READ_LOCK) {	/* only set when bdb_env != NULL */
				ret = lock_record (f, p->key.data, p->key.size);
			}
			if (ret) {
				bdb_close_index (f, p->key_index);
				bdb_close_cursor (f);
				return COB_STATUS_51_RECORD_LOCKED;
			}
		}
		if (p->key_index == 0) {
			memcpy (p->last_readkey[0], p->key.data, (size_t)p->key.size);
		} else {
			memcpy (p->last_readkey[p->key_index], p->temp_key,
			        bdb_keylen(f,p->key_index));
			memcpy (p->last_readkey[p->key_index + f->nkeys], p->key.data, p->primekeylen);
			if (f->keys[p->key_index].tf_duplicates) {
				p->last_dupno[p->key_index] = dupno;
			}
		}
	}

	f->record->size = p->data.size;
	if (f->record->size > f->record_max) {
		f->record->size = f->record_max;
		ret = COB_STATUS_43_READ_NOT_DONE;
	} else {
		ret = COB_STATUS_00_SUCCESS;
	}
	memcpy (f->record->data, p->data.data, f->record->size);

	bdb_close_index (f, p->key_index);
	if (p->key_index != 0) {
		bdb_close_cursor (f);
	}

	return ret;

#else
	COB_UNUSED (f);
	COB_UNUSED (read_opts);

	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}


/* WRITE to the INDEXED file  */

static int
indexed_write (cob_file *f, const int opt)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_write (f, opt);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh = f->file;

	COB_UNUSED (opt);

	if (f->flag_nonexistent) {
		return COB_STATUS_48_OUTPUT_DENIED;
	}
	if (f->access_mode == COB_ACCESS_SEQUENTIAL
	 && indexed_cmpkey (fh, f->record->data, 0, 0) <= 0) {
		return COB_STATUS_21_KEY_INVALID;
	}

#ifdef	ISVARLEN
	if (f->record_min != f->record_max) {
		ISRECLEN = f->record->size;
	}
#endif
	if (unlikely (iswrite (fh->isfd, (void *)f->record->data))) {
		if (f->access_mode == COB_ACCESS_SEQUENTIAL
		 && f->open_mode == COB_OPEN_OUTPUT
#if 0	/* CHECKME */
		 && f->flag_set_isam
#endif
		 && ISERRNO == EDUPL) {
			return COB_STATUS_21_KEY_INVALID;
		}
		return fisretsts (COB_STATUS_49_I_O_DENIED);
	}
	indexed_savekey (fh, f->record->data, 0);

#ifdef	COB_WITH_STATUS_02
	if (isstat1 == '0'
	 && isstat2 == '2') {
		return COB_STATUS_02_SUCCESS_DUPLICATE;
	}
#endif
	return COB_STATUS_00_SUCCESS;

#elif	defined(WITH_DB)

	struct indexed_file	*p = f->file;
	int			ret;

	if (f->flag_nonexistent) {
		return COB_STATUS_48_OUTPUT_DENIED;
	}
	if (bdb_env != NULL
	 && !(f->lock_mode & COB_LOCK_MULTIPLE)) {
		unlock_record (f);
	}

	/* Check record key */
	bdb_setkey (f, 0);
	if (!p->last_key) {
		p->last_key = cob_malloc ((size_t)p->maxkeylen);
	} else
	if (f->access_mode == COB_ACCESS_SEQUENTIAL
	 && indexed_key_compare (p->last_key,  (unsigned char *)p->key.data, (size_t)p->key.size,
				 (unsigned char *)DBT_GET_APP_DATA(&p->key)) > 0) {
		return COB_STATUS_21_KEY_INVALID;
	}
	memcpy (p->last_key, p->key.data, (size_t)p->key.size);

	ret = indexed_write_internal (f, 0, opt);
	bdb_close_cursor (f);

	if (f->access_mode == COB_ACCESS_SEQUENTIAL
	 && f->open_mode == COB_OPEN_OUTPUT
#if 0	/* CHECKME */
	 && f->flag_set_isam
#endif
	 && ret == COB_STATUS_22_KEY_EXISTS) {
		return COB_STATUS_21_KEY_INVALID;
	}
	return ret;

#else
	COB_UNUSED (f);
	COB_UNUSED (opt);

	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}


/* DELETE record from the INDEXED file  */

static int
indexed_delete (cob_file *f)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_delete (f);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh;
	int			ret;

	fh = f->file;
	ret = COB_STATUS_00_SUCCESS;
	if (f->flag_nonexistent) {
		return COB_STATUS_49_I_O_DENIED;
	}
	if (f->curkey == -1) {
		/* Switch to primary index */
		isstart (fh->isfd, &fh->key[0], 0,
			 (void *)f->record->data, ISEQUAL);
		f->curkey = 0;
		fh->readdir = ISNEXT;
	} else {
		savefileposition (f);
		if (f->curkey != 0) {
			/* Switch to primary index */
			isstart (fh->isfd, &fh->key[0], 0,
				 (void *)f->record->data, ISEQUAL);
		}
	}
	if (isread (fh->isfd, (void *)f->record->data, ISEQUAL | ISLOCK)) {
		ret = fisretsts (COB_STATUS_21_KEY_INVALID);
	} else if (isdelete (fh->isfd, (void *)f->record->data)) {
		ret = fisretsts (COB_STATUS_49_I_O_DENIED);
	}
	restorefileposition (f);
	return ret;

#elif	defined(WITH_DB)

	if (f->flag_nonexistent) {
		return COB_STATUS_49_I_O_DENIED;
	}
	return indexed_delete_internal (f, 0);

#else
	COB_UNUSED (f);

	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}

/* REWRITE record to the INDEXED file  */

static int
indexed_rewrite (cob_file *f, const int opt)
{
#ifdef	WITH_INDEX_EXTFH

	return extfh_indexed_rewrite (f, opt);

#elif	defined(WITH_ANY_ISAM)

	struct indexfile	*fh;
	size_t			k;
	int			ret;
	int			retdup = 0;

	COB_UNUSED (opt);

	fh = f->file;
	ret = retdup = COB_STATUS_00_SUCCESS;
	if (f->flag_nonexistent) {
		return COB_STATUS_49_I_O_DENIED;
	}

	if (f->access_mode == COB_ACCESS_SEQUENTIAL
	 && indexed_cmpkey (fh, f->record->data, 0, 0) != 0) {
		return COB_STATUS_21_KEY_INVALID;
	}
	if (f->curkey >= 0) {
		/* Index is active */
		/* Save record data */
		memcpy (fh->recwrk, f->record->data, f->record_max);
		/* RXWRXW - readdir */
		fh->readdir = ISNEXT;
		savefileposition (f);
		memcpy (fh->recwrk, f->record->data, f->record_max);
		if (f->curkey != 0) {
			/* Activate primary index */
			isstart (fh->isfd, &fh->key[0], fh->key[0].k_len,
					 (void *)fh->recwrk, ISEQUAL);
		}
		/* Verify record exists */
		if (isread (fh->isfd, (void *)fh->recwrk, ISEQUAL)) {
			restorefileposition (f);
			return COB_STATUS_21_KEY_INVALID;
		}
		for (k = 1; k < f->nkeys && ret == COB_STATUS_00_SUCCESS; ++k) {
			struct keydesc *key = &fh->key[k];
			if (key->k_flags & ISDUPS) {
				continue;
			}
			memcpy (fh->recwrk, f->record->data, f->record_max);
			isstart (fh->isfd, key, key->k_leng,
				(void *)fh->recwrk, ISEQUAL);
			if (!isread (fh->isfd, (void *)fh->recwrk, ISEQUAL)
			 && ISRECNUM != fh->recnum) {
				ret = COB_STATUS_22_KEY_EXISTS;
				break;
			}
		}
		if (ret == COB_STATUS_00_SUCCESS) {
			memcpy (fh->recwrk, f->record->data, f->record_max);
			isstart (fh->isfd, &fh->key[0], fh->key[0].k_len,
				(void *)fh->recwrk, ISEQUAL);
			if (isread (fh->isfd, (void *)fh->recwrk, ISEQUAL | ISLOCK)) {
				ret = fisretsts (COB_STATUS_49_I_O_DENIED);
			} else {
#ifdef	ISVARLEN
				if (f->record_min != f->record_max) {
					ISRECLEN = f->record->size;
				}
#endif
				if (isrewcurr (fh->isfd, (void *)f->record->data)) {
					ret = fisretsts (COB_STATUS_49_I_O_DENIED);
				}
			}
#ifdef	COB_WITH_STATUS_02
			if (!ret && (isstat1 == '0') && (isstat2 == '2')) {
				retdup = COB_STATUS_02_SUCCESS_DUPLICATE;
			}
#endif
		}

		restorefileposition (f);

	} else {	/* Index is not active */

		memcpy (fh->recwrk, f->record->data, f->record_max);
		if (isread (fh->isfd, (void *)fh->recwrk, ISEQUAL | ISLOCK)) {
			ret = fisretsts (COB_STATUS_49_I_O_DENIED);
		} else {
#ifdef	ISVARLEN
			if (f->record_min != f->record_max) {
				ISRECLEN = f->record->size;
			}
#endif
			if (isrewrite (fh->isfd, (void *)f->record->data)) {
				ret = fisretsts (COB_STATUS_49_I_O_DENIED);
			}
		}
#ifdef	COB_WITH_STATUS_02
		if (!ret && (isstat1 == '0') && (isstat2 == '2')) {
			retdup = COB_STATUS_02_SUCCESS_DUPLICATE;
		}
#endif
		if (!ret) {
			if ((f->lock_mode & COB_LOCK_AUTOMATIC)
			 && !(f->lock_mode & COB_LOCK_MULTIPLE)) {
				isrelease (fh->isfd);
			}
		}
	}

	if (retdup) {
		/* FIXME: use (is_suppressed_key_value) or similar to verify
		   that the duplicate is not a SUPPRESSed KEY */
		return COB_STATUS_02_SUCCESS_DUPLICATE;
	}
	return ret;

#elif	defined(WITH_DB)

	int		ret;

	if (f->flag_nonexistent) {
		return COB_STATUS_49_I_O_DENIED;
	}
	if (bdb_env != NULL
	 &&	!(f->lock_mode & COB_LOCK_MULTIPLE)) {
		unlock_record (f);
	}

	/* Check duplicate alternate keys */
	if (check_alt_keys (f, 1)) {
#if 1	/* CHECKME: removed in RW-Branch r1313 */
		bdb_close_cursor (f);
#endif
		return COB_STATUS_22_KEY_EXISTS;
	}

	/* Delete the current record */
	ret = indexed_delete_internal (f, 1);

	if (ret != COB_STATUS_00_SUCCESS) {
		bdb_close_cursor (f);
		if (ret == COB_STATUS_23_KEY_NOT_EXISTS) {
			return COB_STATUS_21_KEY_INVALID;
		}
		return ret;
	}

	/* Write data */
	bdb_setkey(f, 0);
	ret = indexed_write_internal (f, 1, opt);

	bdb_close_cursor (f);

	if (bdb_env != NULL) {
		if (ret == COB_STATUS_00_SUCCESS
		 || ret == COB_STATUS_02_SUCCESS_DUPLICATE) {
			if ((f->lock_mode & COB_LOCK_AUTOMATIC)) {
				if (!(f->lock_mode & COB_LOCK_MULTIPLE)) {
					unlock_record (f);
				}
			} else {
				if (!(f->lock_mode & COB_LOCK_MULTIPLE)) {
					if (!(opt & COB_WRITE_LOCK)) {
						unlock_record (f);
					}
				} else
				if ((opt & COB_WRITE_LOCK)) {
					unlock_record (f);
				} else
				if ((opt & COB_WRITE_NO_LOCK)) {
					unlock_record (f);
				}
			}
		} else if (ret) {
			unlock_record (f);
		}
	}

	return ret;

#else
	COB_UNUSED (f);
	COB_UNUSED (opt);

	return COB_STATUS_91_NOT_AVAILABLE;
#endif
}


/* Release the record locks of the file */
static void
cob_file_unlock_records (cob_file *f)
{
	if (COB_FILE_SPECIAL(f)) {
		return;
	}

	if (f->open_mode != COB_OPEN_CLOSED &&
	    f->open_mode != COB_OPEN_LOCKED) {
		if (f->organization == COB_ORG_SORT) {
			return;
		}
		if (f->organization != COB_ORG_INDEXED) {
#ifndef	WITH_SEQRA_EXTFH
			if (f->fd >= 0 && f->open_mode != COB_OPEN_INPUT) {
				fdcobsync (f->fd);
			}
#endif
		} else {
#ifdef	WITH_INDEX_EXTFH
			extfh_indexed_unlock (f);
#elif	defined(WITH_DB) || defined(WITH_ANY_ISAM)
			if (f->file) {
#if	defined(WITH_DB)
				if (bdb_env != NULL) {
					unlock_record (f);
				}
#else
				struct indexfile	*fh = f->file;
				isrelease (fh->isfd);
#endif
			}
#endif
		}
	}
}

/* UNLOCK file-name FILE */
static void
cob_file_unlock (cob_file *f)
{
	cob_file_unlock_records (f);

#if 1 /* Release the file-level lock established at OPEN time,
	 as opposed to a temporary lock */
	if (COB_FILE_SPECIAL(f)
	 || f->open_mode == COB_OPEN_CLOSED
	 || f->open_mode == COB_OPEN_LOCKED
	 || f->organization == COB_ORG_SORT) {
		return;
	}
	if (f->organization != COB_ORG_INDEXED) {
#ifndef	WITH_SEQRA_EXTFH
		if (f->fd >= 0
		 && !(f->lock_mode & COB_FILE_EXCLUSIVE)
		 && (f->share_mode & COB_SHARE_ACTIVE)) {
#ifdef	HAVE_FCNTL
			struct flock	lock;
			struct stat	st;

			f->share_mode = (unsigned char)(f->share_mode & ~COB_SHARE_ACTIVE);
			memset ((void *)&lock, 0, sizeof (struct flock));
			lock.l_type = F_UNLCK;
			lock.l_whence = SEEK_SET;
			lock.l_start = 0;
			lock.l_len = 0;
			fcntl (f->fd, F_SETLK, &lock);
			/* That dropped the locks of the other file connectors too */
			if (fstat (f->fd, &st) == 0) {
				share_restore_locks (f, &st);
			}
#elif defined _WIN32
			HANDLE		h = (HANDLE)_get_osfhandle (f->fd);
			unsigned int	i;

			f->share_mode = (unsigned char)(f->share_mode & ~COB_SHARE_ACTIVE);
			if (h != INVALID_HANDLE_VALUE) {
				for (i = 0; i < COB_SHARE_NUM_LOCKS; i++) {
					share_unlock (h, i);
				}
			}
#endif
		}
#endif
	} else {
#if	defined(WITH_DB) && !defined(WITH_INDEX_EXTFH)
		if (f->file && bdb_env != NULL) {
			unlock_file (f);
		}
#endif
	}
#endif
}

/* Global functions */

/*
 * Allocate memory for 'IS EXTERNAL' cob_file
 */
void
cob_file_external_addr (const char *exname,
		cob_file **pfl, cob_file_key **pky,
		const int nkeys, const int linage)
{
	cob_file	**epfl = cob_external_addr (exname, sizeof (cob_file *));

	if (cobglobptr->cob_initial_external) {
		/* if the pointer was setup the first time:
		   allocate the file and store the address for next request */
		cob_file_malloc (pfl, pky, nkeys, linage);
		*epfl = *pfl;
	} else {
		/* external pointer available - get the address stored
		   and set / check keys */
		cob_file	*fl = *pfl = *epfl;
		/* already allocated, just pass on */
		if (pky != NULL) {
			*pky = fl->keys;
		}
#if 0	/* TODO: verify file attributes (here or in the caller?) */
		if (fl->nkeys != nkeys) {
			/* reallocate if KEYCHECK and bigger / raise exception otherwise ? */
		}
		if (linage > 0
		 && fl->linorkeyptr == NULL) {
			/* CHECKME: is this allowed to happen? */
		}
#endif
	}
}

/*
 * Allocate memory for cob_file
 */
void
cob_file_malloc (cob_file **pfl, cob_file_key **pky,
		 const int nkeys, const int linage)
{
	cob_file	*fl;
	fl = cob_cache_malloc (sizeof (cob_file));
	fl->file_version = COB_FILE_VERSION;
	fl->nkeys = (size_t)nkeys;	/* casting away bad difference... */

	if (nkeys > 0
	 && pky != NULL) {
		*pky = fl->keys = cob_cache_malloc (sizeof (cob_file_key) * nkeys);
	}

	if (linage > 0) {
		fl->linorkeyptr = cob_cache_malloc (sizeof (cob_linage));
	}
	*pfl = fl;
}

/*
 * Free memory for cob_file
 */
void
cob_file_free (cob_file **pfl, cob_file_key **pky)
{
	if (pky != NULL) {
		if (*pky != NULL) {
			cob_cache_free (*pky);
			*pky = NULL;
		}
	}
	if (pfl != NULL && *pfl != NULL) {
		struct file_list *fc, *prev;
		cob_file	*fl = *pfl;
		if (fl->linorkeyptr) {
			cob_cache_free (fl->linorkeyptr);
			fl->linorkeyptr = NULL;
		}
		if (fl->org_filename) {
			cob_free (fl->org_filename);
			fl->org_filename = NULL;
		}
		if (fl->convert_field) {
			cob_free (fl->convert_field);
			fl->convert_field = NULL;
		}

		/* Remove from cache  */
		prev = file_cache;
		for (fc = file_cache; fc; fc =fc->next) {
			if (fc->file == fl) {
				if (fc == file_cache) {
					file_cache = fc->next;
				} else {
					prev->next = fc->next;
				}
				cob_free (fc);
				break;
			}
			prev = fc;
		}

		cob_cache_free (*pfl);
		*pfl = NULL;
	}
}


/* UNLOCK file-name FILE */
void
cob_unlock_file (cob_file *f, cob_field *fnstatus)
{
	cob_file_unlock (f);
	save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
}

/* UNLOCK file-name [RECORDS] */
void
cob_unlock_records (cob_file *f, cob_field *fnstatus)
{
	cob_file_unlock_records (f);
	save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
}

/*
 * Prepare for Open of data file; Used by EXTFH routines)
 */
static void
cob_pre_open (cob_file *f)
{
	f->flag_nonexistent = 0;
	f->flag_end_of_file = 0;
	f->flag_begin_of_file = 0;
	f->flag_first_read = 2;
	f->flag_operation = 0;

	/* Obtain the file name */
	if (f->fcd && f->fcd->fnamePtr && f->fcd->fnamePtr[0]) {
		/* copy fieldname and cut at last space */
		/* CHECKME: at least in the open case we directly copied
		            the assign field before and could use the code below */
		size_t i, max;
		max = LDCOMPX2 (f->fcd->fnameLen);
		if (max > (size_t)COB_FILE_MAX) {
			max = (size_t)COB_FILE_MAX;
		}
		strncpy (file_open_name, f->fcd->fnamePtr, max);
		for (i = max - 1; ; i--) {
			if (file_open_name[i] && file_open_name[i] != ' ') {
				file_open_name[i + 1] = 0;
				break;
			}
			if (!i) {
				break;
			}
		}
	} else
	if (f->assign != NULL
	 && f->assign->data != NULL) {
		cob_field_to_string (f->assign, file_open_name, COB_FILE_MAX, CCM_NONE);
	}
}

/*
 * Open the data file
 */

void
cob_open (cob_file *f, const int mode, const int sharing, cob_field *fnstatus)
{
	/*: GC4: mode as cob_open_mode */

	f->last_operation = COB_LAST_OPEN;

	/* File was previously closed with lock */
	if (f->open_mode == COB_OPEN_LOCKED) {
		save_status (f, fnstatus, COB_STATUS_38_CLOSED_WITH_LOCK);
		return;
	}

	/* File is already open */
	if (f->open_mode != COB_OPEN_CLOSED) {
		save_status (f, fnstatus, COB_STATUS_41_ALREADY_OPEN);
		return;
	}

	f->flag_read_done = 0;
	f->curkey = -1;
	f->mapkey = -1;

	f->last_open_mode = mode;
	f->flag_nonexistent = 0;
	f->flag_end_of_file = 0;
	f->flag_begin_of_file = 0;
	f->flag_first_read = 2;
	f->flag_operation = 0;
	f->lock_mode &= ~COB_LOCK_OPEN_EXCLUSIVE;
	if (sharing & (COB_LOCK_OPEN_EXCLUSIVE | COB_SHARE_NO_OTHER)) {
		f->lock_mode |= COB_LOCK_OPEN_EXCLUSIVE;
	}
	f->share_mode = (unsigned char)(sharing & COB_SHARE_MODES);

	if (f->fcd) {
		cob_fcd_file_sync (f, file_open_name);		/* Copy app's FCD to cob_file */
	}

	cob_pre_open (f);

	if (unlikely (COB_FILE_STDIN (f))) {
		if (mode != COB_OPEN_INPUT) {
			save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
			return;
		}
		f->file = COB_STDIN;
		f->fd = fileno (COB_STDIN);
		f->open_mode = mode;
		save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
		return;
	}
	if (unlikely (COB_FILE_STDOUT (f))) {
		if (mode != COB_OPEN_OUTPUT) {
			save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
			return;
		}
		f->file = COB_STDOUT;
		f->fd = fileno (COB_STDOUT);
		f->open_mode = mode;
		save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
		return;
	}

	if (f->assign == NULL) {
		/* CHECKME: that _seems_ to be a codegen error, but may also happen with EXTFH */
		cob_runtime_error (_("ERROR FILE %s has ASSIGN field as NULL"),
							f->select_name);
		save_status (f, fnstatus, COB_STATUS_31_INCONSISTENT_FILENAME);
		return;
	}
	if (f->assign->data == NULL) {
#if 0 /* we don't raise an error in other places and a similar error is raised in cob_fatal_error */
		cob_runtime_error ("file %s has ASSIGN field with NULL address",
			f->select_name);
#endif
		save_status (f, fnstatus, COB_STATUS_31_INCONSISTENT_FILENAME);
		return;
	}

	/* Check for _bad_ quotes */
	if (file_open_name[0] == '"'
	 || file_open_name[0] == '\'') {
		const size_t len = strlen (file_open_name) - 1;
		if (len == 0
		 || file_open_name[len] != file_open_name[0]) {
			save_status (f, fnstatus, COB_STATUS_31_INCONSISTENT_FILENAME);
			return;
		}
	}

	if ( file_open_name[0] == 0
	 || (file_open_name[0] == ' ' && file_open_name[1] == 0)) {
		save_status (f, fnstatus, COB_STATUS_31_INCONSISTENT_FILENAME);
		return;
	}

	cob_cache_file (f);

	f->flag_is_concat = 0;
#if 0 /* Note: file specific features are 4.x only ... */
	if (file_setptr->cob_concat_name
	 && (f->organization == COB_ORG_SEQUENTIAL
	  || f->organization == COB_ORG_LINE_SEQUENTIAL)
	 && (mode == COB_OPEN_INPUT
	  || mode == COB_OPEN_I_O)
	 && strchr (file_open_name, file_setptr->cob_concat_sep[0]) != NULL
	 && file_open_name[0] != '>'
	 && file_open_name[0] != '<'
	 && file_open_name[0] != '|') {
		f->flag_is_concat = 1;
		f->org_filename = cob_strdup (file_open_name);
		f->nxt_filename = strchr (f->org_filename, file_setptr->cob_concat_sep[0]);
		*f->nxt_filename++ = 0;
		strcpy (file_open_name, f->org_filename);
	}
#else
	if (cobsetptr->cob_concat_name
	 && (f->organization == COB_ORG_SEQUENTIAL
	  || f->organization == COB_ORG_LINE_SEQUENTIAL)
	 && (mode == COB_OPEN_INPUT
	  || mode == COB_OPEN_I_O)
	 && strchr (file_open_name, cobsetptr->cob_concat_sep[0]) != NULL
	 && file_open_name[0] != '>'
	 && file_open_name[0] != '<'
	 && file_open_name[0] != '|') {
		f->flag_is_concat = 1;
		f->org_filename = cob_strdup (file_open_name);
		f->nxt_filename = strchr (f->org_filename, cobsetptr->cob_concat_sep[0]);
		*f->nxt_filename++ = 0;
		strcpy (file_open_name, f->org_filename);
	}
#endif

	/* Open the file */
	save_status (f, fnstatus,
		     fileio_funcs[(int)f->organization]->open (f, file_open_name,
								mode, sharing));
}

void
cob_close (cob_file *f, cob_field *fnstatus, const int opt, const int remfil)
{
	/*: GC4: opt as cob_close_mode */

	struct file_list	*l;
	struct file_list	*m;
	int			ret;

	f->last_operation = COB_LAST_CLOSE;
	f->flag_read_done = 0;
	f->flag_operation = 0;

	f->lock_mode &= ~COB_LOCK_OPEN_EXCLUSIVE;

	if (COB_FILE_SPECIAL (f)) {
		f->open_mode = COB_OPEN_CLOSED;
		f->file = NULL;
		f->fd = -1;
		save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
		return;
	}

	if (unlikely (remfil)) {
		/* Remove from cache - Needed for CANCEL */
		/* Setting m silences false compiler warning */
		m = file_cache;
		for (l = file_cache; l; l = l->next) {
			if (f == l->file) {
				if (l == file_cache) {
					file_cache = l->next;
				} else {
					m->next = l->next;
				}
				cob_free (l);
				break;
			}
			m = l;
		}
	}

	if (f->open_mode == COB_OPEN_CLOSED
	 || f->open_mode == COB_OPEN_LOCKED) {
		save_status (f, fnstatus, COB_STATUS_42_NOT_OPEN);
		return;
	}

	if (f->flag_nonexistent) {
		save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
		f->open_mode = COB_OPEN_CLOSED;
		return;
	}

	ret = fileio_funcs[(int)f->organization]->close (f, opt);
	if (ret == COB_STATUS_00_SUCCESS) {
		switch (opt) {
		case COB_CLOSE_LOCK:
			f->open_mode = COB_OPEN_LOCKED;
			break;
		default:
			f->open_mode = COB_OPEN_CLOSED;
			break;
		}
	}

	save_status (f, fnstatus, ret);
}

#if	0	/* RXWRXW - unlock */
void
cob_unlock (cob_file *f)
{
	int	ret;

	f->flag_read_done = 0;

	if (f->open_mode == COB_OPEN_CLOSED) {
		save_status (f, fnstatus, COB_STATUS_42_NOT_OPEN);
		return;
	}

	if (f->flag_nonexistent) {
		ret = COB_STATUS_00_SUCCESS;
	} else {
		ret = fileio_funcs[(int)f->organization]->close (f, opt);
	}

	save_status (f, fnstatus, ret);
}
#endif

void
cob_start (cob_file *f, const int cond, cob_field *key,
	   cob_field *keysize, cob_field *fnstatus)
{
	int		ret;
	cob_field	tempkey;

	f->last_operation = COB_LAST_START;
	f->flag_read_done = 0;
	f->flag_first_read = 0;

	if (unlikely (f->open_mode != COB_OPEN_I_O
		       && f->open_mode != COB_OPEN_INPUT)) {
		save_status (f, fnstatus, COB_STATUS_47_INPUT_DENIED);
		return;
	}

	if (unlikely (f->access_mode == COB_ACCESS_RANDOM)) {
		save_status (f, fnstatus, COB_STATUS_47_INPUT_DENIED);
		return;
	}

	if (f->flag_nonexistent) {
		save_status (f, fnstatus, COB_STATUS_23_KEY_NOT_EXISTS);
		return;
	}

	if (unlikely (keysize)) {
		int		size = cob_get_int (keysize);
		if (size < 1 || size > (int)key->size) {
			save_status (f, fnstatus, COB_STATUS_23_KEY_NOT_EXISTS);
			return;
		}
		tempkey = *key;
		tempkey.size = (size_t)size;
		ret = fileio_funcs[(int)f->organization]->start (f, cond, &tempkey);
	} else {
		ret = fileio_funcs[(int)f->organization]->start (f, cond, key);
	}
	if (ret == COB_STATUS_00_SUCCESS) {
		f->flag_end_of_file = 0;
		f->flag_begin_of_file = 0;
		f->flag_first_read = 1;
	} else {
		f->flag_end_of_file = 1;
		f->flag_begin_of_file = 0;
		f->flag_first_read = 1;
	}

	save_status (f, fnstatus, ret);
}

void
cob_read (cob_file *f, cob_field *key, cob_field *fnstatus, const int read_opts)
{
	int	ret;

	f->flag_read_done = 0;
	f->last_operation = COB_LAST_READ;

	if (unlikely (f->open_mode != COB_OPEN_INPUT
		       && f->open_mode != COB_OPEN_I_O)) {
		save_status (f, fnstatus, COB_STATUS_47_INPUT_DENIED);
		return;
	}

	if (unlikely (f->flag_nonexistent)) {
		if (f->flag_first_read == 0) {
			save_status (f, fnstatus, COB_STATUS_23_KEY_NOT_EXISTS);
			return;
		}
		f->flag_first_read = 0;
		save_status (f, fnstatus, COB_STATUS_10_END_OF_FILE);
		return;
	}

	/* Sequential read at the end of file is an error */
	if (key == NULL) {
		f->last_operation = COB_LAST_READ_SEQ;
		if (unlikely (f->flag_end_of_file
		           && !(read_opts & COB_READ_PREVIOUS))) {
			save_status (f, fnstatus, COB_STATUS_46_READ_ERROR);
			return;
		}
		if (unlikely (f->flag_begin_of_file
			       && (read_opts & COB_READ_PREVIOUS))) {
			save_status (f, fnstatus, COB_STATUS_46_READ_ERROR);
			return;
		}
		ret = fileio_funcs[(int)f->organization]->read_next (f, read_opts);
	} else {
		ret = fileio_funcs[(int)f->organization]->read (f, key, read_opts);
	}

	switch (ret) {
	case COB_STATUS_00_SUCCESS:
	case COB_STATUS_02_SUCCESS_DUPLICATE:
	case COB_STATUS_04_SUCCESS_INCOMPLETE:
	case COB_STATUS_06_READ_TRUNCATE:
	case COB_STATUS_09_READ_DATA_BAD:
#if defined (COB_EXPERIMENTAL)
	case COB_STATUS_0P_NOT_PRINTABLE:
#endif
		f->flag_first_read = 0;
		f->flag_read_done = 1;
		f->flag_end_of_file = 0;
		f->flag_begin_of_file = 0;
		if (f->variable_record) {
			cob_set_int (f->variable_record, (int) f->record->size);
		}
		break;
	case COB_STATUS_10_END_OF_FILE:
		if (read_opts & COB_READ_PREVIOUS) {
			f->flag_begin_of_file = 1;
		} else {
			f->flag_end_of_file = 1;
		}
		break;
	}

	save_status (f, fnstatus, ret);
}

static int
is_suppressed_key_value (cob_file *f, const int idx)
{
	if (idx < 0 || idx >= (int)f->nkeys) {
		return -1;
	}
#if 0	/* TODO: SUPPRESS string not merged yet */
	if (f->keys[idx].len_suppress > 0) {
		(void) cob_savekey (f, idx, f->keys[idx].field->data);
		if (memcmp (f->keys[idx].field->data,
			        f->keys[idx].str_suppress,
			        f->keys[idx].len_suppress) == 0) {
			return 1;
		}
	} else
#endif
	if (f->keys[idx].tf_suppress) {
		int pos = cob_savekey (f, idx, f->keys[idx].field->data);
		for (pos = 0;
			 pos < (int)f->keys[idx].field->size
		  && f->keys[idx].field->data[pos] == (unsigned char)f->keys[idx].char_suppress;
			 pos++);
		/* All SUPPRESS char ? */
		if (pos == f->keys[idx].field->size) {
			return 1;
		}
	}
	return 0;
}


void
cob_read_next (cob_file *f, cob_field *fnstatus, const int read_opts)
{
	int	ret,idx;

	f->last_operation = COB_LAST_READ_SEQ;
	f->flag_read_done = 0;

	if (unlikely (f->open_mode != COB_OPEN_INPUT
		       && f->open_mode != COB_OPEN_I_O)) {
		save_status (f, fnstatus, COB_STATUS_47_INPUT_DENIED);
		return;
	}

	if (unlikely (f->flag_nonexistent)) {
		if (f->flag_first_read == 0) {
			save_status (f, fnstatus, COB_STATUS_46_READ_ERROR);
			return;
		}
		f->flag_first_read = 0;
		save_status (f, fnstatus, COB_STATUS_10_END_OF_FILE);
		return;
	}

	/* Sequential read at the end of file is an error */
	if (unlikely (f->flag_end_of_file && !(read_opts & COB_READ_PREVIOUS))) {
		save_status (f, fnstatus, COB_STATUS_46_READ_ERROR);
		return;
	}
	if (unlikely (f->flag_begin_of_file && (read_opts & COB_READ_PREVIOUS))) {
		save_status (f, fnstatus, COB_STATUS_46_READ_ERROR);
		return;
	}

Again:
	ret = fileio_funcs[(int)f->organization]->read_next (f, read_opts);

	switch (ret) {
	case COB_STATUS_00_SUCCESS:
	case COB_STATUS_02_SUCCESS_DUPLICATE:
	case COB_STATUS_04_SUCCESS_INCOMPLETE:
	case COB_STATUS_06_READ_TRUNCATE:
	case COB_STATUS_09_READ_DATA_BAD:
#if defined (COB_EXPERIMENTAL)
	case COB_STATUS_0P_NOT_PRINTABLE:
#endif
		/* If record has suppressed key, skip it */
		/* This is to catch CISAM, old VBISAM, ODBC & OCI */
		if (f->organization == COB_ORG_INDEXED) {
			idx = f->curkey;
			if (f->mapkey >= 0) {	/* FD has Indexes in alternate appearance */
				idx = f->mapkey;
			}
			if (is_suppressed_key_value (f, idx) > 0) {
				/* SUPPRESS -> so skip */
				goto Again;
			}
		}

		f->flag_first_read = 0;
		f->flag_read_done = 1;
		f->flag_end_of_file = 0;
		f->flag_begin_of_file = 0;
		if (f->variable_record) {
			cob_set_int (f->variable_record, (int) f->record->size);
		}
		break;
	case COB_STATUS_10_END_OF_FILE:
		if (read_opts & COB_READ_PREVIOUS) {
			f->flag_begin_of_file = 1;
		} else {
			f->flag_end_of_file = 1;
		}
		break;
	}

	save_status (f, fnstatus, ret);
}

/* CODE-SET conversion for re-/write */
static unsigned char *
get_code_set_converted_data (cob_file *f)
{
	const size_t size = f->record->size;
	unsigned char *real_rec_data = f->record->data;
	unsigned char *converted_copy = cob_malloc (size);
	if (!converted_copy) return NULL;

	if (f->nconvert_fields) {
		/* CODE-SET FOR - convert specific areas only */
		const unsigned char *rec_end = converted_copy + size;
		size_t ic;
		memcpy (converted_copy, real_rec_data, size);
		for (ic = 0; ic < f->nconvert_fields; ic++) {
			const cob_field to_conv = f->convert_field[ic];
			const unsigned char *to_conv_end = to_conv.data + to_conv.size;
			const unsigned char *conv_end = rec_end < to_conv_end ? rec_end : to_conv_end;
			unsigned char *p;
			for (p = to_conv.data; p < conv_end; p++) {
				*p = f->sort_collating[*p];
			}
		}
	} else {
		/* CODE-SET FOR - convert complete record */
		const unsigned char *rec_end = real_rec_data + size;
		unsigned char *d, *p;
		for (d = converted_copy, p = real_rec_data; p < rec_end; d++, p++) {
			*d = f->sort_collating[*p];
		}
	}

	return converted_copy;
}

void
cob_write (cob_file *f, cob_field *rec, const int opt, cob_field *fnstatus,
	   const unsigned int check_eop)
{
	f->last_operation = COB_LAST_WRITE;
	f->flag_read_done = 0;

	if (f->access_mode == COB_ACCESS_SEQUENTIAL) {
		if (unlikely (f->open_mode != COB_OPEN_OUTPUT
			       && f->open_mode != COB_OPEN_EXTEND)) {
			save_status (f, fnstatus, COB_STATUS_48_OUTPUT_DENIED);
			return;
		}
	} else {
		if (unlikely (f->open_mode != COB_OPEN_OUTPUT
			       && f->open_mode != COB_OPEN_I_O)) {
			save_status (f, fnstatus, COB_STATUS_48_OUTPUT_DENIED);
			return;
		}
	}

	if (f->variable_record) {
		f->record->size = (size_t)cob_get_int (f->variable_record);
		if (unlikely (f->record->size > rec->size)) {
			f->record->size = rec->size;
		}
	} else {
		f->record->size = rec->size;
	}

	if (f->record->size < f->record_min || f->record_max < f->record->size) {
		save_status (f, fnstatus, COB_STATUS_44_RECORD_OVERFLOW);
		return;
	}

	check_eop_status = check_eop;

	if (f->organization == COB_ORG_LINE_SEQUENTIAL) {
		/* Re-Determine the size to be written (done here so possible
		   CODE-SET conversions do not convert trailing spaces when
		   not part of the record [= fixed length] */
		const size_t size = lineseq_size (f);
		/* early pre-validation for data we'd otherwise convert */
		if (cobsetptr->cob_ls_validate
		 && !f->flag_line_adv
		 && f->sort_collating) {
			const unsigned char *p = f->record->data;
			size_t i;
#if 0 /* Note: file specific features are 4.x only ... */
			if (f->file_features & COB_FILE_LS_VALIDATE) {
#else
			if (cobsetptr->cob_ls_validate == 1) {
#endif
				for (i = 0; i < size; ++i, ++p) {
					if (IS_BAD_CHAR (*p)) {
						save_status (f, fnstatus, COB_STATUS_71_BAD_CHAR);
						return;
					}
				}
#if defined (COB_EXPERIMENTAL)
			} else {
				for (i = 0; i < size; ++i, ++p) {
					if (IS_BAD_CHAR (*p)) {
						save_status (f, fnstatus, COB_STATUS_71_BAD_CHAR);
						return;
					}
				}
				int sts = 0;
				for (i = 0; i < size; ++i, ++p) {
					if (IS_BAD_CHAR (*p)) {
						save_status (f, fnstatus, COB_STATUS_71_BAD_CHAR);
						return;
					}
					if (IS_NOT_PRINTABLE (*p)) {
						sts = COB_STATUS_0P_NOT_PRINTABLE;
					}
				}
				if (sts != 0) {
					save_status (f, fnstatus, COB_STATUS_0P_NOT_PRINTABLE);
					return;
				}
#endif
			}
		}
		f->record->size = size;
	}

	/* CODE-SET conversion (write from converted shadow-copy) */
	if (f->organization != COB_ORG_SORT && f->sort_collating) {
		unsigned char *real_rec_data = f->record->data;
		unsigned char *converted_copy = get_code_set_converted_data (f);
		if (!converted_copy) {
			save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
			return;
		}
		f->record->data = converted_copy;
		save_status (f, fnstatus,
			     fileio_funcs[(int)f->organization]->write (f, opt));
		f->record->data = real_rec_data;
		cob_free (converted_copy);
		return;
	}

	save_status (f, fnstatus,
		     fileio_funcs[(int)f->organization]->write (f, opt));
}

void
cob_rewrite (cob_file *f, cob_field *rec, const int opt, cob_field *fnstatus)
{
	int	read_done;

	read_done = f->flag_read_done;
	f->flag_read_done = 0;
	f->last_operation = COB_LAST_REWRITE;

	if (unlikely (f->open_mode != COB_OPEN_I_O)) {
		save_status (f, fnstatus, COB_STATUS_49_I_O_DENIED);
		return;
	}

	if (f->access_mode == COB_ACCESS_SEQUENTIAL && !read_done) {
		save_status (f, fnstatus, COB_STATUS_43_READ_NOT_DONE);
		return;
	}

	if (unlikely (f->organization == COB_ORG_SEQUENTIAL)) {
		if (f->record->size != rec->size) {
			save_status (f, fnstatus, COB_STATUS_44_RECORD_OVERFLOW);
			return;
		}

		if (f->variable_record) {
			if (f->record->size != (size_t)cob_get_int (f->variable_record)) {
				save_status (f, fnstatus, COB_STATUS_44_RECORD_OVERFLOW);
				return;
			}
		}
	}

	if (f->variable_record) {
		f->record->size = (size_t)cob_get_int (f->variable_record);
		if (f->record->size < f->record_min || f->record_max < f->record->size) {
			save_status (f, fnstatus, COB_STATUS_44_RECORD_OVERFLOW);
			return;
		}
		if (unlikely(f->record->size > rec->size)) {
			/* CHECKME: Shouldn't this get a status? */
			f->record->size = rec->size;
		}
	} else {
		f->record->size = rec->size;
	}

	if (f->organization == COB_ORG_LINE_SEQUENTIAL) {
		/* Re-Determine the size to be written (done here so possible
		   CODE-SET conversions do not convert trailing spaces when
		   not part of the record [= fixed length] */
		size_t size = lineseq_size (f);
		/* early pre-validation for data we'd otherwise convert */
		if (cobsetptr->cob_ls_validate
		 && !f->flag_line_adv
		 && f->sort_collating) {
			const unsigned char *p = f->record->data;
			size_t i;
#if 0 /* Note: file specific features are 4.x only ... */
			if (f->file_features & COB_FILE_LS_VALIDATE) {
#else
			if (cobsetptr->cob_ls_validate == 1) {
#endif
				for (i = 0; i < size; ++i, ++p) {
					if (IS_BAD_CHAR (*p)) {
						save_status (f, fnstatus, COB_STATUS_71_BAD_CHAR);
						return;
					}
				}
#if defined (COB_EXPERIMENTAL)
			} else {
				int sts = 0;
				for (i = 0; i < size; ++i, ++p) {
					if (IS_BAD_CHAR (*p)) {
						save_status (f, fnstatus, COB_STATUS_71_BAD_CHAR);
						return;
					}
					if (IS_NOT_PRINTABLE (*p)) {
						sts = COB_STATUS_0P_NOT_PRINTABLE;
					}
				}
				if (sts != 0) {
					save_status (f, fnstatus, COB_STATUS_0P_NOT_PRINTABLE);
					return;
				}
#endif
			}
		}
		f->record->size = size;
	}

	/* CODE-SET conversion (rewrite from converted shadow-copy) */
	if (f->organization != COB_ORG_SORT && f->sort_collating) {
		unsigned char *real_rec_data = f->record->data;
		unsigned char *converted_copy = get_code_set_converted_data (f);
		if (!converted_copy) {
			save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
			return;
		}
		f->record->data = converted_copy;
		save_status (f, fnstatus,
				 fileio_funcs[(int)f->organization]->rewrite (f, opt));
		f->record->data = real_rec_data;
		cob_free (converted_copy);
		return;
	}

	save_status (f, fnstatus,
		     fileio_funcs[(int)f->organization]->rewrite (f, opt));
}

void
cob_delete (cob_file *f, cob_field *fnstatus)
{
	int	read_done;

	read_done = f->flag_read_done;
	f->flag_read_done = 0;
	f->last_operation = COB_LAST_DELETE;

	if (unlikely (f->open_mode != COB_OPEN_I_O)) {
		save_status (f, fnstatus, COB_STATUS_49_I_O_DENIED);
		return;
	}

	if (f->access_mode == COB_ACCESS_SEQUENTIAL && !read_done) {
		save_status (f, fnstatus, COB_STATUS_43_READ_NOT_DONE);
		return;
	}

	save_status (f, fnstatus,
		     fileio_funcs[(int)f->organization]->fdelete (f));
}

void
cob_commit (void)
{
	struct file_list	*l;

	for (l = file_cache; l; l = l->next) {
		if (l->file) {
			cob_file_unlock_records (l->file);
		}
	}
}

void
cob_rollback (void)
{
	struct file_list	*l;

	for (l = file_cache; l; l = l->next) {
		if (l->file) {
			cob_file_unlock_records (l->file);
		}
	}
}

void
cob_delete_file (cob_file *f, cob_field *fnstatus)
{
	f->last_operation = COB_LAST_DELETE_FILE;
	if (f->organization == COB_ORG_SORT) {
		save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
		return;
	}

	/* File was previously closed with lock */
	if (f->open_mode == COB_OPEN_LOCKED) {
		save_status (f, fnstatus, COB_STATUS_38_CLOSED_WITH_LOCK);
		return;
	}

	/* File is open */
	if (f->open_mode != COB_OPEN_CLOSED) {
		save_status (f, fnstatus, COB_STATUS_41_ALREADY_OPEN);
		return;
	}

	if (unlikely (COB_FILE_STDIN (f) || COB_FILE_STDOUT (f))) {
		save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
		return;
	}

	/* Obtain the file name */
	cob_field_to_string (f->assign, file_open_name, COB_FILE_MAX, CCM_NONE);
	cob_chk_file_mapping ();

	if (f->organization != COB_ORG_INDEXED) {
#ifdef	WITH_SEQRA_EXTFH
		save_status (f, fnstatus, COB_STATUS_91_NOT_AVAILABLE);
		return;
#else
		unlink (file_open_name);
#endif
	} else {
#ifdef	WITH_INDEX_EXTFH
		save_status (f, fnstatus, COB_STATUS_91_NOT_AVAILABLE);
		return;
#else
		indexed_file_delete (f, file_open_name);
#endif
	}
	save_status (f, fnstatus, errno_cob_sts(COB_STATUS_00_SUCCESS));
}

/* Return index number for given key and set length attributes,
   storing resulting key field in file's last_key */
int
cob_findkey (cob_file *f, cob_field *kf, int *fullkeylen, int *partlen)
{
	int 	k = cob_findkey_attr (f, kf, fullkeylen, partlen);
#if 0 /* pending merge of r1411 */
	if (k >= 0) {
		f->last_key = f->keys[k].field;
	}
#endif
	return k;
}

/* Copy key data and return length of data copied */
static int
cob_savekey (cob_file *f, int idx, unsigned char *data)
{
	int 	len,part;

	if (f->keys[idx].field == NULL)
		return -1;
	if (f->keys[idx].count_components <= 1) {
		if (data != f->keys[idx].field->data) {
			memcpy (data, f->keys[idx].field->data, f->keys[idx].field->size);
		}
		return (int)f->keys[idx].field->size;
	}
	for (len=part=0; part < f->keys[idx].count_components; part++) {
		memcpy (&data[len], f->keys[idx].component[part]->data,
							f->keys[idx].component[part]->size);
		len += f->keys[idx].component[part]->size;
	}
	return len;
}

/* System routines */

/* stores the field's rtrimmed string content into a fresh allocated
   string, which later needs to be passed to cob_free */
static void *
cob_str_from_fld (const cob_field *f)
{
#if	0	/* Quotes in file */
	register int	quote_switch = 0;
#endif
	register unsigned char	*end, *data, *s;
	void		*mptr;


	if (!f || f->size == 0 || !f->data) {
		return cob_malloc ((size_t)1);
	}

	data = f->data;
	end = data + f->size - 1;
	while (end > data) {
		if (*end != ' ' && *end) {
			break;
		}
		end--;
	}
	s = mptr = cob_fast_malloc (end + 1 - data + 1);
	if (*end == ' ' || *end == 0) {
		*s = 0;
		return s;
	}

	while (data <= end) {
#if 0	/* Quotes in file, per MF, stopping at first space outside */
		if (*data == '"') {
			quote_switch = !quote_switch;
			data++;
			continue;
		}
		if (!quote_switch
		 &&  (*data == ' '
		   || *data == 0)) {
			break;
		}
#else
		if (*data == '"') {
			data++;
			continue;
		}
#endif
		*s++ = *data++;
	}
	*s = 0;

	return mptr;
}

/* set the name for the internal filename buffer from a field
   and apply filename mapping;
   returns the pointer to the static buffer */
char *
cob_setup_filename (const cob_field *file_name)
{
	char	*fn = cob_str_from_fld (file_name);
	strncpy (file_open_name, fn, (size_t)COB_FILE_MAX);
	file_open_name[COB_FILE_MAX] = 0;
	cob_free (fn);

	cob_chk_file_mapping ();

	return file_open_name;
}

/* actual processing for CBL_OPEN_FILE and CBL_CREATE_FILE */
static int
open_cbl_file (unsigned char *fname, unsigned char *file_access,
	       unsigned char *file_handle, const int file_flags)
{
	const char	*file_name;
	int	flag = O_BINARY;
	int	fd;

	COB_UNUSED (fname);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		memset (file_handle, -1, (size_t)4);
		return -1;
	}
	flag |= file_flags;
	switch (*file_access & 0x3F) {
		case 1:
			flag |= O_RDONLY;
			break;
		case 2:
			flag |= O_CREAT | O_TRUNC | O_WRONLY;
			break;
		case 3:
			flag |= O_RDWR;
			break;
		default:
			cob_runtime_warning (_("call to CBL_OPEN_FILE with wrong access mode: %d"), *file_access & 0x3F);
			memset (file_handle, -1, (size_t)4);
			return -1;
	}

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[0]);
	fd = open (file_name, flag, COB_FILE_MODE);
	if (fd == -1) {
		int ret = errno_cob_sts (COB_STATUS_35_NOT_EXISTS);
		memset (file_handle, -1, (size_t)4);
		return ret;
	}
	memcpy (file_handle, &fd, (size_t)4);
	return 0;
}

/* entry point for library routine CBL_OPEN_FILE */
int
cob_sys_open_file (unsigned char *file_name, unsigned char *file_access,
		   unsigned char *file_lock, unsigned char *file_dev,
		   unsigned char *file_handle)
{
	COB_UNUSED (file_lock);
	COB_UNUSED (file_dev);

	COB_CHK_PARMS (CBL_OPEN_FILE, 5);

	file_access = cob_param_low_byte (1, file_access);
#if 0	/* UNUSED */
	file_lock = cob_param_low_byte (2, file_lock);
	file_dev = cob_param_low_byte (3, file_dev);
#endif

	return open_cbl_file (file_name, file_access, file_handle, 0);
}

/* entry point for library routine CBL_CREATE_FILE */
int
cob_sys_create_file (unsigned char *file_name, unsigned char *file_access,
		     unsigned char *file_lock, unsigned char *file_dev,
		     unsigned char *file_handle)
{
	/*
	 * @param: file_access : 1 (read-only), 2 (write-only), 3 (both)
	 * @param: file_lock : not implemented, set 0
	 * @param: file_dev : not implemented, set 0
	 */

	COB_CHK_PARMS (CBL_CREATE_FILE, 5);

	file_access = cob_param_low_byte (1, file_access);
	file_lock = cob_param_low_byte (2, file_lock);
	file_dev = cob_param_low_byte (3, file_dev);

	if (*file_lock != 0) {
		cob_runtime_warning (_("call to CBL_CREATE_FILE with wrong file_lock: %d"), *file_lock);
	}
	if (*file_dev != 0) {
		cob_runtime_warning (_("call to CBL_CREATE_FILE with wrong file_dev: %d"), *file_dev);
	}

	return open_cbl_file (file_name, file_access, file_handle, O_CREAT | O_TRUNC);
}

/* entry point and processing for library routine CBL_READ_FILE */
int
cob_sys_read_file (unsigned char *file_handle, unsigned char *file_offset,
		   unsigned char *file_len, unsigned char *flags,
		   unsigned char *buf)
{
	cob_s64_t	off;
	int		fd;
	int		len;

	COB_CHK_PARMS (CBL_READ_FILE, 5);

	memcpy (&fd, file_handle, 4);
	flags = cob_param_low_byte (3, flags);
	if ((*flags & 0x80) != 0) {
		struct stat	st;
		if (fstat (fd, &st) < 0) {
			return -1;
		}
		off = st.st_size;
#ifndef	WORDS_BIGENDIAN
		off = COB_BSWAP_64 (off);
#endif
		memcpy (file_offset, &off, 8);
		return 0;
	}

	memcpy (&off, file_offset, 8);
	memcpy (&len, file_len, 4);
#ifndef	WORDS_BIGENDIAN
	off = COB_BSWAP_64 (off);
	len = COB_BSWAP_32 (len);
#endif
	if (lseek (fd, off, SEEK_SET) == -1) {
		return -1;	/* error in positioning -> bad offset */
	}

	if (len > 0) {
		const int	rc = read (fd, buf, (size_t)len);
		if (rc < 0) {
			return -1;	/* error in read */
		} else if (rc == 0) {
			/* 0 byte read -> "at end" */
			return COB_STATUS_10_END_OF_FILE;
		}
	}
	return COB_STATUS_00_SUCCESS;
}

/* entry point and processing for library routine CBL_WRITE_FILE */
int
cob_sys_write_file (unsigned char *file_handle, unsigned char *file_offset,
		    unsigned char *file_len, unsigned char *flags,
		    unsigned char *buf)
{
	cob_s64_t	off;
	int		fd;
	int		len;
	int		rc;

	COB_UNUSED (flags);

	COB_CHK_PARMS (CBL_WRITE_FILE, 5);

	memcpy (&fd, file_handle, 4);
	memcpy (&off, file_offset, 8);
	memcpy (&len, file_len, 4);
#ifndef	WORDS_BIGENDIAN
	off = COB_BSWAP_64 (off);
	len = COB_BSWAP_32 (len);
#endif
	if (lseek (fd, off, SEEK_SET) == -1) {
		return -1;
	}
	rc = (int) write (fd, buf, (size_t)len);
	if (rc != len) {
		return COB_STATUS_30_PERMANENT_ERROR;
	}
	return COB_STATUS_00_SUCCESS;
}

/* entry point and processing for library routine CBL_CLOSE_FILE */
int
cob_sys_close_file (unsigned char *file_handle)
{
	int	fd;

	COB_CHK_PARMS (CBL_CLOSE_FILE, 1);

	memcpy (&fd, file_handle, 4);
	return close (fd);
}

/* entry point and processing for library routine CBL_FLUSH_FILE
   (flush bytestream file handle, got from CBL_OPEN_FILE) */
int
cob_sys_flush_file (unsigned char *file_handle)
{
	int	fd;

	COB_CHK_PARMS (CBL_FLUSH_FILE, 1);

	memcpy (&fd, file_handle, sizeof (int));
	return fdcobsync (fd);
}

/* entry point and processing for library routine CBL_DELETE_FILE */
int
cob_sys_delete_file (unsigned char *fname)
{
	const char	*file_name;
	int	ret;

	COB_UNUSED (fname);

	COB_CHK_PARMS (CBL_DELETE_FILE, 1);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		return -1;
	}

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[0]);
	ret = unlink (file_name);
	if (ret) {
		return 128;
	}
	return 0;
}

/* entry point and processing for library routine CBL_COPY_FILE,
   does a direct read + write of the complete file */
int
cob_sys_copy_file (unsigned char *fname1, unsigned char *fname2)
{
	const char	*file_name;
	int	flag = O_BINARY;
	int	ret;
	int	i;
	int	fd1, fd2;

	COB_UNUSED (fname1);
	COB_UNUSED (fname2);

	COB_CHK_PARMS (CBL_COPY_FILE, 2);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		return -1;
	}
	if (!COB_MODULE_PTR->cob_procedure_params[1]) {
		return -1;
	}

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[0]);

	flag |= O_RDONLY;
	fd1 = open (file_name, flag, 0);
	if (fd1 == -1) {
		return errno_cob_sts (COB_STATUS_35_NOT_EXISTS);
	}

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[1]);

	flag &= ~O_RDONLY;
	flag |= O_CREAT | O_TRUNC | O_WRONLY;
	fd2 = open (file_name, flag, COB_FILE_MODE);
	if (fd2 == -1) {
		ret = errno_cob_sts (COB_STATUS_35_NOT_EXISTS);
		close (fd1);
		return ret;
	}

	ret = 0;
	while ((i = read (fd1, file_open_buff, COB_FILE_BUFF)) > 0) {
		if (write (fd2, file_open_buff, (size_t)i) != (size_t)i) {
			ret = -1;
			break;
		}
	}
	close (fd1);
	close (fd2);
	return ret;
}

/* entry point and processing for library routine CBL_CHECK_FILE_EXIST */
int
cob_sys_check_file_exist (unsigned char *fname, unsigned char *file_info)
{
	const char	*file_name;
	struct tm	*tm;
	cob_s64_t	sz;
	struct stat	st;
	short		y;
	short		d, m, hh, mm, ss;

	COB_UNUSED (fname);

	COB_CHK_PARMS (CBL_CHECK_FILE_EXIST, 2);

	if (!COB_MODULE_PTR->cob_procedure_params[0]
	 || !COB_MODULE_PTR->cob_procedure_params[1]) {
		return -1;
	}
	if (COB_MODULE_PTR->cob_procedure_params[1]->size < 16U) {
		cob_runtime_error (_("'%s' - File detail area is too short"), "CBL_CHECK_FILE_EXIST");
#if 0 /* should be handled by the caller,
		TODO: check for better return code (or the one from MF/ACU) */
		cob_hard_failure ();
#else
		return -1;
#endif
	}

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[0]);

	if (stat (file_name, &st) < 0) {
		return 35;
	}

	sz = (cob_s64_t)st.st_size;
	tm = localtime (&st.st_mtime);
	d = (short)tm->tm_mday;
	m = (short)(tm->tm_mon + 1);
	y = (short)(tm->tm_year + 1900);
	hh = (short)tm->tm_hour;
	mm = (short)tm->tm_min;
	/* Leap seconds ? */
	if (tm->tm_sec >= 60) {
		ss = 59;
	} else {
		ss = (short)tm->tm_sec;
	}

#ifndef	WORDS_BIGENDIAN
	sz = COB_BSWAP_64 (sz);
	y = COB_BSWAP_16 (y);
#endif
	memcpy (file_info, &sz, (size_t)8);
	file_info[8] = (unsigned char)d;
	file_info[9] = (unsigned char)m;
	memcpy (file_info+10, &y, (size_t)2);
	file_info[12] = (unsigned char)hh;
	file_info[13] = (unsigned char)mm;
	file_info[14] = (unsigned char)ss;
	file_info[15] = 0;
	return 0;
}

/* entry point and processing for library routine CBL_RENAME_FILE */
int
cob_sys_rename_file (unsigned char *fname1, unsigned char *fname2)
{
	char	localbuff [COB_FILE_BUFF];
	const char	*file_name;
	int 	ret;

	COB_UNUSED (fname1);
	COB_UNUSED (fname2);

	COB_CHK_PARMS (CBL_RENAME_FILE, 2);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		return -1;
	}
	if (!COB_MODULE_PTR->cob_procedure_params[1]) {
		return -1;
	}

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[0]);
	strncpy (localbuff, file_name, (size_t)COB_FILE_MAX);
	localbuff[COB_FILE_MAX] = 0;

	file_name = cob_setup_filename (COB_MODULE_PTR->cob_procedure_params[1]);

	ret = rename (localbuff, file_name);
	if (ret) {
		return 128;
	}
	return 0;
}

/* entry point and processing for library routine CBL_GET_CURRENT_DIR */
int
cob_sys_get_current_dir (const int flags, const int dir_length,
			 unsigned char *dir)
{
	char	*dirname;
	int	dir_size;
	int	has_space;

	COB_CHK_PARMS (CBL_GET_CURRENT_DIR, 3);

	if (dir_length < 1) {
		return 128;
	}
	if (flags) {
		return 129;
	}
	memset (dir, ' ', (size_t)dir_length);
	dirname = getcwd (NULL, (size_t)0);
	if (dirname == NULL) {
		return 128;
	}
	dir_size = (int) strlen (dirname);
	has_space = 0;
	if (strchr (dirname, ' ')) {
		has_space = 2;
	}
	if (dir_size + has_space > dir_length) {
		cob_free (dirname);
		return 128;
	}
	if (has_space) {
		*dir = '"';
		memcpy (&dir[1], dirname, (size_t)dir_size);
		dir[dir_size + 1] = '"';
	} else {
		memcpy (dir, dirname, (size_t)dir_size);
	}
	cob_free (dirname);
	return 0;
}

/* entry point and processing for library routine CBL_CREATE_DIR */
int
cob_sys_create_dir (unsigned char *dir)
{
	char	*fn;
	int	ret;

	COB_UNUSED (dir);

	COB_CHK_PARMS (CBL_CREATE_DIR, 1);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		return -1;
	}
	fn = cob_str_from_fld (COB_MODULE_PTR->cob_procedure_params[0]);
	ret = mkdir (fn, 0770);
	cob_free (fn);
	if (ret) {
		return 128;
	}
	return 0;
}

/* entry point and processing for library routine CBL_CHANGE_DIR */
int
cob_sys_change_dir (unsigned char *dir)
{
	char	*fn;
	int	ret;

	COB_UNUSED (dir);

	COB_CHK_PARMS (CBL_CHANGE_DIR, 1);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		return -1;
	}
	fn = cob_str_from_fld (COB_MODULE_PTR->cob_procedure_params[0]);
	ret = chdir (fn);
	cob_free (fn);
	if (ret) {
		return 128;
	}
	return 0;
}

/* entry point and processing for library routine CBL_DELETE_DIR */
int
cob_sys_delete_dir (unsigned char *dir)
{
	char	*fn;
	int	ret;

	COB_UNUSED (dir);

	COB_CHK_PARMS (CBL_DELETE_DIR, 1);

	if (!COB_MODULE_PTR->cob_procedure_params[0]) {
		return -1;
	}
	fn = cob_str_from_fld (COB_MODULE_PTR->cob_procedure_params[0]);
	ret = rmdir (fn);
	cob_free (fn);
	if (ret) {
		return 128;
	}
	return 0;
}

/* entry point for C$MAKEDIR, processing in cob_sys_create_dir */
int
cob_sys_mkdir (unsigned char *dir)
{
	int		ret;

	COB_CHK_PARMS (C$MAKEDIR, 1);

	ret = cob_sys_create_dir (dir);
	if (ret < 0) {
		ret = 128;
	}
	return ret;
}

/* entry point for C$CHDIR, processing in cob_sys_change_dir */
int
cob_sys_chdir (unsigned char *dir, unsigned char *status)
{
	int		ret;

	COB_UNUSED (status);

	COB_CHK_PARMS (C$CHDIR, 2);

	ret = cob_sys_change_dir (dir);
	if (ret < 0) {
		ret = 128;
	}
	cob_set_int (COB_MODULE_PTR->cob_procedure_params[1], ret);
	return ret;
}

/* entry point for C$COPY, processing in cob_sys_copy_file */
int
cob_sys_copyfile (unsigned char *fname1, unsigned char *fname2,
		  unsigned char *file_type)
{
	int		ret;

	/* RXW - Type is not yet evaluated */
	COB_UNUSED (file_type);

	COB_CHK_PARMS (C$COPY, 3);

	if (cobglobptr->cob_call_params < 3) {
		return 128;
	}
	ret = cob_sys_copy_file (fname1, fname2);
	if (ret < 0) {
		ret = 128;
	}
	return ret;
}

/* entry point and processing for C$FILEINFO */
int
cob_sys_file_info (unsigned char *file_name, unsigned char *file_info)
{
	char			*fn;
	struct tm		*tm;
	cob_u64_t		sz;
	unsigned int		dt;
	short			y;
	short			d, m, hh, mm, ss;
	struct stat		st;

	COB_UNUSED (file_name);

	COB_CHK_PARMS (C$FILEINFO, 2);

	if (cobglobptr->cob_call_params < 2
	 || !COB_MODULE_PTR->cob_procedure_params[0]) {
		return 128;
	}
	if (!COB_MODULE_PTR->cob_procedure_params[1]) {
		return 128;
	}
	if (COB_MODULE_PTR->cob_procedure_params[1]->size < 16U) {
		cob_runtime_error (_("'%s' - File detail area is too short"), "C$FILEINFO");
#if 0 /* should be handled by the caller,
		TODO: check for better return code (or the one from ACU) */
		cob_hard_failure ();
#else
		return 128;
#endif
	}

	fn = cob_str_from_fld (COB_MODULE_PTR->cob_procedure_params[0]);
	if (stat (fn, &st) < 0) {
		cob_free (fn);
		return 35;
	}
	cob_free (fn);
	sz = (cob_u64_t)st.st_size;
	tm = localtime (&st.st_mtime);
	d = (short)tm->tm_mday;
	m = (short)(tm->tm_mon + 1);
	y = (short)(tm->tm_year + 1900);
	hh = (short)tm->tm_hour;
	mm = (short)tm->tm_min;
	/* Leap seconds ? */
	if (tm->tm_sec >= 60) {
		ss = 59;
	} else {
		ss = (short)tm->tm_sec;
	}

#ifndef	WORDS_BIGENDIAN
	sz = COB_BSWAP_64 (sz);
#endif
	memcpy (file_info, &sz, (size_t)8);
	dt = (y * 10000) + (m * 100) + d;
#ifndef	WORDS_BIGENDIAN
	dt = COB_BSWAP_32 (dt);
#endif
	memcpy (file_info + 8, &dt, (size_t)4);
	dt = (hh * 1000000) + (mm * 10000) + (ss * 100);
#ifndef	WORDS_BIGENDIAN
	dt = COB_BSWAP_32 (dt);
#endif
	memcpy (file_info + 12, &dt, (size_t)4);
	return 0;
}

/* entry point for C$DELETE, processing in cob_sys_delete_file */
int
cob_sys_file_delete (unsigned char *file_name, unsigned char *file_type)
{
	int	ret;

	/* RXW - Type is not yet evaluated */
	COB_UNUSED (file_type);

	COB_CHK_PARMS (C$DELETE, 2);

	if (cobglobptr->cob_call_params < 2 ||
	    !COB_MODULE_PTR->cob_procedure_params[0]) {
		return 128;
	}
	ret = cob_sys_delete_file (file_name);
	if (ret < 0) {
		ret = 128;
	}
	return ret;
}

/* SORT */

static int
sort_cmp_col (const unsigned char *s1, const unsigned char *s2, const size_t size,
	   const unsigned char *col)
{
	size_t		i;
	for (i = 0; i < size; ++i) {
		const int 	ret = col[s1[i]] - col[s2[i]];
		if (ret) {
			return ret;
		}
	}
	return 0;
}

static int
cob_file_sort_compare (struct cobitem *k1, struct cobitem *k2, void *pointer)
{
	cob_file	*f = pointer;
	unsigned char *k1_rec = k1->item;
	unsigned char *k2_rec = k2->item;
	size_t		i;

	/* TODO: at the start of the SORT we should "combine" consecutive
	   key fields that can be memcmp'd directly (all of alphanumeric + national
	   as well as unsigned big-endian binary and unsigned numeric-display),
	   mind the colation - if given only same data-type can be "combined */
	for (i = 0; i < f->nkeys; ++i) {
		cob_file_key *key = &f->keys[i];
		cob_field	f1, f2;
		int		cmp;
		f1 = f2 = *(key->field);
		f1.data = k1_rec + key->offset;
		f2.data = k2_rec + key->offset;
		if (unlikely (COB_FIELD_IS_NUMERIC (&f1))) {
			cmp = cob_numeric_cmp (&f1, &f2);
		} else
		if (unlikely (f->sort_collating)) {
			cmp = sort_cmp_col (f1.data, f2.data, f1.size,
					 f->sort_collating);
		} else {
			cmp = memcmp (f1.data, f2.data, f1.size);
		}
		if (cmp != 0) {
			return (key->flag == COB_ASCENDING) ? cmp : -cmp;
		}
	}

	/* same key, so first element wins */
	{
		size_t	u1, u2;

		memcpy (&u1, k1->unique, sizeof (size_t));
		memcpy (&u2, k2->unique, sizeof (size_t));

		return (u1 < u2) ? -1 : 1;
	}
}

static void
cob_free_list (struct cobsort *hp)
{
	struct sort_mem_struct	*s1 = hp->mem_base;
	while (s1) {
		struct sort_mem_struct	*s2 = s1;
		s1 = s1->next;
		cob_free (s2->mem_ptr);
		cob_free (s2);
	}
}

static struct cobitem *
cob_new_item (struct cobsort *hp, const size_t size)
{
	struct cobitem		*q;

	COB_UNUSED (size);

	/* Creation of an empty item */
	if (unlikely (hp->empty != NULL)) {
		q = hp->empty;
		hp->empty = q->next;
		q->block_byte = 0;
		q->next = NULL;
		q->end_of_block = 0;
		return (void *)q;
	}
	if (unlikely ((hp->mem_used + hp->alloc_size) > hp->mem_size)) {
		struct sort_mem_struct	*s;
		s = cob_fast_malloc (sizeof (struct sort_mem_struct));
		s->mem_ptr = cob_fast_malloc (hp->chunk_size);
		s->next = hp->mem_base;
		hp->mem_base = s;
		hp->mem_size = hp->chunk_size;
		hp->mem_total += hp->chunk_size;
		hp->mem_used = 0;
	}
	q = (struct cobitem *)(hp->mem_base->mem_ptr + hp->mem_used);
	hp->mem_used += hp->alloc_size;
	if (unlikely (hp->mem_total >= cobsetptr->cob_sort_memory)) {
		if ((hp->mem_used + hp->alloc_size) > hp->mem_size) {
			hp->switch_to_file = 1;
		}
	}
	q->block_byte = 0;
	q->next = NULL;
	q->end_of_block = 0;
	return q;
}

FILE *
cob_create_tmpfile (const char *ext)
{
	FILE	*fp;
	char	*filename;
	int 	fd;

	filename = cob_malloc ((size_t)COB_FILE_BUFF);
	cob_temp_name (filename, ext);
	cob_incr_temp_iteration ();
#ifdef	_WIN32
	fd = open (filename,
		    _O_CREAT | _O_TRUNC | _O_RDWR | _O_BINARY | _O_TEMPORARY,
		    _S_IREAD | _S_IWRITE);
#else
	fd = open (filename, O_CREAT | O_TRUNC | O_RDWR | O_BINARY, COB_FILE_MODE);
#endif
	if (fd == -1) {
		cob_free (filename);
		return NULL;
	}
	(void)unlink (filename);
	fp = fdopen (fd, "w+b");
	if (!fp) {
		close (fd);
	}
	cob_free (filename);
	return fp;
}

static int
cob_get_sort_tempfile (struct cobsort *hp, const int n)
{
	if (hp->file[n].fp == NULL) {
		hp->file[n].fp = cob_create_tmpfile (NULL);
#if 0 /* error to be handled by the caller */
		if (hp->file[n].fp == NULL) {
			cob_runtime_error (_("SORT is unable to acquire temporary file"));
			cob_hard_failure ();
		}
#endif
	} else {
		rewind (hp->file[n].fp);
	}
	hp->file[n].count = 0;
	return hp->file[n].fp == NULL;
}

static int
cob_sort_queues (struct cobsort *hp)
{
	int 	source = 0;

	while (hp->queue[source + 1].count != 0) {
		int		destination  = source ^ 2;
		hp->queue[destination].first = NULL;
		hp->queue[destination].count = 0;
		hp->queue[destination + 1].first = NULL;
		hp->queue[destination + 1].count = 0;
		for (;;) {
			int		end_of_block[2];
			end_of_block[0] = hp->queue[source].count == 0;
			end_of_block[1] = hp->queue[source + 1].count == 0;
			if (end_of_block[0] && end_of_block[1]) {
				break;
			}
			while (!end_of_block[0] || !end_of_block[1]) {
				struct cobitem	*q;
				int 	move;
				if (end_of_block[0]) {
					move = 1;
				} else if (end_of_block[1]) {
					move = 0;
				} else {
					const int	res
					 = cob_file_sort_compare
						(hp->queue[source].first,
						hp->queue[source + 1].first,
						hp->pointer);
					move = res < 0 ? 0 : 1;
				}
				q = hp->queue[source + move].first;
				if (q->end_of_block) {
					end_of_block[move] = 1;
				}
				hp->queue[source + move].first = q->next;
				if (hp->queue[destination].first == NULL) {
					hp->queue[destination].first = q;
				} else {
					hp->queue[destination].last->next = q;
				}
				hp->queue[destination].last = q;
				hp->queue[source + move].count--;
				hp->queue[destination].count++;
				q->next = NULL;
				q->end_of_block = 0;
			}
			hp->queue[destination].last->end_of_block = 1;
			destination ^= 1;
		}
		source = destination & 2;
	}
	return source;
}

static int
cob_read_item (struct cobsort *hp, const int n)
{
	FILE	*fp = hp->file[n].fp;
	struct queue_struct	queue = hp->queue[n];

	if (getc (fp) != 0) {
		queue.first->end_of_block = 1;
	} else {
		queue.first->end_of_block = 0;
		/* LCOV_EXCL_START */
		if (unlikely (fread (queue.first->unique,
				hp->r_size, (size_t)1, fp) != 1)) {
			return 1;
		}
		/* LCOV_EXCL_STOP */
	}
	return 0;
}

static int
cob_write_block (struct cobsort *hp, const int n)
{
	FILE	*fp = hp->file[hp->destination_file].fp;

	for (;;) {
		struct cobitem	*q = hp->queue[n].first;
		if (q == NULL) {
			break;
		}
		/* LCOV_EXCL_START */
		if (unlikely (fwrite (&(q->block_byte),
				hp->w_size, (size_t)1, fp) != 1)) {
			return 1;
		}
		/* LCOV_EXCL_STOP */
		hp->queue[n].first = q->next;
		q->next = hp->empty;
		hp->empty = q;
	}
	hp->queue[n].count = 0;
	hp->file[hp->destination_file].count++;
	/* LCOV_EXCL_START */
	if (unlikely (putc (1, fp) != 1)) {
		return 1;
	}
	/* LCOV_EXCL_STOP */
	return 0;
}

static void
cob_copy_check (cob_field *to_record, cob_field *from_record)
{
	unsigned char	*toptr = to_record->data;
	unsigned char	*fromptr = from_record->data;
	const size_t	tosize = to_record->size;
	const size_t	fromsize = from_record->size;

	if (unlikely (tosize > fromsize)) {
		memcpy (toptr, fromptr, fromsize);
		memset (toptr + fromsize, ' ', tosize - fromsize);
	} else {
		memcpy (toptr, fromptr, tosize);
	}
}

static int
cob_file_sort_process (struct cobsort *hp)
{
	const int	n = cob_sort_queues (hp);
	int 	source;

	hp->retrieving = 1;
#if	0	/* RXWRXW - Cannot be true */
	/* LCOV_EXCL_START */
	if (unlikely (n < 0)) {
		return COBSORTABORT;
	}
	/* LCOV_EXCL_STOP */
#endif
	if (likely(!hp->files_used)) {
		hp->retrieval_queue = n;
		return 0;
	}
	/* LCOV_EXCL_START */
	if (unlikely (cob_write_block (hp, n))) {
		return COBSORTFILEERR;
	}
	/* LCOV_EXCL_STOP */
	{
		int	i;
		for (i = 0; i < 4; ++i) {
			hp->queue[i].first = hp->empty;
			hp->empty = hp->empty->next;
			hp->queue[i].first->next = NULL;
		}
	}
	rewind (hp->file[0].fp);
	rewind (hp->file[1].fp);
	/* LCOV_EXCL_START */
	if (unlikely (cob_get_sort_tempfile (hp, 2))) {
		return COBSORTFILEERR;
	}
	if (unlikely (cob_get_sort_tempfile (hp, 3))) {
		return COBSORTFILEERR;
	}
	/* LCOV_EXCL_STOP */
	source = 0;
	while (hp->file[source].count > 1) {
		int 	destination = source ^ 2;
		hp->file[destination].count = 0;
		hp->file[destination + 1].count = 0;
		while (hp->file[source].count > 0) {
			/* LCOV_EXCL_START */
			if (unlikely (cob_read_item (hp, source))) {
				return COBSORTFILEERR;
			}
			/* LCOV_EXCL_STOP */
			if (hp->file[source + 1].count > 0) {
				/* LCOV_EXCL_START */
				if (unlikely (cob_read_item (hp, source + 1))) {
					return COBSORTFILEERR;
				}
				/* LCOV_EXCL_STOP */
			} else {
				hp->queue[source + 1].first->end_of_block = 1;
			}
			while (!hp->queue[source].first->end_of_block
			    || !hp->queue[source + 1].first->end_of_block) {
				int 	move;
				if (hp->queue[source].first->end_of_block) {
					move = 1;
				} else if (hp->queue[source + 1].first->end_of_block) {
					move = 0;
				} else {
					const int	res
					 = cob_file_sort_compare
						(hp->queue[source].first,
						hp->queue[source + 1].first,
						hp->pointer);
					move = res < 0 ? 0 : 1;
				}
				/* LCOV_EXCL_START */
				if (unlikely (fwrite (
				    &(hp->queue[source + move].first->block_byte),
				    hp->w_size, (size_t)1,
				    hp->file[destination].fp) != 1)) {
					return COBSORTFILEERR;
				}
				if (unlikely(cob_read_item (hp, source + move))) {
					return COBSORTFILEERR;
				}
				/* LCOV_EXCL_STOP */
			}
			hp->file[destination].count++;
			/* LCOV_EXCL_START */
			if (unlikely (putc (1, hp->file[destination].fp) != 1)) {
				return COBSORTFILEERR;
			}
			/* LCOV_EXCL_STOP */
			hp->file[source].count--;
			hp->file[source + 1].count--;
			destination ^= 1;
		}
		source = destination & 2;
		rewind (hp->file[0].fp);
		rewind (hp->file[1].fp);
		rewind (hp->file[2].fp);
		rewind (hp->file[3].fp);
	}
	hp->retrieval_queue = source;
	/* LCOV_EXCL_START */
	if (unlikely (cob_read_item (hp, source))) {
		return COBSORTFILEERR;
	}
	if (unlikely (cob_read_item (hp, source + 1))) {
		return COBSORTFILEERR;
	}
	/* LCOV_EXCL_STOP */
	return 0;
}

/* SORT/MERGE: insert record 'p' into the sort 'hp' */
static int
cob_file_sort_submit (struct cobsort *hp, const unsigned char *p)
{
	struct cobitem		*q;
	struct queue_struct	*z;
	int 		n;

#if 0	/* can't happen */
	if (unlikely (!hp)) {
		return COBSORTNOTOPEN;
	}
#endif
	if (unlikely (hp->retrieving)) {
		return COBSORTABORT;
	}
	if (unlikely (hp->switch_to_file)) {
		if (!hp->files_used) {
			/* LCOV_EXCL_START */
			if (unlikely (cob_get_sort_tempfile (hp, 0))) {
				return COBSORTFILEERR;
			}
			if (unlikely (cob_get_sort_tempfile (hp, 1))) {
				return COBSORTFILEERR;
			}
			/* LCOV_EXCL_STOP */
			hp->files_used = 1;
			hp->destination_file = 0;
		}
		n = cob_sort_queues (hp);
#if	0	/* RXWRXW - Cannot be true */
		/* LCOV_EXCL_START */
		if (unlikely (n < 0)) {
			return COBSORTABORT;
		}
		/* LCOV_EXCL_STOP */
#endif
		/* LCOV_EXCL_START */
		if (unlikely (cob_write_block (hp, n))) {
			return COBSORTFILEERR;
		}
		/* LCOV_EXCL_STOP */
		hp->destination_file ^= 1;
	}
	q = cob_new_item (hp, sizeof (struct cobitem) + hp->size);
	q->end_of_block = 1;
	memcpy (q->unique, &(hp->unique), sizeof (size_t));
	hp->unique++;
	memcpy (q->item, p, hp->size);
	if (hp->queue[0].count <= hp->queue[1].count) {
		z = &hp->queue[0];
	} else {
		z = &hp->queue[1];
	}
	q->next = z->first;
	z->first = q;
	z->count++;
	return 0;
}

/* SORT/MERGE: retrieve next record to be output for sort 'hp' into 'p' */
static int
cob_file_sort_retrieve (struct cobsort *hp, unsigned char *p)
{
	int 		res;

#if 0	/* can't happen */
	if (unlikely (!hp)) {
		return COBSORTNOTOPEN;
	}
#endif
	if (unlikely (!hp->retrieving)) {
		res = cob_file_sort_process (hp);
		if (res) {
			return res;
		}
	}
	if (unlikely (hp->files_used)) {
		int 	source = hp->retrieval_queue;
		int 	move;
		if (hp->queue[source].first->end_of_block) {
			if (hp->queue[source + 1].first->end_of_block) {
				return COBSORTEND;
			}
			move = 1;
		} else if (hp->queue[source + 1].first->end_of_block) {
			move = 0;
		} else {
			res = cob_file_sort_compare (hp->queue[source].first,
						hp->queue[source + 1].first,
						hp->pointer);
			move = res < 0 ? 0 : 1;
		}
		memcpy (p, hp->queue[source + move].first->item, hp->size);
		/* LCOV_EXCL_START */
		if (unlikely (cob_read_item (hp, source + move))) {
			return COBSORTFILEERR;
		}
		/* LCOV_EXCL_STOP */
	} else {
		struct queue_struct	*z = &hp->queue[hp->retrieval_queue];
		struct cobitem		*next;
		if (z->first == NULL) {
			return COBSORTEND;
		}
		memcpy (p, z->first->item, hp->size);
		next = z->first->next;
		z->first->next = hp->empty;
		hp->empty = z->first;
		z->first = next;
	}
	return 0;
}

/* SORT/MERGE: initial setup with adding sort definitions to sort file 'f' */
void
cob_file_sort_init (cob_file *f, const unsigned int nkeys,
		    const unsigned char *collating_sequence,
		    void *sort_return, cob_field *fnstatus)
{
	struct cobsort	*p;
	size_t		n;

	p = cob_malloc (sizeof (struct cobsort));
	p->fnstatus = fnstatus;
	p->size = f->record_max;
	p->r_size = f->record_max + sizeof (size_t);
	p->w_size = f->record_max + sizeof (size_t) + 1;
	n = sizeof (struct cobitem) - offsetof (struct cobitem, item);
	if (f->record_max <= n) {
		p->alloc_size = sizeof (struct cobitem);
	} else {
		p->alloc_size = offsetof (struct cobitem, item) + f->record_max;
	}
	if (p->alloc_size % sizeof (void *)) {
		p->alloc_size += sizeof (void *) - (p->alloc_size % sizeof (void *));
	}
	p->chunk_size = cobsetptr->cob_sort_chunk;
	if (p->chunk_size % p->alloc_size) {
		p->chunk_size += p->alloc_size - (p->chunk_size % p->alloc_size);
	}
	p->pointer = f;
	if (sort_return) {
		p->sort_return = sort_return;
		*(int *)sort_return = 0;
	}
	p->mem_base = cob_fast_malloc (sizeof (struct sort_mem_struct));
	p->mem_base->mem_ptr = cob_fast_malloc (p->chunk_size);
	p->mem_base->next = NULL;
	p->mem_size = p->chunk_size;
	p->mem_total = p->chunk_size;
	f->file = p;
	f->keys = cob_malloc (sizeof (cob_file_key) * nkeys);
	f->nkeys = 0;
	if (collating_sequence) {
		f->sort_collating = collating_sequence;
	} else {
		f->sort_collating = COB_MODULE_PTR->collating_sequence;
	}
	save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
}

/* SORT/MERGE: additional options for sort file 'f' - so far only note "we're in MERGE" */
void
cob_file_sort_options (cob_file *f, const char *parms, ...)
{
	struct cobsort	*hp = f->file;

	/* note: varargs are currently not used, if more information is added
	   handle as in cob_accept_field */
	hp->flag_merge = (parms[0] == 'M');

	/* FIXME: MERGE should expect to have an ordered file (performance) and also test for
	   that / raise COB_EC_SORT_MERGE_SEQUENCE */
}

/* SORT/MERGE: add key definition to internal sort file 'f' */
void
cob_file_sort_init_key (cob_file *f, cob_field *field, const int flag,
			const unsigned int offset)
{
	f->keys[f->nkeys].field = field;
	f->keys[f->nkeys].flag = flag;
	f->keys[f->nkeys].offset = offset;
	f->nkeys++;
}

/* SORT/MERGE: add all records from GIVING file 'data_file' to 'sort_file' */
void
cob_file_sort_using (cob_file *sort_file, cob_file *data_file)
{
	cob_file_sort_using_extfh (sort_file, data_file, NULL);
}

/* SORT/MERGE: add all records from GIVING file 'data_file' to 'sort_file',
   with optional external file handler 'callfh' */
void
cob_file_sort_using_extfh (cob_file *sort_file, cob_file *data_file,
	int (*callfh)(unsigned char *opcode, FCD3 *fcd))
{
	/* FIXME: on each error the appropriate USAGE AFTER EXCEPTION/ERROR must be called;
	   and for MF/IBM the check for sort_return == 16 when coming back to stop the SORT! */
	struct cobsort *hp = sort_file->file;
	int 	ret;

	if (callfh) {
		cob_extfh_open (callfh, data_file, COB_OPEN_INPUT, 0, NULL);
	} else {
		cob_open (data_file, COB_OPEN_INPUT, 0, NULL);
	}
	if (data_file->file_status[0] != '0') {
		if (data_file->file_status[0] == '4') {
			cob_set_exception (COB_EC_SORT_MERGE_FILE_OPEN);
		}
		if (hp->sort_return) {
			*(int *)(hp->sort_return) = 16;	/* TODO: recheck with MF */
		} else {
			/* IBM doc: if not used then a runtime message is displayed */
		}
		return;
	}
	for (;;) {
		if (callfh) {
			cob_extfh_read_next (callfh, data_file, NULL, COB_READ_NEXT);
		} else {
			cob_read_next (data_file, NULL, COB_READ_NEXT);
		}
		if (data_file->file_status[0] != '0') {
			break;
		}
		cob_copy_check (sort_file->record, data_file->record);
		ret = cob_file_sort_submit (hp, sort_file->record->data);
		if (ret) {
			break;
		}
	}
	if (callfh) {
		cob_extfh_close (callfh, data_file, NULL, COB_CLOSE_NORMAL, 0);
	} else {
		cob_close (data_file, NULL, COB_CLOSE_NORMAL, 0);
	}
}


/* SORT/MERGE: WRITE all records from 'sort_file' to all USING files 'fbase',
   with using their optional external file handlers 'callfh' */
static void
cob_file_sort_giving_internal (cob_file *sort_file, const size_t giving_cnt,
	cob_file **fbase, int (**callfh)(unsigned char *opcode, FCD3 *fcd))
{
	/* FIXME: on each error the appropriate USAGE AFTER EXCEPTION/ERROR must be called;
	   and for MF/IBM the check for sort_return == 16 when coming back to stop the SORT! */

	struct cobsort *hp = sort_file->file;
	int 	*opt;
	size_t		i;
	int 	ret;

	/* OPEN OUTPUT all GIVING files and get write option */
	opt = cob_malloc (giving_cnt * sizeof (int));
	for (i = 0; i < giving_cnt; ++i) {
		cob_file *using_file = fbase[i];
		if (callfh && callfh[i]) {
			cob_extfh_open (callfh[i], using_file, COB_OPEN_OUTPUT, 0, NULL);
		} else {
			cob_open (using_file, COB_OPEN_OUTPUT, 0, NULL);
		}
		if (using_file->file_status[0] == '0') {
			if (COB_FILE_SPECIAL (using_file)
			 || using_file->organization == COB_ORG_LINE_SEQUENTIAL) {
				opt[i] = COB_WRITE_BEFORE | COB_WRITE_LINES | 1;
			} else {
				opt[i] = 0;
			}
		} else {
			if (using_file->file_status[0] == '4') {
				cob_set_exception (COB_EC_SORT_MERGE_FILE_OPEN);
			}
			if (!hp->sort_return) {
				/* IBM doc: if not used then a runtime message is displayed */
			}
			opt[i] = -1;
		}
	}

	/* retrieve all records, WRITE each to every GIVING file */
	for (;;) {
		/* retrieve next record to write, stop AT END / error */
		ret = cob_file_sort_retrieve (hp, sort_file->record->data);
		if (ret) {
			if (ret == COBSORTEND) {
				sort_file->file_status[0] = '1';
				sort_file->file_status[1] = '0';
			} else {
				if (hp->sort_return) {
					*(int *)(hp->sort_return) = 16;
				} else {
					/* IBM doc: if not used then a runtime message is displayed */
				}
				sort_file->file_status[0] = '3';
				sort_file->file_status[1] = '0';
			}
			break;
		}

		/* WRITE record to all GIVING files */
		for (i = 0; i < giving_cnt; ++i) {
			cob_file *using_file = fbase[i];
			/* skip files which got a permanent error before */
			if (opt[i] < 0) {
				continue;
			}
			using_file->record->size = using_file->record_max;
			cob_copy_check (using_file->record, sort_file->record);
			if (callfh && callfh[i]) {
				cob_extfh_write (callfh[i], using_file, using_file->record, opt[i], NULL, 0);
			} else {
				cob_write (using_file, using_file->record, opt[i], NULL, 0);
			}
			/* stop writing to this file if we got a permanent write error;
			   note: other files are still written to; therefore
			         SORT-RETURN 16 (early exit) is NOT set here */
			if (using_file->file_status[0] == '3') {
				int j;
				opt[i] = -2;
				if (!hp->sort_return) {
					/* IBM doc: if not used then a runtime message is displayed */
				}
				/* early exit if no GIVING file left */
				for (j = 0; j < giving_cnt; ++j) {
					if (opt[i] >= 0) {
						break;
					}
				}
				if (j == giving_cnt) {
					break;
				}
			}
		}
		if (i != giving_cnt) {
			break;
		}
	}

	/* all records processed - CLOSE all GIVING files */
	for (i = 0; i < giving_cnt; ++i) {
		cob_file *using_file = fbase[i];
		/* skip files not opened */
		if (opt[i] == -1) {
			continue;
		}
		if (callfh && callfh[i]) {
			cob_extfh_close (callfh[i], using_file, NULL, COB_CLOSE_NORMAL, 0);
		} else {
			cob_close (using_file, NULL, COB_CLOSE_NORMAL, 0);
		}
	}

	/* if any error happened with the GIVING files update SORT-RETURN */
	if (hp->sort_return) {
		for (i = 0; i < giving_cnt; ++i) {
			if (opt[i] < 0) {
				*(int *)(hp->sort_return) = 16;
				break;
			}
		}
	}

	/* cleanup temporary arrays */
	cob_free (opt);
	cob_free (fbase);
	if (callfh) {
		cob_free (callfh);
	}
}

/* SORT: WRITE all records from 'sort_file' to all passed USING files */
void
cob_file_sort_giving (cob_file *sort_file, const size_t varcnt, ...)
{
	cob_file	**fbase;
	va_list		args;
	size_t		i;

	fbase = cob_malloc (varcnt * sizeof (cob_file *));
	va_start (args, varcnt);
	for (i = 0; i < varcnt; ++i) {
		fbase[i] = va_arg (args, cob_file *);
	}
	va_end (args);
	cob_file_sort_giving_internal (sort_file, varcnt, fbase, NULL);
}

/* SORT: WRITE all records from 'sort_file' to all passed USING files,
   with using their optional external file handlers */
void
cob_file_sort_giving_extfh (cob_file *sort_file, const size_t varcnt, ...)
{
	cob_file	**fbase;
	EXTFH_FUNC *callfh;
	va_list		args;
	size_t		i, i_fh;

	fbase = cob_malloc (varcnt * sizeof (cob_file *));
	callfh = cob_malloc (varcnt * sizeof (void *));
	i_fh = 0;
	va_start (args, varcnt);
	for (i = 0; i < varcnt; i += 2) {
		fbase[i_fh] = va_arg (args, cob_file *);
		callfh[i_fh++] = va_arg (args, EXTFH_FUNC);
	}
	va_end (args);
	cob_file_sort_giving_internal (sort_file, i_fh, fbase, callfh);
}

/* SORT: close of internal sort file 'f' and deallocation
   of temporary storage */
void
cob_file_sort_close (cob_file *f)
{
	struct cobsort	*hp = f->file;
	cob_field	*fnstatus;
	size_t		i;

	if (likely (hp)) {
		fnstatus = hp->fnstatus;
		cob_free_list (hp);
		for (i = 0; i < 4; ++i) {
			if (hp->file[i].fp != NULL) {
				fclose (hp->file[i].fp);
			}
		}
		cob_free (hp);
	} else {
		fnstatus = NULL;
	}
	if (f->keys) {
		cob_free (f->keys);
	}
	f->file = NULL;
	save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
}

void
cob_file_release (cob_file *f)
{
	struct cobsort	*hp = f->file;

	if (likely(hp)) {
		cob_field	*fnstatus = hp->fnstatus;
		const int	ret = cob_file_sort_submit (hp, f->record->data);
		if (!ret) {
			save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
			return;
		}
		if (hp->sort_return) {
			*(int *)(hp->sort_return) = 16;
		}
		save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
	} else {
		save_status (f, NULL, COB_STATUS_30_PERMANENT_ERROR);
	}
}

void
cob_file_return (cob_file *f)
{
	struct cobsort	*hp = f->file;

	if (likely(hp)) {
		cob_field	*fnstatus = hp->fnstatus;
		const int	ret = cob_file_sort_retrieve (hp, f->record->data);
		switch (ret) {
		case 0:
			save_status (f, fnstatus, COB_STATUS_00_SUCCESS);
			return;
		case COBSORTEND:
			save_status (f, fnstatus, COB_STATUS_10_END_OF_FILE);
			return;
		}
		if (hp->sort_return) {
			*(int *)(hp->sort_return) = 16;
		}
		save_status (f, fnstatus, COB_STATUS_30_PERMANENT_ERROR);
	} else {
		save_status (f, NULL, COB_STATUS_30_PERMANENT_ERROR);
	}
}

#ifdef _WIN32

static int
get_drive_letter(const char **s)
{
	const char *p = *s;
	if (p[0] == '/'
	 && ((p[1] >= 'A' && p[1] <= 'Z')
	  || (p[1] >= 'a' && p[1] <= 'z'))
	 && p[2] == '/') {
		*s += 3;
		return p[1];
	} else
	if (((p[0] >= 'A' && p[0] <= 'Z')
	  || (p[0] >= 'a' && p[0] <= 'z'))
	 && p[1] == ':'
	 && (p[2] == '\\' || p[2] == '/')) {
		*s += 3;
		return p[0];
	}
	return 0;
}

static int
pathcmp (const char *s1, const char *s2)
{
	int c1, c2;
	c1 = get_drive_letter(&s1);
	c2 = get_drive_letter(&s2);
	if (c1 != c2) {
		return c1 - c2;
	}
	do {
		c1 = (unsigned char)*s1++;
		c2 = (unsigned char)*s2++;
		if (c1 == '\\') c1 = '/';
		if (c2 == '\\') c2 = '/';
	} while (c1 && c1 == c2);
	return c1 - c2;
}

#else

#define pathcmp strcmp

#endif

char *
cob_get_filename_print (cob_file* file, const int show_resolved_name)
{
	size_t offset = 0, len;
	/* Obtain the file name */
	cob_field_to_string (file->assign, file_open_env, COB_FILE_MAX, CCM_NONE);
	if (show_resolved_name) {
		strncpy (file_open_name, file_open_env, COB_FILE_MAX);
		file_open_name[COB_FILE_MAX] = 0;
		cob_chk_file_mapping ();
	}

	len = strlen (file->select_name);
	memcpy (runtime_buffer + offset, file->select_name, len);
	offset += len;

	len = 3;
	memcpy (runtime_buffer + offset, " ('", len);
	offset += len;

	len = strlen (file_open_env);
	memcpy (runtime_buffer + offset, file_open_env, len);
	offset += len;

	if (show_resolved_name
	 && pathcmp (file_open_env, file_open_name)) {
		/* environment name is set; format: "%s ('%s' => %s)" */
		len = 5;
		memcpy (runtime_buffer + offset, "' => ", len);
		offset += len;
		len = strlen (file_open_name);
		memcpy (runtime_buffer + offset, file_open_name, len);
		offset += len;
		memcpy (runtime_buffer + offset, ")", 2);
	} else {
		/* environment name is not set; format: "%s ('%s')" */
		memcpy (runtime_buffer + offset, "')", 3);
	}
	return runtime_buffer;
}

/* Initialization/Termination
   cobsetpr-values with type ENV_PATH or ENV_STR
   like bdb_home and cob_file_path are taken care in cob_exit_common()!
*/
const char *implicit_close_of_msgid = NULL;

void
cob_exit_fileio_msg_only (void)
{
	struct file_list	*l;
	static int output_done = 0;

	if (output_done
	 || (cobsetptr && !cobsetptr->cob_display_warn)) {
		return;
	}
	output_done = 1;

	for (l = file_cache; l; l = l->next) {
		if (l->file
		 && l->file->open_mode != COB_OPEN_CLOSED
		 && l->file->open_mode != COB_OPEN_LOCKED
		 && !l->file->flag_nonexistent
		 && !COB_FILE_SPECIAL (l->file)) {
			if (cob_runtime_warning_ss (implicit_close_of_msgid,
				cob_get_filename_print (l->file, 0))) {
				return;
			}
		}
	}
}

static void
cob_exit_fileio_closeall (void)
{
	struct file_list	*l;

	for (l = file_cache; l; l = l->next) {
		if (l->file
		 && l->file->open_mode != COB_OPEN_CLOSED
		 && l->file->open_mode != COB_OPEN_LOCKED
		 && !l->file->flag_nonexistent
		 && !COB_FILE_SPECIAL (l->file)) {
			cob_close (l->file, NULL, COB_CLOSE_NORMAL, 0);
		}
	}
#ifdef	WITH_DB
	if (bdb_env) {
		DB_LOCKREQ	lckreq[1];
		memset (lckreq, 0, sizeof (DB_LOCKREQ));
		lckreq[0].op = DB_LOCK_PUT_ALL;
		bdb_env->lock_vec (bdb_env, bdb_lock_id, 0, lckreq, 1, NULL);
		bdb_env->lock_id_free (bdb_env, bdb_lock_id);
		bdb_env->close (bdb_env, 0);
		bdb_env = NULL;
	}
#elif	defined(WITH_ANY_ISAM)
#ifndef	WITH_DISAM
	(void)iscleanup ();
#endif
#endif
}

void
cob_exit_fileio (void)
{
	cob_exit_fileio_closeall ();

#if	defined(WITH_INDEX_EXTFH) || defined(WITH_SEQRA_EXTFH)
	extfh_cob_exit_fileio ();
#endif

#ifdef	WITH_DB
	if (record_lock_object) {
		cob_free (record_lock_object);
		record_lock_object = NULL;
		rlo_size = 0;
	}
	if (bdb_buff) {
		cob_free (bdb_buff);
		bdb_buff = NULL;
	}
#endif

	if (runtime_buffer) {
		cob_free (runtime_buffer);
		runtime_buffer = NULL;
	}

	free_extfh_fcd ();

	{
		struct file_list	*l, *p;
		for (l = file_cache; l;) {
			p = l;
			l = l->next;
			cob_free (p);
		}
		file_cache = NULL;
	}
}

void
cob_init_fileio (cob_global *lptr, cob_settings *sptr)
{
	cobglobptr = lptr;
	cobsetptr  = sptr;
	file_cache = NULL;
	eop_status = 0;
	check_eop_status = 0;
	if (cobsetptr->cob_sort_chunk > (cobsetptr->cob_sort_memory / 2)) {
		cobsetptr->cob_sort_chunk = cobsetptr->cob_sort_memory / 2;
	}

	if (cobsetptr->cob_varseq_type == 3) {
		cob_vsq_len = 2;
	} else {
		cob_vsq_len = 4;
	}

	runtime_buffer = cob_fast_malloc ((size_t)(4 * COB_FILE_BUFF));
	file_open_env = runtime_buffer + COB_FILE_BUFF;
	file_open_name = runtime_buffer + (2 * COB_FILE_BUFF);
	file_open_buff = runtime_buffer + (3 * COB_FILE_BUFF);


	/* TRANSLATORS: This msgid is concatenated with a filename;
	   setup translation to allow this to be followed on the right side,
	   if necessary use a colon or hyphen */
	implicit_close_of_msgid = _("implicit CLOSE of ");

#ifdef	WITH_DB
	bdb_env = NULL;
	bdb_data_dir = NULL;
	rlo_size = COB_SMALL_BUFF;
	record_lock_object = cob_malloc (rlo_size);
	bdb_buff = cob_malloc ((size_t)COB_SMALL_BUFF);
#endif

#ifdef VB_RTD
	if (vbisam_rtd == NULL) {	/* VB-ISAM 2.1.1 run-time pointer */
		vbisam_rtd = VB_GET_RTD;
	}
#endif

#if	defined(WITH_INDEX_EXTFH) || defined(WITH_SEQRA_EXTFH)
	extfh_cob_init_fileio (&sequential_funcs, &lineseq_funcs,
			       &relative_funcs, &cob_file_write_opt);
#endif
}

void
cob_settings_fileio (void)
{
#ifdef WITH_DB
	if (bdb_env) {
#if	0	/* RXWRXW - BDB msg */
		bdb_env->set_errcall (bdb_env, bdb_errcall_set);
#if (DB_VERSION_MAJOR > 4) || ((DB_VERSION_MAJOR == 4) && (DB_VERSION_MINOR > 2))
		bdb_env->set_msgcall (bdb_env, bdb_msgcall_set);
#endif
#else
		bdb_env->set_errfile (bdb_env, COB_STDERR);
#if (DB_VERSION_MAJOR > 4) || ((DB_VERSION_MAJOR == 4) && (DB_VERSION_MINOR > 2))
		bdb_env->set_msgfile (bdb_env, COB_STDERR);
#endif
#endif
	}
#endif
}

/********************************************************************************/
/* Following routines are for the External File Handler interface commonly used */
/********************************************************************************/
static struct fcd_file {
	struct fcd_file	*next;
	FCD3		*fcd;
	FCD2		*fcd2;
	cob_file	*f;
	int			sts;
	int			free_fcd;
	int			free_select;
} *fcd_file_list = NULL;
static const cob_field_attr alnum_attr = {COB_TYPE_ALPHANUMERIC, 0, 0, 0, NULL};
static const cob_field_attr compx_attr = {COB_TYPE_NUMERIC_BINARY, 0, 0, 0, NULL};

static void copy_keys_fcd_to_file (FCD3 *fcd, cob_file *f, int doall);
static int	EXTFH3 (unsigned char *opcode, FCD3 *fcd);

/*
 * Free up allocated memory
 */
static void
free_extfh_fcd (void)
{
	struct fcd_file	*ff,*nff;

	for (ff = fcd_file_list; ff; ff = nff) {
		nff = ff->next;
		if (ff->free_select) {
			cob_cache_free ((void*)ff->f->select_name);
		}
		if (ff->free_fcd) {
			if (ff->fcd->fnamePtr != NULL) {
				cob_cache_free ((void*)(ff->fcd->fnamePtr));
			}
			cob_cache_free((void*)ff->fcd);
		} else {
			cob_cache_free((void*)ff->f);
		}
		cob_cache_free((void*)ff);
	}
}

/*
 * Update FCD from cob_file
 */
static void
update_file_to_fcd (cob_file *f, FCD3 *fcd, unsigned char *fnstatus)
{
	if (fnstatus)
		memcpy (fcd->fileStatus, fnstatus, 2);
	else if (f->file_status)
		memcpy (fcd->fileStatus, f->file_status, 2);
	/* FIXME: use switch here */
	if (f->open_mode == COB_OPEN_CLOSED
	 || f->open_mode == COB_OPEN_LOCKED)
		fcd->openMode = OPEN_NOT_OPEN;
	else if (f->open_mode == COB_OPEN_INPUT)
		fcd->openMode = OPEN_INPUT;
	else if (f->open_mode == COB_OPEN_OUTPUT)
		fcd->openMode = OPEN_OUTPUT;
	else if (f->open_mode == COB_OPEN_I_O)
		fcd->openMode = OPEN_IO;
	else if (f->open_mode == COB_OPEN_EXTEND)
		fcd->openMode = OPEN_EXTEND;
	STCOMPX4(f->record_min,fcd->minRecLen);
	STCOMPX4(f->record_max, fcd->maxRecLen);
	if (f->record) {
		STCOMPX4(f->record->size, fcd->curRecLen);
	} else {
		STCOMPX4(f->record_max, fcd->curRecLen);
	}
	if (f->record_min == f->record_max)
		fcd->recordMode = REC_MODE_FIXED;
	else
		fcd->recordMode = REC_MODE_VARIABLE;
	if (f->organization == COB_ORG_SEQUENTIAL) {
		fcd->fileOrg = ORG_SEQ;
		STCOMPX2(0, fcd->refKey);
	} else if (f->organization == COB_ORG_LINE_SEQUENTIAL) {
		fcd->fileOrg = ORG_LINE_SEQ;
		STCOMPX2(0, fcd->refKey);
#if 0 /* Note: file specific features are 4.x only ... */
		if ((f->file_features & COB_FILE_LS_CRLF))
			fcd->fstatusType |= MF_FST_CRdelim;
		if ((f->file_features & COB_FILE_LS_NULLS))
			fcd->fstatusType |= MF_FST_InsertNulls;
		if ((f->file_features & COB_FILE_LS_FIXED))
			fcd->fstatusType |= MF_FST_NoStripSpaces;
#else /* ... so we use the current global setting as info only */
		if ((cobsetptr->cob_ls_uses_cr))
			fcd->fstatusType |= MF_FST_CRdelim;
		if ((cobsetptr->cob_ls_nulls))
			fcd->fstatusType |= MF_FST_InsertNulls;
		if ((cobsetptr->cob_ls_fixed))
			fcd->fstatusType |= MF_FST_NoStripSpaces;
#endif
	} else if (f->organization == COB_ORG_RELATIVE) {
		fcd->fileOrg = ORG_RELATIVE;
		STCOMPX2(0, fcd->refKey);
	} else
	if (f->organization == COB_ORG_INDEXED) {
		fcd->fileOrg = ORG_INDEXED;
	}
}

/*
 * Copy 'cob_file' to FCD based information
 */
static void
copy_file_to_fcd (cob_file *f, FCD3 *fcd)
{
	/* FIXME: ACCESS_USER_STAT is originally ignored, should we store / set it here? */
	if (f->access_mode == COB_ACCESS_SEQUENTIAL)
		fcd->accessFlags = ACCESS_SEQ;
	else if (f->access_mode == COB_ACCESS_RANDOM)
		fcd->accessFlags = ACCESS_RANDOM;
	else if (f->access_mode == COB_ACCESS_DYNAMIC)
		fcd->accessFlags = ACCESS_DYNAMIC;
	if (f->flag_optional) {
		fcd->otherFlags &= ~OTH_NOT_OPTIONAL;
		fcd->otherFlags |= OTH_OPTIONAL;
	} else {
		fcd->otherFlags &= ~OTH_OPTIONAL;
		fcd->otherFlags |= OTH_NOT_OPTIONAL;
	}
	if (f->flag_select_features & COB_SELECT_EXTERNAL)
		fcd->otherFlags |= OTH_EXTERNAL;
	if (f->flag_line_adv)
		fcd->otherFlags |= OTH_LINE_ADVANCE;

	STCOMPX2(sizeof (FCD3),fcd->fcdLen);
	fcd->fcdVer = FCD_VER_64Bit;
	fcd->gcFlags |= MF_CALLFH_GNUCOBOL;
	if (f->record_min != f->record_max) {
		fcd->recordMode = REC_MODE_VARIABLE;
	} else {
		fcd->recordMode = REC_MODE_FIXED;
	}
	if (f->fcd != fcd && fcd->fnamePtr) {
		cob_cache_free ((void*)fcd->fnamePtr);
		fcd->fnamePtr = NULL;
	}
	if (fcd->fnamePtr == NULL) {
		/* when missing add cached name, "early" freed
		   on EXTFH close, otherwise on fileio teardown */
		/* CHECKME: we should likely use cob_malloc/cob_free for this */
		char	assign_to[COB_FILE_BUFF];
		size_t	fnlen;
		if (f->assign) {
			cob_field_to_string (f->assign, assign_to, COB_FILE_MAX, CCM_NONE);
		} else if (f->select_name) {
			strncpy (assign_to, f->select_name, COB_FILE_MAX);
			assign_to[COB_FILE_MAX] = 0;
		} else {
			assign_to[0] = 0;
		}
		fnlen = strlen (assign_to);
		fcd->fnamePtr = cob_cache_malloc (fnlen + 1);
		strcpy (fcd->fnamePtr, assign_to);
		STCOMPX2(fnlen, fcd->fnameLen);
	}
	fcd->openMode |= OPEN_NOT_OPEN;
	STCOMPX2(0, fcd->refKey);
	if ((f->lock_mode & COB_LOCK_EXCLUSIVE)
	 || (f->lock_mode & COB_LOCK_OPEN_EXCLUSIVE))
		fcd->lockMode = FCD_LOCK_EXCL_LOCK;
	else if (f->lock_mode == COB_LOCK_MANUAL)
		 fcd->lockMode = FCD_LOCK_MANU_LOCK;
	else if (f->lock_mode == COB_LOCK_AUTOMATIC)
		 fcd->lockMode = FCD_LOCK_AUTO_LOCK;
	fcd->recPtr = f->record->data;
	if (f->organization == COB_ORG_INDEXED) {
		unsigned int	kdblen,idx,keypos,keycomp,k,nkeys;
		KDB	*kdb;
		EXTKEY	*key;

		STCOMPX2(0, fcd->refKey);
		fcd->fileOrg = ORG_INDEXED;
		fcd->fileFormat = MF_FF_CISAM;
		/* Copy Key information from cob_file to FCD */
		for (idx=keycomp=0; idx < f->nkeys; idx++) {
			if (f->keys[idx].count_components <= 1) {
				keycomp++;
			} else {
				keycomp += f->keys[idx].count_components;
			}
		}
		if (fcd->kdbPtr == NULL
		 && f->nkeys > 0) {
#if 0 /* Change in r4202 - to be applied with a comment, old:
			nkeys = f->nkeys < 16 ? 16 : f->nkeys;	/ * allocate at least 16 keys CHECKME: why? */
#else /* Limit keys to 16 entries - CHECKME: why? */
			nkeys = f->nkeys < 16 ? f->nkeys : 16;
#endif
			kdblen = sizeof (KDB) - sizeof (kdb->key) + (sizeof (KDB_KEY) * nkeys) + (sizeof (EXTKEY) * keycomp);
			nkeys = f->nkeys;
			fcd->kdbPtr = kdb = cob_cache_malloc (kdblen + sizeof (EXTKEY));
			STCOMPX2(kdblen, kdb->kdbLen);
			STCOMPX2(nkeys, kdb->nkeys);
		} else if (fcd->kdbPtr == NULL) {
			nkeys = 16;
			kdblen = sizeof (KDB) - sizeof (kdb->key) + (sizeof (KDB_KEY) * nkeys) + (sizeof (EXTKEY) * keycomp);
			nkeys = 0;
			fcd->kdbPtr = kdb = cob_cache_malloc (kdblen + sizeof (EXTKEY));
			STCOMPX2(kdblen, kdb->kdbLen);
			STCOMPX2(nkeys, kdb->nkeys);
		} else {
			kdb = fcd->kdbPtr;
			nkeys = LDCOMPX2(kdb->nkeys);
			if (nkeys <= 1 && f->nkeys > 0)
				nkeys = f->nkeys;
			else if (nkeys > f->nkeys)
				nkeys = f->nkeys;
			else
				nkeys = 1;
		}
		keypos = (sizeof (KDB_KEY) * nkeys) + sizeof (KDB) - sizeof (kdb->key);
		STCOMPX2(nkeys, kdb->nkeys);
		for (idx=0; idx < nkeys; idx++) {
			key = (EXTKEY*)((char*)((char*)kdb) + keypos);
			STCOMPX2(keypos, kdb->key[idx].offset);
			kdb->key[idx].keyFlags = 0;
			kdb->key[idx].sparse = 0;
			if (f->keys[idx].tf_duplicates)
				kdb->key[idx].keyFlags |= KEY_DUPS;
			if (f->keys[idx].tf_suppress) {
				kdb->key[idx].keyFlags |= KEY_SPARSE;
				kdb->key[idx].sparse = (unsigned char)f->keys[idx].char_suppress;
			}
			if (f->keys[idx].count_components <= 1) {
				if (f->keys[idx].field == NULL)
					continue;
				STCOMPX2(1,kdb->key[idx].count);
				STCOMPX4(f->keys[idx].offset, key->pos);
				STCOMPX4(f->keys[idx].field->size, key->len);
				keypos = keypos + sizeof (EXTKEY);
			} else {
				STCOMPX2(f->keys[idx].count_components, kdb->key[idx].count);
				for (k=0; k < (int)f->keys[idx].count_components; k++) {
					key = (EXTKEY*)((char*)((char*)kdb) + keypos);
					key->desc = 0;
					key->type = 0;
					if (f->keys[idx].component[k] == NULL)
						continue;
					STCOMPX4(f->keys[idx].component[k]->data - f->record->data, key->pos);
					STCOMPX4(f->keys[idx].component[k]->size, key->len);
					keypos = keypos + sizeof (EXTKEY);
				}
			}
		}
	}
	update_file_to_fcd (f, fcd, NULL);
}

/*
 * Update 'cob_file' from 'FCD' information
 */
static void
update_fcd_to_file (FCD3* fcd, cob_file *f, cob_field *fnstatus, int wasOpen)
{
	if (wasOpen >= 0) {
		const int status_code_1 = isdigit(fcd->fileStatus[0])
			? COB_D2I (fcd->fileStatus[0]) : 9;
		cobglobptr->cob_error_file = f;
		if (status_code_1 != 0
		 || cob_last_exception_is (COB_EC_I_O_EOP)) {
			/* EOP is non-fatal therefore 00 status but needs exception;
			   note that the global exception is only set if GnuCOBOL is used
			   as EXTFH, in every other case we currently can't set EOP;
			   also note that fcd->lineCount is never read/set */
			cob_set_exception (status_exception[status_code_1]);
		} else {
			cobglobptr->cob_exception_code = 0;
		}
		if (f->file_status) {
			memcpy (f->file_status, fcd->fileStatus, 2);
		}
		if (fnstatus) {
			memcpy (fnstatus->data, fcd->fileStatus, 2);
		}
	}
	if (wasOpen > 0) {
		if ((fcd->openMode & OPEN_NOT_OPEN))
			f->open_mode = 0;
		else if ((fcd->openMode & 0x7f) == OPEN_INPUT)
			f->open_mode = COB_OPEN_INPUT;
		else if ((fcd->openMode & 0x7f) == OPEN_OUTPUT)
			f->open_mode = COB_OPEN_OUTPUT;
		else if ((fcd->openMode & 0x7f) == OPEN_EXTEND)
			f->open_mode = COB_OPEN_EXTEND;
		else if ((fcd->openMode & 0x7f) == OPEN_IO)
			f->open_mode = COB_OPEN_I_O;
	}
	f->record_min = LDCOMPX4(fcd->minRecLen);
	f->record_max = LDCOMPX4(fcd->maxRecLen);
	if (f->record == NULL) {
		f->record = cob_cache_malloc(sizeof (cob_field));
		f->record->data = fcd->recPtr;
		f->record->attr = &alnum_attr;
	}
	f->record->size = LDCOMPX4(fcd->curRecLen);
#if 0	/* this disables some expected status 44 */
	if (f->record->size < f->record_min)
		f->record->size = f->record_min;
	else if (f->record->size > f->record_max)
		f->record->size = f->record_max;
#endif

	if (f->record->data != fcd->recPtr
	 && fcd->recPtr != NULL) {
		f->record->data = fcd->recPtr;
		if (fcd->fileOrg == ORG_INDEXED) {
			copy_keys_fcd_to_file (fcd, f, 1);
		}
	}

	if ((fcd->lockMode & FCD_LOCK_EXCL_LOCK))
		f->lock_mode = COB_LOCK_EXCLUSIVE;
	else if ((fcd->lockMode & FCD_LOCK_MANU_LOCK))
		f->lock_mode = COB_LOCK_MANUAL;
	else if ((fcd->lockMode & FCD_LOCK_AUTO_LOCK))
		f->lock_mode = COB_LOCK_AUTOMATIC;

}

static void
copy_keys_fcd_to_file (FCD3 *fcd, cob_file *f, int doall)
{
	int		k, p, parts, parts_seen, off, klen;
	EXTKEY	*key;
	parts_seen = 0;
	for (k=0; k < (int)f->nkeys; k++) {
		if (fcd->kdbPtr->key[k].keyFlags & KEY_SPARSE) {
			f->keys[k].char_suppress = fcd->kdbPtr->key[k].sparse;
			f->keys[k].tf_suppress = 1;
		} else {
			f->keys[k].tf_suppress = 0;
		}
		if (fcd->kdbPtr->key[k].keyFlags & KEY_DUPS) {
			f->keys[k].tf_duplicates = 1;
		} else {
			f->keys[k].tf_duplicates = 0;
		}
		parts = LDCOMPX2(fcd->kdbPtr->key[k].count);
		if (parts < 1) {
			parts = 1;
		}
		f->keys[k].count_components = (short)parts;
		/* offset from KDB, calculate by number of keys
		   (expecting consecutive definition, which is _not_ guaranteed, but common) */
		off   = LDCOMPX2(fcd->kdbPtr->key[k].offset);
		if (off == 0) {
			off = sizeof (KDB_GLOBAL)
			    + sizeof (KDB_KEY) * f->nkeys
			    + sizeof (EXTKEY) * parts_seen;
		}
		parts_seen += parts;
		key   = (EXTKEY*) ((char*)(fcd->kdbPtr) + off);
		if (f->keys[k].offset == 0)
			f->keys[k].offset = LDCOMPX4(key->pos);
		if (f->keys[k].field == NULL
		 || doall
		 || f->keys[k].offset != LDCOMPX4(key->pos)
		 || (parts == 1 && f->keys[k].field->size != LDCOMPX4(key->len))) {
			if (f->keys[k].field == NULL)
				f->keys[k].field = cob_cache_malloc(sizeof (cob_field));
			if (f->record
			 && f->record->data)
				f->keys[k].field->data = f->record->data + LDCOMPX4(key->pos);
			f->keys[k].field->attr = &alnum_attr;
			f->keys[k].field->size = LDCOMPX4(key->len);
			f->keys[k].offset = LDCOMPX4(key->pos);
		}
		klen = 0;
		for (p = 0; p < parts; p++) {
			if (f->keys[k].component[p] == NULL) {
				f->keys[k].component[p] = cob_cache_malloc (sizeof (cob_field));
			}
			if (f->record
			 && f->record->data) {
				f->keys[k].component[p]->data = f->record->data + LDCOMPX4(key->pos);
			}
			f->keys[k].component[p]->attr = &alnum_attr;
			f->keys[k].component[p]->size = LDCOMPX4(key->len);
			klen += LDCOMPX4(key->len);
			key   = (EXTKEY*) ((char*)(key) + sizeof (EXTKEY));
		}
		if (f->keys[k].field == NULL)
			f->keys[k].field = cob_cache_malloc(sizeof (cob_field));
		if (parts > 1
		 && f->keys[k].field != NULL) {
			if (f->keys[k].field->data == NULL
			 || f->keys[k].field->size != klen) {
				f->keys[k].field->data = cob_cache_malloc ((size_t)klen);
				f->keys[k].field->size = klen;
			}
		}
	}
}

/*
 * Copy 'FCD' to 'cob_file' based information
 */
static void
copy_fcd_to_file (FCD3* fcd, cob_file *f, struct fcd_file *fcd_list_entry)
{
	int	k, min, max;

	if ((fcd->accessFlags & 0x7F) == ACCESS_SEQ)
		f->access_mode = COB_ACCESS_SEQUENTIAL;
	else if ((fcd->accessFlags & 0x7F) == ACCESS_RANDOM)
		f->access_mode = COB_ACCESS_RANDOM;
	else if ((fcd->accessFlags & 0x7F) == ACCESS_DYNAMIC)
		f->access_mode = COB_ACCESS_DYNAMIC;
	if ((fcd->otherFlags & OTH_EXTERNAL))
		f->flag_select_features |= COB_SELECT_EXTERNAL;
	f->flag_optional = 0;
	if ((fcd->otherFlags & OTH_OPTIONAL))
		f->flag_optional = 1;
	if ((fcd->otherFlags & OTH_NOT_OPTIONAL))
		f->flag_optional = 0;
	if ((fcd->otherFlags & OTH_LINE_ADVANCE))
		f->flag_line_adv = 1;
	else
		f->flag_line_adv = 0;

#if 0 /* FIXME */
	if (fcd->recordMode == REC_MODE_FIXED) {
		/* TODO */
	} else {
		/* TODO */
	}
#endif

	if (fcd->fileOrg == ORG_INDEXED) {
		f->organization = COB_ORG_INDEXED;
	} else if (fcd->fileOrg == ORG_SEQ) {
		f->organization = COB_ORG_SEQUENTIAL;
	} else if (fcd->fileOrg == ORG_LINE_SEQ) {
		f->organization = COB_ORG_LINE_SEQUENTIAL;
#if 0 /* note file_features are a 4.x-only feature */
#ifdef	_WIN32
		if (file_setptr->cob_unix_lf &&
		  !(fcd->fstatusType & MF_FST_CRdelim)) {
			f->file_features |= COB_FILE_LS_LF;
		} else {
			f->file_features |= COB_FILE_LS_CRLF;
		}
#else
		if ((fcd->fstatusType & MF_FST_CRdelim)) {
			f->file_features |= COB_FILE_LS_CRLF;
		} else {
			f->file_features |= COB_FILE_LS_LF;
		}
#endif
		if ((fcd->fstatusType & MF_FST_InsertNulls))
			f->file_features |= COB_FILE_LS_NULLS;
		if ((fcd->fstatusType & MF_FST_NoStripSpaces))
			f->file_features |= COB_FILE_LS_FIXED;
#endif
	} else if (fcd->fileOrg == ORG_RELATIVE) {
		f->organization = COB_ORG_RELATIVE;
		if (f->keys == NULL) {
			f->keys = cob_cache_malloc(sizeof (cob_file_key));
		}
		if (f->keys[0].field == NULL) {
			f->keys[0].field = cob_cache_malloc(sizeof (cob_field));
		}
		f->keys[0].field->data = cob_cache_malloc (4);
		f->keys[0].field->attr = &compx_attr;
		f->keys[0].field->size = 4;
	} else {
		f->organization = COB_ORG_MAX;
	}

	/* Try for some record size */
	min = LDCOMPX4(fcd->minRecLen);
	if (min < 0) {
		min = 0;
		STCOMPX4 (min, fcd->minRecLen);
	}
	k   = LDCOMPX4(fcd->curRecLen);
	if (k < min) {
		k = min;
		STCOMPX4 (k, fcd->curRecLen);
	}
	max = LDCOMPX4(fcd->maxRecLen);
	if (max < k) {
		max = k;
		STCOMPX4 (max, fcd->maxRecLen);
	}
	f->record_min = min;
	f->record_max = max;
	/* Allocate cob_file fields as needed and copy from FCD */
	if (f->record == NULL
	 && fcd->recPtr != NULL
	 && k > 0) {
		f->record = cob_cache_malloc(sizeof (cob_field));
		f->record->data = fcd->recPtr;
		f->record->size = k;
		f->record->attr = &alnum_attr;
	}
#if 1 /* CHECKME: not in trunk - not needed ? */
	if (f->file_status == NULL) {
		f->file_status = cob_cache_malloc (2);
	}
#endif

	/* CHECKME: possibly only check/adjust assign + select at OPEN/GET-INFO */

	if (f->assign == NULL
	 && fcd->fnamePtr != NULL) {
		f->assign = cob_cache_malloc(sizeof (cob_field));
		f->assign->data = (unsigned char*)fcd->fnamePtr;
		f->assign->size = LDCOMPX2(fcd->fnameLen);
		f->assign->attr = &alnum_attr;
	}

	/* build select name from assign value, if missing */
	if (f->select_name == NULL
	 && f->assign != NULL) {
		const int	max_size = ((int)f->assign->size > 48)
		         	         ? 48 : (int)f->assign->size;
		char	fdname[49];
		char	*origin = (char*)f->assign->data;
		/* limit filename to last element after
		   path separator, when specified */
		for (k = max_size - 1; k; k--) {
			if (f->assign->data[k] == SLASH_CHAR
#ifdef	_WIN32
			 || f->assign->data[k] == '/'
#endif
			) {
				origin = (char *)f->assign->data + k + 1;
				break;
			}
		}
		/* now copy that until the first space/low-value up to
		   max_size as upper-case */
		for (k = 0; origin[k] && origin[k] > ' ' && k < max_size; k++) {
			fdname[k] = (char)toupper((unsigned char)origin[k]);
		}
		fdname[k] = 0;
		k++;	/* copy with trailing NUL */
		/* we don't necessarily know later if we built the name ourself,
		   so we need to cache the storage */
		f->select_name = cob_cache_malloc (k);
		memcpy ((void *)f->select_name, fdname, k);
		if (fcd_list_entry) {
			fcd_list_entry->free_select = 1;
		}
	}

	if (f->organization == COB_ORG_INDEXED) {
		if (f->keys == NULL) {
			if (fcd->kdbPtr != NULL
			 && LDCOMPX2(fcd->kdbPtr->nkeys) > 0) {
				/* Copy Key information from FCD to cob_file,
				   CHECKME: possibly only for ORG_DETERMINE + OP-DELETE-FILE ? */
				f->nkeys = LDCOMPX2(fcd->kdbPtr->nkeys);
				if (f->nkeys > MAX_FILE_KEYS) {
					/* CHECKME - Should this result in any error handling? */
					cob_runtime_warning (_("maximum keys (%d/%d) exceeded for file '%s'"),
						(int)f->nkeys, MAX_FILE_KEYS, cob_get_filename_print (f->file, 0));
					f->nkeys = MAX_FILE_KEYS;
				}
				f->keys = cob_cache_malloc (sizeof (cob_file_key) * f->nkeys);
				copy_keys_fcd_to_file (fcd, f, 0);
			} else {
				f->keys = cob_cache_malloc(sizeof (cob_file_key));
			}
		} else if (f->nkeys > 0
		        && fcd->kdbPtr != NULL
		        && LDCOMPX2(fcd->kdbPtr->nkeys) >= (int)f->nkeys) {
			copy_keys_fcd_to_file (fcd, f, 0);
		}
	}
	update_fcd_to_file (fcd, f, NULL, 0);
}

/*
 * Construct FCD based on information from 'cob_file'
 */
static FCD3 *
find_fcd (cob_file *f, int free_fcd)
{
	FCD3	*fcd;
	struct fcd_file	*ff;
	for (ff = fcd_file_list; ff; ff=ff->next) {
		if (ff->f == f) {
			if (free_fcd == -1) {
				ff->free_fcd = -1;
			}
			return ff->fcd;
		}
	}
	fcd = cob_cache_malloc (sizeof (FCD3));
	copy_file_to_fcd (f, fcd);
	ff = cob_cache_malloc (sizeof (struct fcd_file));
	ff->next = fcd_file_list;
	ff->fcd = fcd;
	ff->f = f;
	ff->free_fcd = free_fcd;
	fcd_file_list = ff;
	return fcd;
}


#if !COB_64_BIT_POINTER
/*
 * Construct FCD based on information from 'FCD2'
 */
static FCD3 *
find_fcd2 (FCD2 *fcd2)
{
	FCD3	*fcd;
	struct fcd_file	*ff;
	for (ff = fcd_file_list; ff; ff=ff->next) {
		if (ff->fcd2 == fcd2) {
			return ff->fcd;
		}
	}
	fcd = cob_cache_malloc (sizeof (FCD3));
	fcd->fcdVer = FCD_VER_64Bit;
	STCOMPX2 (sizeof (FCD3), fcd->fcdLen);
	ff = cob_cache_malloc (sizeof (struct fcd_file));
	ff->next = fcd_file_list;
	ff->fcd = fcd;
	ff->fcd2 = fcd2;
	ff->free_fcd = 2;
	fcd_file_list = ff;
	return fcd;
}

/*
 * Free FCD from 'FCD2'
 */
static void
free_fcd2 (FCD2 *fcd2)
{
	struct fcd_file	*ff, *pff;
	pff = NULL;
	for (ff = fcd_file_list; ff; ff=ff->next) {
		if (ff->fcd2 == fcd2) {
			if (pff) {
				pff->next = ff->next;
			} else {
				fcd_file_list = ff->next;
			}
			if (ff->fcd) {
				cob_cache_free ((void*)ff->fcd);
			}
			if (ff->f) {
				cob_cache_free ((void*)ff->f);
			}
			cob_cache_free ((void*)ff);
			return;
		}
		pff = ff;
	}
	return;
}

/* Convert FCD2 into FCD3 format, note: explicit no checks here
   as those have to be in EXTFH3 / fileio later */
static FCD3 *
fcd2_to_fcd3 (FCD2 *fcd2)
{
	FCD3 *fcd = find_fcd2 (fcd2);
	memcpy (fcd->fileStatus, fcd2->fileStatus, 2);
	fcd->fileOrg = fcd2->fileOrg;
	fcd->accessFlags = fcd2->accessFlags;
	fcd->openMode = fcd2->openMode;
	fcd->recordMode = fcd2->recordMode;
	fcd->fileFormat = fcd2->fileFormat;
	fcd->lockMode = fcd2->lockMode;
	fcd->otherFlags = fcd2->otherFlags;
	fcd->fstatusType = fcd2->fstatusType;
	fcd->compType = fcd2->compType;
	fcd->blockSize = fcd2->blockSize;
	fcd->gcFlags = fcd2->gcFlags;
	fcd->gcFlags |= MF_CALLFH_GNUCOBOL;
	fcd->lockMode = fcd2->lockMode;
	fcd->fsv2Flags = fcd2->fsv2Flags;
	fcd->confFlags = fcd2->confFlags;
	fcd->confFlags2 = fcd2->confFlags2;
	fcd->idxCacheSz = fcd2->idxCacheSz;
	fcd->idxCacheArea = fcd2->idxCacheArea;
	STCOMPX4 (LDCOMPX2 (fcd2->curRecLen), fcd->curRecLen);
	STCOMPX4 (LDCOMPX2 (fcd2->minRecLen), fcd->minRecLen);
	STCOMPX4 (LDCOMPX2 (fcd2->maxRecLen), fcd->maxRecLen);
	if (fcd->fileOrg == ORG_INDEXED) {
		memset (fcd->lineCount, 0, 2);
		memcpy (fcd->refKey, fcd2->refKey, 2);
	} else {
		memcpy (fcd->lineCount, fcd2->refKey, 2);
		memset (fcd->refKey, 0, 2);
	}
	memcpy (fcd->effKeyLen, fcd2->effKeyLen, 2);
	memcpy (fcd->fnameLen, fcd2->fnameLen, 2);
	memcpy (fcd->relByteAdrs, fcd2->relByteAdrs64, 8);
	fcd->fileHandle = fcd2->fileHandle2;
	fcd->recPtr = fcd2->recPtr2;
	fcd->fnamePtr = fcd2->fnamePtr2;
	fcd->kdbPtr = fcd2->kdbPtr2;
	return fcd;
}

/* Convert FCD3 to FCD2 format */
static void
fcd3_to_fcd2 (FCD3 *fcd, FCD2 *fcd2)
{
#if 0 /* Should be already set externally */
	fcd2->fcdVer = FCD2_VER;
	STCOMPX2 (sizeof (FCD2), fcd2->fcdLen);
#endif
	memcpy (fcd2->fileStatus, fcd->fileStatus, 2);
	fcd2->fileOrg = fcd->fileOrg;
	fcd2->accessFlags = fcd->accessFlags;
	fcd2->openMode = fcd->openMode;
	fcd2->recordMode = fcd->recordMode;
	fcd2->fileFormat = fcd->fileFormat;
	fcd2->lockMode = fcd->lockMode;
	fcd2->otherFlags = fcd->otherFlags;
	fcd2->fstatusType = fcd->fstatusType;
	fcd2->compType = fcd->compType;
	fcd2->blockSize = fcd->blockSize;
	fcd2->gcFlags = fcd->gcFlags;
	fcd2->fsv2Flags = fcd->fsv2Flags;
	fcd2->confFlags = fcd->confFlags;
	fcd2->confFlags2 = fcd->confFlags2;
	fcd2->idxCacheSz = fcd->idxCacheSz;
	fcd2->idxCacheArea = fcd->idxCacheArea;
	STCOMPX2 (LDCOMPX4 (fcd->curRecLen), fcd2->curRecLen);
	STCOMPX2 (LDCOMPX4 (fcd->minRecLen), fcd2->minRecLen);
	STCOMPX2 (LDCOMPX4 (fcd->maxRecLen), fcd2->maxRecLen);
	if (fcd->fileOrg == ORG_INDEXED) {
		memcpy (fcd2->refKey, fcd->refKey, 2);
	} else {
		memcpy (fcd2->refKey, fcd->lineCount, 2);
	}
	memcpy (fcd2->effKeyLen, fcd->effKeyLen, 2);
	memcpy (fcd2->fnameLen, fcd->fnameLen, 2);
	memcpy (fcd2->relByteAdrs64, fcd->relByteAdrs, 8);
	fcd2->fileHandle2 = fcd->fileHandle;
	fcd2->recPtr2 = fcd->recPtr;
	fcd2->fnamePtr2 = fcd->fnamePtr;
	fcd2->kdbPtr2 = fcd->kdbPtr;
}
#endif

/*
 * Construct cob_file based on information from 'FCD'
 */
static cob_file *
find_file (FCD3 *fcd)
{
	cob_file	*f;
	struct fcd_file	*ff;
	for (ff = fcd_file_list; ff; ff=ff->next) {
		if (ff->fcd == fcd) {
			f = ff->f;
			if (f == NULL) {
				/* entry in fcd_file_list found, but has no cob_file, create below */
				break;
			}
			/* entry in fcd_file_list found with cob_file, all done */
			return f;
		}
	}
	/* create cob_file */
	f = cob_cache_malloc (sizeof (cob_file));
	f->file_version = COB_FILE_VERSION;
	f->open_mode = COB_OPEN_CLOSED;
	f->fcd = fcd;
	/* attach it to our fcd_file_list, if not found above create a new one */
	if (!ff) {
		ff = cob_cache_malloc (sizeof (struct fcd_file));
		ff->free_fcd = 0;
		ff->next = fcd_file_list;
		ff->fcd = fcd;
		fcd_file_list = ff;
	}
	ff->f = f;
	copy_fcd_to_file (fcd, f, ff);

	return f;
}

/*
 * If record area not allocated then allocate it
 * If record address has changed then adjust accordingly
 *                       including the INDEXED keys
 */
static void
update_record_and_keys_if_necessary (cob_file * f, FCD3 *fcd)
{
	if (f->record == NULL) {
		/* that's actually an error, it seems */
		return;
	}
	if (f->record->data != fcd->recPtr
	 || f->record->data == NULL) {
		if (fcd->recPtr != NULL) {
			f->record->data = fcd->recPtr;
		} else {
			f->record->data = cob_cache_malloc (f->record_max + 1);
			/* CHECKME: is that somewhere freed? */
		}
		f->record->size = LDCOMPX4(fcd->curRecLen);
		f->record->attr = &alnum_attr;
#if 0	/* this disables some expected status 44
		   (the min/max may only be set during OPEN) */
		f->record_min = LDCOMPX4(fcd->minRecLen);
		f->record_max = LDCOMPX4(fcd->maxRecLen);
#endif
#if 1	/* this disables some expected status 44
		   and SIGSEGVs if the actual data is only
		   curRecLen long (+ accessed longer) */
		if (f->record->size < f->record_min)
			f->record->size = f->record_min;
		if (f->record->size > f->record_max)
			f->record->size = f->record_max;
#endif
		if (fcd->fileOrg == ORG_INDEXED) {
			copy_keys_fcd_to_file (fcd, f, 1);
		}
	}
}

static void
save_fcd_status (FCD3 *fcd, int sts)
{
	struct fcd_file	*ff;
	for (ff = fcd_file_list; ff; ff=ff->next) {
		if (ff->fcd == fcd) {
			ff->sts = sts;
			return;
		}
	}
}

/*
 * NOTES: It would be best if 'cob_file' had a pointer to the full/complete file name
 *        ISAM & BDB already keep this in a separate structure
 *        The filename should be passed via EXTFH interface
 */

/*
 * OPEN file
 */
void
cob_extfh_open (EXTFH_FUNC callfh, cob_file *f,
	const int mode, const int sharing, cob_field *fnstatus)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	sts;

	COB_UNUSED (sharing);

	f->last_operation = COB_LAST_OPEN;
	fcd = find_fcd (f, 1);
	f->last_open_mode = (unsigned char)mode;
	if (mode == COB_OPEN_OUTPUT)
		STCOMPX2(OP_OPEN_OUTPUT, opcode);
	else if (mode == COB_OPEN_I_O)
		STCOMPX2(OP_OPEN_IO, opcode);
	else if (mode == COB_OPEN_EXTEND)
		STCOMPX2(OP_OPEN_EXTEND, opcode);
	else
		STCOMPX2(OP_OPEN_INPUT, opcode);

	/* Keep table of 'fcd' created */
	sts = callfh (opcode, fcd);
	if (f->file_status) {
		if (memcmp(f->file_status,"00",2) == 0
		 || memcmp(f->file_status,"05",2) == 0) {
			fcd->openMode &= ~OPEN_NOT_OPEN;
		}
	} else {
		fcd->openMode &= ~OPEN_NOT_OPEN;
	}
	update_fcd_to_file (fcd, f, fnstatus, 1);
	save_fcd_status (fcd, sts);
}

/*
 * CLOSE file
 */
void
cob_extfh_close (EXTFH_FUNC callfh, cob_file *f,
	cob_field *fnstatus, const int opt, const int remfil)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	struct fcd_file	*ff,*pff;

	COB_UNUSED (remfil);

	f->last_operation = COB_LAST_CLOSE;
	fcd = find_fcd (f, 1);
	STCOMPX4 (opt, fcd->opt);

	switch (opt) {
	case COB_CLOSE_LOCK:
		STCOMPX2 (OP_CLOSE_LOCK, opcode);
		break;
	case COB_CLOSE_NO_REWIND:
		STCOMPX2 (OP_CLOSE_NO_REWIND, opcode);
		break;
	case COB_CLOSE_UNIT:
		STCOMPX2 (OP_CLOSE_REEL, opcode);
		break;
	case COB_CLOSE_UNIT_REMOVAL:
		STCOMPX2 (OP_CLOSE_REMOVE, opcode);
		break;
	default:
		STCOMPX2 (OP_CLOSE, opcode);
		break;
	}

	/* Keep table of 'fcd' created */
	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);

	/* drop internal FCD entry if file was closed */
	if (f->open_mode == COB_OPEN_CLOSED) {
		pff = NULL;
		for (ff = fcd_file_list; ff; ff=ff->next) {
			if (ff->fcd == fcd) {
				if (ff->free_fcd == -1) {
					break;
				}
				if (pff) {
					pff->next = ff->next;
				} else {
					fcd_file_list = ff->next;
				}
				if (ff->free_fcd) {
					if (ff->fcd->fnamePtr != NULL) {
						cob_cache_free ((void*)(ff->fcd->fnamePtr));
					}
					cob_cache_free((void*)ff->fcd);
				} else {
					cob_cache_free((void*)ff->f);
				}
				cob_cache_free((void*)ff);
				break;
			}
			pff = ff;
		}
	}
}

/*
 * START
 */
void
cob_extfh_start (EXTFH_FUNC callfh, cob_file *f,
	const int cond, cob_field *key, cob_field *keysize, cob_field *fnstatus)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	recn;
	int	keyn,keylen,partlen;

	f->last_operation = COB_LAST_START;
	fcd = find_fcd (f, 1);
	if (f->organization == COB_ORG_INDEXED) {
		keyn = cob_findkey(f,key,&keylen,&partlen);
		STCOMPX2(keyn, fcd->refKey);
		if (keysize)
			partlen = cob_get_int (keysize);
		STCOMPX2(partlen, fcd->effKeyLen);
		STCOMPX2(keyn, fcd->refKey);
	} else if (f->organization == COB_ORG_RELATIVE) {
		memset(fcd->relKey,0,sizeof (fcd->relKey));
		recn = cob_get_int(f->keys[0].field);
		STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
	}

	switch (cond) {
	case COB_EQ:	STCOMPX2(OP_START_EQ, opcode); break;
	case COB_GE:	STCOMPX2(OP_START_GE, opcode); break;
	case COB_LE:	STCOMPX2(OP_START_LE, opcode); break;
	case COB_GT:	STCOMPX2(OP_START_GT, opcode); break;
	case COB_LT:	STCOMPX2(OP_START_LT, opcode); break;
	case COB_FI:	STCOMPX2(OP_START_FI, opcode); break;
	case COB_LA:	STCOMPX2(OP_START_LA, opcode); break;
	default:
			STCOMPX2(OP_START_EQ_ANY, opcode); break;
	}

	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);
}

/*
 * READ
 */
void
cob_extfh_read (EXTFH_FUNC callfh, cob_file *f,
	cob_field *key, cob_field *fnstatus, const int read_opts)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	recn;
	int	keyn,keylen,partlen;

	f->last_operation = COB_LAST_READ;
	fcd = find_fcd (f, 1);
	STCOMPX4 (read_opts, fcd->opt);
	if (key == NULL) {
		f->last_operation = COB_LAST_READ_SEQ;
		if ((read_opts & COB_READ_PREVIOUS)) {
			STCOMPX2(OP_READ_PREV, opcode);
		} else {
			STCOMPX2(OP_READ_SEQ, opcode);
		}
		if (f->organization == COB_ORG_RELATIVE) {
			memset (fcd->relKey, 0, sizeof (fcd->relKey));
			recn = cob_get_int (f->keys[0].field);
			STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
			if (f->access_mode != COB_ACCESS_SEQUENTIAL)
				STCOMPX2(OP_READ_RAN, opcode);
		}
	} else if (f->organization == COB_ORG_INDEXED) {
		keyn = cob_findkey (f, key, &keylen, &partlen);
		STCOMPX2(keyn, fcd->refKey);
		STCOMPX2(keylen, fcd->effKeyLen);
		STCOMPX2(OP_READ_RAN, opcode);
	} else if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey, 0, sizeof (fcd->relKey));
		recn = cob_get_int (key);
		STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
		STCOMPX2(OP_READ_RAN, opcode);
	} else {
		STCOMPX2(OP_READ_SEQ, opcode);
	}

	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);
}

/*
 * READ next
 */
void
cob_extfh_read_next (EXTFH_FUNC callfh, cob_file *f,
	cob_field *fnstatus, const int read_opts)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	recn;

	f->last_operation = COB_LAST_READ_SEQ;
	fcd = find_fcd (f, 1);
	STCOMPX4(read_opts, fcd->opt);
	if ((read_opts & COB_READ_PREVIOUS)) {
		STCOMPX2(OP_READ_PREV, opcode);
	} else {
		STCOMPX2(OP_READ_SEQ, opcode);
	}
	if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey, 0, sizeof (fcd->relKey));
		recn = cob_get_int (f->keys[0].field);
		STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
	}

	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);
}
/*
 * WRITE
 */
void
cob_extfh_write (EXTFH_FUNC callfh, cob_file *f,
	cob_field *rec, const int opt, cob_field *fnstatus, const unsigned int check_eop)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	recn;

	f->last_operation = COB_LAST_WRITE;
	fcd = find_fcd (f, 1);
	STCOMPX2(OP_WRITE, opcode);
	STCOMPX2(check_eop, fcd->eop);
	STCOMPX4(opt, fcd->opt);
	if (f->variable_record) {
		f->record->size = (size_t)cob_get_int (f->variable_record);
		if (unlikely(f->record->size > rec->size)) {
			f->record->size = rec->size;
		}
	} else {
		f->record->size = rec->size;
	}
	STCOMPX4(f->record->size,fcd->curRecLen);
	fcd->recPtr = rec->data;
	if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey, 0, sizeof (fcd->relKey));
		recn = cob_get_int (f->keys[0].field);
		STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
	}

	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);
}

/*
 * REWRITE
 */
void
cob_extfh_rewrite (EXTFH_FUNC callfh, cob_file *f,
	cob_field *rec, const int opt, cob_field *fnstatus)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	recn;

	f->last_operation = COB_LAST_REWRITE;
	fcd = find_fcd (f, 1);
	STCOMPX2 (OP_REWRITE, opcode);
	STCOMPX4 (opt, fcd->opt);
	fcd->recPtr = rec->data;
	if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey ,0, sizeof (fcd->relKey));
		recn = cob_get_int (f->keys[0].field);
		STCOMPX4 (recn, LSUCHAR (fcd->relKey + 4));
	}
	STCOMPX4(rec->size,fcd->curRecLen);
	fcd->recPtr = rec->data;
	if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey, 0, sizeof (fcd->relKey));
		recn = cob_get_int (f->keys[0].field);
		STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
	}

	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);
}

/*
 * DELETE
 */
void
cob_extfh_delete (EXTFH_FUNC callfh, cob_file *f,
	cob_field *fnstatus)
{
	unsigned char opcode[2];
	FCD3	*fcd;
	int	recn;

	f->last_operation = COB_LAST_DELETE;
	fcd = find_fcd (f, 1);
	STCOMPX2 (OP_DELETE, opcode);
	if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey, 0, sizeof (fcd->relKey));
		recn = cob_get_int (f->keys[0].field);
		STCOMPX4 (recn, LSUCHAR(fcd->relKey + 4));
	}
	if (f->organization == COB_ORG_RELATIVE) {
		memset (fcd->relKey, 0, sizeof (fcd->relKey));
		recn = cob_get_int (f->keys[0].field);
		STCOMPX4(recn, LSUCHAR(fcd->relKey+4));
	}

	(void)callfh (opcode, fcd);
	update_fcd_to_file (fcd, f, fnstatus, 0);
}

/* COBOL wrapper for EXTFH call to prevent warnings about FCD3 structure
   with additional checks */
int
cob_sys_extfh (const void *opcode_ptr, void *fcd_ptr)
{
	FCD3 *fcd = (FCD3 *) fcd_ptr;

	COB_CHK_PARMS (EXTFH, 2);

	if (cobglobptr->cob_call_params < 2
	 || !COB_MODULE_PTR->cob_procedure_params[0]
	 || !COB_MODULE_PTR->cob_procedure_params[1]
	 || COB_MODULE_PTR->cob_procedure_params[1]->size < 2) {
		cob_set_exception (COB_EC_PROGRAM_ARG_MISMATCH);
		return 1;	/* correct? */
	}
	if (COB_MODULE_PTR->cob_procedure_params[0]->size < 2
	 || COB_MODULE_PTR->cob_procedure_params[1]->size < 5) {
		fcd->fileStatus[0] = '9';
		fcd->fileStatus[1] = 161;
		cob_set_exception (COB_EC_PROGRAM_ARG_MISMATCH);
		return 1;	/* correct? */
	}

#if !COB_64_BIT_POINTER	/* Only FCD3 is accepted for 64 bit, otherwise we can convert */
	if (COB_MODULE_PTR->cob_procedure_params[1]->size >= sizeof (FCD2)
	 && fcd->fcdVer == FCD2_VER) {
		/* EXTFH with auto-conversion FCD2<->FCD3*/
		int retsts = EXTFH ((unsigned char *)opcode_ptr, fcd);
		if (retsts) {
			cob_set_exception (COB_EC_PROGRAM_ARG_MISMATCH);
		}
		return retsts;
	}
#endif

	if (COB_MODULE_PTR->cob_procedure_params[1]->size < sizeof (FCD3)
	 || fcd->fcdVer != FCD_VER_64Bit) {
		fcd->fileStatus[0] = '9';
		fcd->fileStatus[1] = 161;
		cob_set_exception (COB_EC_PROGRAM_ARG_MISMATCH);
		if (fcd->fcdVer != FCD_VER_64Bit) {
			cob_runtime_warning (_("ERROR: EXTFH called with FCD version %d"), fcd->fcdVer);
		}
		return 1;	/* correct? */
	}
	return EXTFH3 ((unsigned char *)opcode_ptr, fcd);
}

/*
 * Sync FCD3 values to cob_file values
 */
static void
cob_fcd_file_sync (cob_file *f, char *external_file_open_name)
{
	COB_UNUSED (external_file_open_name);
	copy_fcd_to_file (f->fcd, f, NULL);
}

/*
 * Sync cob_file values to FCD3 values
 */
static void
cob_file_fcd_sync (cob_file *f)
{
	if (f->last_operation == COB_LAST_OPEN) {
		copy_file_to_fcd (f, f->fcd);
	} else {
		update_file_to_fcd (f, f->fcd, NULL);
	}
	return;
}
/*
 * Return address of FH--FCD for the given file
 * Create the FCD3 as needed
 */
void
cob_file_fcd_adrs (cob_file *f, void *pfcd)
{
	FCD3	*fcd = NULL;
	/* LCOV_EXCL_START */
	if (f == NULL) {
		cob_runtime_error (_("invalid internal call of %s"), "cob_file_fcd_adrs");
		cob_hard_failure_internal ("libcob");
	}
	/* LCOV_EXCL_STOP */
	if (f->fcd == NULL) {
		f->fcd = find_fcd (f, -1);
	}
	fcd = f->fcd;
	if (fcd->openMode == OPEN_NOT_OPEN) {
		cob_pre_open (f);
	}
	if (fcd->kdbPtr == NULL) {
		copy_file_to_fcd (f, fcd);
	}
	memcpy (pfcd, &f->fcd, sizeof (void *));
	return;
}

/*
 * Return address of FH--KEYDEF for the given file
 * Create the FCD3 is needed
 */
void
cob_file_fcdkey_adrs (cob_file *f, void *pkey)
{
	FCD3	*fcd = NULL;
	/* LCOV_EXCL_START */
	if (f == NULL) {
		cob_runtime_error (_("invalid internal call of %s"), "cob_file_fcdkey_adrs");
		cob_hard_failure_internal ("libcob");
	}
	/* LCOV_EXCL_STOP */
	cob_file_fcd_adrs (f, &fcd);
	memcpy (pkey, &f->fcd->kdbPtr, sizeof (void *));
	return;
}

/*
 * EXTFH: maybe called by user own 'callfh' routine
 *        to call normal fileio routine in fileio.c
 */
int
EXTFH (unsigned char *opcode, FCD3 *fcd)
{
	if (opcode == NULL || fcd == NULL) {
		cob_runtime_warning (_("call to '%s' with invalid parameter '%s'"),
			"EXTFH", opcode == NULL ? "opcode" : "fcd");
		return -1;
	}
#if !COB_64_BIT_POINTER
	if (fcd->fcdVer == FCD2_VER) {
		int		rtnsts, opcd;
		FCD2 *fcd2 = (FCD2 *) fcd;

		fcd = fcd2_to_fcd3 (fcd2);
		if (fcd == NULL) {
			cob_runtime_warning (_("call to '%s' with invalid parameter '%s'"),
				"EXTFH", "fcd");
			return -1;
		}
		rtnsts = EXTFH3 (opcode, fcd);
		/* Convert FCD3 back to FCD2 format */
		fcd3_to_fcd2 (fcd, fcd2);

		if (*opcode == 0xFA) {
			opcd = 0xFA00 + opcode[1];
		} else {
			opcd = opcode[1];
		}

		if (opcd == OP_CLOSE) {
			free_fcd2 (fcd2);
		}

		return rtnsts;
	}
#endif
	return EXTFH3 (opcode, fcd);
}

static void
update_key_from_fcd (cob_file *f, FCD3 *fcd, cob_field *kf)
{
	if (fcd->fileOrg == ORG_INDEXED) {
		const int k = LDCOMPX2 (fcd->refKey);
		const int keylen = LDCOMPX2 (fcd->effKeyLen);
		if (k >= 0
		 && k <= (int)f->nkeys
		 && f->keys[k].field) {
			cob_field *key = f->keys[k].field;
#if 0	/* the following sets up the _real_ key data,
	   but the functions called afterwards look out for
	   the "intermediate" key field; therefore leave as-is */
			kf->size = key->size;
			kf->attr = key->attr;
			if (f->keys[k].count_components <= 1) {
				kf->data = f->record->data + f->keys[k].offset;
			} else {
				kf->data = key->data;
			}
#else
			/* copy over key field's attributes and data pointer */
			memcpy (kf, key, sizeof (cob_field));
#endif
		} else {
			/* CHECKME: Shouldn't this just result in an error? */
			static unsigned char	keywrk[80]; 	/* key data used for IDX, if not passed */
			memset (keywrk, 0, sizeof (keywrk));
			kf->size = sizeof (keywrk);
			kf->attr = &alnum_attr;
			kf->data = keywrk;
		}
		if (keylen != 0
		 && keylen < kf->size) {
			kf->size = keylen;
		}
	} else
	if (fcd->fileOrg == ORG_RELATIVE) {
		cob_field *rel_key = f->keys[0].field;
		/* set value in the key field (several functions don't pass this outside of "f") */
		cob_set_int (rel_key, LDCOMPX4 (LSUCHAR (fcd->relKey + 4)));
		/* copy over key field's attributes and data pointer */
		memcpy (kf, rel_key, sizeof (cob_field));
	}
}

/*
 * EXTFH: internal routine
 */
static int
EXTFH3 (unsigned char *opcode, FCD3 *fcd)
{
	/* TODO check CODE-SET conversion for lsq/seq read/write */

	int	opcd,sts,opts,eop,k;
	unsigned char	fnstatus[2];	/* storage for local file status field */
	/* different cob_fields as some ABI functions operate on those */
	cob_field fs[1];
	cob_field key[1];
	cob_file *f;

	if (fcd->fcdVer != FCD_VER_64Bit) {
		fcd->fileStatus[0] = '9';
		fcd->fileStatus[1] = 161;
		cob_runtime_warning (_("ERROR: EXTFH called with FCD version %d"), fcd->fcdVer);
		return 1;
	}
	sts = opts = 0;
	/* create a local file status field as different ABI functions expect it */
	fs->data = fnstatus;
	fs->size = sizeof (fnstatus);
	fs->attr = &alnum_attr;
#if 0	/* why? */
	memcpy (fnstatus, "00", 2);
	memcpy (fcd->fileStatus, "00", 2);
#endif

	if (cobglobptr == NULL) {	/* Auto Init GnuCOBOL runtime */
		cob_init (0, NULL);
		/* COB_MODULE_PTR (part of cobglobptr structure) was not set,
		   add to allow tracing and to get better messages on fileio errors */
		COB_MODULE_PTR = cob_malloc( sizeof (cob_module) );
		COB_MODULE_PTR->module_name = "GnuCOBOL-fileio";
		COB_MODULE_PTR->module_source = "GnuCOBOL-fileio";
		COB_MODULE_PTR->module_formatted_date = "2023/02/06 12:01:20";
	}

	if (*opcode == 0xFA) {
		opcd = 0xFA00 + opcode[1];
	} else {
		opcd = opcode[1];
	}

	/* Look for fcd in table and if found use associated 'cob_file' after copying values over */
	/* If fcd is not found, then 'callfh' created it, so create a new 'cob_file' and table that */
	f = find_file (fcd);

	update_record_and_keys_if_necessary (f, fcd);

org_handling:
	switch (fcd->fileOrg) {
	case ORG_INDEXED:
		f->organization = COB_ORG_INDEXED;
		break;
	case ORG_RELATIVE:
		f->organization = COB_ORG_RELATIVE;
		break;
	case ORG_SEQ:
		f->organization = COB_ORG_SEQUENTIAL;
		break;
	case ORG_LINE_SEQ:
		f->organization = COB_ORG_LINE_SEQUENTIAL;
		break;
	case ORG_DETERMINE:
		if (opcd == OP_GETINFO) {
			if (fcd->fnamePtr) {
				k = strlen (fcd->fnamePtr);
				if (k > LDCOMPX2 (fcd->fnameLen)) {
					k = LDCOMPX2 (fcd->fnameLen);
				}
				while (k > 0 && fcd->fnamePtr[k-1] == ' ') {
					--k;
				}
				STCOMPX2(k,fcd->fnameLen);
				memcpy (file_open_name, fcd->fnamePtr, k);
				file_open_name[k] = 0;
#if 0	/* GC 4.x+ only */
				f->flag_auto_type = 1;
				f->flag_keycheck = 0;
#endif
				if (f->record == NULL
				 && fcd->recPtr != NULL
				 && LDCOMPX4 (fcd->curRecLen) > 0) {
					f->record = cob_cache_malloc (sizeof (cob_field));
					f->record->data = fcd->recPtr;
					f->record->attr = &alnum_attr;
					f->record->size = LDCOMPX4 (fcd->maxRecLen);
					f->record_min = LDCOMPX4 (fcd->minRecLen);
					f->record_max = LDCOMPX4 (fcd->maxRecLen);
				}
				cob_chk_file_mapping ();
#if 0	/* GC 4.x+ only */
				f->organization = COB_ORG_MAX;	/* To Force file.dd to be processed */
				sts = cob_read_dict (f, fname, 1);
				if (sts == -1) { /* Not present; check file */
					int ftype = indexed_file_type (f, fname);
					if (ftype >= 0) {
						f->io_routine = (unsigned char) ftype;
						f->organization = COB_ORG_INDEXED;
						return 0;
					}
				}
#endif
			}
			copy_file_to_fcd (f, fcd);
			return sts;
		}
		/* if we already registered this FCD to a file we can copy the old type */
		if (f->organization == COB_ORG_INDEXED) {
			fcd->fileOrg = ORG_INDEXED;
		} else if (f->organization == COB_ORG_SEQUENTIAL) {
			fcd->fileOrg = ORG_SEQ;
		} else if (f->organization == COB_ORG_LINE_SEQUENTIAL) {
			fcd->fileOrg = ORG_LINE_SEQ;
		} else if (f->organization == COB_ORG_RELATIVE) {
			fcd->fileOrg = ORG_RELATIVE;
		}
		if (fcd->fileOrg != ORG_DETERMINE) {
			goto org_handling;
#if 0
		} else {
			/* TODO: magic to get file type, for example try to idx-open the file */
			if (fcd->fileOrg != ORG_DETERMINE) {
				goto org_handling;
			}
#endif
		}
		/* Fall through */
	default:
		fcd->fileStatus[0] = '9';
		fcd->fileStatus[1] = 161;
		cob_runtime_warning (_("ERROR: EXTFH called with wrong file organization %d"), fcd->fileOrg);
		return -1;
	}

	if (fcd->fnamePtr == NULL) {
		fcd->fileStatus[0] = '9';
		fcd->fileStatus[1] = 141;
		cob_runtime_warning (_("ERROR: EXTFH called with no %s pointer"),"filename");
		return -1;
	}

#if 0	/* this disables some expected status 44
	   and SIGSEGV if the actual data is only
	   record_min long (+ accessed longer) */
	if (f->record
	 && f->record->size < f->record_min) {
		f->record->size = f->record_min;
	}
#endif

	/* handle OPEN/CLOSE operations */

	switch (opcd) {
	case OP_OPEN_INPUT:
	case OP_OPEN_INPUT_NOREWIND:
	case OP_OPEN_INPUT_REVERSED:
		cob_open (f, COB_OPEN_INPUT, 0, fs);
		if (f->organization == COB_ORG_INDEXED
		 && f->file_status[0] == '0') {	/* 00 or 05 are both ok */
			f->open_mode = COB_OPEN_INPUT;
		}
		f->record_min = LDCOMPX4(fcd->minRecLen);
		f->record_max = LDCOMPX4(fcd->maxRecLen);
		STCOMPX4(f->record_max,fcd->curRecLen);
		update_file_to_fcd (f, fcd, fnstatus);
#if 0 /* Simon: general mapping needed, depending
	 on a compile time switch (also for other dialects)
	 --> no "single place extension" here */
		if (f->organization == COB_ORG_INDEXED
		 && memcmp (f->file_status, "61", 2) == 0) {/* 61 --> 9A for MF */
			memcpy (fcd->fileStatus,"9A", 2);
		}
#endif
		return sts;

	case OP_OPEN_OUTPUT:
	case OP_OPEN_OUTPUT_NOREWIND:
		cob_open (f, COB_OPEN_OUTPUT, 0, fs);
		if (f->organization == COB_ORG_INDEXED
		 && f->file_status[0] == '0') {	/* 00 or 05 are both ok */
			f->open_mode = COB_OPEN_OUTPUT;
		}
		update_file_to_fcd (f, fcd, fnstatus);
#if 0 /* Simon: general mapping needed, depending
	 on a compile time switch (also for other dialects)
	 --> no "single place extension" here */
		if (f->organization == COB_ORG_INDEXED
		 && memcmp (f->file_status, "61", 2) == 0) {/* 61 --> 9A for MF */
			memcpy (fcd->fileStatus,"9A", 2);
		}
#endif
		return sts;

	case OP_OPEN_IO:
		cob_open (f, COB_OPEN_I_O, 0, fs);
		if (f->organization == COB_ORG_INDEXED
		 && (memcmp (f->file_status, "00", 2) == 0
		  || memcmp (f->file_status, "05", 2) == 0
		  || memcmp (f->file_status, "35", 2) == 0)) {
			f->open_mode = COB_OPEN_I_O;
		}
		update_file_to_fcd (f, fcd, fnstatus);
#if 0 /* Simon: general mapping needed, depending
	 on a compile time switch (also for other dialects)
	 --> no "single place extension" here */
		if (f->organization == COB_ORG_INDEXED
		 && memcmp (f->file_status, "61", 2) == 0) {/* 61 --> 9A for MF */
			memcpy (fcd->fileStatus,"9A", 2);
		}
#endif
		return sts;

	case OP_OPEN_EXTEND:
		cob_open (f, COB_OPEN_EXTEND, 0, fs);
		if (f->organization == COB_ORG_INDEXED
		 && f->file_status[0] == '0') {	/* 00 or 05 are both ok */
			f->open_mode = COB_OPEN_EXTEND;
		}
		update_file_to_fcd (f, fcd, fnstatus);
#if 0 /* Simon: general mapping needed, depending
	 on a compile time switch (also for other dialects)
	 --> no "single place extension" here */
		if (f->organization == COB_ORG_INDEXED
		 && memcmp (f->file_status, "61", 2) == 0) {/* 61 --> 9A for MF */
			memcpy (fcd->fileStatus,"9A", 2);
		}
#endif
		return sts;

	case OP_CLOSE:
		cob_close (f, fs, COB_CLOSE_NORMAL, 0);
		update_file_to_fcd (f, fcd, fnstatus);
		return sts;

	case OP_CLOSE_REEL:
		cob_close (f, fs, COB_CLOSE_UNIT, 0);
		update_file_to_fcd (f, fcd, fnstatus);
		return sts;

	case OP_CLOSE_LOCK:
		cob_close (f, fs, COB_CLOSE_LOCK, 0);
		update_file_to_fcd (f, fcd, fnstatus);
		return sts;

	case OP_CLOSE_REMOVE:
		cob_close (f, fs, COB_CLOSE_UNIT_REMOVAL, 0);
		update_file_to_fcd (f, fcd, fnstatus);
		return sts;

	case OP_CLOSE_NO_REWIND:
	case OP_CLOSE_NOREWIND:
		cob_close (f, fs, COB_CLOSE_NO_REWIND, 0);
		update_file_to_fcd (f, fcd, fnstatus);
		return sts;

	case OP_FLUSH:
		cob_sync (f);
		return sts;

	case OP_DELETE_FILE:
		cob_delete_file (f, fs);
		memcpy (fcd->fileStatus, fnstatus, 2);
		return sts;

	case OP_GETINFO:			/* Nothing needed here */
		return sts;

	case OP_COMMIT:
		cob_commit ();
		return sts;

	case OP_ROLLBACK:
		cob_rollback ();
		return sts;
	}

	/* handle record related operations */

	if (fcd->recPtr == NULL) {
		fcd->fileStatus[0] = '9';
		fcd->fileStatus[1] = 141;
		cob_runtime_warning (_("ERROR: EXTFH called with no %s pointer; Function %d"),
						"record", opcd & 0xFF);
		return -1;
	}

#if 0	/* CHECKME: why should we adjust the access mode?
	If wrong file, status should be raised in the following functions */
	if (f->organization == COB_ORG_INDEXED
	&& (f->open_mode == COB_OPEN_I_O
	 || f->open_mode == COB_OPEN_OUTPUT)) {
		fcd->accessFlags = ACCESS_DYNAMIC;
		f->access_mode = COB_ACCESS_DYNAMIC;
	}
#endif

	switch (opcd) {
	case OP_READ_PREV:
	case OP_READ_PREV_LOCK:
	case OP_READ_PREV_NO_LOCK:
	case OP_READ_PREV_KEPT_LOCK:
		opts = COB_READ_PREVIOUS;
		if (opcd == OP_READ_PREV_LOCK)
			opts |= COB_READ_LOCK;
		else if (opcd == OP_READ_PREV_NO_LOCK)
			opts |= COB_READ_NO_LOCK;
		else if (opcd == OP_READ_PREV_KEPT_LOCK)
			opts |= COB_READ_KEPT_LOCK;
		cob_read_next (f, fs, opts);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_READ_SEQ:
	case OP_READ_SEQ_LOCK:
	case OP_READ_SEQ_NO_LOCK:
	case OP_READ_SEQ_KEPT_LOCK:
		opts = COB_READ_NEXT;
		if (opcd == OP_READ_SEQ_LOCK)
			opts |= COB_READ_LOCK;
		else if (opcd == OP_READ_SEQ_NO_LOCK)
			opts |= COB_READ_NO_LOCK;
		else if (opcd == OP_READ_SEQ_KEPT_LOCK)
			opts |= COB_READ_KEPT_LOCK;
		cob_read_next (f, fs, opts);
		update_file_to_fcd (f, fcd, NULL);
		break;

	case OP_STEP_NEXT:
	case OP_STEP_NEXT_LOCK:
	case OP_STEP_NEXT_NO_LOCK:
	case OP_STEP_NEXT_KEPT_LOCK:
		/* use READ as an alias for STEP */
		opts = COB_READ_NEXT;
		/* FIXME "the current record pointer is not changed with STEP",
		   so either store on first STEP / restore on first non-STEP;
		   or implement step routines */
		if (opcd == OP_STEP_NEXT_LOCK)
			opts |= COB_READ_LOCK;
		else if (opcd == OP_STEP_NEXT_NO_LOCK)
			opts |= COB_READ_NO_LOCK;
		else if (opcd == OP_STEP_NEXT_KEPT_LOCK)
			opts |= COB_READ_KEPT_LOCK;
		cob_read_next (f, fs, opts);
		update_file_to_fcd (f, fcd, NULL);
		break;

	case OP_STEP_FIRST:
	case OP_STEP_FIRST_LOCK:
	case OP_STEP_FIRST_NO_LOCK:
	case OP_STEP_FIRST_KEPT_LOCK:
		/* use READ as an alias for STEP */
		opts = COB_READ_FIRST;
		/* FIXME "the current record pointer is not changed with STEP",
		   so either store on first STEP / restore on first non-STEP;
		   or implement step routines */
		if (opcd == OP_STEP_FIRST_LOCK)
			opts |= COB_READ_LOCK;
		else if (opcd == OP_STEP_FIRST_NO_LOCK)
			opts |= COB_READ_NO_LOCK;
		else if (opcd == OP_STEP_FIRST_KEPT_LOCK)
			opts |= COB_READ_KEPT_LOCK;
		cob_read_next (f, fs, opts);
		update_file_to_fcd (f, fcd, NULL);
		break;

	case OP_READ_DIR:
	case OP_READ_DIR_LOCK:
	case OP_READ_DIR_NO_LOCK:
	case OP_READ_DIR_KEPT_LOCK:
		/* CHECKME: is this handling correct? */
		/* Fall through */

	case OP_READ_RAN:
	case OP_READ_RAN_LOCK:
	case OP_READ_RAN_NO_LOCK:
	case OP_READ_RAN_KEPT_LOCK:
		opts = LDCOMPX4(fcd->opt);
		if (opcd == OP_READ_RAN_LOCK)
			opts |= COB_READ_LOCK;
		else if (opcd == OP_READ_RAN_NO_LOCK)
			opts |= COB_READ_NO_LOCK;
		else if (opcd == OP_READ_RAN_KEPT_LOCK)
			opts |= COB_READ_KEPT_LOCK;
		update_key_from_fcd (f, fcd, key);
		cob_read (f, key, fs, opts);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_WRITE: {
		cob_field rec[1];
		rec->data = fcd->recPtr;
		rec->size = LDCOMPX4 (fcd->curRecLen);
		rec->attr = &alnum_attr;
#if 0	/* Simon: min/max from FCD may only be accessed on OPEN */
		if (f->record
		 && rec->size >= LDCOMPX4(fcd->minRecLen)
		 && rec->size <= LDCOMPX4(fcd->maxRecLen)) {
			f->record->size = rec->size;
		}
#endif
#if 1	/* Simon: breaks status 44 and
	   can lead to SIGSEGV if there's only curRecLen
	   data available */
		if (rec->size < f->record_min) {
			rec->size = f->record_min;
		}
#endif
		eop = LDCOMPX2(fcd->eop);
		opts = LDCOMPX4(fcd->opt);
		update_key_from_fcd (f, fcd, key);
		cob_write (f, rec, opts, fs, eop);
		update_file_to_fcd (f, fcd, fnstatus);
		break;
	}

	case OP_REWRITE: {
		cob_field rec[1];
		rec->data = fcd->recPtr;
		rec->size = LDCOMPX4 (fcd->curRecLen);
		rec->attr = &alnum_attr;
#if 0	/* Simon: min/max from FCD may only be accessed on OPEN */
		if (f->record
			&& rec->size >= LDCOMPX4 (fcd->minRecLen)
			&& rec->size <= LDCOMPX4 (fcd->maxRecLen)) {
			f->record->size = rec->size;
		}
#endif
#if 1	/* Simon: breaks status 44 and
	   can lead to SIGSEGV if there's only curRecLen
	   data available */
		if (rec->size < f->record_min) {
			rec->size = f->record_min;
		}
#endif
		opts = LDCOMPX4(fcd->opt);
		update_key_from_fcd (f, fcd, key);
		cob_rewrite (f, rec, opts, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;
	}

	case OP_DELETE:
		update_key_from_fcd (f, fcd, key);
		cob_delete (f, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_EQ:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_EQ, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_GE:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_GE, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_LE:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_LE, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_LT:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_LT, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_GT:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_GT, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_FI:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_FI, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_START_LA:
		update_key_from_fcd (f, fcd, key);
		cob_start (f, COB_LA, key, NULL, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	case OP_UNLOCK_REC:
		cob_unlock_records (f, fs);
		update_file_to_fcd (f, fcd, fnstatus);
		break;

	/* Similar for other possible 'opcode' values */
	default:
		fcd->fileStatus[0] = '9';
#if 0	/* MF seems to return 142 file not open, possibly only until opened;
	   we use 100->invalid file operation */
		fcd->fileStatus[1] = 142;
#else
		fcd->fileStatus[1] = 100;
#endif
		cob_runtime_warning (_("ERROR: EXTFH called with unknown Function %d"),
				opcd & 0xFF);
		/* MF does not set the return-code in this case - we possible want to do that */
		break;
	}
	return sts;
}


char *
cob_path_to_absolute (const char *path)
{
	char *abs_path = NULL;
	if (path) {
#if	defined(HAVE_CANONICALIZE_FILE_NAME)
		/* Returns malloced path or NULL */
		abs_path = canonicalize_file_name (path);
#elif	defined(HAVE_REALPATH)
		char	*s;

		s = cob_malloc ((size_t)COB_NORMAL_BUFF);
		if (realpath (path, s) != NULL) {
			abs_path = cob_strdup (s);
		}
		cob_free (s);
#elif	defined	(_WIN32)
		/* Returns malloced path or NULL */
		abs_path = _fullpath (NULL, path, 1);
#endif
		if (!abs_path) {
			abs_path = cob_strdup (path);
		}
	}
	return abs_path;
}

/* ============================================ */
/*                heap functions                */
/* ============================================ */


static int
create_first_segment (PHEAP_ENTRY ptr_heap)
{
	const unsigned int	data_size = ptr_heap->alloc_size - sizeof(SEG_HDR);
	PSEG_HDR	ptr_seg = cob_fast_malloc (ptr_heap->alloc_size);

	if (ptr_seg == NULL) {
		return INSUFFICIENT_MEMORY;
	}

/*	====> first populate HEAP_ENTRY					*/

	ptr_heap->ptr_seg_first	= ptr_seg;
	ptr_heap->ptr_seg_last		= ptr_seg;
	ptr_heap->seg_count			= 1;
	ptr_heap->total_alloc		= ptr_heap->alloc_size;
	ptr_heap->total_data_alloc  = data_size;

/*	====> next populate SEG header info				*/

	#ifdef _DEBUG
	memcpy ((void *)&ptr_seg->eye_ball ,"SEGMENT ", EYE_BALL_SIZE);
	#endif
	ptr_seg->ptr_prev_seg		= NULL;
	ptr_seg->ptr_next_seg		= NULL;
	ptr_seg->seg_data_rel_start = 0;
	ptr_seg->seg_data_rel_end	= data_size;

	return 0;
}

/*  CBL_OPEN_VFILE */
static int
open_vfile (cob_u16_ptr heap_id, unsigned char status[2], const int gc_ext)
{
	PHEAP_ENTRY		ptr_heap;
	cob_u16_t		heap;

	int return_code;

	if (cobglobptr->cob_call_params < 2
	 || !COB_MODULE_PTR->cob_procedure_params[0]
	 || !COB_MODULE_PTR->cob_procedure_params[1]
	 || COB_MODULE_PTR->cob_procedure_params[0]->size != sizeof(cob_u16_t)
	 || COB_MODULE_PTR->cob_procedure_params[1]->size != 2) {
		cob_set_exception (COB_EC_PROGRAM_ARG_MISMATCH);
		return 1;
	}

/*		if first vfile open then initial heap_array			*/

	if (heap_array[0].heap_id == 0) {
		ptr_heap = &heap_array[0];
		for (heap = 0; heap < MAX_HEAP; heap++, ptr_heap++) {
			#ifdef _DEBUG
			memcpy ((void *)&ptr_heap->eye_ball ,"HEAP ENT", EYE_BALL_SIZE);
			#endif
			ptr_heap->heap_id			= heap + 1;
			ptr_heap->ptr_seg_first	= NULL;
			ptr_heap->ptr_seg_last	= NULL;
			ptr_heap->seg_count		= 0;
			ptr_heap->total_alloc		= 0;
			ptr_heap->total_data_alloc = 0;
		}
	}

/*		find next available heap id				*/

	ptr_heap = &heap_array[0];
	for (heap = 0;
		heap < MAX_HEAP && ptr_heap->ptr_seg_first != NULL;
		ptr_heap++, heap++)
	{
	}

	if (heap == MAX_HEAP) {
		memcpy (status, "99", 2);
		return MAX_HEAPS_EXCEEDED;
	}

	*heap_id = heap + 1;
	ptr_heap->alloc_size = gc_ext ? cobsetptr->cob_heap_memory_64 : cobsetptr->cob_heap_memory;

	return_code = create_first_segment (ptr_heap);
	if (return_code == 0) {
		memcpy (status, "00", 2);
	} else {
		memcpy (status, "99", 2);
	}

	return return_code;
}

/*  CBL_OPEN_VFILE */
int
cob_sys_open_vfile (unsigned char *heap_id, unsigned char *status)
{
	COB_CHK_PARMS (CBL_OPEN_VFILE, 2);

	return open_vfile ((cob_u16_ptr)heap_id, status, 0);
}

/*  CBL_OPEN_VFILE64 */
int
cob_sys_open_vfile2 (unsigned char *heap_id, unsigned char *status)
{
	COB_CHK_PARMS (CBL_GC_OPEN_VFILE64, 2);

	return open_vfile ((cob_u16_ptr)heap_id, status, 1);
}

static int
get_new_segment (PHEAP_ENTRY ptr_heap, PSEG_HDR ptr_seg_curr)
{
	const unsigned int	data_size = ptr_heap->alloc_size - sizeof(SEG_HDR);
	PSEG_HDR	ptr_seg = cob_fast_malloc (ptr_heap->alloc_size);

	if (ptr_seg == NULL) {
		return INSUFFICIENT_MEMORY;
	}

/*	====> first populate HEAP_ENTRY				*/

	ptr_heap->ptr_seg_last		= ptr_seg;
	ptr_heap->seg_count++;
	ptr_heap->total_alloc		= ptr_heap->alloc_size * ptr_heap->seg_count;
	ptr_heap->total_data_alloc  = data_size * ptr_heap->seg_count;

/*	====> next populate new SEG header info		*/

	#ifdef _DEBUG
	memcpy ((void *)&ptr_seg->eye_ball, "SEGMENT ", EYE_BALL_SIZE);
	#endif
	ptr_seg->ptr_prev_seg		= ptr_seg_curr;
	ptr_seg->ptr_next_seg		= NULL;
	ptr_seg->seg_data_rel_start = ptr_seg_curr->seg_data_rel_end;
	ptr_seg->seg_data_rel_end	= ptr_seg_curr->seg_data_rel_end + data_size;

	/*	====> next populate curr SEG header info	*/
	ptr_seg_curr->ptr_next_seg		= ptr_seg;

	return 0;
}

static int
locate_segment (cob_u16_t heap, cob_u64_t data_loc, cob_u32_t size, void *data_buffer, const int for_read)
{
	void			*ptr_data;
	void			*ptr_buffer;
	cob_u32_t		move_len;
	cob_u64_t		offset;
	cob_u64_t		data_middle;
	PHEAP_ENTRY		ptr_heap;
	PSEG_HDR		ptr_seg;

	if (cobglobptr->cob_call_params < 4
	 || !COB_MODULE_PTR->cob_procedure_params[3]
	 || COB_MODULE_PTR->cob_procedure_params[3]->size < size) {
		cob_set_exception (COB_EC_PROGRAM_ARG_MISMATCH);
		return 1;
	}

/*	=====> first locate HEAP_ENTRY			*/

	if (heap > MAX_HEAP || heap == 0
	 || heap_array[heap - 1].heap_id == 0) {
		cob_runtime_warning ("heap out of bounds %u", heap);
		return HEAP_OUT_BOUNDS;
	}

	ptr_heap						= &heap_array[heap - 1];

	/* verify that we actually initialized that heap */
	if (!ptr_heap->ptr_seg_first) {
		return HEAP_OUT_BOUNDS;
	}


	/* don't read after the data we already wrote - note  is writtn */
	if (for_read
	 && data_loc + size > ptr_heap->total_data_alloc) {
		return ERROR_OUT_OF_DATA_RANGE;
	}

	move_len	= size;
	ptr_buffer  = data_buffer;
/*	=====> next check to see if the search should be from the
			front of the linked list or the end of it			*/

	data_middle	= ptr_heap->total_data_alloc>>2;

	if (data_loc < data_middle) {
		ptr_seg	= ptr_heap->ptr_seg_first;
	} else {
		ptr_seg	= ptr_heap->ptr_seg_last;
	}

/*	=====> find the first segment with a matching range
			on the data_loc									*/

	while ((data_loc < ptr_seg->seg_data_rel_start)
		|| (data_loc > ptr_seg->seg_data_rel_end))
	{
		if (data_loc < ptr_seg->seg_data_rel_start) {
			ptr_seg = ptr_seg->ptr_prev_seg;
			/* LCOV_EXCL_START */
			if (!ptr_seg) {
				cob_runtime_error (_("invalid internal call of %s"), "locate_segment");
				cob_hard_failure_internal ("libcob");
			}
			/* LCOV_EXCL_STOP */
		} else if (data_loc > ptr_seg->seg_data_rel_end) {
			ptr_seg = ptr_seg->ptr_next_seg;
			if (!ptr_seg) {
				int return_code = get_new_segment (ptr_heap, ptr_seg);
				if (return_code != 0) {
					return return_code;
				}
				ptr_seg = ptr_heap->ptr_seg_last;
			}
		}
	}

/*	====> FIND THE OFFSET IN THE CURRENT DATA AREA		*/

	ptr_data = (char*)ptr_seg + sizeof(SEG_HDR);
	offset = data_loc - ptr_seg->seg_data_rel_start;

	/* CHECKME: this validation leads to the while-loop being executed
	   exactly one or two times; either drop it (and test that),
	   or unroll the loop */
	if (offset > ptr_heap->alloc_size - sizeof(SEG_HDR)) {
		return ERROR_OUT_OF_DATA_RANGE;
	}

/*	====> NOW START MOVING THE DATA EITHER IN OR OUT		*/

	while (move_len > 0)
	{
		const cob_u64_t data_remain = ptr_heap->alloc_size - sizeof(SEG_HDR) - offset;
		ptr_data = (char*)ptr_data + offset;
		if (data_remain >= move_len) {
			if (for_read) {
				memcpy (ptr_buffer, ptr_data, move_len);
			} else {
				memcpy (ptr_data, ptr_buffer, move_len);
			}
			move_len = 0;
		} else {
			if (for_read)  {
				memcpy (ptr_buffer, ptr_data, data_remain);
			} else {
				memcpy (ptr_data, ptr_buffer, data_remain);
			}
			move_len = move_len - data_remain;
			if (ptr_seg->ptr_next_seg != NULL) {
					ptr_seg = ptr_seg->ptr_next_seg;
			} else {
				int return_code = get_new_segment (ptr_heap, ptr_seg);
				if (return_code != 0) {
					return return_code;
				}
				ptr_seg = ptr_seg->ptr_next_seg;
			}
			offset		= 0;
			ptr_buffer  = (char*)ptr_buffer + data_remain;
			ptr_data	= ptr_seg;
			ptr_data	= (char*)ptr_data + sizeof(SEG_HDR);
		}
	}

	return 0;
}

int
cob_sys_read_vfile (cob_u16_t heap, cob_u32_t offset, cob_u32_t size, unsigned char *data)
{
	COB_CHK_PARMS (CBL_READ_VFILE, 4);
	return locate_segment (heap, offset, size, data, 1);
}


int
cob_sys_write_vfile (cob_u16_t heap, cob_u32_t offset, cob_u32_t size, unsigned char *data)
{
	COB_CHK_PARMS (CBL_WRITE_VFILE, 4);
	return locate_segment (heap, offset, size, data, 0);
}

int
cob_sys_read_vfile2 (cob_u16_t heap, cob_u64_t offset, cob_u32_t size, unsigned char *data)
{
	COB_CHK_PARMS (CBL_GC_READ_VFILE64, 4);
	return locate_segment (heap, offset, size, data, 1);
}


int
cob_sys_write_vfile2 (cob_u16_t heap, cob_u64_t offset, cob_u32_t size, unsigned char *data)
{
	COB_CHK_PARMS (CBL_GC_WRITE_VFILE64, 4);
	return locate_segment (heap, offset, size, data, 0);
}


int
cob_sys_close_vfile (const cob_u16_t heap)
{
	PHEAP_ENTRY		ptr_heap;
	PSEG_HDR	ptr_seg;

	COB_CHK_PARMS (CBL_CLOSE_VFILE, 1);

	if (heap > MAX_HEAP || heap == 0
	 || heap_array[heap - 1].heap_id == 0) {
		return HEAP_OUT_BOUNDS;
	}

	ptr_heap					= &heap_array[heap - 1];
	ptr_seg						= ptr_heap->ptr_seg_first;

	while (ptr_seg != NULL)
	{
		PSEG_HDR	ptr_seg_delete = ptr_seg;
		ptr_seg			= ptr_seg->ptr_next_seg;
		free (ptr_seg_delete);
	}

	ptr_heap->ptr_seg_first		= NULL;
	ptr_heap->ptr_seg_last		= NULL;
	ptr_heap->seg_count			= 0;
	ptr_heap->total_alloc		= 0;
	ptr_heap->total_data_alloc	= 0;

	return 0;
}

/* End of heap functions					*/
