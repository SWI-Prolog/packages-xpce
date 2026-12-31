/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  1999-2025, University of Amsterdam
                              VU University Amsterdam
                              SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

#define _XOPEN_SOURCE 700	/* Get PTY API and O_CLOEXEC */
#undef _WIN32_WINNT
#define _WIN32_WINNT 0x0B00	/* Get PseudoConsole API */
#define SWIPL_WINDOWS_NATIVE_ACCESS 1
#ifdef __APPLE__
#define _DARWIN_C_SOURCE 1		/* _XOPEN_SOURCE hides u_short, etc. */
#include <libproc.h>			/* <-foreground_directory.  Must be
					   included before kernel.h, which
					   #defines send() */
#endif
#include <h/kernel.h>
#include <h/text.h>
#include <h/charwidth.h>
#include <txt/terminal.h>
#include <evt/event.h>
#include <gra/font.h>
#include <gra/graphical.h>
#include <txt/chararray.h>
#include <txt/i18n.h>
#include <txt/keybinding.h>
#include <txt/regex.h>
#include <txt/str.h>
#include <txt/string.h>
#include <txt/textcursor.h>
#include <win/displaymgr.h>
#include <win/window.h>
#include <txt/rlcdata.h>
#include "../sdl/sdlevent.h"
#if defined(__FreeBSD__) || defined(__DragonFly__)
#include <sys/sysctl.h>
#include <sys/user.h>
#endif
#include <SWI-Stream.h>

/* This file  implements a terminal  emulator in XPCE.  A  terminal is
 * connected to a Prolog thread, the _client_.
 *
 * ## I/O Handling
 *
 * Typed characters  are encoded as  UTF-8 and written to  the client
 * using rlc_send().  On  Unix systems that is the  master side of the
 * pty; on Windows the input handle of the pseudo console.  The client
 * reads them  as a normal  terminal, so the  line discipline (or  the
 * ConPTY) does the echoing and line editing.
 */

#define MAXLINE	     1024		/* max chars per line */

#define CHG_RESET	0		/* unchanged */
#define CHG_CHANGED	1		/* changed, but no clear */
#define CHG_CLEAR	2		/* clear */
#define CHG_CARET	4		/* caret has moved */

#define SEL_CHAR	0		/* character-unit selection */
#define SEL_WORD	1		/* word-unit selection */
#define SEL_LINE	2		/* line-unit selection */

#ifndef EOS
#define EOS 0
#endif

#define ESC 27				/* the escape character */
#define S_ESC "\033"

#define NextLine(b, i) ((i) < (b)->height-1 ? (i)+1 : 0)
#define PrevLine(b, i) ((i) > 0 ? (i)-1 : (b)->height-1)
#define Bounds(v, mn, mx) ((v) < (mn) ? (mn) : (v) > (mx) ? (mx) : (v))

/* Optional terminal byte / caret trace.  Compile with -DXPCE_TERM_TRACE
 * to activate; at runtime set XPCE_TERM_TRACE=<file> (or "1" for
 * "xpce-terminal.log" in CWD) to capture every byte through
 * rlc_putansi plus caret moves, puts, inserts and deletes.  Used to
 * chase Windows surrogate-pair / cursor-tracking bugs against
 * libedit's matching EL_REFRESH_TRACE log.  Inert and zero-cost when
 * the macro is undefined: tlog collapses to ((void)0). */
#ifdef XPCE_TERM_TRACE
#include <stdarg.h>
static FILE *xpce_term_trace_fp = NULL;
static int   xpce_term_trace_enabled = -1;	/* -1 = uninitialised */

static void
xpce_term_trace_init(void)
{ const char *env = getenv("XPCE_TERM_TRACE");
  if ( env && *env )
  { const char *path = (env[0] == '1' && env[1] == '\0')
		     ? "xpce-terminal.log" : env;
    xpce_term_trace_fp = fopen(path, "w");
    xpce_term_trace_enabled = (xpce_term_trace_fp != NULL);
  } else
  { xpce_term_trace_enabled = 0;
  }
}

static void
tlog(const char *fmt, ...)
{ if ( xpce_term_trace_enabled == -1 )
    xpce_term_trace_init();
  if ( !xpce_term_trace_enabled )
    return;
  va_list ap;
  va_start(ap, fmt);
  vfprintf(xpce_term_trace_fp, fmt, ap);
  va_end(ap);
  fflush(xpce_term_trace_fp);
}
#else
# define tlog(...) ((void)0)
#endif

		 /*******************************
		 *	  UNICODE WIDTH		*
		 *******************************/

/* uchar_display_width() is a static inline in <h/charwidth.h>.  Its
 * fallback path goes through hostWcWidth() (defined in itf/interface.c),
 * which routes to PL_wcwidth() in libswipl — no _XOPEN_SOURCE plumbing
 * needed in this file. */

/* Per-line cell capacity.  One cell per visual column is not enough:
   NFD content attaches combining marks as their own (width-0) cells, so a
   single visual column can consume several cells.  The factor below
   accommodates a base plus up to two combining marks per column, which
   covers NFD Latin, common emoji with variation selectors, and Hangul
   decomposed jamo.  The +1 is a scratch cell past the last column. */
#define LINE_CELL_CAPACITY(b) (((b)->width * 3) + 1)

/** Return the per-cell display column width of a text_char cell.
 *
 * The cell array is a column-grid view: each cell corresponds to ONE
 * visible column on the terminal, not to one code point.  A wide char
 * is stored across TWO cells — a base cell (stored width 2) and a
 * placeholder (code 0) — and each of them contributes ONE column to
 * the sum.  Combining marks and variation selectors have stored
 * width 0 and contribute 0 (they attach to the preceding base cell's
 * cluster rather than taking their own column).
 *
 * Reporting per-cell widths makes caret arithmetic and click-translation
 * uniform: summing tc_display_width() over cells [0, n) always yields
 * the visual column, and caret_x can land on the placeholder to
 * represent the right half of a wide char (matching a '\b' from the
 * cluster's end).
 */

static inline int
tc_display_width(const text_char *tc)
{ if ( tc->code == 0 )
    return 1;				/* right half of a wide char */
  if ( tc->flags.width == 2 )
    return 1;				/* left half of a wide char */
  return tc->flags.width;		/* 0 for combining marks, 1 for normal */
}

/* The Block Elements are drawn as rectangles of the cell rather than as
 * glyphs of the font; see block_element_rects() below for why and for
 * which ones.
 */

typedef struct
{ int x, y, w, h;			/* eighths of the cell */
} cell_rect;

#define MAX_CELL_RECTS 4

static int	block_element_rects(int code, cell_rect *r);

/** Cells occupied by `c` in the terminal's column grid.
 *
 * The grid is a contract with whatever writes to the pty.  That program
 * lays its output out with its own wcwidth() — EastAsianWidth W/F is
 * two columns, everything else printable is one — and then positions
 * the cursor by counting those columns.  It cannot see our font, so the
 * only classification we may use is the same static Unicode one, which
 * is what uchar_display_width() gives.
 *
 * A font that draws a glyph wider than the cells Unicode allots it is
 * therefore a *painting* problem, never a width problem: widening the
 * grid slot instead puts us a column ahead of the client for the rest
 * of the line.  paint_chunks() condenses such a glyph into its cells.
 */
static inline int
terminal_char_cells(uchar_t c)
{ return uchar_display_width(c);
}


/** Convert a visual column to a cell index within a text line.
 *
 * `caret_x` and all other indices into text[] are CELL indices: one
 * code point per cell, with combining marks and wide-char right-half
 * placeholders stored as zero-width cells.  ANSI cursor control
 * sequences (CUP, HPA, ...) speak VISUAL columns.  This helper walks
 * the line, summing display widths, until it reaches the requested
 * visual column.  Lands on the first cell of the containing grapheme
 * cluster (never mid-cluster on a combining mark).
 *
 * When vcol extends beyond the stored content, each additional visual
 * column maps to one cell (an implicit space that rlc_prepare_line
 * will materialise when content is next written there).
 */
static int
rlc_vcol_to_cell(const RlcTextLine tl, int vcol)
{ int cell = 0;
  int col  = 0;

  if ( tl->text )
  { while ( cell < tl->size && col < vcol )
    { int w = tc_display_width(&tl->text[cell]);
      col += w;
      cell++;
      /* Skip combining marks and variation selectors (code != 0,
         stored width 0) attached to the preceding cluster.  Do NOT
         skip wide-char right-half placeholders (code == 0): each is
         its own visual column in the per-cell width model. */
      while ( cell < tl->size &&
	      tl->text[cell].flags.width == 0 &&
	      tl->text[cell].code != 0 )
	cell++;
    }
  }
  if ( col < vcol )
    cell += vcol - col;			/* virtual cells past end of line */

  return cell;
}


/** Inverse of rlc_vcol_to_cell: convert a cell index to a visual column. */
static int
rlc_cell_to_vcol(const RlcTextLine tl, int cell)
{ int col = 0;
  int lim = (tl->text && cell < tl->size) ? cell : (tl->text ? tl->size : 0);

  if ( tl->text )
  { for(int i=0; i<lim; i++)
      col += tc_display_width(&tl->text[i]);
  }
  if ( cell > lim )
    col += cell - lim;			/* virtual cells past end */

  return col;
}


/** Snap a cell index backward to the start of its grapheme cluster.
 *
 * If `cell` points to a combining mark or a wide-char right-half placeholder
 * (both have width == 0), walk back to the preceding base cell.  Indices
 * at or past tl->size are left unchanged — there's no cluster to snap to.
 */
static int
rlc_snap_start(const RlcTextLine tl, int cell)
{ if ( !tl->text || cell <= 0 || cell >= tl->size )
    return cell;
  while ( cell > 0 && tl->text[cell].flags.width == 0 )
    cell--;
  return cell;
}


/** Snap a cell index forward past any combining marks of the preceding
 *  cluster.  Used for the exclusive END of a selection range so the final
 *  grapheme is wholly included (or wholly excluded) rather than split.
 */
static int
rlc_snap_end(const RlcTextLine tl, int cell)
{ if ( !tl->text )
    return cell;
  while ( cell < tl->size && tl->text[cell].flags.width == 0 )
    cell++;
  return cell;
}


/** Advance past the grapheme cluster starting at `pos`.  Returns the cell
 *  index of the next cluster's base (or tl->size if no more clusters).
 */
static int
rlc_cluster_next(const RlcTextLine tl, int pos)
{ if ( !tl->text || pos >= tl->size )
    return pos;
  pos++;
  while ( pos < tl->size && tl->text[pos].flags.width == 0 )
    pos++;
  return pos;
}


/** Return the cell index of the cluster immediately before the one
 *  containing `pos`.  Returns 0 if there is no earlier cluster.
 */
static int
rlc_cluster_prev(const RlcTextLine tl, int pos)
{ if ( !tl->text || pos <= 0 )
    return 0;
  /* First snap pos back to the start of its own cluster. */
  pos = rlc_snap_start(tl, pos);
  if ( pos == 0 )
    return 0;
  pos--;
  while ( pos > 0 && tl->text[pos].flags.width == 0 )
    pos--;
  return pos;
}


		 /*******************************
		 *	     FUNCTIONS		*
		 *******************************/

static void	assign_variant_fonts(TerminalImage ti, FontObj bold,
				     FontObj italic, FontObj bold_italic);
static void	rlc_destroy_buffer(RlcData b);
static void	osc_string_reset(osc_string *os);
static bool	osc_string_ends(const osc_string *os, int chr);
static void	osc_string_add(osc_string *os, int chr, bool valid,
			       size_t max);
static bool	rlc_caret_xy(RlcData b, int *x, int *y);
static void	blink_changed_caret(Graphical gr);
static void	rlc_resize_pixel_units(RlcData b, int w, int h);
static void	rlc_pixels_to_cells(RlcData b, int w, int h,
				    int *cols, int *rows);
static RlcData	rlc_make_buffer(int h);
static int	rlc_count_lines(RlcData b, int from, int to);
static void	rlc_add_line(RlcData b);
static void	rlc_open_line(RlcData b);
static RlcTextLine rlc_prepare_line(RlcData b, int y);
static text_flags rlc_eol_flags(const RlcTextLine tl);
static void	rlc_caret_down(RlcData b, int arg);
static void	rlc_init_tabs(RlcData b);
static void	rlc_erase_display(RlcData b);
static void	rlc_erase_tail(RlcData b, RlcTextLine tl, bool bce);
static void	rlc_restore_screen(RlcData b);
static void	rlc_save_screen(RlcData b);
static void	rlc_update_scrollbar(RlcData b);
static void	rlc_init_text_dimensions(RlcData b, FontObj f);
static int	rlc_add_lines(RlcData b, int here, int add);
static void	rlc_start_selection(RlcData b, int x, int y);
static void	rlc_extend_selection(RlcData b, int x, int y);
static void	rlc_drop_selection(RlcData b);
static void	rlc_word_selection(RlcData b, int x, int y);
static void	rlc_line_selection(RlcData b, int x, int y);
static bool	rlc_has_selection(RlcData b);
static void	rlc_select_all(RlcData b);
static uchar_t   *rlc_selection(RlcData b);
static uchar_t   *rlc_read_from_window(RlcData b, int sl, int sc,
				       int el, int ec, const char *sep,
				       int skip);
static void	rlc_free(void *ptr);
static void   *rlc_malloc(size_t bytes);
static void	rlc_set_selection(RlcData b, int sl, int sc, int el, int ec);
static void	rlc_update_selection_string(RlcData b);
static bool	rlc_match_word(RlcData b);
static void	reportSelectionTerminalImage(TerminalImage ti);
static bool	rlc_alt_screen(RlcData b);
static href    *rlc_clicked_link(RlcData b, int x, int y, int *line);
static const uchar_t *rlc_over_link(RlcData b, int x, int y);
static href    *rlc_cell_href(RlcTextLine tl, int cell);
static href    *rlc_href_at(RlcData b, int x, int y, int *l, int *c);
static status	refreshTerminalImage(TerminalImage ti);
static status	promptMarkTerminalImage(TerminalImage ti, Name kind,
					BoolObj continuation);
static status	endIsearchTerminalImage(TerminalImage ti, BoolObj keep);
static status	executeIsearchTerminalImage(TerminalImage ti, Int chr,
					    bool repeat);
static bool	rlc_isearching(RlcData b);
static bool	rlc_is_word_char(RlcData b, int chr);
static href    *rlc_add_link(RlcTextLine tl, const uchar_t *link,
			     int start, int len, bool autolink);
static void	rlc_free_link(RlcData b, href *hr);
static void	rlc_free_links(RlcData b, href *links);
static void	rlc_check_links(RlcTextLine tl);
static void	rlc_link_cells(RlcData b, RlcTextLine tl, int start, int len);
static void	rlc_link_end(RlcData b);
static void	rlc_ellipsis_end(RlcData b);

static inline bool
rlc_in_link(RlcData b)			/* new cells are part of an href */
{ return b->link_url || b->ellipsis;
}

static bool	href_is_ellipsis(const href *hr);
static href    *rlc_href_continued(RlcData b, int *line, href *hr, int dir);
static bool	rlc_expand_ellipsis(RlcData b, int line, href *hr);
static bool	rlc_href_armed(RlcData b, int line, href *hr);
static bool	rlc_copy(RlcData b, Name to);
static void	rlc_request_redraw(RlcData b);
static void	rlc_redraw(RlcData b, int x, int y, int w, int h, Area a);
static void	rlc_resize(RlcData b, int w, int h);
static void	rlc_adjust_line(RlcData b, int line);
static int	chars_columns(const text_char *chars, int len);
static void     rlc_reinit_line(RlcData b, int line);
static void	rlc_free_line(RlcData b, int line);
static void	rlc_destroy_saved_screen(RlcData b);
static bool	rlc_between(RlcData b, int f, int t, int v);
static void	typed_char(RlcData b, int chr);
static void	rlc_putansi(RlcData b, int chr);
static void	rlc_update(rlc_console c);
static void	changed_caret(RlcData b);
static bool	rlc_open_pty_pair(RlcData b);
static void	rlc_close_connection(RlcData b);
static ssize_t	rlc_send(RlcData b, const char *buffer, size_t count);
static int	rlc_foreground_process(RlcData b);
static int	rlc_tty_echo(RlcData b);
static bool	rlc_client_owns_terminal(RlcData b);
static bool	rlc_foreground_directory(RlcData b, char *buf, size_t size);
static bool	rlc_foreground_command(RlcData b, char *buf, size_t size);
static void	rlc_check_foreground(RlcData b);
#ifdef HAVE_POSIX_OPENPT
static void	rlc_expect_foreground_change(RlcData b);
#endif
static int	rlc_interrupt_char(RlcData b);
static int	rlc_suspend_char(RlcData b);
static bool	rlc_caret_to_selection_end(RlcData b, int x, int y);
static void	rlc_caret_to(RlcData b, int line, int chr);
static int	rlc_cluster_distance(RlcData b, int l1, int c1,
				     int l2, int c2);
static bool	rlc_selection_in_input(RlcData b, int *sl, int *sc,
				       int *el, int *ec);
static bool	rlc_selection_on_input(RlcData b);
static void	init_client_terminals(void);
static bool	rlc_first_input(RlcData b, int *sl, int *sc,
					int *el, int *ec);
static status	clearSelectionTerminalImage(TerminalImage ti);
static void	dropInputSelectionTerminalImage(TerminalImage ti);
static void	rlc_resize_pty(RlcData b, int cols, int rows);
static int	rlc_caret_below_cell(RlcData b);
static void	rlc_translate_mouse(RlcData b, int x, int y,
				   int *line, int *chr);
static Name	TCHAR2Name(const uchar_t *str);
static StringObj TCHAR2String(const uchar_t *str);
static void	rlc_scroll_bubble(RlcData b,
				  int *length, int *start, int *view);
static void	rlc_scroll_lines(RlcData b, int lines);
static void	rlc_shift_up(RlcData b, int shift);
static void	rlc_drop_blocks(RlcData b);
static void	rlc_expire_blocks(RlcData b, int dying);
static void	rlc_sweep_blocks(RlcData b);
static TerminalBlock rlc_last_block(RlcData b);
static void	rlc_restamp_folds(RlcData b);
static void	rlc_keep_end_in_view(RlcData b, bool at_end);
static void	rlc_set_view(RlcData b, int start);
static void	rlc_attach_view(RlcData b);
static void	rlc_input_to_screen(RlcData b);
static void	rlc_begin_output(RlcData b);
static bool	rlc_end_output(RlcData b);
static int	rlc_last_window_start(RlcData b);
static int	rlc_clamp_window_start(RlcData b, int here);
static void	rlc_set_height(RlcData b, int h);
static bool	rlc_scroll_past_end(RlcData b);
static bool	rlc_fold_lines(RlcData b, TerminalBlock tb,
			       int *headp, int *fromp, int *top);
static TerminalBlock rlc_fold_head_block(RlcData b, int line);
static bool	rlc_unfold_line(RlcData b, int line);
static Any	rlc_fold_colour(TerminalImage ti);
static bool	rlc_folded(RlcData b, int line);
static int	rlc_view_next(RlcData b, int line);
static int	rlc_view_count(RlcData b, int from, int to);
static int	rlc_view_add(RlcData b, int here, int add);
static int	rlc_view_line_at_row(RlcData b, int row);
static int	rlc_logical_start(RlcData b, int line);
static bool	rlc_sel_lt(RlcData b, int l1, int c1, int l2, int c2);

typedef struct				/* Where a character is; see the */
{ int line;				/* comment above rlc_buffer_text() */
  int cell;
} rlc_pos;

static rlc_pos	rlc_pos_start(RlcData b, const uchar_t *text,
			      const rlc_pos *pos, size_t len, size_t index);

static uchar_t *rlc_buffer_text(RlcData b, size_t *lenp, rlc_pos **posp);
static rlc_pos	rlc_pos_start(RlcData b, const uchar_t *text,
			      const rlc_pos *pos, size_t len, size_t index);
static rlc_pos	rlc_pos_end(const rlc_pos *pos, size_t index);
static ssize_t	ucs_find(RlcData b, const uchar_t *text, size_t len,
			 ssize_t here, PceString s, ssize_t times, char az,
			 bool exact_case, bool word);

typedef struct				/* A range of cells on a line; see */
{ int line;				/* rlc_match_spans() */
  int from;
  int to;
} rlc_span;

#define MAX_MATCH_SPANS 512

static int	rlc_overlay_width(RlcData b);
static bool	rlc_line_in_selection(RlcData b, int line);
static int	rlc_match_spans(RlcData b, rlc_span *spans, int max);
static void	rlc_autolink_reset(RlcData b);
static void	rlc_line_overlay(RlcData b, int line, RlcTextLine tl,
				 bool insel, const rlc_span *spans,
				 int nspans, Style *overlay);


		 /*******************************
		 *        DEBUG SUPPORT         *
		 *******************************/

static void Dprint_links(RlcTextLine tl, const char *msg);
static void Dprint_line(RlcTextLine tl, bool links);
static void Dprint_lines(RlcData b, int from, int to);
static void Dprint_chr(int chr);
static void Dprint_csi(RlcData b, int chr);

static void
rlc_check_assertions(RlcData b)
{ int window_last = rlc_add_lines(b, b->window_start, b->window_size-1);
  int y;

  /* An empty buffer sits at the start of the ring: rlc_restart_buffer()
   * is what empties one and it puts it there.  The alternate screen is
   * the exception: it takes the window over where it stands, as the
   * normal screen comes back to the very same slots, so the one line it
   * starts from can be anywhere.
   */
  assert(b->last != b->first || b->first == 0 || rlc_alt_screen(b));
  assert(b->caret_x >= 0 && b->caret_x < LINE_CELL_CAPACITY(b));
					/* TBD: debug properly */
/*assert(rlc_between(b, b->window_start, window_last, b->caret_y));*/
  (void)window_last;

  /* This runs for every character the client writes, and our release
   * builds keep assert(): a walk over the whole ring here made it the
   * most expensive thing about printing.
   */
#if defined(_DEBUG) || defined(O_DEBUG)
  for(y=0; y<b->height; y++)
  { RlcTextLine tl = &b->lines[y];

    assert(tl->size >= 0 && tl->size <= LINE_CELL_CAPACITY(b));
    (void)tl;
  }
#else
  (void)y;
#endif
}

		 /*******************************
		 *         XPCE BINDING         *
		 *******************************/

#ifdef __WINDOWS__
static status launchTerminalImage(TerminalImage ti, CharArray cmdline);
#endif
static void	stopDragScrollTerminalImage(TerminalImage ti);

static status
initialiseTerminalImage(TerminalImage ti, Int w, Int h)
{ if ( isDefault(w) )
    w = toInt(200);
  if ( isDefault(h) )
    h = toInt(100);
  initialiseGraphical(ti, ZERO, ZERO, w, h);
  assign(ti, bindings, newObject(ClassKeyBinding, NIL, NAME_terminal, EAV));
  assign(ti, armed_link, OFF);
  assign(ti, armed_fold, OFF);
  assign(ti, focus_function, NIL);
  assign(ti, search_string, NIL);
  assign(ti, selection_string, NIL);
  assign(ti, search_direction, NAME_backward);
  assign(ti, search_wrapped_warned, OFF);
  assign(ti, working_directory, NIL);
  assign(ti, blocks, newObject(ClassChain, EAV));
  assign(ti, drag_scroll_timer, NIL);
  assign(ti, foreground_timer, NIL);
  assign(ti, auto_links, NIL);
  assign(ti, hover_message, NIL);
  assign(ti, hover_link, NIL);
  obtainClassVariablesObject(ti);
  /* The class variables name the variant fonts by alias; they need the
     same pitch check as the ones ->font derives. */
  assign_variant_fonts(ti, ti->bold_font, ti->italic_font,
		       ti->bold_italic_font);

  RlcData b = rlc_make_buffer(valInt(ti->save_lines));
  ti->data = b;
  b->object = ti;
  rlc_init_text_dimensions(b, ti->font);
  /* The size in cells follows from the size in pixels.  Later only a
   * change of either makes us compute it again, so a terminal that is
   * never resized had 25 rows whatever its height.  The buffer is still
   * empty: there is nothing to rewrap.
   */
  rlc_pixels_to_cells(b, valInt(w), valInt(h), &b->width, &b->window_size);
  b->scroll_bottom = b->window_size-1;

  succeed;
}

static status
unlinkTerminalImage(TerminalImage ti)
{ ScrollBar sb = ti->scroll_bar;

  stopDragScrollTerminalImage(ti);
  if ( notNil(ti->foreground_timer) )
  { stopTimer(ti->foreground_timer);
    assign(ti, foreground_timer, NIL);
  }
  if ( sb && notNil(sb) )
  { assign(ti, scroll_bar, NIL);
    send(sb, NAME_destroy, EAV);
  }
  if ( ti->data )
  { ti->data->object = NULL;
    rlc_destroy_buffer(ti->data);
    ti->data = NULL;
  }
  if ( notNil(ti->blocks) )
  { Cell cl;

    for_cell(cl, ti->blocks)		/* they point back at us */
      assign((TerminalBlock)cl->value, terminal, NIL);
    clearChain(ti->blocks);
  }

  return unlinkGraphical((Graphical)ti);
}

static status
computeTerminalImage(TerminalImage ti)
{ if ( notNil(ti->request_compute) )
  { rlc_init_text_dimensions(ti->data, ti->font);
    rlc_resize_pixel_units(ti->data, valInt(ti->area->w), valInt(ti->area->h));
  }

  succeed;
}

static status
RedrawAreaTerminalImage(TerminalImage ti, Area a)
{ int x, y, w, h;
  Any obg;

  initialiseDeviceGraphical(ti, &x, &y, &w, &h);

  /* A terminal may share its window with other graphicals.  rlc_redraw()
   * paints whole lines, including a partial one at the bottom, and sets
   * the background: keep both to the terminal.
   */
  obg = r_background(ti->background);
  d_clip(x, y, w, h);
  rlc_redraw(ti->data, x, y, w, h, a);
  d_clip_done();
  r_background(obg);

  return RedrawAreaGraphical(ti, a);
}

static status
ChangedEntireTerminalImage(TerminalImage ti)
{ requestComputeGraphical(ti, DEFAULT);

  succeed;
}

static status
geometryTerminalImage(TerminalImage ti, Int x, Int y, Int w, Int h)
{
#define Changed(a) ( notDefault(a) && (a) != ti->area->a )

  if ( Changed(w) || Changed(h) )	/* resize */
  { geometryGraphical(ti, x, y, w, h);
    rlc_resize_pixel_units(ti->data, valInt(ti->area->w), valInt(ti->area->h));
    ChangedEntireTerminalImage(ti);
  } else
    geometryGraphical(ti, x, y, DEFAULT, DEFAULT); /* move only */
#undef Changed

  succeed;
}

/** True while the alternate screen (DEC private mode 1049) is up.
 *
 * The alternate screen has no scrollback: the lines it replaced belong
 * to the normal screen and a full screen application owns the window
 * until it gives them back.  Scrolling the ring buffer there shows the
 * text under the application, which is never what the user asked for.
 */

static bool
rlc_alt_screen(RlcData b)
{ return b->saved.lines != NULL;
}

static status
bubbleScrollBarTerminalImage(TerminalImage ti, ScrollBar sb)
{ int length, start, view;
  rlc_scroll_bubble(ti->data, &length, &start, &view);
  send(sb, NAME_bubble,
       toInt(length), toInt(start), toInt(view), EAV);

  succeed;
}

static status
scrollVerticalTerminalImage(TerminalImage ti,
			    Name dir, Name unit, Int amount)
{ RlcData b = ti->data;

  if ( rlc_alt_screen(b) )		/* the application owns the window */
    fail;

  if ( unit == NAME_file )
  { int lines = rlc_view_count(b, b->first, b->last);
    int start;

    if ( rlc_scroll_past_end(b) )	/* as rlc_scroll_bubble() */
      lines += b->window_size-1;
    start = lines*valInt(amount)/1000;
    rlc_set_view(b, rlc_clamp_window_start(b,
		      rlc_view_add(b, b->first, start)));
    b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
    rlc_request_redraw(b);
  } else if ( unit == NAME_line )
  { int lines = valInt(amount);
    if ( dir == NAME_backwards )
      lines = -lines;
    rlc_scroll_lines(b, lines);
  } else if ( unit == NAME_page )
  { int lines = b->window_size*valInt(amount)/1000;
    if ( dir == NAME_backwards )
      lines = -lines;
    rlc_scroll_lines(b, lines);
  } else
  { Cprintf("scroll unit is %s\n", pp(unit));
    fail;
  }

  succeed;
}

static status
clickedLinkTerminalImage(TerminalImage ti, Name href)
{ if ( ti->link_message )
    forwardReceiverCode(ti->link_message, ti, href, EAV);
  succeed;
}

/** Lines the window scrolls per notch of the wheel.  Both xpce (see
 * mapWheelMouseEvent()) and VTE use three; the wheel must move the
 * same distance whether we scroll ourselves or the application does.
 */

#define WHEEL_LINES 3

/** How far the wheel turned, in notches.  Negative is towards the
 * user, i.e. forwards through the text.  Fails on an event that
 * carries no rotation, which is not a wheel event at all.  In a window
 * with smooth_scroll, a wheel event may turn a fraction of a notch.
 * These add up to whole notches, so `*notches` may be 0.
 */

static bool
rlc_wheel_notches(EventObj ev, int *notches)
{ Int rot = ev->rotation;

  if ( isNil(rot) )
    return false;

  if ( valNum(rot) != (double)valInt(rot) )
  { *notches = (int)wheelStepsEvent(ev, ev->receiver, 1.0);
    return true;
  }

  int deg = valInt(rot);		/* a notch is 15 degrees */
  int n   = deg/15;
  if ( n == 0 )				/* a fraction of a notch still moves */
    n = deg > 0 ? 1 : deg < 0 ? -1 : 0;

  *notches = n;
  return n != 0;
}

/** Alternate scroll (DEC private mode 1007, on by default as in xterm
 * and VTE): while the alternate screen is up there is no scroll back
 * to scroll, so the wheel is sent to the application as cursor keys.
 * That is what makes the wheel scroll `less', `man' and any other full
 * screen application that never asked for a mouse.
 *
 * Shift is the user's way out: it keeps the wheel on this side, where
 * the alternate screen leaves it with nothing to do.
 */

static bool
rlc_alt_scroll(TerminalImage ti, EventObj ev)
{ RlcData b = ti->data;
  int notches;

  if ( !b->alt_scroll || !rlc_alt_screen(b) ||
       (valInt(ev->buttons) & BUTTON_shift) ||
       !rlc_wheel_notches(ev, &notches) )
    return false;

  const char *seq = notches > 0
	  ? (b->app_escape ? S_ESC"OA" : S_ESC"[A")
	  : (b->app_escape ? S_ESC"OB" : S_ESC"[B");

  for(int i=abs(notches)*WHEEL_LINES; i-- > 0; )
    rlc_send(b, seq, strlen(seq));

  return true;
}

		 /*******************************
		 *        MOUSE REPORTING       *
		 *******************************/

/** Mouse reporting, DEC private modes 9, 1000, 1002 and 1003, in the
 * encoding of DEC private mode 1005, 1006 or 1015.  An application
 * that asked for it gets the mouse: `emacs -nw', `less --mouse', vim,
 * mc and tmux all do, and the wheel is a button to them like any
 * other.
 *
 * Shift is the user's way out, as in xterm: a shifted event is never
 * reported, so selecting, pasting, scrolling back and the popup menu
 * keep working whatever the application asked for.  That is also why shift is not
 * among the modifiers we encode.
 */

#define MOUSE_BUTTON_NONE  3		/* release, or motion with no button */
#define MOUSE_META	0x08
#define MOUSE_CONTROL	0x10
#define MOUSE_MOTION	0x20
#define MOUSE_WHEEL_UP	  64
#define MOUSE_WHEEL_DOWN  65
#define MOUSE_MAX_X10	 223		/* 255-32: what one byte can hold */

typedef enum
{ MOUSE_PRESS,
  MOUSE_RELEASE,
  MOUSE_DRAG,				/* motion with a button down */
  MOUSE_MOVE				/* motion without */
} mouse_kind;

static int
rlc_mouse_modifiers(EventObj ev)
{ int bts  = valInt(ev->buttons);
  int mods = 0;

  if ( bts & BUTTON_meta )
    mods |= MOUSE_META;
  if ( bts & BUTTON_control )
    mods |= MOUSE_CONTROL;

  return mods;
}

/** The cell the event points at, as a 0-based column and row in the
 * visible window.
 *
 * This is the grid the terminal draws on rather than what
 * rlc_translate_mouse() finds: that one maps to a character in a line
 * and so stops where the line does, while an application wants the
 * cell the pointer is over, text or no text.
 */

static bool
rlc_event_cell(TerminalImage ti, EventObj ev, int *colp, int *rowp)
{ RlcData b = ti->data;
  Int x, y;

  if ( !get_xy_event(ev, ti, ON, &x, &y) )
    return false;

  int col = (int)((valInt(x) - b->cw)/b->cw); /* a cell of left margin */
  int row = valInt(y)/b->ch;

  *colp = Bounds(col, 0, b->width-1);
  *rowp = Bounds(row, 0, b->window_size-1);

  return true;
}

/** The xterm button number of a mouse event and what kind of report it
 * makes.  Fails on any other event.
 */

static bool
rlc_mouse_kind(EventObj ev, int *button, mouse_kind *kind)
{ Name id = ev->id;

  if ( id == NAME_msLeftDown )
  { *button = 0; *kind = MOUSE_PRESS;
  } else if ( id == NAME_msMiddleDown )
  { *button = 1; *kind = MOUSE_PRESS;
  } else if ( id == NAME_msRightDown )
  { *button = 2; *kind = MOUSE_PRESS;
  } else if ( id == NAME_msLeftUp )
  { *button = 0; *kind = MOUSE_RELEASE;
  } else if ( id == NAME_msMiddleUp )
  { *button = 1; *kind = MOUSE_RELEASE;
  } else if ( id == NAME_msRightUp )
  { *button = 2; *kind = MOUSE_RELEASE;
  } else if ( id == NAME_msLeftDrag )
  { *button = 0; *kind = MOUSE_DRAG;
  } else if ( id == NAME_msMiddleDrag )
  { *button = 1; *kind = MOUSE_DRAG;
  } else if ( id == NAME_msRightDrag )
  { *button = 2; *kind = MOUSE_DRAG;
  } else if ( id == NAME_locMove )
  { *button = MOUSE_BUTTON_NONE; *kind = MOUSE_MOVE;
  } else
    return false;

  return true;
}

/** Write one report.  `cb' is the button with its modifiers and the
 * motion flag; in every encoding but 1006 a release says only that a
 * button came up, not which one.
 */

static void
rlc_mouse_report(RlcData b, int cb, int col, int row, bool release)
{ char buf[32];
  int len;

  col++; row++;				/* the wire format is 1-based */

  if ( b->mouse_encoding == 1006 )	/* CSI < Cb ; Cx ; Cy M or m */
  { len = snprintf(buf, sizeof(buf), S_ESC"[<%d;%d;%d%c",
		   cb, col, row, release ? 'm' : 'M');
  } else
  { if ( release )
      cb = (cb & ~0x3) | MOUSE_BUTTON_NONE;

    if ( b->mouse_encoding == 1015 )	/* urxvt: CSI Cb ; Cx ; Cy M */
    { len = snprintf(buf, sizeof(buf), S_ESC"[%d;%d;%dM",
		     cb+32, col, row);
    } else if ( b->mouse_encoding == 1005 ) /* CSI M and three code points */
    { char *o = buf;

      *o++ = ESC; *o++ = '['; *o++ = 'M';
      o = utf8_put_char(o, cb+32);
      o = utf8_put_char(o, col+32);
      o = utf8_put_char(o, row+32);
      len = (int)(o-buf);
    } else				/* the default: three bytes, and
					   nothing past column 223 fits */
    { if ( col > MOUSE_MAX_X10 || row > MOUSE_MAX_X10 )
	return;

      len = snprintf(buf, sizeof(buf), S_ESC"[M%c%c%c",
		     cb+32, col+32, row+32);
    }
  }

  rlc_send(b, buf, len);
}

/** A wheel event is a button press per notch and has no release. */

static bool
rlc_mouse_wheel(TerminalImage ti, EventObj ev)
{ RlcData b = ti->data;
  int notches, col, row;

  if ( !rlc_wheel_notches(ev, &notches) ||
       !rlc_event_cell(ti, ev, &col, &row) )
    return false;

  int cb = (notches > 0 ? MOUSE_WHEEL_UP : MOUSE_WHEEL_DOWN) |
	   rlc_mouse_modifiers(ev);

  for(int i=abs(notches); i-- > 0; )
    rlc_mouse_report(b, cb, col, row, false);

  return true;
}

/** Report the event to the application if it asked for this kind of
 * report.  True if it did, in which case the event was the
 * application's: it is not ours to select, paste or scroll with.
 */

static bool
rlc_mouse_event(TerminalImage ti, EventObj ev)
{ RlcData b = ti->data;
  int button, col, row;
  mouse_kind kind;

  if ( !b->mouse_tracking || (valInt(ev->buttons) & BUTTON_shift) )
    return false;

  if ( ev->id == NAME_wheel )
    return rlc_mouse_wheel(ti, ev);

  if ( !rlc_mouse_kind(ev, &button, &kind) )
    return false;

  switch(kind)				/* what did it ask for? */
  { case MOUSE_PRESS:
      break;
    case MOUSE_RELEASE:
      if ( b->mouse_tracking == 9 )	/* X10 reports presses only */
	return false;
      break;
    case MOUSE_DRAG:
      if ( b->mouse_tracking < 1002 )
	return false;
      break;
    case MOUSE_MOVE:
      if ( b->mouse_tracking < 1003 )
	return false;
      break;
  }

  if ( !rlc_event_cell(ti, ev, &col, &row) )
    return false;

  int cb = button | rlc_mouse_modifiers(ev);
  if ( kind == MOUSE_DRAG || kind == MOUSE_MOVE )
  { if ( col == b->mouse_col && row == b->mouse_row )
      return true;			/* still in the cell it reported */
    cb |= MOUSE_MOTION;
  }
  b->mouse_col = col;
  b->mouse_row = row;

  /* A press the application takes starts a gesture of its own, and
   * many make a selection of their own with it.  Ours, and the place it
   * started, are then not what the user is working on: a Shift-click
   * that extended them would pick text the user never saw selected.
   */
  if ( kind == MOUSE_PRESS )
    rlc_drop_selection(b);

  rlc_mouse_report(b, cb, col, row, kind == MOUSE_RELEASE);

  return true;
}

/* The fold whose marker is under the pointer, if the pointer is in the
 * one column of margin the marker is drawn in.  A plain click there
 * opens or closes it: the marker is ours rather than the client's, so
 * unlike a hyperlink it needs no modifier to tell it from the text.
 */

static TerminalBlock
rlc_fold_at_gutter(TerminalImage ti, int x, int y)
{ RlcData b = ti->data;
  int line, chr;

  if ( x < 0 || x >= (int)b->cw || rlc_alt_screen(b) || !rlc_fold_colour(ti) )
    return NULL;

  rlc_translate_mouse(b, x, y, &line, &chr);
  if ( !b->lines[line].fold_head )
    return NULL;

  return rlc_fold_head_block(b, line);
}


/* ->input_focus: bool
 *
 * The terminal gained (@on) or lost (@off) the keyboard focus.  This is
 * called from ->event on the activate_keyboard_focus and
 * deactivate_keyboard_focus events.  It may be refined to react on focus
 * changes.  A refinement should call the super method to keep the caret,
 * the platform text input state and the client's focus in/out reporting
 * (CSI ? 1004 h) in sync.
 */

static status
inputFocusTerminalImage(TerminalImage ti, BoolObj val)
{ RlcData b = ti->data;

  if ( val == ON )
  { ws_enable_text_input((Graphical)ti, ON);
    b->has_focus = true;
    caret_blink_start((Graphical)ti, blink_changed_caret);
    if ( b->focus_inout_events )
    { const char *focus_in = S_ESC"[I";
      rlc_send(b, focus_in, strlen(focus_in));
    }
  } else
  { ws_enable_text_input((Graphical)ti, OFF);
    b->has_focus = false;
    caret_blink_stop((Graphical)ti);
    endIsearchTerminalImage(ti, ON);	/* it lives off the keyboard */
    if ( b->focus_inout_events )
    { const char *focus_out = S_ESC"[O";
      rlc_send(b, focus_out, strlen(focus_out));
    }
  }
  changed_caret(b);

  succeed;
}


/* Drag-scrolling.  Dragging the selection above or below the window
 * scrolls towards the pointer and extends the selection over what comes
 * into view.  A timer does the steps, so the pointer need not move to
 * keep it going; the further out it is, the more lines a step takes.
 */

#define DRAG_SCROLL_INTERVAL 0.05	/* seconds between steps */

static int
rlc_drag_scroll_lines(TerminalImage ti, int y)
{ RlcData b = ti->data;
  int h = valInt(ti->area->h);
  int lines;

  if ( rlc_alt_screen(b) )		/* no scroll-back to scroll */
    return 0;
  if ( y < 0 )
    lines = -(1 - y/b->ch);
  else if ( y >= h )
    lines = 1 + (y-h)/b->ch;
  else
    return 0;

  if ( abs(lines) > b->window_size )
    lines = lines < 0 ? -b->window_size : b->window_size;

  return lines;
}

static void
stopDragScrollTerminalImage(TerminalImage ti)
{ if ( notNil(ti->drag_scroll_timer) )
  { stopTimer(ti->drag_scroll_timer);
    assign(ti, drag_scroll_timer, NIL);
  }
}

/* Extend the selection to the pointer.  Outside the window that is the
 * nearest row inside it: rlc_translate_mouse() would take the row below
 * the last one, which is out of view.
 */

static void
rlc_drag_extend_selection(TerminalImage ti)
{ RlcData b = ti->data;
  int h = valInt(ti->area->h);
  int y = b->drag_y;

  if ( y < 0 )
    y = 0;
  else if ( y >= h )
    y = h-1;

  rlc_extend_selection(b, b->drag_x, y);
  rlc_caret_to_selection_end(b, b->drag_x, y);
}

static void
dragSelectionTerminalImage(TerminalImage ti, int x, int y)
{ RlcData b = ti->data;

  b->drag_x = x;
  b->drag_y = y;
  rlc_drag_extend_selection(ti);

  if ( !rlc_drag_scroll_lines(ti, y) )
  { stopDragScrollTerminalImage(ti);
  } else if ( isNil(ti->drag_scroll_timer) )
  { assign(ti, drag_scroll_timer,
	   newObject(ClassTimer, toNum(DRAG_SCROLL_INTERVAL),
		     newObject(ClassMessage, ti, NAME_dragScroll, EAV), EAV));
    startTimer(ti->drag_scroll_timer, NAME_repeat, DEFAULT);
  }
}

static status
dragScrollTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int lines;

  if ( !b || !(lines = rlc_drag_scroll_lines(ti, b->drag_y)) )
  { stopDragScrollTerminalImage(ti);
    succeed;
  }

  rlc_scroll_lines(b, lines);
  rlc_drag_extend_selection(ti);

  succeed;
}

/* Following a link is Control-click, except on MacOS, where that asks
 * for the popup menu (see isPopupEvent()).  There it is Command-click,
 * which is what Terminal.app and iTerm2 use to open a URL.  Option is
 * not available: a terminal sends it to the application as the Meta
 * modifier and MacOS uses Option-drag for a rectangular selection.
 */

#ifdef __APPLE__
#define BUTTON_follow_link (BUTTON_gui)
#else
#define BUTTON_follow_link (BUTTON_control)
#endif

/* Decide what the pointer at (b->hover_x,b->hover_y) hovers: a link or
 * the marker of a fold.  This runs when the pointer moves and when the
 * text moves under a pointer that stands still: output that scrolls the
 * window must not leave a link armed that is no longer under the
 * pointer.  Sets *link_changed if the armed link changed, which means
 * its runs must be repainted.  Returns true if the displayed cursor may
 * have changed.
 *
 * If the target of the hovered link differs from the one last reported,
 * ->hover_message is told: @arg1 is the target or @nil, @arg2 the y of
 * the pointer or @nil.  For a soft ellipsis, the target is `ellipsis:'.
 * The target rather than the href is compared:
 * two links to the same place are one as far as the user is concerned,
 * and an href may be freed while the pointer is on it.
 */

static bool
rlc_update_hover(TerminalImage ti, bool *link_changed)
{ RlcData b = ti->data;
  bool was_armed = isOn(ti->armed_link) || isOn(ti->armed_fold);
  TerminalBlock fold = NULL;
  href *hr = NULL;

  if ( b->hover_valid )
  { fold = rlc_fold_at_gutter(ti, b->hover_x, b->hover_y);
    hr = rlc_href_at(b, b->hover_x, b->hover_y, NULL, NULL);
    if ( hr && isNil(ti->link_message) && !href_is_ellipsis(hr) )
      hr = NULL;
  }

  assign(ti, armed_fold, fold ? ON : OFF);
  *link_changed = (hr != b->armed_href);
  if ( *link_changed )
  { b->armed_href = hr;
    assign(ti, armed_link, hr ? ON : OFF);
  }

  if ( notNil(ti->hover_message) && !isFreeingObj(ti) )
  { Name target = ( !hr ? (Name)NIL :
		    href_is_ellipsis(hr) ? CtoName("ellipsis:") :
					   TCHAR2Name(hr->link) );

    if ( target != ti->hover_link )
    { assign(ti, hover_link, target);
      forwardReceiverCode(ti->hover_message, ti, target,
			  hr ? (Any)toInt(b->hover_y) : NIL, EAV);
    }
  }

  return was_armed != (isOn(ti->armed_link) || isOn(ti->armed_fold));
}

static status
eventTerminalImage(TerminalImage ti, EventObj ev)
{ if ( ev->id == NAME_locMove )
  { Int x, y;
    RlcData b = ti->data;
    bool link_changed;

    get_xy_event(ev, ti, ON, &x, &y);
    b->hover_x = valInt(x);
    b->hover_y = valInt(y);
    b->hover_valid = true;
    rlc_update_hover(ti, &link_changed);	/* window updates the cursor */
    if ( link_changed )
      refreshTerminalImage(ti);		/* repaint old + new armed run */

    if ( isNil(ti->link_message) )
      fail;				/* nothing else here is ours */

    if ( rlc_mouse_event(ti, ev) )	/* the link is ours, the motion */
      succeed;				/* may be the application's */

    fail;
  }

  if ( isAEvent(ev, NAME_areaExit) )
  { RlcData b = ti->data;
    bool link_changed;

    b->hover_valid = false;
    rlc_update_hover(ti, &link_changed);
    if ( link_changed )
      refreshTerminalImage(ti);
  }

  DEBUG(NAME_event, Cprintf("Event: %s\n", pp(ev->id)));

  if ( rlc_mouse_event(ti, ev) )
    succeed;

  if ( ev->id == NAME_wheel && rlc_alt_scroll(ti, ev) )
    succeed;

  if ( mapWheelMouseEvent(ev, ti) )
    succeed;

  if ( isAEvent(ev, NAME_focus) )
  { if ( isAEvent(ev, NAME_activateKeyboardFocus) )
      send(ti, NAME_inputFocus, ON, EAV);
    else if ( isAEvent(ev, NAME_deactivateKeyboardFocus) )
      send(ti, NAME_inputFocus, OFF, EAV);
    else
      changed_caret(ti->data);

    succeed;
  }

  if ( isAEvent(ev, NAME_keyboard) )
    return send(ti, NAME_typed, ev, EAV);
  if ( isAEvent(ev, NAME_msMiddleUp) )
    return send(ti, NAME_paste, NAME_primary, EAV);
  if ( isAEvent(ev, NAME_msLeftDown) )
  { RlcData b = ti->data;
    Int x, y;

    if ( isPopupEvent(ev) )		/* MacOS Control-click asks for the */
      fail;				/* menu, not for a selection */

    endIsearchTerminalImage(ti, ON);	/* the mouse takes the selection */
					/* from the page the search found */
    get_xy_event(ev, ti, ON, &x, &y);
    if ( rlc_fold_at_gutter(ti, valInt(x), valInt(y)) )
      succeed;				/* ->msLeftUp does the folding */
    stopDragScrollTerminalImage(ti);
    b->caret_asked.valid = false;	/* a new gesture starts from the */
					/* caret as it is now */
    /* Keep the drag ours when the pointer leaves the terminal, so
     * dragging past its edge can scroll.  The window drops the focus
     * again on the button going up.
     */
    if ( instanceOfObject(ev->window, ClassWindow) )
      focusWindow(ev->window, (Graphical)ti, NIL, DEFAULT,
		  getButtonEvent(ev));
    Name multi = getMulticlickEvent(ev);

    /* Shift-click extends the selection from where it started.  While
     * an application takes the mouse, Shift is also the only way to
     * our own gestures, so there Shift with a double or triple click
     * selects a word or line as it does without Shift elsewhere.
     */
    if ( (valInt(ev->buttons) & BUTTON_shift) &&
	 !(b->mouse_tracking && multi != NAME_single) )
    { if ( b->sel_anchored )
	rlc_extend_selection(b, valInt(x), valInt(y));
      else
	rlc_start_selection(b, valInt(x), valInt(y));
    } else
    { if ( multi == NAME_double )
      { rlc_word_selection(b, valInt(x), valInt(y));
      } else if ( multi == NAME_triple )
      { rlc_line_selection(b, valInt(x), valInt(y));
      } else
	rlc_start_selection(b, valInt(x), valInt(y));
    }
    /* Track the pointer with the caret from here, as an editor does:
     * pressing puts it at the click and dragging carries it along, so
     * that it ends up at the end of the selection.
     */
    rlc_caret_to_selection_end(b, valInt(x), valInt(y));
    succeed;
  }
  if ( isAEvent(ev, NAME_msLeftUp) )
  { RlcData b = ti->data;
    Int x, y;
    TerminalBlock fold;
    stopDragScrollTerminalImage(ti);
    get_xy_event(ev, ti, ON, &x, &y);
    if ( (fold=rlc_fold_at_gutter(ti, valInt(x), valInt(y))) )
      return send(fold, NAME_toggleFold, EAV);
    href *hr = NULL;
    int line;
    if ( (valInt(ev->buttons) & BUTTON_follow_link) )
      hr = rlc_clicked_link(b, valInt(x), valInt(y), &line);
    if ( hr && href_is_ellipsis(hr) )
    { rlc_expand_ellipsis(b, line, hr);
    } else if ( hr && notNil(ti->link_message) )
    { clickedLinkTerminalImage(ti, TCHAR2Name(hr->link));
    } else
    { rlc_caret_to_selection_end(b, valInt(x), valInt(y));
      if ( rlc_has_selection(b) &&
	   isOn(getClassVariableValueObject(ti, NAME_autoCopy)) )
	send(ti, NAME_copy, EAV);
    }
    b->caret_asked.valid = false;	/* the gesture is over */
    /* Not from rlc_set_selection(): the tally is over the whole
     * scroll-back, which is too much to count for every motion event of
     * a drag, and a number that flickers while the selection is still
     * being made is not one to read anyway.
     */
    reportSelectionTerminalImage(ti);
    succeed;
  }
  if ( isAEvent(ev, NAME_msLeftDrag) )
  { Int x, y;
    get_xy_event(ev, ti, ON, &x, &y);
    dragSelectionTerminalImage(ti, valInt(x), valInt(y));
    succeed;
  }
  if ( isAEvent(ev, NAME_msRightUp) )
  { RlcData b = ti->data;
    if ( rlc_has_selection(b) )
    { Int x, y;

      get_xy_event(ev, ti, ON, &x, &y);
      b->caret_asked.valid = false;	/* not part of a left drag */
      rlc_extend_selection(b, valInt(x), valInt(y));
      rlc_caret_to_selection_end(b, valInt(x), valInt(y));
      if ( rlc_has_selection(b) &&
	   getClassVariableValueObject(ti, NAME_autoCopy) )
	send(ti, NAME_copy, EAV);
      reportSelectionTerminalImage(ti);
      succeed;
    }
  }

  fail;
}

/* 1..24 if `id' is a function key event, else 0. */

static int
function_key_number(Any id)
{ const Name fkeys[] =
  { NAME_f1,  NAME_f2,  NAME_f3,  NAME_f4,  NAME_f5,  NAME_f6,
    NAME_f7,  NAME_f8,  NAME_f9,  NAME_f10, NAME_f11, NAME_f12,
    NAME_f13, NAME_f14, NAME_f15, NAME_f16, NAME_f17, NAME_f18,
    NAME_f19, NAME_f20, NAME_f21, NAME_f22, NAME_f23, NAME_f24
  };

  for(size_t i=0; i<sizeof(fkeys)/sizeof(*fkeys); i++)
  { if ( fkeys[i] == id )
      return (int)i+1;
  }

  return 0;
}

/* While a process group of another session owns the pty, control
 * characters belong to that process: it is the tty line discipline,
 * not this window, that decides whether ^C raises a signal or is
 * plain input.  Passing them on is what makes ^C, ^X, ^V and friends
 * work in a program started by shell/1 or process_create/3.
 *
 * The function keys go the same way.  They are epilog's debugger keys
 * at the prompt, but they belong to `mc', `vim' or whatever else the
 * user started: a key the window keeps for itself is one that program
 * can never be given.
 *
 * Page Up and Page Down go the same way, and also while the alternate
 * screen is up: `less', `man', `vim' and the pagers of this world are
 * read with those keys and there is no scroll back for the window to
 * scroll for as long as one of them owns the screen.  Shift is the
 * user's way out, as it is for the wheel (see rlc_alt_scroll()): it
 * keeps the key on this side and scrolls what scroll back there is.
 *
 * Meta combinations do not produce a control character, so the
 * window's own bindings keep working throughout.  Ctrl+Shift does
 * produce one -- the keymap ignores the shift -- and is dealt with in
 * ->typed, which keeps such a key for the window when it has a
 * binding for it.
 */

static bool
clientOwnsKeyTerminalImage(TerminalImage ti, EventObj ev)
{ RlcData b = ti->data;

  if ( ev->id == NAME_pageUp || ev->id == NAME_pageDown )
    return ( !(valInt(ev->buttons) & BUTTON_shift) &&
	     (rlc_alt_screen(b) || rlc_client_owns_terminal(b)) );

  if ( !rlc_client_owns_terminal(b) )
    return false;

  return ( (isInteger(ev->id) && valInt(ev->id) < 32) ||
	   function_key_number(ev->id) != 0 );
}

/* The xterm modifier parameter: 1 plus a bit for each modifier held.
 * Zero if none are, in which case the sequence carries no parameter.
 */

static int
xterm_modifier(EventObj ev)
{ int b = valInt(ev->buttons);
  int m = 0;

  if ( b & BUTTON_shift )   m |= 0x1;
  if ( b & BUTTON_meta )    m |= 0x2;		/* Alt */
  if ( b & BUTTON_control ) m |= 0x4;

  return m ? m+1 : 0;
}

/* Keys xterm reports as a lone final character: the cursor keys (A..D)
 * and F1..F4 (P..S).  Unmodified they use SS3 in application mode and
 * CSI otherwise; F1..F4 always use SS3.  With a modifier they are
 * always `CSI 1 ; <mod> <final>'.
 */

static const char *
final_seq(char *buf, size_t size, int final, int mod, bool app)
{ if ( mod )
    snprintf(buf, size, S_ESC"[1;%d%c", mod, final);
  else if ( app )
    snprintf(buf, size, S_ESC"O%c", final);
  else
    snprintf(buf, size, S_ESC"[%c", final);

  return buf;
}

/* Keys xterm reports as `CSI <num> ~': Insert, Delete, Find, Select and
 * F5..F12.  With a modifier the number is followed by `; <mod>'.
 */

static const char *
tilde_seq(char *buf, size_t size, int num, int mod)
{ if ( mod )
    snprintf(buf, size, S_ESC"[%d;%d~", num, mod);
  else
    snprintf(buf, size, S_ESC"[%d~", num);

  return buf;
}

/* The same modifier parameter with the shift bit set.  It is 1 plus a
 * bit per modifier, so a key that had none becomes 2 (shift alone).
 */

static int
shifted_modifier(int mod)
{ int m = mod ? mod-1 : 0;

  return (m|0x1)+1;
}

static status
typedTerminalImage(TerminalImage ti, EventObj ev)
{ int chr;
  int fn;
  const char *seq = NULL;
  size_t seqlen = 0;			/* 0: strlen(seq) */
  char buf[16];
  RlcData b = ti->data;
  int mod = xterm_modifier(ev);

  /* An incremental search owns the keyboard until it lets go, ahead of
   * everything below: the accelerators would fire on their keys and a
   * process on the terminal would be handed the very letters the user
   * is typing at the window.
   */
  if ( notNil(ti->focus_function) )
  { if ( send(ti, ti->focus_function, ev, EAV) )
      succeed;
    assign(ti, focus_function, NIL);
  }

  /* Command (the GUI key) and Ctrl+Shift are the window's own
   * modifiers: they run our bindings ahead of everything below, and
   * the client never sees them.  A key we have a binding for is ours
   * even when the binding declines -- ->copy without a selection must
   * not leave Command-C to insert a `c' in whatever is reading, nor
   * Ctrl+Shift-C to reach it as the ^C the keymap made of it.  Command
   * is ours whether or not it is bound: it is not terminal input on
   * any platform that has it.
   */
  int btns = valInt(ev->buttons);
  bool ours = ( (btns & BUTTON_gui) ||
		((btns & (BUTTON_shift|BUTTON_control)) ==
		 (BUTTON_shift|BUTTON_control)) );

  if ( ours )
  { bool bound = !!getFunctionKeyBinding(ti->bindings, ev);

    if ( typedKeyBinding(ti->bindings, ev, (Graphical)ti) )
      succeed;
    if ( bound || (btns & BUTTON_gui) )
      succeed;
  }

  if ( !clientOwnsKeyTerminalImage(ti, ev) &&
       typedKeyBinding(ti->bindings, ev, (Graphical)ti) )
    succeed;

  /* Backspace or Delete with a selection in the line being edited takes
   * the selection, as it would in any editor, rather than one character
   * next to the caret.  ->delete_selection fails when the selection is
   * elsewhere on the screen, and the key then does its usual work.
   */
  if ( (ev->id == NAME_BS || ev->id == NAME_DEL ||
	ev->id == NAME_delete) &&
       send(ti, NAME_deleteSelection, EAV) )
    succeed;

  if ( isInteger(ev->id) )
  { chr = valInt(ev->id);
    /* Ctrl+Space is NUL, as in xterm: Emacs' set-mark.  SDL reports it
     * as a space with Control held, there being no `@' on the key.
     */
    if ( chr == ' ' && (btns & BUTTON_control) )
      chr = 0;
  } else if ( ev->id == NAME_BS )
  { chr = 127;
  } else if ( ev->id == NAME_DEL )
  { seq = tilde_seq(buf, sizeof(buf), 3, mod);
  } else if ( ev->id == NAME_TAB )
  { /* Shift+Tab is the back-tab (CBT), which xterm reports as `CSI Z'
     * and every client that walks a form backwards reads as that.  A
     * plain tab is what the shift-less key sends, and what Shift+Tab
     * used to send: indistinguishable from Tab, so the client only
     * ever went forwards.
     */
    if ( (valInt(ev->buttons) & (BUTTON_shift|BUTTON_meta)) == BUTTON_shift )
    { if ( mod > 2 )			/* shift and something else */
	snprintf(buf, sizeof(buf), S_ESC"[1;%dZ", mod);
      else
	strcpy(buf, S_ESC"[Z");
      seq = buf;
    } else
    { chr = '\t';
    }
  } else if ( ev->id == NAME_RET )
  { chr = '\r';
  } else if ( ev->id == NAME_ESC )
  { chr = ESC;
  } else if ( ev->id == NAME_cursorUp )
  { seq = final_seq(buf, sizeof(buf), 'A', mod, b->app_escape);
  } else if ( ev->id == NAME_cursorDown )
  { seq = final_seq(buf, sizeof(buf), 'B', mod, b->app_escape);
  } else if ( ev->id == NAME_cursorRight )
  { seq = final_seq(buf, sizeof(buf), 'C', mod, b->app_escape);
  } else if ( ev->id == NAME_cursorLeft )
  { seq = final_seq(buf, sizeof(buf), 'D', mod, b->app_escape);
  } else if ( ev->id == NAME_end )	/* unmodified: ->cursor_end */
  { seq = final_seq(buf, sizeof(buf), 'F', mod, b->app_escape);
  } else if ( ev->id == NAME_cursorHome ) /* unmodified: ->cursor_home */
  { seq = final_seq(buf, sizeof(buf), 'H', mod, b->app_escape);
  } else if ( ev->id == NAME_delete )
  { seq = tilde_seq(buf, sizeof(buf), 3, mod);
  } else if ( ev->id == NAME_pageUp || ev->id == NAME_pageDown )
  { /* The unmodified keys are bound to ->cursor_page_up and
     * ->cursor_page_down, which only get here through the binding
     * being skipped for a client that owns them.  A modified one has
     * no binding and arrives here whether or not there is a client to
     * read it; without one we scroll, as the plain key does.
     */
    if ( !clientOwnsKeyTerminalImage(ti, ev) )
      return send(ti, ev->id == NAME_pageUp ? NAME_cursorPageUp
					    : NAME_cursorPageDown, EAV);

    seq = tilde_seq(buf, sizeof(buf), ev->id == NAME_pageUp ? 5 : 6, mod);
  } else if ( ev->id == NAME_insert )
  { seq = tilde_seq(buf, sizeof(buf), 2, mod);
  } else if ( ev->id == NAME_find )	/* the VT220 editing keys that */
  { seq = tilde_seq(buf, sizeof(buf), 1, mod);	/* are not Home and End */
  } else if ( ev->id == NAME_select )
  { seq = tilde_seq(buf, sizeof(buf), 4, mod);
  } else if ( ev->id == NAME_begin )	/* the middle of the keypad */
  { seq = final_seq(buf, sizeof(buf), 'E', mod, b->app_escape);
  } else if ( (fn=function_key_number(ev->id)) )
  { static const int tilde[] = {15,17,18,19,20,21,23,24}; /* F5..F12 */

    /* F13..F24 are Shift+F1..F12: that is what the terminfo entry for
     * xterm says they send (kf13=\E[1;2P ... kf24=\E[24;2~), and it is
     * what a keyboard without that second row produces for them.
     */
    if ( fn > 12 )
    { fn -= 12;
      mod = shifted_modifier(mod);
    }

    if ( fn <= 4 )
      seq = final_seq(buf, sizeof(buf), 'P'+fn-1, mod, true);
    else
      seq = tilde_seq(buf, sizeof(buf), tilde[fn-5], mod);
  } else
    fail;

  /* Alt sends ESC ahead of the key, as xterm's metaSendsEscape */
  if ( !seq && (btns & BUTTON_meta) && chr >= 0 && chr < 128 )
  { buf[0] = ESC;
    buf[1] = chr;
    buf[2] = 0;
    seq = buf;
    seqlen = 2;				/* Alt+Ctrl+Space is ESC NUL */
  }

  if ( seq )
  { dropInputSelectionTerminalImage(ti);
    rlc_input_to_screen(ti->data);
    rlc_send(ti->data, seq, seqlen ? seqlen : strlen(seq));
  } else
  { /* Typing over a selection replaces it, as it would in any editor.
     * Only for a character that inserts itself: a control key is a
     * command, and the meta keys became a sequence above.
     * ->delete_selection declines a selection that is not in the input,
     * so this costs nothing anywhere else on the screen.  What it
     * declines is dropped instead: the line is about to look different
     * either way.
     */
    if ( chr < ' ' || chr == DEL ||
	 !send(ti, NAME_deleteSelection, EAV) )
      dropInputSelectionTerminalImage(ti);
    typed_char(ti->data, chr);
  }

  succeed;
}

static status
insertSelfTerminalImage(TerminalImage ti, Int chr)
{ typed_char(ti->data, valInt(chr));

  succeed;
}

static Name
getURLTerminalImage(TerminalImage ti, Any from)
{ Int x, y;

  if ( instanceOfObject(from, ClassEvent) )
  { get_xy_event(from, ti, ON, &x, &y);
  } else
  { Point pt = from;
    x = pt->x;
    y = pt->y;
  }

  const uchar_t *link = rlc_over_link(ti->data, valInt(x), valInt(y));
  if ( link )
    answer(TCHAR2Name(link));

  fail;
}


static CursorObj
getDisplayedCursorTerminalImage(TerminalImage ti)
{ if ( isOn(ti->armed_link) || isOn(ti->armed_fold) )
    return getClassVariableValueObject(ti, NAME_linkCursor);
  else
    return ti->cursor;
}

static status
hasSelectionTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  return rlc_has_selection(b);
}

static status
selectAllTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  rlc_select_all(b);
  reportSelectionTerminalImage(ti);
  succeed;
}

static StringObj
getSelectedTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  uchar_t *sel = rlc_selection(b);

  if ( sel )
  { StringObj str = TCHAR2String(sel);
    if ( str )
      pushAnswerObject(str);
    answer(str);
  }

  fail;
}


		 /*******************************
		 *            SEARCH            *
		 *******************************/

/* The methods below address the buffer as a flat sequence of
 * characters; see the comment above rlc_buffer_text() for what an
 * index is and how long it stays valid.
 */

static Int
getLengthTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_buffer_text(b, &len, &pos);

  if ( !text )
    fail;
  rlc_free(text);
  rlc_free(pos);

  answer(toInt(len));
}

static StringObj
getContentsTerminalImage(TerminalImage ti, Int from, Int size)
{ RlcData b = ti->data;
  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_buffer_text(b, &len, &pos);

  if ( !text )
    fail;

  size_t f = isDefault(from) ? 0 : (size_t)max(0, valInt(from));
  if ( f > len )
    f = len;
  size_t n = isDefault(size) ? len-f : (size_t)max(0, valInt(size));
  if ( n > len-f )
    n = len-f;

  text[f+n] = 0;
  StringObj str = TCHAR2String(&text[f]);
  rlc_free(text);
  rlc_free(pos);
  if ( str )
  { pushAnswerObject(str);
    answer(str);
  }

  fail;
}

/* Search for a string, as text_buffer<-find does and with the same
 * defaults: the search is case sensitive, ignores word boundaries and
 * reports the end of a match going forwards and its start going back.
 * `from` outside the buffer is clamped to the nearest end.  Fails if
 * there is no match.
 */

static Int
getFindTerminalImage(TerminalImage ti, Int from, StringObj str, Int times,
		     Name start, BoolObj exactcase, BoolObj wordmode)
{ RlcData b = ti->data;
  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_buffer_text(b, &len, &pos);

  if ( !text )
    fail;
  rlc_free(pos);

  ssize_t n  = isDefault(times) ? 1 : valInt(times);
  char az    = ( isDefault(start) ? (n >= 0 ? 'z' : 'a')
				  : start == NAME_start ? 'a' : 'z' );
  bool ec    = isDefault(exactcase) || exactcase == ON;
  bool wm    = notDefault(wordmode) && wordmode == ON;
  ssize_t f  = valInt(from);
  if ( f < 0 )
    f = 0;
  else if ( (size_t)f > len )
    f = len;

  ssize_t hit = ucs_find(b, text, len, f, &str->data, n, az, ec, wm);
  rlc_free(text);

  if ( hit < 0 )
    fail;

  answer(toInt(hit));
}

/* Make [from, to) the selection.  Both @default clears it, as does an
 * empty region; a single @default reaches to that end of the buffer.
 * The endpoints are clamped and swapped if they arrive the wrong way
 * round: the paint path walks the ring from the start of the selection
 * to its end and draws nothing sensible if the start comes last.
 */

static status
selectionTerminalImage(TerminalImage ti, Int from, Int to)
{ RlcData b = ti->data;

  b->sel_word = false;			/* an index says characters */

  if ( isDefault(from) && isDefault(to) )
  { rlc_set_selection(b, 0, 0, 0, 0);
    reportSelectionTerminalImage(ti);
    succeed;
  }

  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_buffer_text(b, &len, &pos);
  if ( !text )
    fail;

  ssize_t f = isDefault(from) ? 0            : valInt(from);
  ssize_t t = isDefault(to)   ? (ssize_t)len : valInt(to);

  f = min(max(f, 0), (ssize_t)len);
  t = min(max(t, 0), (ssize_t)len);
  if ( f > t )
  { ssize_t tmp = f; f = t; t = tmp;
  }

  if ( f == t )
  { rlc_set_selection(b, 0, 0, 0, 0);
  } else
  { rlc_pos ps = rlc_pos_start(b, text, pos, len, f);
    rlc_pos pe = rlc_pos_end(pos, t);

    rlc_set_selection(b, ps.line, ps.cell, pe.line, pe.cell);
  }

  rlc_free(text);
  rlc_free(pos);
  reportSelectionTerminalImage(ti);
  succeed;
}

/* Scroll the line holding `index` into view, moving as little as we
 * can: an incremental search asks for this on every keystroke, and a
 * window that recentres each time is one the eye cannot follow.  Does
 * nothing while the line is already on the screen.
 */

static status
scrollToTerminalImage(TerminalImage ti, Int index)
{ RlcData b = ti->data;

  if ( rlc_alt_screen(b) )		/* the application owns the window */
    fail;

  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_buffer_text(b, &len, &pos);
  if ( !text )
    fail;

  ssize_t i = valInt(index);
  status rc = FAIL;

  if ( i >= 0 && (size_t)i <= len )
  { rlc_pos p = rlc_pos_start(b, text, pos, len, i);

    rlc_unfold_line(b, p.line);		/* show what was asked for */

    /* Both counts run from b->first: rlc_view_count() cannot return a
     * negative, so asking it directly how far the line is from the top
     * of the window reports a line above the window as far below it.
     */
    int row = ( rlc_view_count(b, b->first, p.line) -
		rlc_view_count(b, b->first, b->window_start) );

    if ( row < 0 )
      rlc_scroll_lines(b, row-1);	/* a line of context above */
    else if ( row >= b->window_size )
      rlc_scroll_lines(b, row - (b->window_size-1));
    rc = SUCCEED;
  }

  rlc_free(text);
  rlc_free(pos);
  return rc;
}


		 /*******************************
		 *     INCREMENTAL SEARCH       *
		 *******************************/

/* Emacs-style incremental search over the buffer, as class editor does
 * it: ->isearch_backward puts a focus function in the way of ->typed,
 * which then sees every key until the search ends.
 *
 * Backward, because a terminal's history lies behind the caret: there
 * is nothing ahead of a prompt to find.
 *
 * The hit is the selection.  The ring already carries the selection
 * through everything that can happen to it -- a rewrap moves it, a
 * recycled line clears it -- so the search has nothing of its own to
 * keep up to date except where it started from, which it needs to give
 * back the caret and the view when the user gives up.
 */

static bool
rlc_isearching(RlcData b)
{ TerminalImage ti = b->object;

  return ti && notNil(ti->focus_function);
}

/* Index of a ring position in the text rlc_buffer_text() handed out,
 * or -1 if the position is not in the buffer (any more).
 */

static ssize_t
rlc_index_at(const rlc_pos *pos, size_t len, int line, int cell)
{ for(size_t i=0; i<=len; i++)
  { if ( pos[i].line == line && pos[i].cell >= cell )
      return i;
  }

  return -1;
}

/* Where the next search step starts.
 *
 * A repeat steps one character off the hit it is on, which is what
 * makes it move on rather than find what it is standing on.  Off the
 * *start* of the hit: a match going backwards begins before its end
 * and would be found all over again.
 *
 * Everything that changes the search string starts from the base
 * instead, which is where the search began or, once it has been
 * repeated, the hit that repeat landed on.  So the hit for a string is
 * the first one from the base, whatever order the characters were
 * typed and deleted in.  Looking from the current hit instead would
 * make deleting a character keep whatever the search had walked to:
 * type `fora' over `format ... forall ... format' and the hit leaves
 * the format it was narrowing down for the forall behind it; deleting
 * the `a' has to give that format back.
 */

static ssize_t
rlc_isearch_start(RlcData b, const rlc_pos *pos, size_t len,
		  bool fwd, bool repeat)
{ ssize_t start;

  if ( repeat )				/* one on from the hit we are on */
  { start = ( rlc_has_selection(b)
	      ? rlc_index_at(pos, len, b->sel_start_line, b->sel_start_char)
	      : rlc_index_at(pos, len,
			     b->isearch.base_line, b->isearch.base_char) );
  } else				/* the first hit from the base */
  { start = rlc_index_at(pos, len,
			 b->isearch.base_line, b->isearch.base_char);
  }

  if ( start < 0 )			/* scrolled out from under us */
    return fwd ? 0 : (ssize_t)len;

  /* After the fallback, not before it: stepping off the far end of the
   * buffer is how a repeat runs out of places to look, and turning
   * that into "start over at the other end" here would wrap on the
   * first failure rather than on the attempt after it.
   */
  if ( repeat )
    start += fwd ? 1 : -1;

  return start;
}

static void
reportIsearchTerminalImage(TerminalImage ti, int index, int total)
{ StringObj s = ti->search_string;

  if ( total > 0 )
    send(ti, NAME_report, NAME_status, CtoName("ISearch %s: %s (%d/%d)"),
	 ti->search_direction, s, toInt(index), toInt(total), EAV);
  else
    send(ti, NAME_report, NAME_status, CtoName("ISearch %s: %s"),
	 ti->search_direction, isNil(s) ? (Any)CtoName("") : (Any)s, EAV);
}

/* Which of the buffer's matches `hit' is, and how many there are.
 * Counted from the start of the buffer whichever way the search is
 * going, so that `3/4' says the third of four places rather than the
 * third one looked at, and walking back through them counts down.
 *
 * Every position the string occurs at counts, overlapping ones
 * included: a repeat steps a single character, so those are places the
 * user can get to and would otherwise be missing from the tally.
 *
 * The whole buffer, not the page: what the number is for is knowing
 * how much there is to walk through, and most of it is off the screen.
 */

static int
rlc_match_count(RlcData b, const uchar_t *text, size_t len, PceString str,
		bool exact_case, bool word, ssize_t hit, int *index)
{ int total = 0;
  ssize_t at = 0;

  *index = 0;
  for(;;)
  { at = ucs_find(b, text, len, at, str, 1, 'a', exact_case, word);
    if ( at < 0 )
      break;
    total++;
    if ( at == hit )
      *index = total;
    at++;
  }

  return total;
}

/* Say on the bar how many other places the selection occurs, in the
 * shape an incremental search reports its hit in and counted the same
 * way: over the whole buffer, most of which is off the screen, while
 * what is highlighted is the page.
 *
 * A selection that occurs nowhere else says nothing at all -- there is
 * nothing to walk to, and a plain selection is what the user asked for
 * by making it.  Neither does one we do not look for (see
 * rlc_selection_needle()); both take the bar down again, as leaving a
 * tally up for a selection that is gone would be worse than saying
 * nothing.
 *
 * Whole-word matching can put the selection itself outside the matches
 * -- it is not a word where it sits, but the same letters are a word
 * elsewhere -- and then there is no `n of' to give.
 */

static void
reportSelectionTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  StringObj s = ti->selection_string;

  if ( notNil(s) )
  { size_t len;
    rlc_pos *pos;
    uchar_t *text = rlc_buffer_text(b, &len, &pos);

    if ( text )
    { ssize_t hit = rlc_index_at(pos, len,
				 b->sel_start_line, b->sel_start_char);
      int index;
      int total = rlc_match_count(b, text, len, &s->data,
				  ti->exact_case == ON,
				  rlc_match_word(b), hit, &index);

      rlc_free(text);
      rlc_free(pos);

      if ( total > 1 )
      { if ( index > 0 )
	  send(ti, NAME_report, NAME_status,
	       CtoName("Selection: %s (%d/%d)"),
	       s, toInt(index), toInt(total), EAV);
	else
	  send(ti, NAME_report, NAME_status,
	       CtoName("Selection: %s (%d matches)"), s, toInt(total), EAV);
	return;
      }
    }
  }

  send(ti, NAME_report, NAME_status, CtoName(""), EAV);
}

/* Start a search.  `seed' is what to look for, or `@nil' to start with
 * nothing and take what the user types.
 *
 * A seeded search starts from the selection the seed came from rather
 * than from the caret, and keeps that selection: the next thing it does
 * is a repeat, and a repeat steps off the hit it is on, which is what
 * makes the first ^R over a selection land on the match before it.  The
 * selection is put back if the search is abandoned, so ^G gives back
 * what was picked as well as the view it was picked in.
 */

static status
startIsearchTerminalImage(TerminalImage ti, Name direction, StringObj seed)
{ RlcData b = ti->data;

  if ( rlc_alt_screen(b) )
  { send(ti, NAME_report, NAME_warning,
	 CtoName("Cannot search the alternate screen"), EAV);
    fail;
  }

  assign(ti, search_direction,      direction);
  assign(ti, search_wrapped_warned, OFF);
  assign(ti, focus_function,        NAME_Isearch);

  b->isearch.window_start = b->window_start;
  b->isearch.seeded       = notNil(seed);

  if ( isNil(seed) )
  { assign(ti, search_string, NIL);

    b->isearch.origin_line = b->caret_y;
    b->isearch.origin_char = b->caret_x;

    b->sel_word = false;		/* it starts without a selection, */
    rlc_set_selection(b, 0, 0, 0, 0);	/* so without one to take this from */
  } else
  { /* A copy: the search edits its string as the user types and
     * backspaces, and <-selection_string is not its to edit.
     */
    assign(ti, search_string,
	   newObject(ClassString, name_procent_s, seed, EAV));

    b->isearch.origin_line     = b->sel_start_line;
    b->isearch.origin_char     = b->sel_start_char;
    b->isearch.held_start_line = b->sel_start_line;
    b->isearch.held_start_char = b->sel_start_char;
    b->isearch.held_end_line   = b->sel_end_line;
    b->isearch.held_end_char   = b->sel_end_char;
  }

  b->isearch.base_line = b->isearch.origin_line;
  b->isearch.base_char = b->isearch.origin_char;

  reportIsearchTerminalImage(ti, 0, 0);

  succeed;
}

static status
beginIsearchTerminalImage(TerminalImage ti, Name direction)
{ return startIsearchTerminalImage(ti, direction, NIL);
}

/* Search on from the selection for what it holds: the matches that are
 * already lit up (see rlc_selection_needle()) are the ones this walks,
 * and it is the ordinary incremental search from there on.  Fails when
 * there is no such selection, which is what lets ^S and ^R keep their
 * ordinary meaning for whatever is reading from the terminal.
 */

static status
isearchSelectionTerminalImage(TerminalImage ti, Name direction)
{ StringObj seed = ti->selection_string;

  if ( isNil(seed) )
    fail;

  if ( !startIsearchTerminalImage(ti, direction, seed) )
    fail;

  executeIsearchTerminalImage(ti, DEFAULT, true);
  succeed;			/* the search has the key from here on, */
}				/* whether or not it found anything */

/* Leave the search.  `keep' says whether the hit stays selected: ^G
 * gives back the view and the selection the search started from, any
 * other way out leaves what was found on the screen.
 */

static status
endIsearchTerminalImage(TerminalImage ti, BoolObj keep)
{ RlcData b = ti->data;

  if ( !rlc_isearching(b) )
    succeed;

  assign(ti, focus_function, NIL);
  assign(ti, search_string,  NIL);

  b->changed |= CHG_CHANGED;		/* the matches all over the page go */

  if ( keep == OFF )
  { /* Only what is still in the ring: output during the search may have
     * pushed the lines we started from out, and a stale index counts as
     * a line like any other.  A search that started from a selection
     * gives that selection back; one that started from the caret had
     * none to give.
     */
    if ( b->isearch.seeded &&
	 rlc_between(b, b->first, b->last, b->isearch.held_start_line) &&
	 rlc_between(b, b->first, b->last, b->isearch.held_end_line) )
      rlc_set_selection(b, b->isearch.held_start_line,
			 b->isearch.held_start_char,
			 b->isearch.held_end_line,
			 b->isearch.held_end_char);
    else
      rlc_set_selection(b, 0, 0, 0, 0);

    if ( rlc_between(b, b->first, b->last, b->isearch.window_start) )
      rlc_scroll_lines(b, ( rlc_count_lines(b, b->first,
					    b->isearch.window_start) -
			    rlc_count_lines(b, b->first, b->window_start) ));
  }
  b->isearch.seeded = false;

  /* The hit that stays selected is a selection like any other, so the
   * matches the search was showing carry straight over to the ones the
   * selection shows rather than blinking out under the cursor: the
   * needle could not be set while the search ran, and the redraw sets
   * it now that the focus function has let go.
   */
  rlc_request_redraw(b);
  reportSelectionTerminalImage(ti);	/* hides the bar when there is */
					/* nothing to say */
  succeed;
}

/* One search step.  `chr' is a character to append to the search
 * string, or @default when the string is already what it should be.
 *
 * `repeat' says whether this asks for the *next* hit -- what ^S and ^R
 * do -- rather than for a fresh look at where the current one is.
 * Only a repeat steps off the hit; changing the search string, whether
 * by typing, by backspace or by ^W, looks again at the place the hit
 * already is, so a search stays where the user can see it for as long
 * as it still matches there.
 *
 * The wrap follows Emacs and class editor: the first failure only says
 * so, and the attempt after it starts over at the far end.
 */

static status
executeIsearchTerminalImage(TerminalImage ti, Int chr, bool repeat)
{ RlcData b = ti->data;
  bool fwd = ti->search_direction == NAME_forward;

  if ( notDefault(chr) )
  { if ( isNil(ti->search_string) )
      assign(ti, search_string, newObject(ClassString, EAV));
    insertCharacterString(ti->search_string, chr, DEFAULT, DEFAULT);
  }

  if ( isNil(ti->search_string) ||
       valInt(getSizeCharArray(ti->search_string)) == 0 )
  { reportIsearchTerminalImage(ti, 0, 0);
    succeed;
  }

  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_buffer_text(b, &len, &pos);
  if ( !text )
    fail;

  ssize_t start = rlc_isearch_start(b, pos, len, fwd, repeat);
  ssize_t times = fwd ? 1 : -1;
  bool ec = ti->exact_case == ON;
  bool wm = rlc_match_word(b);
  ssize_t hit = ucs_find(b, text, len, start, &ti->search_string->data,
			 times, 'a', ec, wm);

  if ( hit < 0 && ti->search_wrapped_warned == ON )
  { hit = ucs_find(b, text, len, fwd ? 0 : (ssize_t)len,
		   &ti->search_string->data, times, 'a', ec, wm);
    assign(ti, search_wrapped_warned, OFF);
  }

  /* Every line on the page can hold a match, and a redraw otherwise
   * repaints only the lines that say they changed -- which for a
   * search step is just the two the hit moved between.  The rest kept
   * whatever they were painted with, so matches went unpainted and old
   * ones stayed.
   */
  b->changed |= CHG_CHANGED;
  rlc_request_redraw(b);

  if ( hit < 0 )
  { send(ti, NAME_report, NAME_warning, CtoName("Failing ISearch: %s"),
	 ti->search_string, EAV);
    if ( ti->search_wrapped_warned == OFF )
      assign(ti, search_wrapped_warned, ON);
  } else
  { size_t end = hit + valInt(getSizeCharArray(ti->search_string));
    if ( end > len )
      end = len;
    rlc_pos ps = rlc_pos_start(b, text, pos, len, hit);
    rlc_pos pe = rlc_pos_end(pos, end);

    int index;
    int total = rlc_match_count(b, text, len, &ti->search_string->data,
				ec, wm, hit, &index);

    rlc_set_selection(b, ps.line, ps.cell, pe.line, pe.cell);
    send(ti, NAME_scrollTo, toInt(hit), EAV);
    reportIsearchTerminalImage(ti, index, total);
    assign(ti, search_wrapped_warned, OFF); /* we are somewhere again */
    if ( repeat )			/* asked to move on, so we did: the */
    { b->isearch.base_line = ps.line;	/* string is looked up from here now */
      b->isearch.base_char = ps.cell;
    }
  }

  rlc_free(text);
  rlc_free(pos);
  succeed;
}

/* The two things that decide what counts as a match.  Changing one
 * while a search is running looks again from where it is looking from,
 * so the hit, the tally and what is painted all follow at once.
 */

static status
searchAgainTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;

  if ( rlc_isearching(b) && notNil(ti->search_string) )
    return executeIsearchTerminalImage(ti, DEFAULT, false);

  /* They decide what a selection matches as well.  ->search_word also
   * decides whether a one-character selection is looked for at all, so
   * the needle itself has to be worked out again, not just the tally.
   *
   * The page is damaged whether or not the needle changed: these change
   * which places on it match without changing what is looked for, and
   * the redraw only damages when the string itself moved.
   */
  if ( rlc_has_selection(b) )
  { b->changed |= CHG_CHANGED;
    rlc_request_redraw(b);
    reportSelectionTerminalImage(ti);
  }

  succeed;
}

static status
exactCaseTerminalImage(TerminalImage ti, BoolObj exact)
{ assign(ti, exact_case, exact);
  return searchAgainTerminalImage(ti);
}

static status
searchWordTerminalImage(TerminalImage ti, BoolObj word)
{ RlcData b = ti->data;

  assign(ti, search_word, word);
  /* Otherwise the box could not be turned off over a double-clicked
   * word: the selection would go on asking for whole words and the box
   * would say something the matching disagrees with.
   */
  if ( word == OFF )
    b->sel_word = false;

  return searchAgainTerminalImage(ti);
}

static status
isearchForwardTerminalImage(TerminalImage ti)
{ return beginIsearchTerminalImage(ti, NAME_forward);
}

static status
isearchBackwardTerminalImage(TerminalImage ti)
{ return beginIsearchTerminalImage(ti, NAME_backward);
}

static status
isearchSelectionForwardTerminalImage(TerminalImage ti)
{ return isearchSelectionTerminalImage(ti, NAME_forward);
}

static status
isearchSelectionBackwardTerminalImage(TerminalImage ti)
{ return isearchSelectionTerminalImage(ti, NAME_backward);
}

/* Take the word behind the hit into the search string, the way ^W does
 * in Emacs: having found where something starts, this is how one asks
 * for the whole of it without typing it out.
 */

static status
extendIsearchToWordTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  size_t len;
  rlc_pos *pos;
  uchar_t *text;

  if ( !rlc_has_selection(b) || isNil(ti->search_string) )
    succeed;				/* nothing found to extend */

  if ( !(text=rlc_buffer_text(b, &len, &pos)) )
    fail;

  ssize_t start = rlc_index_at(pos, len, b->sel_start_line, b->sel_start_char);
  ssize_t end   = ( start < 0 ? (ssize_t)len
		    : start + valInt(getSizeCharArray(ti->search_string)) );

  /* Whatever separates the hit from the next word comes along with it,
   * so that pressing this again walks on word by word.  Not across a
   * line though: on a terminal a line is what things are written in,
   * and a search string with a line break in it matches almost nothing.
   */
  ssize_t gap = end;
  while( gap >= 0 && (size_t)gap < len &&
	 text[gap] != '\n' && !rlc_is_word_char(b, text[gap]) )
    gap++;
  ssize_t word = gap;
  while( word >= 0 && (size_t)word < len && rlc_is_word_char(b, text[word]) )
    word++;

  bool grew = word > gap;
  if ( grew )
  { for(ssize_t i=end; i<word; i++)
      insertCharacterString(ti->search_string, toInt(text[i]), DEFAULT, DEFAULT);
  }

  rlc_free(text);
  rlc_free(pos);

  if ( !grew )
  { /* Not the report's status: it fails when there is nowhere to show
     * it, and a focus function that fails hands the key to the client.
     */
    send(ti, NAME_report, NAME_warning,
	 CtoName("No word behind the hit"), EAV);
    succeed;
  }

  return executeIsearchTerminalImage(ti, DEFAULT, false);
}

/* Drop the last character of the search string, and say whether
 * anything is left.
 */

static bool
shortenIsearchTerminalImage(TerminalImage ti)
{ if ( notNil(ti->search_string) )
  { int size = valInt(getSizeCharArray(ti->search_string));

    if ( size > 1 )
    { deleteString(ti->search_string, toInt(size-1), DEFAULT);
      return true;
    }
  }

  assign(ti, search_string, NIL);
  return false;
}

/* The focus function: every key while the search runs.  Where class
 * editor lets a key it does not want fall through to its ordinary
 * meaning, we have to be careful about which ones: an unhandled key
 * here is sent to the process on the terminal, and ending a search
 * with Return is not a reason to submit a line to the shell.  So the
 * keys that end the search are swallowed, and only those whose
 * ordinary meaning is worth having -- ^C above all, which is how one
 * interrupts a program that is still running -- fall through.
 */

static status
IsearchTerminalImage(TerminalImage ti, EventObj ev)
{ RlcData b = ti->data;
  Name cnm = characterName(ev);
  Any cmd  = getFunctionKeyBinding(ti->bindings, cnm);
  int chr  = isInteger(ev->id) ? valInt(ev->id) : -1;

  if ( cmd == NAME_isearchForward || cmd == NAME_isearchBackward ||
       chr == Control('S') || chr == Control('R') )
  { Name dir = ( cmd == NAME_isearchBackward || chr == Control('R')
		 ? NAME_backward : NAME_forward );

    assign(ti, search_direction, dir);
    return executeIsearchTerminalImage(ti, DEFAULT, true);
  }

  if ( cnm == NAME_backspace || ev->id == NAME_BS ||
       chr == Control('H') || chr == 127 )
  { if ( shortenIsearchTerminalImage(ti) )
      return executeIsearchTerminalImage(ti, DEFAULT, false);

    rlc_set_selection(b, 0, 0, 0, 0);	/* nothing left to look for */
    reportIsearchTerminalImage(ti, 0, 0);
    succeed;
  }

  if ( chr == Control('W') )		/* take the rest of the word too */
    return extendIsearchToWordTerminalImage(ti);

  if ( valInt(ev->buttons) & BUTTON_meta )
  { if ( chr == 'c' )			/* what counts as a match */
      return exactCaseTerminalImage(ti, ti->exact_case == ON ? OFF : ON);
    if ( chr == 'w' )
      return searchWordTerminalImage(ti, rlc_match_word(b) ? OFF : ON);
  }

  if ( chr == Control('G') )		/* abort: give back view and hit */
    return endIsearchTerminalImage(ti, OFF);

  if ( chr == ESC || chr == '\r' || chr == '\n' ||
       ev->id == NAME_ESC || ev->id == NAME_RET )
    return endIsearchTerminalImage(ti, ON);

  if ( chr >= ' ' && !(valInt(ev->buttons) & BUTTON_meta) )
    return executeIsearchTerminalImage(ti, toInt(chr), false);

  endIsearchTerminalImage(ti, ON);	/* let the key mean what it means */
  fail;
}


/* Return the logical cursor position as a Point(col, row).
 *
 * col is the visual column on the current line (sum of display widths
 * for cells [0, caret_x)), row is the 0-based visible row counted from
 * the top of the terminal window.  These are the same coordinates that
 * ANSI cursor commands, click translation, and rlc_caret_xy use
 * internally, so tests can drive and inspect the terminal in one
 * consistent coordinate system.
 */
static Point
getCursorPositionTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int col = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);
  int row = rlc_view_count(b, b->window_start, b->caret_y);

  answer(answerObject(ClassPoint, toInt(col), toInt(row), EAV));
}


/* Return the ends of the selection as Point(col, row).
 *
 * The coordinates are the ones <-cursor_position uses, so a selection
 * that is scrolled out of view answers rows outside 0..<-rows-1.  Both
 * fail if there is no selection.  As in class editor, `start' is where
 * the selection was anchored and `end' the side that moved, which is
 * to say that `end' may come before `start' in the text.
 */

static Point
selection_position(RlcData b, int line, int chr)
{ int col = rlc_cell_to_vcol(&b->lines[line], chr);
  int row = rlc_view_count(b, b->window_start, line);

  answer(answerObject(ClassPoint, toInt(col), toInt(row), EAV));
}


static Point
getSelectionStartTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;

  if ( !rlc_has_selection(b) )
    fail;

  return selection_position(b, b->sel_start_line, b->sel_start_char);
}


static Point
getSelectionEndTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;

  if ( !rlc_has_selection(b) )
    fail;

  return selection_position(b, b->sel_end_line, b->sel_end_char);
}


/* Return the size of the terminal in character units.
 *
 * The pixel size (<-width, <-height) only yields this after dividing
 * by the font's cell width and subtracting the margin, i.e. after
 * duplicating rlc_resize_pixel_units().  Report it directly instead,
 * so callers that reason in columns and rows -- the coordinate system
 * <-cursor_position and <-row already use -- need not know the font.
 */
/* The style painted over a cell: the selection, the hit of an
 * incremental search, one of its other matches, or the hyperlink under
 * it.  Fails when the cell is drawn from its own attributes, which is
 * to say from the colours and the bold or underline the client asked
 * for.
 *
 * This goes through the very computation the painter does, so what it
 * answers is what is on the screen rather than a second opinion about
 * it.  Without it nothing outside the window can see a highlight at
 * all, which leaves the whole of the feedback an incremental search
 * gives beyond the reach of a test.
 */

static Style
getCellStyleTerminalImage(TerminalImage ti, Int column, Int row)
{ RlcData b = ti->data;
  int c = valInt(column);
  int r = valInt(row);

  if ( r < 0 || r >= b->window_size || c < 0 || c >= rlc_overlay_width(b) )
    fail;

  int line = rlc_view_line_at_row(b, r);
  RlcTextLine tl = &b->lines[line];
  rlc_span spans[MAX_MATCH_SPANS];
  int nspans = rlc_match_spans(b, spans, MAX_MATCH_SPANS);
  Style overlay[MAXLINE];

  rlc_line_overlay(b, line, tl, rlc_line_in_selection(b, line),
		   spans, nspans, overlay);
  if ( overlay[c] )
    answer(overlay[c]);

  int cell = rlc_vcol_to_cell(tl, c);	/* a hyperlink, then? */
  href *hr = rlc_cell_href(tl, cell);
  if ( hr )
  { Style ls = ( rlc_href_armed(b, line, hr) &&
		 notNil(ti->link_armed_style) &&
		 !isDefault(ti->link_armed_style)
		 ? ti->link_armed_style : ti->link_style );
    if ( notNil(ls) && !isDefault(ls) )
      answer(ls);
  }

  fail;
}

/* What <->search_word says, or what the selection asks for: see
 * rlc_match_word().  The box on the report bar shows this rather than
 * the flag, so that it says what is being matched now.
 */

static BoolObj
getMatchWordTerminalImage(TerminalImage ti)
{ answer(rlc_match_word(ti->data) ? ON : OFF);
}

static Int
getColumnsTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;

  answer(toInt(b->width));
}


static Int
getRowsTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;

  answer(toInt(b->window_size));
}


/* Size in pixels that holds `cols' by `rows' characters.  The inverse
 * of rlc_pixels_to_cells(), so it includes the room for the margins
 * and for the caret below the last row.
 */

static Size
getCellsSizeTerminalImage(TerminalImage ti, Int cols, Int rows)
{ RlcData b = ti->data;
  int w = (valInt(cols)+2)*b->cw;
  int h = valInt(rows)*b->ch + rlc_caret_below_cell(b);

  answer(answerObject(ClassSize, toInt(w), toInt(h), EAV));
}


/* Return the content of the visible row `arg` as a string.
 *
 * `arg` is a 0-based row counted from the top of the terminal window
 * (same reference as <-cursor_position's y).  Wide-char right-half
 * placeholders (code == 0) are skipped; combining marks stay attached
 * to their preceding base.  Rows beyond the active content fail.
 */
static StringObj
getRowTerminalImage(TerminalImage ti, Int arg)
{ RlcData b = ti->data;
  int row  = valInt(arg);

  if ( row < 0 || row >= b->window_size )
    fail;

  int line = rlc_view_line_at_row(b, row);
  RlcTextLine tl = &b->lines[line];

  uchar_t *buf = rlc_read_from_window(b, line, 0, line, tl->size, "\n", 0);
  if ( buf )
  { StringObj str = TCHAR2String(buf);
    rlc_free(buf);
    if ( str )
      pushAnswerObject(str);
    answer(str);
  }

  fail;
}


/* True if `c` is not a Unicode scalar value: out of range, a UTF-16
 * surrogate or a non-character.  None of these can be drawn, so the
 * font has no glyph for them and measuring one yields the width of the
 * "missing glyph" box (typically two cells) rather than a meaningful
 * answer.  Note that clients working in UTF-16 (libedit on Windows) do
 * hand us surrogates and sentinels: see getCwidthTerminalImage().
 */

static bool
not_a_character(uchar_t c)
{ return ( c > 0x10FFFF ||
	   (c >= 0xD800  && c <= 0xDFFF) ||	/* surrogates */
	   (c >= 0xFDD0  && c <= 0xFDEF) ||	/* non-characters */
	   (c&0xFFFE) == 0xFFFE );		/* U+xFFFE, U+xFFFF */
}


/* Return the number of terminal columns occupied by code point `chr`.
 *
 * This exposes terminal_char_cells() -- the classification the grid
 * itself uses -- so that clients needing to predict our layout have a
 * single point of truth rather than a second, drifting copy.  It is in
 * particular consulted by library(editline) (through the hook
 * editline:el_wcwidth/2) so that libedit's cursor arithmetic agrees
 * with our column grid.  Note that the answer deliberately does not
 * depend on the font: see terminal_char_cells().
 *
 * Fails while the terminal has no buffer or cell metrics yet, or if
 * `chr` is not a drawable character, leaving the caller to fall back on
 * its own notion of width.
 */
static Int
getCwidthTerminalImage(TerminalImage ti, Int chr)
{ RlcData b = ti->data;
  uchar_t c = (uchar_t)valInt(chr);

  if ( !b || b->cw <= 0.0 || not_a_character(c) )
    fail;

  answer(toInt(terminal_char_cells(c)));
}

static status
clearSelectionTerminalImage(TerminalImage ti)
{ ti->data->sel_word = false;
  rlc_set_selection(ti->data, 0, 0, 0, 0);
  reportSelectionTerminalImage(ti);
  succeed;
}

/* Send text as a paste: between the brackets of DEC private mode 2004
 * when the client asked for them, so that its line editor inserts the
 * text rather than acting on the keys in it -- a TAB that completes, a
 * newline that enters the line.
 *
 * A line break is sent as the Return key, CR, as xterm does.  The text
 * comes with "\r\n" from Windows and "\n" elsewhere; sending "\r\n"
 * made clients that take both as a line end -- libedit's paste
 * handler, Claude Code -- insert an empty line after every line.
 *
 * Other control characters are dropped, as xterm does.  Pasted text is
 * often copied from a web page or a file someone else wrote, and an
 * ESC in it could end the bracketed paste ("\e[201~") after which the
 * client runs the rest as keys: a newline then enters a command the
 * user never saw.
 */

static bool
rlc_send_pasted(RlcData b, const char *u, size_t ulen)
{ const char *bsm_start = S_ESC"[200~";
  const char *bsm_end = S_ESC"[201~";
  char *text = rlc_malloc(ulen ? ulen : 1);
  size_t tlen = 0;

  if ( !text )
    return false;
  for(size_t i=0; i<ulen; i++)
  { unsigned char c = (unsigned char)u[i];

    if ( c == '\r' && i+1 < ulen && u[i+1] == '\n' )
      continue;				/* \r\n: the \n below sends \r */
    if ( (c < ' ' && c != '\t' && c != '\n' && c != '\r') || c == 0x7f )
      continue;				/* ESC, ^C, ...: see above */
    text[tlen++] = (c == '\n' ? '\r' : c);
  }

  rlc_input_to_screen(b);
  if ( b->bracketed_paste_mode )
    rlc_send(b, bsm_start, strlen(bsm_start));
  if ( rlc_send(b, text, tlen) != (ssize_t)tlen )
  { Cprintf("Failed to send %s\n", u);
    rlc_free(text);
    return false;
  }
  rlc_free(text);
  if ( b->bracketed_paste_mode )
    rlc_send(b, bsm_end, strlen(bsm_end));

  return true;
}

static status
pasteTerminalImage(TerminalImage ti, Name which)
{ if ( isDefault(which) )
    which = NAME_clipboard;
  StringObj str = get(CurrentDisplay(ti), NAME_paste, which, EAV);
  size_t ulen;
  const char *u = stringToUTF8(&str->data, &ulen);

  /* A clipboard paste replaces the selection, as it would in any
   * editor.  Not a primary one: that is the middle-click paste, whose
   * selection is the text being pasted -- deleting it would turn the
   * copy into a move.  ->delete_selection declines a selection outside
   * the input, and clears it either way.
   */
  if ( which != NAME_clipboard || !send(ti, NAME_deleteSelection, EAV) )
    clearSelectionTerminalImage(ti);
  DEBUG(NAME_paste, Cprintf("Paste %zd bytes from %s\n", ulen, pp(which)));

  return rlc_send_pasted(ti->data, u, ulen);
}

static status
copyTerminalImage(TerminalImage ti, Name which)
{ if ( isDefault(which) )
  { StringObj s = getSelectedTerminalImage(ti);
    DisplayObj d = getDisplayGraphical((Graphical)ti);

    if ( s && d )
      return send(d, NAME_copy, s, EAV);

    fail;
  }

  return rlc_copy(ti->data, which);
}

/* Interrupt the process running in this terminal.  If another session
 * owns the pty we hand the tty its interrupt character and let the
 * line discipline signal the foreground process group.  If there is
 * none we fail, leaving the interrupt to a subclass: a prolog_terminal
 * runs its client as a thread of this process, which no tty can reach.
 */

static status
interruptTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int intr;

  if ( rlc_client_owns_terminal(b) && (intr=rlc_interrupt_char(b)) >= 0 )
  { char chr = intr;

    rlc_input_to_screen(b);
    return rlc_send(b, &chr, 1) == 1;
  }

  fail;
}

static Int
getForegroundProcessTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;			/* NULL after ->unlink */
  int pgid;

  if ( b && (pgid=rlc_foreground_process(b)) > 0 )
    answer(toInt(pgid));

  fail;
}

/**
 * Does the tty echo what is sent to it?
 *
 * Echo off says a client put the tty in raw mode and is thus reading
 * and displaying by itself.  That tells us when text we send arrives
 * at a client that is ready for it rather than at one still setting
 * the terminal up, which would display it twice.  Fails if we have no
 * pty, or on a platform that cannot tell.
 */

static BoolObj
getTtyEchoTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;			/* NULL after ->unlink */
  int echo;

  if ( b && (echo=rlc_tty_echo(b)) >= 0 )
    answer(echo ? ON : OFF);

  fail;
}

/**
 * Working directory of the process group that owns the pty, asked of
 * the OS rather than of the client.  Unlike <-working_directory this
 * needs no cooperation, but it only works on some platforms and only
 * while another process owns the terminal.
 */

static Name
getForegroundDirectoryTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;			/* NULL after ->unlink */
  char buf[PATH_MAX];

  if ( b && rlc_foreground_directory(b, buf, sizeof(buf)) )
    answer(FNToName(buf));

  fail;
}

/**
 * Name of the program in <-foreground_process.  See
 * rlc_foreground_command().
 */

static Name
getForegroundCommandTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;			/* NULL after ->unlink */
  char buf[256];

  if ( b && rlc_foreground_command(b, buf, sizeof(buf)) )
    answer(CtoName(buf));

  fail;
}

/**
 * Another program took the terminal or gave it back: the foreground
 * process group changed.  We notice when the client writes and once
 * more shortly after a line is sent to it (see
 * rlc_expect_foreground_change()), so a program that starts without
 * writing anything is seen as well.  Nothing to do here; a subclass
 * may follow the program, e.g., to label its window.
 */

static status
foregroundChangedTerminalImage(TerminalImage ti)
{ (void)ti;

  succeed;
}

static status
checkForegroundTerminalImage(TerminalImage ti)
{ if ( ti->data )
    rlc_check_foreground(ti->data);

  succeed;
}

/**
 * The client reported where it is; see osc7_directory().  A subclass
 * may trap this to follow the client, e.g., to label the window or to
 * open file dialogs in the right place.
 */

static status
workingDirectoryTerminalImage(TerminalImage ti, Name dir, Name host)
{ assign(ti, working_directory, dir);
  assign(ti, host, host);

  succeed;
}

static status
copyOrInterruptTerminalImage(TerminalImage ti)
{ if ( send(ti, NAME_copy, NAME_clipboard, EAV) )
    succeed;
  return send(ti, NAME_interrupt, EAV);
}


/* Drop a selection that the line being edited is about to leave behind.
 *
 * A key we hand the program moves its caret or changes what it is
 * reading, and a highlight over that line then stands over something
 * else than what was picked -- which is why an editor drops the
 * selection as soon as one types on.  What the key cannot touch is left
 * alone: the prompt in front of the input and the output above it come
 * back as they were.
 *
 * Any overlap with the input counts, not just a selection wholly inside
 * it as ->delete_selection asks for: ->select_all makes one that starts
 * in the output and runs into the line being typed, and editing on
 * leaves that one as stale as the rest.
 */

static void
dropInputSelectionTerminalImage(TerminalImage ti)
{ if ( rlc_selection_on_input(ti->data) )
    clearSelectionTerminalImage(ti);
}


/* ->delete_selection
 *	Delete the selection, if it lies inside the line being edited.
 *	Fails otherwise, so that a key bound to this can fall through to
 *	whatever it normally does; the rest of the screen is output and
 *	cannot be taken back.
 *
 *	As with a click that moves the caret, the program on the terminal
 *	does the work: we walk its caret to the end of the selection and
 *	then hand it one delete per grapheme cluster.
 */

/* rlc_delete_input()
 *	Delete [(sl,sc), (el,ec)) of the line being edited.  We can only
 *	ask: walk the caret of the line editor to the end of the range and
 *	hand it a DEL per grapheme cluster.  Unlike a kill command this
 *	also works in vi insert mode, and it leaves the kill buffer alone.
 */

static void
rlc_delete_input(RlcData b, int sl, int sc, int el, int ec)
{ int n, i;

  if ( (n=rlc_cluster_distance(b, sl, sc, el, ec)) > 0 )
  { rlc_caret_to(b, el, ec);
    for(i=0; i<n; i++)
      rlc_send(b, "\177", 1);		/* DEL: ->delete_prev_char */
  }
}

static status
deleteSelectionTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int sl, sc, el, ec;

  if ( !rlc_selection_in_input(b, &sl, &sc, &el, &ec) )
    fail;

  rlc_delete_input(b, sl, sc, el, ec);
  rlc_set_selection(b, 0, 0, 0, 0);
  succeed;
}


/* <-input, ->clear_input and ->send_input act on the first line of a
 * command while the client reads it; see rlc_first_input().  Together
 * they let a command be typed while the user is halfway a line: take
 * the line out, type the command and put the line back when the client
 * asks for the next one.
 *
 * <-input answers tuple(Text, Tail): the text of that line and the
 * number of grapheme clusters behind the caret, which is what
 * ->send_input needs to put the caret back.
 */

static Tuple
getInputTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int sl, sc, el, ec, tail;
  uchar_t *text;
  StringObj str;

  if ( !b || !rlc_first_input(b, &sl, &sc, &el, &ec) )
    fail;

  if ( rlc_sel_lt(b, b->caret_y, b->caret_x, sl, sc) )
    tail = rlc_cluster_distance(b, sl, sc, el, ec);
  else
    tail = rlc_cluster_distance(b, b->caret_y, b->caret_x, el, ec);

  if ( !(text=rlc_read_from_window(b, sl, sc, el, ec, "\n", 0)) )
    fail;
  str = TCHAR2String(text);
  rlc_free(text);
  if ( !str )
    fail;

  answer(answerObject(ClassTuple, str, toInt(tail), EAV));
}


static status
clearInputTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int sl, sc, el, ec;

  if ( !b || !rlc_first_input(b, &sl, &sc, &el, &ec) )
    fail;

  rlc_delete_input(b, sl, sc, el, ec);
  succeed;
}


static status
sendInputTerminalImage(TerminalImage ti, CharArray text, Int tail)
{ RlcData b = ti->data;
  int sl, sc, el, ec;
  size_t ulen;
  const char *u;

  if ( !b || !rlc_first_input(b, &sl, &sc, &el, &ec) )
    fail;

  u = stringToUTF8(&text->data, &ulen);
  if ( !rlc_send_pasted(b, u, ulen) )
    fail;

  if ( notDefault(tail) )
  { const char *left = b->app_escape ? S_ESC"OD" : S_ESC"[D";
    int i, n = valInt(tail);

    for(i=0; i<n; i++)			/* the caret back where it was */
      rlc_send(b, left, strlen(left));
  }

  succeed;
}


/* ->cua_key_as_prefix: event
 *	Is ^X (or ^C) the prefix key it usually is, rather than cut?
 *	Answers the question keybinding.c asks for `prefix_or_cut', and
 *	mirrors editor->cua_key_as_prefix: a prefix unless there is
 *	something here to take and the user stops at the one key.  We ask
 *	for a selection in the input, not just any selection, since that
 *	is all ->cut can act on.
 */

static status
cuaKeyAsPrefixTerminalImage(TerminalImage ti, EventObj ev)
{ int sl, sc, el, ec;

  if ( instanceOfObject(ev, ClassEvent) &&
       (valInt(ev->buttons) & BUTTON_shift) )
    succeed;

  if ( !rlc_selection_in_input(ti->data, &sl, &sc, &el, &ec) )
    succeed;

  if ( ws_wait_for_key(250) )		/* another key follows: a prefix */
    succeed;

  fail;
}


/* ->cut
 *	Copy the selection and delete it.  Only inside the line being
 *	edited: a cut that quietly did no more than copy would be worse
 *	than a key that does nothing.
 */

static status
cutTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  int sl, sc, el, ec;

  if ( !rlc_selection_in_input(b, &sl, &sc, &el, &ec) )
    fail;

  return send(ti, NAME_copy, NAME_clipboard, EAV) &&
	 send(ti, NAME_deleteSelection, EAV);
}

static status
cursorEndTerminalImage(TerminalImage ti)
{ char buf[16];
  const char *seq = final_seq(buf, sizeof(buf), 'F', 0, ti->data->app_escape);

  rlc_send(ti->data, seq, strlen(seq));
  succeed;
}

static status
cursorHomeTerminalImage(TerminalImage ti)
{ char buf[16];
  const char *seq = final_seq(buf, sizeof(buf), 'H', 0, ti->data->app_escape);

  rlc_send(ti->data, seq, strlen(seq));
  succeed;
}

/* ->cursor_page_up, ->cursor_page_down: scroll the scroll back by a
 * page.  These are what the Page Up and Page Down keys are bound to
 * while the window owns them; a client that owns them instead is sent
 * `CSI 5~'/`CSI 6~' by ->typed.
 */

static status
cursorPageUpTerminalImage(TerminalImage ti)
{ return send(ti, NAME_scrollVertical, NAME_backwards,
	      NAME_page, toInt(900), EAV);
}

static status
cursorPageDownTerminalImage(TerminalImage ti)
{ return send(ti, NAME_scrollVertical, NAME_forwards,
	      NAME_page, toInt(900), EAV);
}


static status
saveLinesTerminalImage(TerminalImage ti, Int lines)
{ RlcData b = ti->data;

  if ( b )				/* not while initialising */
  { rlc_set_height(b, valInt(lines));
    lines = toInt(b->height);
    rlc_request_redraw(b);
  }
  assign(ti, save_lines, lines);

  succeed;
}

/* ->scroll_past_end: @on allows scrolling down until the last line is
   at the top of the window, leaving the rest of it empty for what comes
   next.  Switching it off scrolls back if the window is past the end.
*/

static status
scrollPastEndTerminalImage(TerminalImage ti, BoolObj val)
{ if ( ti->scroll_past_end != val )
  { RlcData b = ti->data;

    assign(ti, scroll_past_end, val);
    if ( b && val == OFF )
    { rlc_set_view(b, rlc_clamp_window_start(b, b->window_start));
      b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
      rlc_request_redraw(b);
    }
    if ( b )
      rlc_update_scrollbar(b);
  }

  succeed;
}

static status
refreshTerminalImage(TerminalImage ti)
{ RlcData b = ti->data;
  if ( b )
  { b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
    rlc_request_redraw(b);
  }
  succeed;
}

/* Resolve one of the variants of <-font: the boldened, the slanted and
 * the boldened slanted one.  @default means "derive it from <-font",
 * which is what makes the variants follow a font the client set without
 * naming them.  Whatever we end up with must advance by the same amount
 * as the regular font: the cell grid (b->cw) comes from that font alone
 * (rlc_init_text_dimensions()), so a variant of another pitch would put
 * its glyphs beside the cells they belong to.  Such a variant is derived
 * from <-font instead.  This is what happens to the variants the class
 * variables name if the user only changed the size of <-font: they name
 * fonts of the default size.  If the derived variant does not fit
 * either, the variant becomes @nil and the painter falls back to a font
 * that does fit.
 *
 * `style' is the font style to derive and `weight' its weight, which
 * only the boldened slanted variant needs to name: initialiseFont()
 * infers a bold weight from the style `bold' but not from `italic'.
 */

static bool
same_pitch_font(FontObj f1, FontObj f2)
{ CharArray cmp = (CharArray)NAME_x;

  return getAdvanceFont(f1, cmp) == getAdvanceFont(f2, cmp);
}

static FontObj
variant_font(FontObj font, FontObj var, Name style, Name weight)
{ if ( isNil(var) )
    return var;

  FontObj derived = newObject(ClassFont, font->family, style, font->points,
			      weight, EAV);
  if ( isDefault(var) )
    var = derived;

  if ( var != font && !same_pitch_font(font, var) )
  { if ( var != derived && same_pitch_font(font, derived) )
    { var = derived;
    } else
    { Cprintf("%s: pitch differs from %s; ignored\n", pp(var), pp(font));
      var = NIL;
    }
  }

  return var;
}


/* Fill the three variant slots from `bold', `italic' and `bold_italic',
 * each of which may be @default to have it derived from <-font.  Used
 * both by ->font and by ->initialise, where the slots arrive from the
 * class variables and are as much in need of the pitch check.
 */

static void
assign_variant_fonts(TerminalImage ti,
		     FontObj bold, FontObj italic, FontObj bold_italic)
{ FontObj font = ti->font;

  assign(ti, bold_font,
	 variant_font(font, bold, NAME_bold, DEFAULT));
  assign(ti, italic_font,
	 variant_font(font, italic, NAME_italic, DEFAULT));
  assign(ti, bold_italic_font,
	 variant_font(font, bold_italic, NAME_italic, NAME_bold));
}


static status
fontTerminalImage(TerminalImage ti, FontObj font,
		  FontObj bold, FontObj italic, FontObj bold_italic)
{ assign(ti, font, font);
  assign_variant_fonts(ti, bold, italic, bold_italic);
  requestComputeGraphical(ti, DEFAULT);
  changedEntireImageGraphical(ti);

  succeed;
}

static status
backgroundTerminalImage(TerminalImage ti, Colour bg)
{ assign(ti, background, bg);
  return refreshTerminalImage(ti);
}

static status
selectionStyleTerminalImage(TerminalImage ti, Style sel)
{ assign(ti, selection_style, sel);
  return refreshTerminalImage(ti);
}

static status
isearchStyleTerminalImage(TerminalImage ti, Style s)
{ assign(ti, isearch_style, s);
  return refreshTerminalImage(ti);
}

static status
isearchOtherStyleTerminalImage(TerminalImage ti, Style s)
{ assign(ti, isearch_other_style, s);
  return refreshTerminalImage(ti);
}

static status
nfdStyleTerminalImage(TerminalImage ti, Style s)
{ assign(ti, nfd_style, s);
  return refreshTerminalImage(ti);
}


static status
foldStyleTerminalImage(TerminalImage ti, Style s)
{ assign(ti, fold_style, s);
  return refreshTerminalImage(ti);
}

static status
linkStyleTerminalImage(TerminalImage ti, Style s)
{ assign(ti, link_style, s);
  return refreshTerminalImage(ti);
}

static status
linkArmedStyleTerminalImage(TerminalImage ti, Style s)
{ assign(ti, link_armed_style, s);
  return refreshTerminalImage(ti);
}

/* An element of <-auto_links is a regex, whose match becomes the
 * target of the link, or tuple(Regex, Template), where \0 .. \9 in
 * the template are replaced by what the registers matched.
 */

static status
validAutoLink(Any pattern)
{ if ( instanceOfObject(pattern, ClassTuple) )
  { Tuple t = pattern;

    if ( !instanceOfObject(t->second, ClassCharArray) )
      return errorPce(t->second, NAME_unexpectedType,
		      nameToType(NAME_charArray));
    pattern = t->first;
  }
  if ( !instanceOfObject(pattern, ClassRegex) )
    return errorPce(pattern, NAME_unexpectedType, nameToType(NAME_regex));

  return compile_search_regex(pattern);
}

static status
autoLinksTerminalImage(TerminalImage ti, Chain patterns)
{ RlcData b = ti->data;

  if ( notNil(patterns) )
  { Cell cell;

    for_cell(cell, patterns)
      TRY(validAutoLink(cell->value));
  }

  assign(ti, auto_links, patterns);
  if ( b )
  { rlc_autolink_reset(b);
    rlc_request_redraw(b);
  }

  succeed;
}

static status
autoLinkTerminalImage(TerminalImage ti, Regex re, CharArray template)
{ Any pattern = re;

  if ( notDefault(template) )
    pattern = newObject(ClassTuple, re, template, EAV);
  TRY(validAutoLink(pattern));
  if ( isNil(ti->auto_links) )
    assign(ti, auto_links, newObject(ClassChain, EAV));
  appendChain(ti->auto_links, pattern);

  return autoLinksTerminalImage(ti, ti->auto_links);
}

static status
ansiColoursTerminalImage(TerminalImage ti, Vector colours)
{ assign(ti, ansi_colours, colours);
  return refreshTerminalImage(ti);
}

/* Not `window ->label': that is delegated to the <-decoration and wraps
   the window in a window_decorator to put a label on it, which is not
   what a client asking for a window title means.  Where the title does
   belong depends on where the window is shown, so hand it to the window
   and let `window ->window_label' and whoever overrules it decide.
*/

static status
windowLabelTerminalImage(TerminalImage ti, CharArray label)
{ PceWindow sw = getWindowGraphical((Graphical)ti);

  if ( sw )
    return send(sw, NAME_windowLabel, label, EAV);

  fail;
}

static status
insertTerminalImage(TerminalImage ti, CharArray ca)
{ PceString s = &ca->data;

  rlc_begin_output(ti->data);
  if ( s->s_iswide )
  { for(size_t i=0; i<s->s_size; i++)
      rlc_putansi(ti->data, s->s_textW[i]);
  } else
  { for(size_t i=0; i<s->s_size; i++)
      rlc_putansi(ti->data, s->s_textA[i]);
  }
  rlc_update(ti->data);

  succeed;
}

static status
sendTerminalImage(TerminalImage ti, CharArray ca)
{ size_t ulen;
  const char *u8 = stringToUTF8(&ca->data, &ulen);

  rlc_input_to_screen(ti->data);
  return rlc_send(ti->data, u8, ulen) == ulen;
}

static Name
getPtyNameTerminalImage(TerminalImage ti)
{
#if HAVE_POSIX_OPENPT
  RlcData b = ti->data;

  if ( !b->pty.slave_name[0] )
  { if ( !rlc_open_pty_pair(b) )
      fail;
  }

  return CtoName(b->pty.slave_name);
#else
  return NIL;
#endif
}

		 /*******************************
		 *       TEMPORARY STUFF        *
		 *******************************/

static status
printTerminalImage(TerminalImage ti, Int start, Int count)
{ RlcData b = ti->data;
  Cprintf("################\n");
  Cprintf("# first = %d; last = %d; window_start = %d\n",
	  b->first, b->last, b->window_start);

  int from  = isDefault(start) ? b->window_start : valInt(start);
  int lines = isDefault(count) ? b->window_size  : valInt(count);

  Dprint_lines(b, from, rlc_add_lines(b, from, lines));

  succeed;
}

		 /*******************************
		 *       SEMANTIC BLOCKS        *
		 *******************************/

/* A terminal_block is what the OSC 133 marks of one command add up to:
 * the prompt (`A'), the line the user edited (`B'), the output of
 * running it (`C') and the end of that output (`D', or the prompt after
 * it).  ->prompt_mark builds them; they hang in <-blocks of the terminal
 * in the order they were made.
 *
 * A block outlives the marks it was made from but not the text it points
 * at.  Its anchors are ring positions, which say nothing once the line
 * they name has been recycled, so rlc_expire_blocks() clears an anchor as
 * its line leaves the scroll-back and lets go of the block once nothing
 * of it is left.  What remains is checked rather than trusted: every
 * method that needs text asks block_range() first.
 */

#define ANCHOR_NONE (-1)

static RlcAnchors
rlc_new_anchors(void)
{ RlcAnchors a = rlc_malloc(sizeof(*a));

  if ( a )
  { a->prompt_line = a->prompt_char = ANCHOR_NONE;
    a->input_line  = a->input_char  = ANCHOR_NONE;
    a->output_line = a->output_char = ANCHOR_NONE;
    a->end_line    = a->end_char    = ANCHOR_NONE;
    a->continued   = false;
    a->cont_char   = ANCHOR_NONE;
    a->hidden_lines = 0;
  }

  return a;
}


static status
initialiseTerminalBlock(TerminalBlock tb, TerminalImage ti)
{ assign(tb, terminal, ti);
  assign(tb, id,       ZERO);
  assign(tb, folded,   OFF);
  assign(tb, running,  OFF);
  tb->anchors = rlc_new_anchors();

  return tb->anchors ? SUCCEED : FAIL;
}


static status
unlinkTerminalBlock(TerminalBlock tb)
{ if ( tb->anchors )
  { rlc_free(tb->anchors);
    tb->anchors = NULL;
  }
  assign(tb, terminal, NIL);

  succeed;
}


/* The buffer a block belongs to, or NULL once it has been detached from
 * its terminal.  Everything below starts here.
 */

static RlcData
block_data(TerminalBlock tb)
{ if ( notNil(tb->terminal) && tb->anchors )
    return tb->terminal->data;

  return NULL;
}


static bool
block_anchor(RlcData b, int line)
{ return line != ANCHOR_NONE && rlc_between(b, b->first, b->last, line);
}


/* The lines a block covers, as a pair of ring positions.  `what' names
 * the part: the command the user typed, the output it produced, or both
 * with the prompt in front.  A mark that never arrived -- the output of a
 * command still running, the prompt of a read that printed none -- is
 * taken to reach to the caret, which is where the client is writing.
 */

static bool
block_range(TerminalBlock tb, Name what,
	    int *sl, int *sc, int *el, int *ec)
{ RlcData b = block_data(tb);
  RlcAnchors a;

  if ( !b )
    return false;
  a = tb->anchors;

  if ( what == NAME_command )
  { if ( !block_anchor(b, a->input_line) )
      return false;
    *sl = a->input_line;
    *sc = a->input_char;
  } else if ( what == NAME_output )
  { if ( !block_anchor(b, a->output_line) )
      return false;
    *sl = a->output_line;
    *sc = a->output_char;
  } else				/* NAME_all */
  { if ( block_anchor(b, a->prompt_line) )
    { *sl = a->prompt_line;
      *sc = a->prompt_char;
    } else if ( block_anchor(b, a->input_line) )
    { *sl = a->input_line;		/* a read that printed no prompt */
      *sc = a->input_char;
    } else
      return false;
  }

  /* An anchor that was recorded and has since gone -- its line erased by
   * ED 2, or pushed out of the scroll-back -- is not the same as one that
   * never arrived.  The first means the block can no longer say where it
   * ends, and nothing may be read from it; only the second, a command
   * still running, reaches to where the client is writing.
   */
  { int endl = what == NAME_command ? a->output_line : a->end_line;

    if ( endl != ANCHOR_NONE && !block_anchor(b, endl) )
      return false;
  }

  if ( what == NAME_command )
  { if ( block_anchor(b, a->output_line) )
    { /* The output begins where the line the user entered ended, which
       * is the start of the line below it: the client echoed the return
       * that entered it.  What was typed stops short of that break --
       * a command is a command, not a command and a newline.
       */
      if ( a->output_char == 0 && a->output_line != b->first )
      { *el = PrevLine(b, a->output_line);
	*ec = b->lines[*el].size;
      } else
      { *el = a->output_line;
	*ec = a->output_char;
      }
    } else				/* still being edited */
    { *el = b->caret_y;
      *ec = b->caret_x;
    }
  } else
  { if ( block_anchor(b, a->end_line) )
    { *el = a->end_line;
      *ec = a->end_char;
    } else				/* still running */
    { *el = b->caret_y;
      *ec = b->caret_x;
    }
  }

  return true;
}


/* The marks as indices in the flat character space of the terminal, so
 * that a block composes with <-contents, <-find, ->selection and
 * ->scroll_to.  The "Character indices" section of the terminal_image
 * documentation says how long such an index is good for; <-id is the
 * handle that outlives them.
 */

static Int
block_index(TerminalBlock tb, int line, int chr)
{ RlcData b = block_data(tb);
  size_t len;
  rlc_pos *pos;
  uchar_t *text;
  ssize_t i;

  if ( !b || !block_anchor(b, line) )
    fail;
  if ( !(text=rlc_buffer_text(b, &len, &pos)) )
    fail;

  i = rlc_index_at(pos, len, line, chr);
  rlc_free(text);
  rlc_free(pos);

  if ( i < 0 )
    fail;

  answer(toInt(i));
}


static Int
getPromptTerminalBlock(TerminalBlock tb)
{ RlcAnchors a = tb->anchors;

  return a ? block_index(tb, a->prompt_line, a->prompt_char) : FAIL;
}


static Int
getInputTerminalBlock(TerminalBlock tb)
{ RlcAnchors a = tb->anchors;

  return a ? block_index(tb, a->input_line, a->input_char) : FAIL;
}


static Int
getOutputTerminalBlock(TerminalBlock tb)
{ RlcAnchors a = tb->anchors;

  return a ? block_index(tb, a->output_line, a->output_char) : FAIL;
}


static Int
getEndTerminalBlock(TerminalBlock tb)
{ RlcAnchors a = tb->anchors;

  return a ? block_index(tb, a->end_line, a->end_char) : FAIL;
}


/* The text of the block.  Lines are separated by a single newline, as
 * <-contents does; ->copy hands the clipboard the form that <-selected
 * uses (see CLIPBOARD_NEWLINE), by going through the selection.
 */

static uchar_t *
block_text(TerminalBlock tb, Name what, const char *sep)
{ RlcData b = block_data(tb);
  int sl, sc, el, ec, skip = 0;

  if ( !block_range(tb, what, &sl, &sc, &el, &ec) )
    return NULL;

  /* The command of an input the client collected over several lines has
   * a continuation prompt down its left-hand side.  Those belong to the
   * client rather than to what was typed, so they are read over: what
   * comes back is the command, which is what a copy of it is for and
   * what handing it back to the client needs.  `all' keeps them: it is
   * what the window shows.
   */
  if ( what == NAME_command && tb->anchors->cont_char != ANCHOR_NONE )
    skip = tb->anchors->cont_char;

  return rlc_read_from_window(b, sl, sc, el, ec, sep, skip);
}


static StringObj
getContentTerminalBlock(TerminalBlock tb, Name what)
{ uchar_t *text;

  if ( isDefault(what) )
    what = NAME_output;

  if ( (text=block_text(tb, what, "\n")) )
  { StringObj str = TCHAR2String(text);

    rlc_free(text);
    if ( str )
    { pushAnswerObject(str);
      answer(str);
    }
  }

  fail;
}


static status
selectTerminalBlock(TerminalBlock tb, Name what)
{ RlcData b = block_data(tb);
  int sl, sc, el, ec;

  if ( isDefault(what) )
    what = NAME_output;
  if ( !block_range(tb, what, &sl, &sc, &el, &ec) )
    fail;

  rlc_set_selection(b, sl, sc, el, ec);
  reportSelectionTerminalImage(tb->terminal);

  succeed;
}


/* Copy goes by the text of the block rather than by the region of the
 * screen it covers, which is what ->select makes the selection: the
 * continuation prompts of a command collected over several lines are on
 * the screen but were never typed, and a copy of the command is for
 * handing back to something that will read it.  Lines are separated the
 * way <-selected separates them, which is what another program expects.
 */

static status
copyTerminalBlock(TerminalBlock tb, Name what, Name which)
{ uchar_t *text;

  if ( isDefault(what) )
    what = NAME_output;
  if ( !(text=block_text(tb, what, "\n")) )
    fail;

  StringObj str = TCHAR2String(text);
  rlc_free(text);
  if ( !str )
    fail;

  DisplayObj d = CurrentDisplay(tb->terminal);
  status rc;

  addCodeReference(str);
  if ( isDefault(which) )
    rc = send(d, NAME_copy, str, EAV);
  else
    rc = send(d, NAME_selection, which, str, EAV);
  considerPreserveObject(str);

  return rc;
}


static status
scrollToTerminalBlock(TerminalBlock tb)
{ Int i;

  if ( !(i=getPromptTerminalBlock(tb)) &&
       !(i=getInputTerminalBlock(tb)) )
    fail;

  return send(tb->terminal, NAME_scrollTo, i, EAV);
}


/* Folding hides the output of a command from the display.  It is a
 * property of the view rather than of the text: <-contents, <-find and
 * ->select_all keep seeing what a fold hides, and only the paint loop and
 * the geometry feeding it skip it.  See rlc_view_next().
 *
 * The lines carry the answer as a bit each, which is what the paint loop
 * can afford to ask.  Those bits are a cache of what the blocks say;
 * rlc_restamp_folds() writes them, and everything that moves lines about
 * calls it afterwards rather than trying to keep them up to date.
 */

static status
foldedTerminalBlock(TerminalBlock tb, BoolObj folded)
{ RlcData b = block_data(tb);
  int head, from, to;

  if ( tb->folded == folded )
    succeed;

  if ( isOn(folded) )
  { if ( !b || rlc_alt_screen(b) )	/* the application owns the window */
      fail;
    if ( !rlc_fold_lines(b, tb, &head, &from, &to) )
      fail;				/* still running, or nothing to hide */
  }

  bool at_end = b && rlc_view_count(b, b->window_start, b->last)
			< b->window_size;

  assign(tb, folded, folded);

  if ( b )
  { rlc_restamp_folds(b);
    rlc_keep_end_in_view(b, at_end);
    b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
    rlc_request_redraw(b);
  }

  succeed;
}


static status
foldTerminalBlock(TerminalBlock tb)
{ return foldedTerminalBlock(tb, ON);
}


static status
unfoldTerminalBlock(TerminalBlock tb)
{ return foldedTerminalBlock(tb, OFF);
}


static status
toggleFoldTerminalBlock(TerminalBlock tb)
{ return foldedTerminalBlock(tb, isOn(tb->folded) ? OFF : ON);
}


		 /*******************************
		 *          REMOVING            *
		 *******************************/

/* Taking a command out of the buffer altogether: the lines it covers go
 * and the text under them moves up into the gap.  Under them rather than
 * over: the history a removal was not about stays where it is, and the
 * buffer gets shorter at the end the client is writing to, which is the
 * end it can afford to lose.
 *
 * Everything that names a line by its place in the ring has to be told.
 * The selection and an incremental search are ended rather than
 * followed -- what they were on may be what is going -- and the caret,
 * the window and the marks of every other command are moved with the
 * text.
 */

/* The lines a block covers: from the line its command starts on to the
 * last line of its output.  `D' lands on the line the prompt after it
 * goes on, which belongs to that prompt and not to this command.
 */

static bool
rlc_block_lines(RlcData b, TerminalBlock tb, int *fromp, int *top)
{ int from, sc, el, ec;

  if ( isOn(tb->running) ||
       !block_range(tb, NAME_all, &from, &sc, &el, &ec) )
    return false;
  if ( !block_anchor(b, tb->anchors->end_line) )
    return false;			/* it has not finished */

  from = rlc_logical_start(b, from);
  *top = ec == 0 ? PrevLine(b, el) : el;
  *fromp = from;

  return rlc_count_lines(b, b->first, from) <=
	 rlc_count_lines(b, b->first, *top);
}


/** Where a ring position ends up once the lines `from'..`to' are gone:
 * one below the range moves up with the text, one above it does not
 * move at all, and one inside it has nothing left to name.
 */

static int
rlc_position_after_removal(RlcData b, int from, int to, int n, int line)
{ if ( line == ANCHOR_NONE )
    return ANCHOR_NONE;

  int f = rlc_count_lines(b, b->first, from);
  int t = rlc_count_lines(b, b->first, to);
  int l = rlc_count_lines(b, b->first, line);

  if ( l < f )
    return line;
  if ( l <= t )
    return ANCHOR_NONE;

  return rlc_add_lines(b, line, -n);
}


/** One mark of a block, moved with the text it named.  A mark inside the
 * range goes to the start of the line the gap closed on: that is where
 * what it pointed at used to be and where its neighbour now is.
 */

static void
rlc_mark_after_removal(RlcData b, int from, int to, int n,
		       int *line, int *chr)
{ int l;

  if ( *line == ANCHOR_NONE )
    return;

  if ( (l=rlc_position_after_removal(b, from, to, n, *line)) == ANCHOR_NONE )
  { *line = from;
    *chr  = 0;
  } else
    *line = l;
}


/** Take the lines `from'..`to' out of the ring.  Only the lines: what
 * names them is the caller's to put right.
 */

static void
rlc_delete_lines(RlcData b, int from, int to)
{ int n     = rlc_count_lines(b, from, to) + 1;
  int below = rlc_count_lines(b, to, b->last);
  int dst   = from;
  int src   = NextLine(b, to);

  for(int i=0; i<n; i++)		/* the text that is going */
    rlc_free_line(b, rlc_add_lines(b, from, i));

  for(int i=0; i<below; i++)		/* what was under it comes up */
  { b->lines[dst] = b->lines[src];
    b->lines[dst].line_no  = dst;
    b->lines[dst].changed |= CHG_CHANGED;
    dst = NextLine(b, dst);
    src = NextLine(b, src);
  }

  for(int i=0; i<n; i++)		/* and the end falls off */
  { rlc_reinit_line(b, dst);
    dst = NextLine(b, dst);
  }

  b->last = rlc_add_lines(b, b->last, -n);
  b->changed |= CHG_CHANGED|CHG_CLEAR|CHG_CARET;
}


static status
removeTerminalBlock(TerminalBlock tb)
{ RlcData b = block_data(tb);
  TerminalImage ti;
  Chain blocks;
  Cell cl;
  int from, to, n;

  if ( !b || rlc_alt_screen(b) )	/* the application owns the window */
    fail;
  if ( !rlc_block_lines(b, tb, &from, &to) )
    fail;

  n = rlc_count_lines(b, from, to) + 1;

  /* The line the client is writing on, and the one the caret is on, are
   * not ours to take away.
   */
  if ( rlc_position_after_removal(b, from, to, n, b->last)   == ANCHOR_NONE ||
       rlc_position_after_removal(b, from, to, n, b->caret_y) == ANCHOR_NONE )
    fail;

  ti = tb->terminal;
  if ( rlc_isearching(b) )		/* it may be looking at what goes */
    endIsearchTerminalImage(ti, OFF);
  rlc_set_selection(b, 0, 0, 0, 0);

  bool at_end = rlc_view_count(b, b->window_start, b->last) < b->window_size;

  rlc_delete_lines(b, from, to);

  b->caret_y = rlc_position_after_removal(b, from, to, n, b->caret_y);
  b->input_line = rlc_position_after_removal(b, from, to, n, b->input_line);
  if ( b->input_line == ANCHOR_NONE )
    b->input_active = false;

  int ws = rlc_position_after_removal(b, from, to, n, b->window_start);
  b->window_start = ws == ANCHOR_NONE ? from : ws;
  if ( b->detached )
  { int ss = rlc_position_after_removal(b, from, to, n, b->screen_start);
    b->screen_start = ss == ANCHOR_NONE ? from : ss;
  }

  blocks = ti->blocks;
  for_cell(cl, blocks)
  { TerminalBlock t2 = cl->value;
    RlcAnchors a = t2->anchors;

    if ( !a || t2 == tb )
      continue;
    /* A mark inside the range goes to where the gap closed rather than
     * being let go of.  The one that lands there is the `D' of the
     * command before this one, which the client wrote on the line this
     * one's prompt went on: its output now ends where the text that came
     * up to fill the gap begins.
     */
    rlc_mark_after_removal(b, from, to, n, &a->prompt_line, &a->prompt_char);
    rlc_mark_after_removal(b, from, to, n, &a->input_line,  &a->input_char);
    rlc_mark_after_removal(b, from, to, n, &a->output_line, &a->output_char);
    rlc_mark_after_removal(b, from, to, n, &a->end_line,    &a->end_char);
  }

  assign(tb, terminal, NIL);
  deleteChain(blocks, tb);

  rlc_restamp_folds(b);
  rlc_keep_end_in_view(b, at_end);	/* it was showing the end; still is */
  rlc_request_redraw(b);

  succeed;
}


#define T_blockWhat "what=[{command,output,all}]"
static char *T_blockCopy[] =
{ "what=[{command,output,all}]", "which=[{primary,clipboard}]" };

static vardecl var_terminal_block[] =
{ IV(NAME_terminal, "terminal_image*", IV_GET,
     NAME_context, "Terminal it belongs to (@nil: its text is gone)"),
  IV(NAME_id, "int", IV_GET,
     NAME_context, "Handle that outlives the character indices"),
  SV(NAME_folded, "bool", IV_GET|IV_STORE, foldedTerminalBlock,
     NAME_appearance, "Its output is collapsed"),
  IV(NAME_running, "bool", IV_GET,
     NAME_status, "The command is still writing its output"),
  IV(NAME_anchors, "alien:RlcAnchors", IV_NONE,
     NAME_cache, "Where its OSC 133 marks landed")
};

static senddecl send_terminal_block[] =
{ SM(NAME_initialise, 1, "terminal=terminal_image", initialiseTerminalBlock,
     DEFAULT, "Create a block on a terminal"),
  SM(NAME_unlink, 0, NULL, unlinkTerminalBlock,
     DEFAULT, "Release the recorded positions"),
  SM(NAME_select, 1, T_blockWhat, selectTerminalBlock,
     NAME_selection, "Make this block the selection"),
  SM(NAME_copy, 2, T_blockCopy, copyTerminalBlock,
     NAME_selection, "Copy this block to the clipboard"),
  SM(NAME_scrollTo, 0, NULL, scrollToTerminalBlock,
     NAME_scroll, "Scroll the prompt of this block into view"),
  SM(NAME_fold, 0, NULL, foldTerminalBlock,
     NAME_appearance, "Hide the output of this block"),
  SM(NAME_unfold, 0, NULL, unfoldTerminalBlock,
     NAME_appearance, "Show the output of this block"),
  SM(NAME_toggleFold, 0, NULL, toggleFoldTerminalBlock,
     NAME_appearance, "Hide the output if it is shown and back"),
  SM(NAME_remove, 0, NULL, removeTerminalBlock,
     NAME_edit, "Take this command out of the buffer")
};

static getdecl get_terminal_block[] =
{ GM(NAME_prompt, 0, "int", NULL, getPromptTerminalBlock,
     NAME_indices, "Index where the prompt starts (OSC 133 A)"),
  GM(NAME_input, 0, "int", NULL, getInputTerminalBlock,
     NAME_indices, "Index where the entered line starts (OSC 133 B)"),
  GM(NAME_output, 0, "int", NULL, getOutputTerminalBlock,
     NAME_indices, "Index where its output starts (OSC 133 C)"),
  GM(NAME_end, 0, "int", NULL, getEndTerminalBlock,
     NAME_indices, "Index where its output ends (OSC 133 D)"),
  GM(NAME_content, 1, "string", T_blockWhat, getContentTerminalBlock,
     NAME_text, "New string with the text of this block")
};

#define rc_terminal_block NULL

static Name terminal_block_termnames[] =
	{ NAME_terminal };

ClassDecl(terminal_block_decls,
	  var_terminal_block, send_terminal_block, get_terminal_block,
	  rc_terminal_block,
	  1, terminal_block_termnames);

status
makeClassTerminalBlock(Class class)
{ declareClass(class, &terminal_block_decls);

  succeed;
}


/* Which block a place in the buffer belongs to, if any.  A place is a
 * character index, or a point or an event to take the pixels from -- the
 * same choice <-link offers.  A click in the gutter asks this to find out
 * what its triangle belongs to.
 */

static TerminalBlock
block_at_position(TerminalImage ti, int line, int cell)
{ RlcData b = ti->data;
  Cell cl;

  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;
    int sl, sc, el, ec;

    if ( block_range(tb, NAME_all, &sl, &sc, &el, &ec) &&
	 !rlc_sel_lt(b, line, cell, sl, sc) &&
	 !rlc_sel_lt(b, el, ec, line, cell) )
      return tb;
  }

  return NULL;
}


static TerminalBlock
getBlockAtTerminalImage(TerminalImage ti, Any where)
{ RlcData b = ti->data;
  TerminalBlock tb;
  int line, cell;

  if ( isInteger(where) )
  { size_t len;
    rlc_pos *pos;
    uchar_t *text = rlc_buffer_text(b, &len, &pos);
    ssize_t i = valInt(where);

    if ( !text )
      fail;
    if ( i >= 0 && (size_t)i <= len )
    { rlc_pos p = rlc_pos_start(b, text, pos, len, i);
      line = p.line;
      cell = p.cell;
    } else
      line = -1;
    rlc_free(text);
    rlc_free(pos);
    if ( line < 0 )
      fail;
  } else
  { Int x, y;

    if ( instanceOfObject(where, ClassEvent) )
    { get_xy_event(where, ti, ON, &x, &y);
    } else
    { Point pt = where;
      x = pt->x;
      y = pt->y;
    }
    rlc_translate_mouse(b, valInt(x), valInt(y), &line, &cell);
  }

  if ( (tb=block_at_position(ti, line, cell)) )
    answer(tb);

  fail;
}


/** The block whose fold marker is at a position, i.e. whether the
 * pointer is on a triangle in the margin.  What a click there acts on,
 * and what decides whether a popup is about the block or about the
 * terminal.
 */

static TerminalBlock
getFoldAtTerminalImage(TerminalImage ti, Any where)
{ TerminalBlock tb;
  Int x, y;

  if ( instanceOfObject(where, ClassEvent) )
  { get_xy_event(where, ti, ON, &x, &y);
  } else
  { Point pt = where;
    x = pt->x;
    y = pt->y;
  }

  if ( (tb=rlc_fold_at_gutter(ti, valInt(x), valInt(y))) )
    answer(tb);

  fail;
}


static TerminalBlock
getBlockTerminalImage(TerminalImage ti, Int id)
{ Cell cl;

  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;

    if ( tb->id == id )
      answer(tb);
  }

  fail;
}


static status
foldAllTerminalImage(TerminalImage ti)
{ Cell cl;

  for_cell(cl, ti->blocks)
    send(cl->value, NAME_fold, EAV);

  succeed;
}


static status
unfoldAllTerminalImage(TerminalImage ti)
{ Cell cl;

  for_cell(cl, ti->blocks)
    send(cl->value, NAME_unfold, EAV);

  succeed;
}


/* Type declarations */

static char *T_initialise[] =
{ "width=[int]", "height=[int]" };
static char *T_geometry[] =
{ "x=[int]", "y=[int]", "width=[int]", "height=[int]" };
static char *T_scrollVertical[] =
{ "direction={forwards,backwards,goto}",
  "unit={file,page,line}", "amount=int" };
static char *T_autoLink[] =
{ "pattern=regex", "target=[char_array]" };
static char *T_font[] =
{ "font=mono_font", "bold=[mono_font]", "italic=[mono_font]",
  "bold_italic=[mono_font]" };
static char *T_workingDirectory[] =
{ "directory=name*", "host=name*" };
static char *T_promptMark[] =
{ "kind={prompt,input,output,end}", "continuation=[bool]" };
static char *T_sendInput[] =
{ "text=char_array", "tail=[0..]" };
static char *T_print[] =
{ "start=[int]", "count=[int]" };
static char *T_find[] =
{ "from=int", "for=string", "times=[int]",
  "return=[{start,end}]", "exact_case=[bool]", "word=[bool]" };
static char *T_contents[] =
{ "from=[int]", "size=[int]" };
static char *T_selection[] =
{ "from=[int]", "to=[int]" };
static char *T_cellStyle[] =
{ "column=int", "row=int" };
static char *T_cellsSize[] =
{ "cols=int", "rows=int" };

static vardecl var_terminal_image[] =
{ IV(NAME_bindings, "key_binding", IV_BOTH,
     NAME_accelerator, "key_binding table"),
  IV(NAME_font, "mono_font", IV_GET,
     NAME_appearance, "Font used to draw the string"),
  IV(NAME_boldFont, "mono_font*", IV_GET,
     NAME_appearance, "Font for bold text"),
  IV(NAME_italicFont, "mono_font*", IV_GET,
     NAME_appearance, "Font for italic text"),
  IV(NAME_boldItalicFont, "mono_font*", IV_GET,
     NAME_appearance, "Font for bold italic text"),
  SV(NAME_background, "[colour]", IV_GET|IV_STORE, backgroundTerminalImage,
     NAME_appearance, "Terminal background colour"),
  SV(NAME_selectionStyle, "[style]", IV_GET|IV_STORE,
     selectionStyleTerminalImage,
     NAME_appearance, "Feedback for the selection"),
  SV(NAME_isearchStyle, "style*", IV_GET|IV_STORE, isearchStyleTerminalImage,
     NAME_appearance, "Feedback for the hit of an incremental search"),
  SV(NAME_isearchOtherStyle, "style*", IV_GET|IV_STORE,
     isearchOtherStyleTerminalImage,
     NAME_appearance, "Feedback for its other matches on the page"),
  SV(NAME_nfdStyle, "style*", IV_GET|IV_STORE, nfdStyleTerminalImage,
     NAME_appearance, "Style for NFD grapheme clusters (@nil to disable)"),
  SV(NAME_linkStyle, "style*", IV_GET|IV_STORE, linkStyleTerminalImage,
     NAME_appearance, "Style for hyperlinks (@nil for none)"),
  SV(NAME_linkArmedStyle, "style*", IV_GET|IV_STORE,
     linkArmedStyleTerminalImage,
     NAME_appearance, "Style for the hyperlink under the mouse"),
  SV(NAME_foldStyle, "style*", IV_GET|IV_STORE, foldStyleTerminalImage,
     NAME_appearance, "Style for the fold marker (@nil for none)"),
  SV(NAME_ansiColours, "vector*", IV_GET|IV_STORE, ansiColoursTerminalImage,
     NAME_appearance, "The 16 ansi colours"),
  IV(NAME_armedLink, "bool", IV_GET,
     NAME_event, "Hovering a link"),
  IV(NAME_armedFold, "bool", IV_GET,
     NAME_event, "Hovering the marker of a fold"),
  IV(NAME_linkMessage, "code*", IV_BOTH,
     NAME_event, "Hovering a link"),
  IV(NAME_hoverMessage, "code*", IV_BOTH,
     NAME_event, "Called with the target and y when the hovered link changes"),
  IV(NAME_hoverLink, "name*", IV_GET,
     NAME_event, "Target of the link last reported to hover_message"),
  SV(NAME_autoLinks, "chain*", IV_GET|IV_STORE, autoLinksTerminalImage,
     NAME_event, "Patterns that turn the text they match into links"),
  IV(NAME_scrollBar, "scroll_bar*", IV_BOTH,
     NAME_event, "Associated scroll_bar"),
  SV(NAME_saveLines, "int", IV_GET|IV_STORE, saveLinesTerminalImage,
     NAME_memory, "How many lines are saved for scroll back"),
  SV(NAME_scrollPastEnd, "bool", IV_GET|IV_STORE, scrollPastEndTerminalImage,
     NAME_scroll, "Scrolling may take the last line up to the top"),
  IV(NAME_scrollOnOutput, "bool", IV_BOTH,
     NAME_scroll, "Output scrolls a view the user scrolled back"),
  IV(NAME_syntax, "syntax_table", IV_BOTH,
     NAME_language, "Description of the used syntax"),
  IV(NAME_focusFunction, "name*", IV_GET,
     NAME_event, "Method that gets the keys while it succeeds"),
  IV(NAME_searchString, "string*", IV_GET,
     NAME_search, "What the incremental search is looking for"),
  IV(NAME_selectionString, "string*", IV_GET,
     NAME_search, "Selection whose other occurrences are highlighted"),
  IV(NAME_searchDirection, "{forward,backward}", IV_GET,
     NAME_search, "Direction of the incremental search"),
  IV(NAME_searchWrappedWarned, "bool", IV_NONE,
     NAME_search, "The search reported hitting the end of the buffer"),
  SV(NAME_exactCase, "bool", IV_GET|IV_STORE, exactCaseTerminalImage,
     NAME_search, "Search is case sensitive"),
  SV(NAME_searchWord, "bool", IV_GET|IV_STORE, searchWordTerminalImage,
     NAME_search, "Search matches whole words only"),
  IV(NAME_workingDirectory, "name*", IV_GET,
     NAME_process, "Directory the client reported (OSC 7 or OSC 9;9)"),
  IV(NAME_host, "name*", IV_GET,
     NAME_process, "Host it reported that directory on (@nil: this one)"),
  IV(NAME_blocks, "chain", IV_GET,
     NAME_process, "terminal_block objects, oldest first"),
  IV(NAME_dragScrollTimer, "timer*", IV_NONE,
     NAME_scroll, "Scrolls while the selection is dragged outside"),
  IV(NAME_foregroundTimer, "timer*", IV_NONE,
     NAME_process, "Looks for a program started by a line sent"),
  IV(NAME_data, "alien:RlcData", IV_NONE,
     NAME_cache, "Line buffer and related data")
};

static senddecl send_terminal_image[] =
{ SM(NAME_initialise, 2, T_initialise, initialiseTerminalImage,
     DEFAULT, "Create terminal_image from width and height and font"),
  SM(NAME_unlink, 0, NULL, unlinkTerminalImage,
     DEFAULT, "Destroy data"),
  SM(NAME_geometry, 4, T_geometry, geometryTerminalImage,
     DEFAULT, "Change geometry"),
  SM(NAME_font, 4, T_font, fontTerminalImage,
     NAME_appearance, "Set font and its bold and italic variants"),
  SM(NAME_compute, 0, NULL, computeTerminalImage,
     NAME_repaint, "Recompute the terminal image"),
  SM(NAME_bubbleScrollBar, 1, "scroll_bar", bubbleScrollBarTerminalImage,
     NAME_scroll, "Update bubble of given scroll_bar object"),
  SM(NAME_scrollVertical, 3, T_scrollVertical, scrollVerticalTerminalImage,
     NAME_scroll, "Trap scroll_bar request"),
  SM(NAME_dragScroll, 0, NULL, dragScrollTerminalImage,
     NAME_event, "Scroll and extend the selection dragged outside"),
  SM(NAME_WantsKeyboardFocus, 0, NULL, succeedObject,
     NAME_event, "Test if ready to accept input (true)"),
  SM(NAME_event, 1, "event", eventTerminalImage,
     NAME_event, "Handle a general event"),
  SM(NAME_inputFocus, 1, "bool", inputFocusTerminalImage,
     NAME_event, "The terminal gained or lost the keyboard focus"),
  SM(NAME_typed, 1, "event", typedTerminalImage,
     NAME_event, "Process a keystroke"),
  SM(NAME_insertSelf, 1, "char", insertSelfTerminalImage,
     NAME_insert, "Insert the typed character"),
  SM(NAME_copy, 1, "which=[{primary,clipboard}]", copyTerminalImage,
     NAME_selection, "Copy selected text to clipboard or primary selection"),
  SM(NAME_paste, 1, "which=[{primary,clipboard}]", pasteTerminalImage,
     NAME_selection, "Paste content of clipboard or primary selection"),
  SM(NAME_interrupt, 0, NULL, interruptTerminalImage,
     NAME_process, "Interrupt the foreground process; fail if there is none"),
  SM(NAME_copyOrInterrupt, 0, NULL, copyOrInterruptTerminalImage,
     NAME_selection, "Copy if there is selected text; else interrupt"),
  SM(NAME_cursorEnd, 0, NULL, cursorEndTerminalImage,
     NAME_caret, "Handle 'end'-key"),
  SM(NAME_cursorHome, 0, NULL, cursorHomeTerminalImage,
     NAME_caret, "Handle 'home'-key"),
  SM(NAME_cursorPageUp, 0, NULL, cursorPageUpTerminalImage,
     NAME_caret, "Handle 'page-up'-key"),
  SM(NAME_cursorPageDown, 0, NULL, cursorPageDownTerminalImage,
     NAME_caret, "Handle 'page-down'-key"),
  SM(NAME_hasSelection, 0, NULL, hasSelectionTerminalImage,
     NAME_test, "True if the image has a non-empty selection"),
  SM(NAME_foldAll, 0, NULL, foldAllTerminalImage,
     NAME_appearance, "Hide the output of every finished command"),
  SM(NAME_unfoldAll, 0, NULL, unfoldAllTerminalImage,
     NAME_appearance, "Show the output of every command again"),
  SM(NAME_selectAll, 0, NULL, selectAllTerminalImage,
     NAME_selection, "Select all text in the buffer"),
  SM(NAME_deleteSelection, 0, NULL, deleteSelectionTerminalImage,
     NAME_selection, "Delete the selection if it is in the input"),
  SM(NAME_cut, 0, NULL, cutTerminalImage,
     NAME_selection, "Copy and delete the selection in the input"),
  SM(NAME_cuaKeyAsPrefix, 1, "event|event_id", cuaKeyAsPrefixTerminalImage,
     NAME_event, "Is ^X a prefix rather than cut?"),
  SM(NAME_selection, 2, T_selection, selectionTerminalImage,
     NAME_selection, "Make [from, to) the selection"),
  SM(NAME_scrollTo, 1, "index=int", scrollToTerminalImage,
     NAME_scroll, "Scroll the line holding index into view"),
  SM(NAME_autoLink, 2, T_autoLink, autoLinkTerminalImage,
     NAME_event, "Turn text that matches pattern into a link"),
  SM(NAME_isearchForward, 0, NULL, isearchForwardTerminalImage,
     NAME_search, "Start an incremental search towards the end"),
  SM(NAME_isearchBackward, 0, NULL, isearchBackwardTerminalImage,
     NAME_search, "Start an incremental search towards the start"),
  SM(NAME_isearchSelectionForward, 0, NULL,
     isearchSelectionForwardTerminalImage,
     NAME_search, "Search on from the selection towards the end"),
  SM(NAME_isearchSelectionBackward, 0, NULL,
     isearchSelectionBackwardTerminalImage,
     NAME_search, "Search on from the selection towards the start"),
  SM(NAME_Isearch, 1, "event", IsearchTerminalImage,
     NAME_search, "Focus function of an incremental search"),
  SM(NAME_send, 1, "text=char_array", sendTerminalImage,
     NAME_insert, "Send text to the connected process"),
  SM(NAME_clearInput, 0, NULL, clearInputTerminalImage,
     NAME_insert, "Delete the first line of a command being edited"),
  SM(NAME_sendInput, 2, T_sendInput, sendInputTerminalImage,
     NAME_insert, "Paste into the first line of a command being edited"),
  SM(NAME_insert, 1, "text=char_array", insertTerminalImage,
     NAME_insert, "Insert text at caret (moves caret)"),
  SM(NAME_print, 2, T_print, printTerminalImage,
     NAME_debug, "Print content of the window"),
  SM(NAME_windowLabel, 1, "char_array", windowLabelTerminalImage,
     NAME_label, "Called on OSC 0 <window title>"),
  SM(NAME_workingDirectory, 2, T_workingDirectory,
     workingDirectoryTerminalImage,
     NAME_process, "Called on OSC 7 or OSC 9;9 <directory>"),
  SM(NAME_promptMark, 2, T_promptMark, promptMarkTerminalImage,
     NAME_process, "Called on OSC 133 <semantic prompt mark>"),
  SM(NAME_foregroundChanged, 0, NULL, foregroundChangedTerminalImage,
     NAME_process, "Called when <-foreground_process changed"),
  SM(NAME_checkForeground, 0, NULL, checkForegroundTerminalImage,
     NAME_process, "Send ->foreground_changed if it changed"),
#ifdef __WINDOWS__
  SM(NAME_launch, 1, "char_array", launchTerminalImage,
     NAME_process, "Run process in the terminal"),
#endif
};

static getdecl get_terminal_image[] =
{ GM(NAME_ptyName, 0, "pty=name*", NULL, getPtyNameTerminalImage,
     NAME_process, "Path name for the pty"),
  GM(NAME_foregroundProcess, 0, "int", NULL,
     getForegroundProcessTerminalImage,
     NAME_process, "Process group of another session owning the pty"),
  GM(NAME_ttyEcho, 0, "bool", NULL,
     getTtyEchoTerminalImage,
     NAME_process, "Whether the tty echoes what we send it"),
  GM(NAME_input, 0, "tuple", NULL, getInputTerminalImage,
     NAME_insert, "tuple(Text, Tail) of the command line being edited"),
  GM(NAME_foregroundDirectory, 0, "directory=name", NULL,
     getForegroundDirectoryTerminalImage,
     NAME_process, "Working directory of <-foreground_process"),
  GM(NAME_foregroundCommand, 0, "command=name", NULL,
     getForegroundCommandTerminalImage,
     NAME_process, "Program name of <-foreground_process"),
  GM(NAME_displayedCursor, 0, "cursor=cursor", NULL,
     getDisplayedCursorTerminalImage,
     NAME_event, "Indicate normal cursor or link"),
  GM(NAME_selected, 0, "string", NULL,
     getSelectedTerminalImage,
     NAME_selection, "New string with contents of selection"),
  GM(NAME_matchWord, 0, "bool", NULL,
     getMatchWordTerminalImage,
     NAME_search, "Whether matching asks for whole words now"),
  GM(NAME_cursorPosition, 0, "point", NULL,
     getCursorPositionTerminalImage,
     NAME_cursor, "Logical cursor position as point(col, row)"),
  GM(NAME_selectionStart, 0, "point", NULL,
     getSelectionStartTerminalImage,
     NAME_selection, "Anchor of the selection as point(col, row)"),
  GM(NAME_selectionEnd, 0, "point", NULL,
     getSelectionEndTerminalImage,
     NAME_selection, "Moving end of the selection as point(col, row)"),
  GM(NAME_row, 1, "string", "int",
     getRowTerminalImage,
     NAME_text, "Text content of visible row (0-based from top)"),
  GM(NAME_columns, 0, "int", NULL,
     getColumnsTerminalImage,
     NAME_dimension, "Width of the terminal in characters"),
  GM(NAME_rows, 0, "int", NULL,
     getRowsTerminalImage,
     NAME_dimension, "Height of the terminal in characters"),
  GM(NAME_cellsSize, 2, "size", T_cellsSize,
     getCellsSizeTerminalImage,
     NAME_dimension, "Size in pixels that holds cols by rows characters"),
  GM(NAME_link, 1, "name", "point|event",
     getURLTerminalImage,
     NAME_selected, "Hyperlink content and location"),
  GM(NAME_cellStyle, 2, "style", T_cellStyle,
     getCellStyleTerminalImage,
     NAME_appearance, "Style painted over a cell, if any"),
  GM(NAME_cwidth, 1, "int", "code=int",
     getCwidthTerminalImage,
     NAME_text, "Columns occupied by a code point in this font"),
  GM(NAME_find, 6, "index=int", T_find,
     getFindTerminalImage,
     NAME_search, "Search for a string"),
  GM(NAME_length, 0, "int", NULL,
     getLengthTerminalImage,
     NAME_search, "Number of characters in the buffer"),
  GM(NAME_contents, 2, "string", T_contents,
     getContentsTerminalImage,
     NAME_text, "Text of the buffer from index"),
  GM(NAME_block, 1, "terminal_block", "id=int",
     getBlockTerminalImage,
     NAME_process, "Block with this <-id"),
  GM(NAME_blockAt, 1, "terminal_block", "at=int|point|event",
     getBlockAtTerminalImage,
     NAME_process, "Block holding an index or a position"),
  GM(NAME_foldAt, 1, "terminal_block", "at=point|event",
     getFoldAtTerminalImage,
     NAME_process, "Block whose fold marker is at this position")
};

static classvardecl rc_terminal_image[] =
{ RC(NAME_cursor, "cursor", "xterm",
     "Default cursor"),
  RC(NAME_linkCursor, "cursor", "pointer",
     "Default cursor when hovering a link"),
  RC(NAME_background, "colour", "ui_window_background",
     "Colour of the background"),
  RC(NAME_colour, "colour", "ui_window_foreground",
     "Colour for the foreground"),
  RC(NAME_selectionStyle, "[style]",
     "style(background := ui_text_selection_background)",
     "Style for <-selection"),
  RC(NAME_isearchStyle, "style*",
     "style(background := ui_isearch_background)",
     "Style for the hit of an incremental search (@nil: as the selection)"),
  RC(NAME_isearchOtherStyle, "style*",
     "style(background := ui_isearch_other_background)",
     "Style for its other matches on the page (@nil for none)"),
  RC(NAME_exactCase, "bool", "@off",
     "Incremental search is case sensitive"),
  RC(NAME_searchWord, "bool", "@off",
     "Incremental search matches whole words only"),
  RC(NAME_nfdStyle, "style*", "@nil",
     "Style for NFD grapheme clusters (default off)"),
  RC(NAME_linkStyle, "style*",
     "style(colour := ui_link, underline := dotted)",
     "Style for hyperlinks"),
  RC(NAME_linkArmedStyle, "style*",
     "style(colour := ui_link, underline := @on)",
     "Style for the hyperlink under the mouse"),
  RC(NAME_foldStyle, "style*",
     "style(colour := ui_fold)",
     "Style for the fold marker and its tally (@nil for none)"),
  RC(NAME_autoCopy, "bool", UXWINMAC("@on", "@off", "@off"),
     "Automatically copy selected text to the clipboard"),
  RC(NAME_clipboardWrite, "bool", "@on",
     "The client may set the clipboard (OSC 52)"),
  RC(NAME_saveLines, "int", "1000",
     "How many lines are saved for scroll back"),
  RC(NAME_scrollPastEnd, "bool", "@off",
     "Scrolling may take the last line up to the top of the window"),
  RC(NAME_scrollOnOutput, "bool", "@off",
     "Output scrolls a view the user scrolled back to the end"),
  RC(NAME_syntax, "[syntax_table]", "default",
     "Syntax definition"),
  RC(NAME_font, "mono_font", "tt",
     "Default font"),
  RC(NAME_boldFont, "mono_font*", "boldtt",
     "Bold font"),
  RC(NAME_italicFont, "mono_font*", "itt",
     "Italic font"),
  RC(NAME_boldItalicFont, "mono_font*", "bitt",
     "Bold italic font"),
  RC(NAME_ansiColours, "vector*",
     "vector("
     "colour(ansi_black),"
     "colour(ansi_red),"
     "colour(ansi_green),"
     "colour(ansi_yellow),"
     "colour(ansi_blue),"
     "colour(ansi_magenta),"
     "colour(ansi_cyan),"
     "colour(ansi_white),"
     /* Bright versions */
     "colour(ansi_bright_black),"
     "colour(ansi_bright_red),"
     "colour(ansi_bright_green),"
     "colour(ansi_bright_yellow),"
     "colour(ansi_bright_blue),"
     "colour(ansi_bright_magenta),"
     "colour(ansi_bright_cyan),"
     "colour(ansi_bright_white)"
     ")",
     "The ANSI colours")
};

static Name terminal_image_termnames[] =
	{ NAME_width, NAME_height };

ClassDecl(terminal_image_decls,
          var_terminal_image, send_terminal_image, get_terminal_image,
	  rc_terminal_image,
          2, terminal_image_termnames);

status
makeClassTerminalImage(Class class)
{ declareClass(class, &terminal_image_decls);

  setRedrawFunctionClass(class, RedrawAreaTerminalImage);
  init_client_terminals();

  succeed;
}

		 /*******************************
		 *            MALLOC            *
		 *******************************/

static void *
rlc_malloc(size_t bytes)
{ return malloc(bytes);
}

static void *
rlc_realloc(void *ptr, size_t size)
{ return realloc(ptr, size);
}

static void
rlc_free(void *ptr)
{ free(ptr);
}

		 /*******************************
		 *       STRING FUNCTIONS       *
		 *******************************/

static size_t
ucslen(const uchar_t *s)
{ size_t len = 0;
  for( ; *s; s++ )
    len++;
  return len;
}

static void
ucscpy(uchar_t *dst, const uchar_t *src)
{ while(*src)
    *dst++ = *src++;
  *dst = 0;
}

static int
ucscmp(const uchar_t *s1, const uchar_t *s2)
{ while(*s1 == *s2 && *s1)
  { s1++;
    s2++;
  }

  return *s1-*s2;
}



static Name
TCHAR2Name(const uchar_t *str)
{ char tmp[MAXLINE*4];
  char *u8 = tmp;

  char *o = u8;
  for(const uchar_t *s = str; *s; s++)
  { if ( o < tmp+sizeof(tmp)-8 )
      o = utf8_put_char(o, *s);
    else
      break;			/* for now, truncate  */
  }
  *o = 0;

  Name nm = UTF8ToName(tmp);
  return nm;
}

static StringObj
TCHAR2String(const uchar_t *str)
{ char tmp[MAXLINE*4];
  char *u8 = tmp;
  char *end = tmp+sizeof(tmp)-8;
  char *o;

again:
  o = u8;
  for(const uchar_t *s = str; *s; s++)
  { if ( o < end )
    { o = utf8_put_char(o, *s);
    } else
    { size_t len = ucslen(str);
      if ( !(u8=rlc_malloc((len+1)*4)) )
	fail;
      end = u8+len*4-8;
      goto again;
    }
  }
  *o = 0;

  StringObj s = UTF8ToString(u8);
  if ( u8 != tmp )
    rlc_free(u8);
  return s;
}


		 /*******************************
		 *         HANDLE INPUT         *
		 *******************************/

/**
 * Send a typed character to the client as UTF-8.
 *
 * ^Z is dropped while we are our own client: it would stop the thread
 * running this window and nothing is left to continue it.  Once a
 * process group of another session holds the terminal the character
 * goes through, so that a shell started on it can suspend its jobs.
 * A client that turned signals off wants the character as data, and
 * then rlc_suspend_char() reports none.
 */
static void
typed_char(RlcData b, int chr)
{ int susp;

  rlc_set_selection(b, 0, 0, 0, 0);

  if ( !rlc_client_owns_terminal(b) &&
       (susp=rlc_suspend_char(b)) > 0 && chr == susp )
  { DEBUG(NAME_term, Cprintf("Not sending %d: would stop the client\n", chr));
    return;
  }

  DEBUG(NAME_term, Cprintf("Send %d to client\n", chr));
  rlc_input_to_screen(b);
  char buf[6];
  char *e = utf8_put_char(buf, chr);
  size_t count = e-buf;
  if ( rlc_send(b, buf, count) != count )
    Cprintf("Failed to send %d\n", chr);
}


		 /*******************************
		 *	 CHARACTER TYPES	*
		 *******************************/

static bool
rlc_is_word_char(RlcData b, int chr)
{ TerminalImage ti = b->object;

  return tisalnum(ti->syntax, chr);
}


		 /*******************************
		 *	    SELECTION		*
		 *******************************/

/* Is (l1,c1) before (l2,c2)?  The lines live in a ring, so their bare
 * indices do not order them: once it has wrapped, a line further down
 * the screen has the smaller index.  Comparing the indices made a drag
 * downwards look like a drag upwards, and extending a selection over
 * the wrap did not extend it at all. */

static bool
rlc_sel_lt(RlcData b, int l1, int c1, int l2, int c2)
{ int n1 = rlc_count_lines(b, b->first, l1);
  int n2 = rlc_count_lines(b, b->first, l2);

  return n1 < n2 || (n1 == n2 && c1 < c2);
}

#define SelEQ(l1, c1, l2, c2) ((l1) == (l2) && (c1) == (c2))

static int
rlc_min(RlcData b, int x, int y)
{ if ( rlc_count_lines(b, b->first, x) < rlc_count_lines(b, b->first, y) )
    return x;

  return y;
}


static int
rlc_max(RlcData b, int x, int y)
{ if ( rlc_count_lines(b, b->first, x) > rlc_count_lines(b, b->first, y) )
    return x;

  return y;
}


static void
rlc_changed_line(RlcData b, int i, int mask)
{ b->lines[i].changed |= mask;
}


static void
rlc_set_selection(RlcData b, int sl, int sc, int el, int ec)
{ /* Snap the endpoints to grapheme-cluster boundaries.  `sc` is the
   * inclusive start: any combining mark there logically belongs to the
   * cluster before, so move the start back to that base.  `ec` is the
   * exclusive end: any trailing combining marks of the previous cluster
   * should be included, so move the end forward past them.
   */
  if ( rlc_between(b, b->first, b->last, sl) )
    sc = rlc_snap_start(&b->lines[sl], sc);
  if ( rlc_between(b, b->first, b->last, el) )
    ec = rlc_snap_end(&b->lines[el], ec);

  int sch = rlc_min(b, sl, b->sel_start_line);
  int ech = rlc_max(b, el, b->sel_end_line);
  int nel = NextLine(b, el);
  int nsel= NextLine(b, b->sel_end_line);
  int i;
  int innow  = false;
  int insoon = false;

					/* find the lines that changed */
  for(i=sch; ; i = NextLine(b, i))
  { if ( i == sl )
    { insoon = true;
      if ( i == b->sel_start_line )
      { innow = true;
	if ( sc != b->sel_start_char ||
	     (i == el && i != b->sel_end_line) ||
	     (i == b->sel_end_line && i != el) )
	  rlc_changed_line(b, i, CHG_CHANGED);
      } else
	rlc_changed_line(b, i, CHG_CHANGED);
    } else if ( i == b->sel_start_line )
    { innow = true;
      rlc_changed_line(b, i, CHG_CHANGED);
    }

    if ( i == b->sel_end_line )
    { if ( (i == el && ec != b->sel_end_char) || el != i )
	rlc_changed_line(b, i, CHG_CHANGED);
    }

    if ( innow != insoon )
      rlc_changed_line(b, i, CHG_CHANGED);

    if ( i == nel )
    { insoon = false;
      if ( i == nsel )
	innow = false;
      else
	rlc_changed_line(b, i, CHG_CHANGED);
    } else if ( i == nsel )
    { innow = false;
      rlc_changed_line(b, i, CHG_CHANGED);
    }

    if ( i == ech )
      break;
  }

					/* update the attributes */
  b->sel_start_line = sl;
  b->sel_start_char = sc;
  b->sel_end_line   = el;
  b->sel_end_char   = ec;

					/* ... and request a repaint, which */
					/* says what to highlight as well */
  rlc_request_redraw(b);
}


static void
rlc_translate_mouse(RlcData b, int x, int y, int *line, int *chr)
{ int ln = b->window_start;
  int n = b->window_size;		/* # lines */
  RlcTextLine tl;
  x-= b->cw;				/* margin */

  while( y > b->ch && ln != b->last && n-- > 0 )
  { ln = rlc_view_next(b, ln);
    y -= b->ch;
  }
  *line = ln;
  tl = &b->lines[ln];

  /* Map pixel x to the character index of the cell it is in, accounting
   * for double-width cells.  This is the same col × cw geometry that
   * paint uses, for a proportional font as well: see
   * rlc_init_text_dimensions().  A cell owns the pixels from its own
   * column boundary up to the next one, so the leftmost pixel of a cell
   * belongs to that cell rather than to the one before it.  Combining
   * marks take no column, so the result is a cluster base or tl->size.
   */
  int col = 0;			/* accumulated visual column (in cw units) */
  int ci  = 0;			/* character index */
  while ( ci < tl->size )
  { int w = tc_display_width(&tl->text[ci]);
    if ( w == 0 ) { ci++; continue; }	/* skip combining chars */
    if ( (col + w) * (int)b->cw > x )
      break;
    col += w;
    ci++;
  }
  *chr = ci;
}


/* Move the client's caret to where the mouse points.
 *
 * The line being edited belongs to the client, not to us, so we cannot
 * put the caret anywhere: we can only ask, and the request every line
 * editor understands is cursor-left and cursor-right.  Count the
 * grapheme clusters between the caret and the target and send that
 * many.  Only inside the input being edited, so a click anywhere else
 * still just starts a selection.  Without OSC 133 marks that is the
 * logical line the caret is on.  With them it is everything from where
 * `B' put the start of the input to the end of the buffer, which holds
 * all lines of an input with embedded newlines, such as a multi-line
 * query pasted or recalled from the history.  A line editor such as
 * libedit moves over such a newline with a single cursor key.
 *
 * The caret follows the pointer for the whole gesture, as it does in an
 * editor: to the click on the way down, along with a drag, and so to
 * the end of a selection that the drag makes.
 *
 * And only while a line editor is there to understand the request.
 * The client that asks for a single character -- the Prolog tracer at
 * its `? ' prompt, get_single_char/1, with_tty_raw/1 -- reads the ESC
 * of the first cursor key as the answer and reports it as an unknown
 * command.  The tty tells us nothing: it is in the same non-canonical
 * mode either way.  Two things a client says do.
 *
 * The OSC 133 marks say it outright: between `B' and `C' there is a
 * line being edited, and `B' landed where it starts, so a click in
 * front of it can be taken to mean the start of the input rather than
 * a walk into the prompt.
 *
 * Bracketed paste is what is left for a client that does not mark its
 * prompts, which is most of them: a line editor turns DEC private mode
 * 2004 on while it owns the input and off while a command runs, so it
 * is on when there is a caret to move.  See rlc_editing_line().
 */

#define MAX_CLICK_MOVE 4096		/* don't flood the client */

static int
rlc_logical_start(RlcData b, int line)
{ while ( line != b->first && b->lines[PrevLine(b, line)].softreturn )
    line = PrevLine(b, line);

  return line;
}

/* Grapheme clusters from (l1,c1) forward to (l2,c2).  The caller
 * guarantees both are in the input being edited and (l1,c1) comes
 * first.  A soft wrap costs nothing, a hard line break is the newline
 * in the input and costs a step.
 */

static int
rlc_cluster_distance(RlcData b, int l1, int c1, int l2, int c2)
{ int n = 0;

  for(;;)
  { RlcTextLine tl = &b->lines[l1];

    if ( (l1 == l2 && c1 >= c2) || n >= MAX_CLICK_MOVE )
      return n;

    if ( c1 >= tl->size )		/* on to the next row */
    { if ( l1 == b->last )
	return n;
      if ( !tl->softreturn )		/* over the newline */
	n++;
      l1 = NextLine(b, l1);
      c1 = 0;
      continue;
    }

    c1 = rlc_cluster_next(tl, c1);
    n++;
  }
}

/* Is a line editor there to understand a request to move its caret?
 *
 * A client that marks its prompts is taken at its word.  One that does
 * not leaves us with bracketed paste, which a line editor turns on
 * while it owns the input and off while a command runs.  Which of the
 * two is asked is decided per prompt: turning bracketed paste on
 * without marking what follows is how a shell that never heard of OSC
 * 133 takes this window over.
 */

static bool
rlc_editing_line(RlcData b)
{ return b->prompt_marks ? b->input_active : b->bracketed_paste_mode;
}


/* Where the line being edited starts, if the client marked it and the
 * mark is still on the line the caret is on.  Scrolling the mark out of
 * the buffer or off its line leaves it behind, so it is checked rather
 * than trusted.
 */

static bool
rlc_input_start(RlcData b, int line, int *sl, int *sc)
{ if ( b->input_active &&
       rlc_between(b, b->first, b->last, b->input_line) &&
       rlc_logical_start(b, b->input_line) == rlc_logical_start(b, line) )
  { *sl = b->input_line;
    *sc = b->input_char;
    return true;
  }

  return false;
}


/* Is `line' part of the input being edited?  The caret's logical line
 * always is.  If the client marked where the input starts, so is every
 * line from there to the end of the buffer: an input with newlines in
 * it spans several logical lines, and while it is being edited nothing
 * is written below it.  See also rlc_input_range().
 */

static bool
rlc_line_in_input(RlcData b, int line)
{ if ( !rlc_between(b, b->first, b->last, line) )
    return false;

  if ( rlc_logical_start(b, line) == rlc_logical_start(b, b->caret_y) )
    return true;

  return ( b->prompt_marks && b->input_active &&
	   rlc_between(b, b->first, b->last, b->input_line) &&
	   rlc_between(b, b->input_line, b->last, line) &&
	   rlc_between(b, b->input_line, b->last, b->caret_y) );
}


/* rlc_caret_move()
 *	Walk the caret of the line being edited from (fl, fc) to
 *	(line, chr) by handing the client cursor keys.  We do not move it
 *	ourselves: the program on the terminal owns the line, and only it
 *	knows what a step across a grapheme cluster costs.
 */

static void
rlc_caret_move(RlcData b, int fl, int fc, int line, int chr)
{ const char *seq;
  int n, i;

  if ( rlc_sel_lt(b, line, chr, fl, fc) )
  { n = rlc_cluster_distance(b, line, chr, fl, fc);
    seq = b->app_escape ? S_ESC"OD" : S_ESC"[D";
  } else
  { n = rlc_cluster_distance(b, fl, fc, line, chr);
    seq = b->app_escape ? S_ESC"OC" : S_ESC"[C";
  }

  for(i=0; i<n; i++)
    rlc_send(b, seq, strlen(seq));
}


/* rlc_caret_to()
 *	Ask for the caret at (line, chr), counting from where it is now.
 */

static void
rlc_caret_to(RlcData b, int line, int chr)
{ rlc_caret_move(b, b->caret_y, b->caret_x, line, chr);
}


/* rlc_caret_track()
 *	The same, for the mouse.  A drag asks on every motion event,
 *	which is faster than the round trip through the client: counting
 *	from the caret on the screen would count the keys still under way
 *	a second time and walk past the pointer.  Count from where those
 *	keys leave it instead.  Only for as long as the gesture lasts:
 *	->ms_left_down drops the bookkeeping, so anything else that moves
 *	the caret in between is no concern of ours.
 */

static void
rlc_caret_track(RlcData b, int line, int chr)
{ int fl = b->caret_asked.valid ? b->caret_asked.line : b->caret_y;
  int fc = b->caret_asked.valid ? b->caret_asked.chr  : b->caret_x;

  rlc_caret_move(b, fl, fc, line, chr);
  b->caret_asked.line  = line;
  b->caret_asked.chr   = chr;
  b->caret_asked.valid = true;
}


static bool
rlc_caret_to_position(RlcData b, int line, int chr)
{ int sl, sc;

  if ( !rlc_editing_line(b) )		/* nobody is editing a line */
    return false;

  if ( !rlc_line_in_input(b, line) )
    return false;

  if ( rlc_input_start(b, line, &sl, &sc) &&
       rlc_sel_lt(b, line, chr, sl, sc) )
  { line = sl;				/* a click in the prompt means */
    chr  = sc;				/* the start of the input */
  }

  rlc_caret_track(b, line, chr);

  return true;
}


/* rlc_caret_to_selection_end()
 *	Put the caret where the pointer at (x, y) leaves the selection it
 *	is making: at the end of it the pointer is at, as dragging over
 *	text does in an editor.  For a selection by the character that is
 *	the pointer itself; for one by word or line it is the end of the
 *	word or the line the pointer is in, which is the end of the
 *	selection away from where the gesture started.
 *
 *	Nothing happens if that end is not in the line being edited: a
 *	selection made over the output above it is not the caret's
 *	business.
 */

static bool
rlc_caret_to_selection_end(RlcData b, int x, int y)
{ int line, chr;

  rlc_translate_mouse(b, x, y, &line, &chr);

  if ( b->sel_unit != SEL_CHAR && rlc_has_selection(b) )
  { if ( rlc_sel_lt(b, line, chr, b->sel_org_line, b->sel_org_char) )
    { line = b->sel_start_line;
      chr  = b->sel_start_char;
    } else
    { line = b->sel_end_line;
      chr  = b->sel_end_char;
    }
  }

  return rlc_caret_to_position(b, line, chr);
}


/* rlc_logical_end()
 *	The last position of the logical line `line' is part of: the end
 *	of the text on the last of its soft-wrapped rows.
 */

static void
rlc_logical_end(RlcData b, int line, int *el, int *ec)
{ while ( line != b->last && b->lines[line].softreturn )
    line = NextLine(b, line);

  *el = line;
  *ec = b->lines[line].size;
}


/* rlc_input_range()
 *	Where the input being edited runs: from where the client marked
 *	it (OSC 133 `B') to the end of its text.  Without newlines in it
 *	that is the end of the logical line of the caret.  An input with
 *	newlines -- a multi-line query pasted or recalled from the history
 *	-- spans several logical lines, and as nothing is written below an
 *	input while it is edited, it ends with the text in the buffer.
 *	Empty rows below that text are not part of it: the line editor
 *	may leave them behind when the input shrinks.
 *
 *	Fails unless the caret is in the input, as it is whenever the
 *	client is editing it.
 */

static bool
rlc_input_range(RlcData b, int *sl, int *sc, int *el, int *ec)
{ int line;

  if ( !b->prompt_marks || !b->input_active ||
       !rlc_between(b, b->first, b->last, b->input_line) ||
       !rlc_between(b, b->input_line, b->last, b->caret_y) )
    return false;

  *sl = b->input_line;
  *sc = b->input_char;

  for(line = b->last;
      line != b->caret_y && line != b->input_line &&
	b->lines[line].size == 0;
      line = PrevLine(b, line))
    ;
  rlc_logical_end(b, line, el, ec);
  if ( rlc_sel_lt(b, *el, *ec, *sl, *sc) )
  { *el = *sl;				/* nothing typed behind the mark */
    *ec = *sc;
  }

  return true;
}


/* rlc_selection_in_input()
 *	Is the selection entirely inside the input being edited (see
 *	rlc_input_range())?  If so, answer its range, ordered.  Only then
 *	may we delete it: anything else on the screen is output, which we
 *	cannot take back.
 */

/* rlc_selection_range()
 *	The selection ordered: (sl,sc) is where it starts in the text and
 *	(el,ec) where it ends, whichever of the two the user anchored it
 *	at.
 */

static void
rlc_selection_range(RlcData b, int *sl, int *sc, int *el, int *ec)
{ if ( rlc_sel_lt(b, b->sel_start_line, b->sel_start_char,
		     b->sel_end_line, b->sel_end_char) )
  { *sl = b->sel_start_line; *sc = b->sel_start_char;
    *el = b->sel_end_line;   *ec = b->sel_end_char;
  } else
  { *sl = b->sel_end_line;   *sc = b->sel_end_char;
    *el = b->sel_start_line; *ec = b->sel_start_char;
  }
}


static bool
rlc_selection_in_input(RlcData b, int *sl, int *sc, int *el, int *ec)
{ int isl, isc, iel, iec;

  if ( !rlc_editing_line(b) || !rlc_has_selection(b) ||
       !rlc_input_range(b, &isl, &isc, &iel, &iec) )
    return false;

  rlc_selection_range(b, sl, sc, el, ec);

  return ( !rlc_sel_lt(b, *sl, *sc, isl, isc) && /* at or after the prompt */
	   !rlc_sel_lt(b, iel, iec, *el, *ec) );  /* not past the text */
}


/* rlc_selection_on_input()
 *	Does the selection cover any of the text being edited?  Where
 *	rlc_selection_in_input() asks whether we may edit the selection,
 *	this asks only whether editing the line can leave it standing
 *	over something else, so a selection that runs from the output
 *	into the input counts too.  The prompt in front of the input does
 *	not: it is redrawn as it was.
 */

static bool
rlc_selection_on_input(RlcData b)
{ int sl, sc, el, ec, isl, isc, lel, lec;

  if ( !rlc_editing_line(b) || !rlc_has_selection(b) ||
       !rlc_input_range(b, &isl, &isc, &lel, &lec) )
    return false;

  rlc_selection_range(b, &sl, &sc, &el, &ec);

  return rlc_sel_lt(b, sl, sc, lel, lec) &&	/* starts before its end */
	 rlc_sel_lt(b, isl, isc, el, ec);	/* ends after its start */
}


/* rlc_first_input()
 *	Is the client reading the first line of a command, and if so, where
 *	does that line run?  As rlc_input_range(): from where the client
 *	marked its input (OSC 133 `B') to the end of its text, which may
 *	hold newlines.
 *
 *	Only a prompt the client does not mark `k=s' counts.  A `k=s'
 *	prompt asks for more of an input the client has not finished
 *	collecting, and what it has read of it cannot be taken back.  The
 *	Prolog toplevel is such a client: once the prompt of a query is
 *	used, everything it reads is a continuation, a read/1 of the goal
 *	that runs included.  A client that marks no prompts tells us
 *	nothing, and neither does bracketed paste: it is on for every line
 *	that is edited, not just for the first.
 */

static bool
rlc_first_input(RlcData b, int *sl, int *sc, int *el, int *ec)
{ return !b->input_continued && rlc_input_range(b, sl, sc, el, ec);
}


/* A gesture of ours starts a selection at (line, chr): extending it
 * keeps that end.  A double or triple click anchors it too, rather than
 * leaving that to the click before it, which need not be on the same
 * cell.
 */

static void
rlc_anchor_selection(RlcData b, int line, int chr)
{ b->sel_org_line = line;
  b->sel_org_char = chr;
  b->sel_anchored = true;
}

static void
rlc_start_selection(RlcData b, int x, int y)
{ int l, c;

  rlc_translate_mouse(b, x, y, &l, &c);
  b->sel_unit = SEL_CHAR;
  b->sel_word = false;
  rlc_anchor_selection(b, l, c);
  rlc_set_selection(b, l, c, l, c);
}


/* Forget the selection and where it started, as when the text it was
 * made over is gone.
 */

static void
rlc_drop_selection(RlcData b)
{ b->sel_word     = false;
  b->sel_unit     = SEL_CHAR;
  b->sel_anchored = false;
  rlc_set_selection(b, 0, 0, 0, 0);
}

/* The href that covers `cell'.  Erasing or overwriting cells leaves the
 * href, so we must check the flag of the cell.
 */

static href *
rlc_cell_href(RlcTextLine tl, int cell)
{ if ( tl->text && cell >= 0 && cell < tl->size && tl->text[cell].flags.link )
  { for(href *hr=tl->links; hr; hr = hr->next)
    { if ( cell >= hr->start && cell < hr->start + hr->length )
	return hr;
    }
  }

  return NULL;
}

/* Locate the href at viewport (x,y), or NULL.  When found, (l,c) record
 * the line ring index and cell of the hit, useful for redraw scheduling.
 */
static href *
rlc_href_at(RlcData b, int x, int y, int *line_out, int *cell_out)
{ int l, c;
  href *hr;

  rlc_translate_mouse(b, x, y, &l, &c);
  if ( (hr=rlc_cell_href(&b->lines[l], c)) )
  { if ( line_out ) *line_out = l;
    if ( cell_out ) *cell_out = c;
  }

  return hr;
}

/* As rlc_href_at(), provided the button went down at the same cell */

static href *
rlc_clicked_link(RlcData b, int x, int y, int *line)
{ int c;
  href *hr = rlc_href_at(b, x, y, line, &c);

  if ( hr &&
       b->sel_unit == SEL_CHAR &&
       b->sel_org_line == *line &&
       b->sel_org_char == c )
    return hr;

  return NULL;
}

static const uchar_t *
rlc_over_link(RlcData b, int x, int y)
{ href *hr = rlc_href_at(b, x, y, NULL, NULL);
  return hr && !href_is_ellipsis(hr) ? hr->link : NULL;
}

static bool				/* v >= f && v <= t */
rlc_between(RlcData b, int f, int t, int v)
{ int h = rlc_count_lines(b, b->first, v);

  if ( h >= rlc_count_lines(b, b->first, f) &&
       h <= rlc_count_lines(b, b->first, t) )
    return true;

  return false;
}


static void
rlc_word_selection(RlcData b, int x, int y)
{ int l, c;

  /* Before rlc_set_selection(), which is what works out the matches:
   * picking a word says to look for that word.
   */
  b->sel_word = true;

  rlc_translate_mouse(b, x, y, &l, &c);
  rlc_anchor_selection(b, l, c);
  if ( rlc_between(b, b->first, b->last, l) )
  { RlcTextLine tl = &b->lines[l];

    if ( c < tl->size && rlc_is_word_char(b, tl->text[c].code) )
    { int f, t;

      /* Walk backward one grapheme cluster at a time.  rlc_is_word_char
       * is checked on the cluster's BASE cell (combining marks and
       * wide-char placeholders are not word characters themselves). */
      f = c;
      while ( f > 0 )
      { int p = rlc_cluster_prev(tl, f);
	if ( !rlc_is_word_char(b, tl->text[p].code) )
	  break;
	f = p;
      }

      /* Walk forward one cluster at a time; t ends up past the last
       * selected cluster (including its trailing combining marks). */
      t = c;
      while ( t < tl->size )
      { if ( !rlc_is_word_char(b, tl->text[t].code) )
	  break;
	t = rlc_cluster_next(tl, t);
      }

      rlc_set_selection(b, l, f, l, t);
    }
  }

  b->sel_unit = SEL_WORD;
}

static void
rlc_line_selection(RlcData b, int x, int y)
{ int l, c;

  b->sel_word = false;
  rlc_translate_mouse(b, x, y, &l, &c);
  rlc_anchor_selection(b, l, c);
  if ( rlc_between(b, b->first, b->last, l) )
  { RlcTextLine tl = &b->lines[l];

    rlc_set_selection(b, l, 0, l, tl->size);
  }

  b->sel_unit = SEL_LINE;
}

static void
rlc_extend_selection(RlcData b, int x, int y)
{ int l, c;
  int el = b->sel_org_line;
  int ec = b->sel_org_char;

  rlc_translate_mouse(b, x, y, &l, &c);
  if ( rlc_sel_lt(b, l, c, b->sel_org_line, b->sel_org_char) )
  {				/* Backward */
    if ( b->sel_unit == SEL_WORD )
    { if ( rlc_between(b, b->first, b->last, l) )
      { RlcTextLine tl = &b->lines[l];

	/* Start point: walk backward one cluster at a time while the
	 * cluster's base is a word character. */
	if ( c < tl->size && rlc_is_word_char(b, tl->text[c].code) )
	{ while ( c > 0 )
	  { int p = rlc_cluster_prev(tl, c);
	    if ( !rlc_is_word_char(b, tl->text[p].code) )
	      break;
	    c = p;
	  }
	}
      }
      if ( rlc_between(b, b->first, b->last, el) )
      { RlcTextLine tl = &b->lines[el];

	/* End point: walk forward past word clusters, landing just after
	 * the last one (including its trailing combining marks). */
	if ( ec < tl->size && rlc_is_word_char(b, tl->text[ec].code) )
	{ while ( ec < tl->size &&
		  rlc_is_word_char(b, tl->text[ec].code) )
	    ec = rlc_cluster_next(tl, ec);
	}
      }
    } else if ( b->sel_unit == SEL_LINE )
    { ec = b->width;
      c = 0;
    }
    rlc_set_selection(b, l, c, el, ec);
  } else if ( rlc_sel_lt(b, b->sel_org_line, b->sel_org_char, l, c) )
  {				/* forward */
    if ( b->sel_unit == SEL_WORD )
    { if ( rlc_between(b, b->first, b->last, l) )
      { RlcTextLine tl = &b->lines[l];

	/* End point: walk forward past word clusters. */
	if ( c < tl->size && rlc_is_word_char(b, tl->text[c].code) )
	{ while ( c < tl->size &&
		  rlc_is_word_char(b, tl->text[c].code) )
	    c = rlc_cluster_next(tl, c);
	}
      }
      if ( rlc_between(b, b->first, b->last, el) )
      { RlcTextLine tl = &b->lines[el];

	/* Start point: walk backward one cluster at a time. */
	if ( ec < tl->size && rlc_is_word_char(b, tl->text[ec].code) )
	{ while ( ec > 0 )
	  { int p = rlc_cluster_prev(tl, ec);
	    if ( !rlc_is_word_char(b, tl->text[p].code) )
	      break;
	    ec = p;
	  }
	}
      }
    } else if ( b->sel_unit == SEL_LINE )
    { ec = 0;
      c = b->width;
    }

    rlc_set_selection(b, el, ec, l, c);
  }
}

static void
rlc_select_all(RlcData b)
{ b->sel_word = false;
  rlc_set_selection(b, b->first, 0, b->last, b->width);
}

/* Text of the region that starts at cell `sc` of line `sl` and ends
 * before cell `ec` of line `el`, with `sep` between lines that are not
 * soft-wrapped continuations of the line above.
 *
 * The separator is the caller's because the clipboard and the search
 * index space want different ones.  Text handed to another program
 * carries the platform's line end (CLIPBOARD_NEWLINE); the index space
 * of <-find and friends is defined with a single "\n", as a
 * two-character separator would make the distance between the start
 * and the end of a match depend on how many line breaks it spans.
 */

#ifdef __WINDOWS__
#define CLIPBOARD_NEWLINE "\r\n"
#else
#define CLIPBOARD_NEWLINE "\n"
#endif

static uchar_t *
rlc_read_from_window(RlcData b, int sl, int sc, int el, int ec,
		     const char *sep, int skip)
{ int bufsize = 256;
  size_t seplen = strlen(sep);
  uchar_t *buf;
  int i = 0;

  /* Order the endpoints in the ring, not by their bare indices: once
   * the ring has wrapped, the end of a region that spans the wrap has
   * the smaller index.  Comparing the indices themselves rejected
   * exactly the selections covering both ends of the buffer -- which
   * is what select-all does once the terminal has scrolled. */
  if ( rlc_count_lines(b, b->first, el) < rlc_count_lines(b, b->first, sl) ||
       (el == sl && ec < sc) )
    return NULL;			/* invalid region */
  if ( !(buf = rlc_malloc(bufsize * sizeof(uchar_t))) )
    return NULL;			/* not enough memory */

  for( ; ; )
  { RlcTextLine tl = &b->lines[sl];
    if ( tl )
    { int e = (sl == el ? ec : tl->size);

      if ( e > tl->size )
	e = tl->size;

      while(sc < e)
      { if ( i+1 >= bufsize )
	{ bufsize *= 2;
	  if ( !(buf = rlc_realloc(buf, bufsize * sizeof(uchar_t))) )
	    return NULL;		/* not enough memory */
	}
	uchar_t code = tl->text[sc++].code;
	if ( code != 0 )		/* skip wide-char right-half placeholders */
	  buf[i++] = code;
      }
    }

    if ( sl == el || sl == b->last )
    { buf[i++] = '\0';			/* Always room for the 0 */
      return buf;
    }

    bool hard = tl && !tl->softreturn;

    if ( hard )
    { if ( i+(int)seplen >= bufsize )
      { bufsize *= 2;
	if ( !(buf = rlc_realloc(buf, bufsize * sizeof(uchar_t))) )
	  return NULL;			/* not enough memory */
      }
      for(const char *s = sep; *s; s++)
	buf[i++] = *s;
    }

    sl = NextLine(b, sl);
    /* `skip' passes over what stands in front of every line but the
     * first, which is how the text of a command typed over several
     * lines is read without the continuation prompts the client drew
     * down its left-hand side.  A wrapped line has no prompt of its
     * own, so only a hard break skips.
     */
    sc = hard ? skip : 0;
  }
}


static bool
rlc_has_selection(RlcData b)
{ if ( SelEQ(b->sel_start_line, b->sel_start_char,
	     b->sel_end_line,   b->sel_end_char) )
    return false;
  return true;
}


static uchar_t *
rlc_selection(RlcData b)
{ if ( rlc_has_selection(b) )
    return rlc_read_from_window(b,
				b->sel_start_line, b->sel_start_char,
				b->sel_end_line,   b->sel_end_char,
				CLIPBOARD_NEWLINE, 0);
  return NULL;
}


static bool
rlc_copy(RlcData b, Name to)	/* NAME_clipboard or NAME_primary */
{ uchar_t *sel = rlc_selection(b);

  if ( sel )
  { StringObj str = TCHAR2String(sel);
    addCodeReference(str);
    send(CurrentDisplay(b->object), NAME_selection, to, str, EAV);
    DEBUG(NAME_term, Cprintf("Copy to %s: \"%s\"\n", pp(to), pp(str)));
    considerPreserveObject(str);

    rlc_free(sel);
    return true;
  }

  return false;
}


/* Selecting text says what to look for as well as what to copy: the
 * other places it occurs on the page are shown the way the other
 * matches of an incremental search are, so that picking out a variable
 * or an atom finds the rest of them without typing it again.
 *
 * Not every selection is one to look for.  A drag over blank space, or
 * one that runs past the end of a line, would light up most of the
 * screen; so would a single character, unless whole-word matching is on
 * and a single character can be a word of its own.  Those stay a plain
 * selection.
 *
 * The text, rlc_malloc()ed for the caller to free, or NULL if this is
 * not a selection we look for.
 */

/* Whether what is looked for has to be a whole word.  The two ways of
 * saying so: the flag, which the box on the report bar sets and which
 * outlives what used it, and the way the selection was made -- picking
 * a word with a double click says to look for that word, not for the
 * letters it happens to be made of.
 *
 * A search takes this from the selection it was seeded with, which is
 * why `sel_word' is left alone while one runs; an unseeded search
 * clears it along with the selection it starts without.
 */

static bool
rlc_match_word(RlcData b)
{ TerminalImage ti = b->object;

  return ti && (ti->search_word == ON || b->sel_word);
}

#define SEL_MATCH_MAX 100		/* longest selection we look for */

static uchar_t *
rlc_selection_needle(RlcData b)
{ TerminalImage ti = b->object;

  if ( !ti ||
       rlc_isearching(b) ||		/* the search owns the overlay */
       rlc_alt_screen(b) ||		/* the application owns the window */
       !rlc_has_selection(b) )
    return NULL;

  uchar_t *sel = rlc_read_from_window(b,
				      b->sel_start_line, b->sel_start_char,
				      b->sel_end_line,   b->sel_end_char,
				      "\n", 0);
  if ( !sel )
    return NULL;

  size_t len = 0;
  bool blank = true;
  for(uchar_t *q = sel; *q; q++)
  { if ( *q == '\n' )			/* more than a line: too much */
    { len = SEL_MATCH_MAX+1;
      break;
    }
    if ( !iswspace(*q) )
      blank = false;
    len++;
  }

  if ( blank || len > SEL_MATCH_MAX ||
       (len < 2 && !rlc_match_word(b)) )
  { rlc_free(sel);
    return NULL;
  }

  return sel;
}

/* Is `s' the same text as the 0-terminated `text'?  What we have to
 * compare is a string object against a freshly read selection, and
 * making a string object of the latter just to throw it away again is
 * what this is here to avoid.
 */

static bool
rlc_str_eq_tchar(PceString s, const uchar_t *text)
{ size_t i;

  for(i=0; i<(size_t)s->s_size; i++)
  { if ( !text[i] || str_fetch(s, i) != text[i] )
      return false;
  }

  return text[i] == 0;
}

/* Keep <-selection_string on what rlc_match_spans() should look for.
 * Called from rlc_request_redraw(), so for every change of the
 * selection and for every batch of output, and it does as little as it
 * can: reading the selected text is a walk over the selection, and
 * neither the string object nor the repaint happens unless the text
 * actually changed.
 *
 * That repaint has to be the whole page.  Unlike the selection, whose
 * lines rlc_set_selection() can name, a match can be on any line of the
 * page, and a redraw only paints the lines that say they changed.
 */

static void
rlc_update_selection_string(RlcData b)
{ TerminalImage ti = b->object;

  if ( !ti )
    return;

  uchar_t *sel = rlc_selection_needle(b);
  StringObj old = ti->selection_string;

  if ( !sel )
  { if ( notNil(old) )
    { assign(ti, selection_string, NIL);
      b->changed |= CHG_CHANGED;
    }
    return;
  }

  if ( notNil(old) && rlc_str_eq_tchar(&old->data, sel) )
  { rlc_free(sel);			/* nothing on the page changes */
    return;
  }

  assign(ti, selection_string, TCHAR2String(sel));
  b->changed |= CHG_CHANGED;
  rlc_free(sel);
}


		 /*******************************
		 *            SEARCH            *
		 *******************************/

/* The buffer as a flat sequence of characters, which is what <-find,
 * <-length, <-contents, ->selection and ->scroll_to address.  Index 0
 * is the first character of the oldest line we still keep; a line
 * contributes the cells that hold a character, so a wide character
 * counts once and the placeholder cell of its right half not at all;
 * a line that is not a soft-wrapped continuation is followed by a
 * single newline, except for the last line.
 *
 * A ring line and a cell in it say where a character is; an index says
 * how far into the text it is.  The two need each other -- a search
 * wants text, the selection wants cells -- and rlc_buffer_text() hands
 * out both from the same walk, so they cannot disagree about which
 * cells hold a character.
 *
 * Indices are relative to the oldest line we keep and therefore shift
 * as output pushes lines out of the scroll-back.  They say where
 * something is now, not what it is: an index is only good until the
 * next thing the client writes.
 */

/* Text of the lines `from' .. `to', plus the position of each character
 * and one more for the end.  Both are rlc_malloc()ed; the caller frees
 * them.  Returns NULL if we are out of memory.
 *
 * The whole buffer is what the index space is defined over; a range of
 * it is what the painter wants, which only ever asks about the lines it
 * is about to draw.
 */

static uchar_t *
rlc_text_between(RlcData b, int from, int to, size_t *lenp, rlc_pos **posp)
{ size_t len = 0;
  int line = from;

  for(;;)				/* count first: one alloc, no realloc */
  { RlcTextLine tl = &b->lines[line];

    for(int i=0; i<tl->size; i++)
    { if ( tl->text[i].code )
	len++;
    }
    if ( line == to )
      break;
    if ( !tl->softreturn )
      len++;				/* the newline */
    line = NextLine(b, line);
  }

  uchar_t *text = rlc_malloc((len+1)*sizeof(*text));
  rlc_pos *pos  = rlc_malloc((len+1)*sizeof(*pos));
  if ( !text || !pos )
  { if ( text ) rlc_free(text);
    if ( pos )  rlc_free(pos);
    return NULL;
  }

  size_t i = 0;
  line = from;
  for(;;)
  { RlcTextLine tl = &b->lines[line];

    for(int c=0; c<tl->size; c++)
    { if ( tl->text[c].code )
      { text[i]      = tl->text[c].code;
	pos[i].line  = line;
	pos[i].cell  = c;
	i++;
      }
    }
    if ( line == to )
    { pos[i].line = line;		/* the end: past the last cell */
      pos[i].cell = tl->size;
      break;
    }
    if ( !tl->softreturn )
    { text[i]     = '\n';
      pos[i].line = line;		/* the newline sits at the line end */
      pos[i].cell = tl->size;
      i++;
    }
    line = NextLine(b, line);
  }
  text[len] = 0;
  assert(i == len);

  *lenp = len;
  *posp = pos;
  return text;
}

static uchar_t *
rlc_buffer_text(RlcData b, size_t *lenp, rlc_pos **posp)
{ return rlc_text_between(b, b->first, b->last, lenp, posp);
}

/* Where an index is, as a line and a cell.  An index that names a
 * newline is two places at once: the end of the line it terminates and
 * the start of the line below.  Which one is meant depends on the side
 * of a region it is on, so there are two of these, as there are for
 * grapheme clusters one level down (rlc_snap_start(), rlc_snap_end()).
 */

static rlc_pos
rlc_pos_start(RlcData b, const uchar_t *text, const rlc_pos *pos,
	      size_t len, size_t index)
{ rlc_pos p = pos[index];

  if ( index < len && text[index] == '\n' )
  { p.line = NextLine(b, p.line);	/* the line below starts here */
    p.cell = 0;
  }

  return p;
}

static rlc_pos
rlc_pos_end(const rlc_pos *pos, size_t index)
{ return pos[index];			/* the end of the line it closes */
}

/* Character at `index`, or 0 outside the text.  Word mode asks about
 * the characters just outside a match, and nothing is a word character
 * beyond the ends of the buffer.
 */

#define BFETCH(text, len, index) \
	((index) < 0 || (size_t)(index) >= (len) ? 0 : (text)[index])

static bool
ucs_match(RlcData b, const uchar_t *text, size_t len, ssize_t here,
	  PceString s, bool exact_case, bool word)
{ ssize_t l = s->s_size;

  if ( word &&
       (rlc_is_word_char(b, BFETCH(text, len, here-1)) ||
	rlc_is_word_char(b, BFETCH(text, len, here+l))) )
    return false;

  for(ssize_t i=0; i<l; i++)
  { uchar_t c1 = BFETCH(text, len, here+i);
    uchar_t c2 = str_fetch(s, i);

    if ( exact_case ? c1 != c2 : towlower(c1) != towlower(c2) )
      return false;
  }

  return true;
}

/* Index of the `times`-th match at or after (before, if `times` is
 * negative) `here`, or -1 if there is none.  `az` says whether to
 * report the start of the match or its end.
 *
 * Unlike find_textbuffer(), which this follows in everything else, a
 * repeat starts one character past the match it found: leaving `here`
 * on the hit made every repeat find the same place again.
 */

/* The string the page is highlighted for: what an incremental search is
 * looking for while one is running, and otherwise the selection, when
 * it is one we show the other occurrences of (see
 * rlc_selection_needle()).  NULL if the page carries no matches.
 *
 * A search owns the overlay while it runs -- the hit is the selection,
 * and matching the selection as well would be matching the same string
 * twice.
 */

static PceString
rlc_match_string(RlcData b)
{ TerminalImage ti = b->object;

  if ( !ti )
    return NULL;
  if ( rlc_isearching(b) )
    return isNil(ti->search_string) ? NULL : &ti->search_string->data;

  return isNil(ti->selection_string) ? NULL : &ti->selection_string->data;
}

/* Every place on the visible page where that string occurs, as cell
 * ranges: a match that crosses a wrap makes one of these per line.
 *
 * The painter asks for this while it draws, rather than the search or
 * the selection keeping a list up to date.  A redraw walks every row of
 * the page anyway, so looking through the page for the string as well
 * costs a constant factor and no bookkeeping: nothing to invalidate
 * when a line is recycled or the window rewrapped, and nothing left
 * behind when the search ends or the selection goes.
 *
 * What it does cost is the damage.  A redraw only *paints* the lines
 * that say they changed, and a match can be on any of them, so both the
 * things that can change the string mark the whole window changed (see
 * executeIsearchTerminalImage() and rlc_update_selection_string()).
 */

static int
rlc_match_spans(RlcData b, rlc_span *spans, int max)
{ TerminalImage ti = b->object;
  PceString needle = rlc_match_string(b);
  int n = 0;

  if ( !needle )
    return 0;
  size_t slen = needle->s_size;
  if ( slen == 0 )
    return 0;

  /* Back to the start of the logical line the page starts on and
   * forward to the end of the one it ends on: a match that straddles a
   * wrap is only found if both halves are there to be found.
   */
  int from = rlc_logical_start(b, b->window_start);
  int to   = ( rlc_view_count(b, b->window_start, b->last) < b->window_size
	       ? b->last
	       : rlc_view_add(b, b->window_start, b->window_size-1) );
  while( to != b->last && b->lines[to].softreturn )
    to = NextLine(b, to);

  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_text_between(b, from, to, &len, &pos);
  if ( !text )
    return 0;

  bool ec = ti->exact_case == ON;
  bool wm = rlc_match_word(b);
  ssize_t here = 0;

  while( n < max )
  { ssize_t hit = ucs_find(b, text, len, here, needle, 1, 'a', ec, wm);
    if ( hit < 0 )
      break;

    size_t end = hit + slen;
    if ( end > len )
      end = len;

    for(size_t i=hit; i<end && n<max; )	/* one span per line it covers */
    { int line  = pos[i].line;
      int first = pos[i].cell;
      int last  = first;

      while( i < end && pos[i].line == line )
      { last = pos[i].cell + 1;
	i++;
      }
      last = rlc_snap_end(&b->lines[line], last);

      if ( n > 0 && spans[n-1].line == line && first <= spans[n-1].to )
      { if ( last > spans[n-1].to )	/* runs into the one before it */
	  spans[n-1].to = last;
      } else
      { spans[n].line = line;
	spans[n].from = first;
	spans[n].to   = last;
	n++;
      }
    }

    here = hit+1;			/* every place it occurs, as the */
  }					/* count does; see rlc_match_count() */

  rlc_free(text);
  rlc_free(pos);

  return n;
}

		 /*******************************
		 *          AUTO LINKS          *
		 *******************************/

/* Links found by matching <-auto_links against the text rather than
 * marked by the client using OSC 8.  They are hrefs like any other, so
 * hovering, the link styles, clicking and rewrapping need not know
 * about them.  What is special is when they are found.
 *
 * Only what is shown needs them, so rlc_request_redraw() looks at the
 * logical lines on the page before it works out the damage.  A logical
 * line is the run of lines joined by soft returns: a URL that wraps is
 * matched as a whole and gets an href on each line it covers, as an
 * OSC 8 link that wraps does (see rlc_href_continued()).
 *
 * Matching every pattern against the page for each chunk of output
 * would be wasted on lines that did not change.  So the lines of a
 * logical line remember a hash of the text their links were found in,
 * and while all of them hold the hash of what they hold now, those
 * links are still the right ones.  Nothing that changes a line needs to
 * know about this: a line that is written to hashes differently and
 * one that is freed or reused holds 0, which is never a hash.
 *
 * The logical line the caret is on is left alone: that is the line
 * being written or edited, and a URL that arrives in pieces would be
 * linked as each of its prefixes.  The alternate screen is left alone
 * as well: what a full screen application draws is not running text.
 */

#define AUTOLINK_MAX_LINES 256		/* longer logical lines get none */

static uint32_t
rlc_autolink_hash(RlcData b, int head, int tail)
{ uint32_t h = 2166136261u;		/* FNV-1a */

  for(int line=head; ; line = NextLine(b, line))
  { RlcTextLine tl = &b->lines[line];

    for(int i=0; i<tl->size; i++)
    { h ^= tl->text[i].code;
      h *= 16777619u;
    }
    h ^= 0x80000000u|tl->size;		/* where the line breaks */
    h *= 16777619u;
    if ( line == tail )
      break;
  }

  return h ? h : 1;
}

static bool
rlc_osc8_cell(RlcTextLine tl, int cell)
{ for(href *hr = tl->links; hr; hr = hr->next)
  { if ( !hr->autolink && cell >= hr->start && cell < hr->start+hr->length )
      return true;
  }

  return false;
}

/* Remove the auto links of `tl` and forget what they were found in.
 * The cells keep the link flag if an OSC 8 link covers them.
 */

static void
rlc_autolink_strip_line(RlcData b, RlcTextLine tl)
{ bool changed = false;

  for(href **hp = &tl->links; *hp; )
  { href *hr = *hp;

    if ( hr->autolink )
    { *hp = hr->next;
      for(int i=hr->start; i < hr->start+hr->length && i < tl->size; i++)
	tl->text[i].flags.link = rlc_osc8_cell(tl, i);
      rlc_free_link(b, hr);
      changed = true;
    } else
      hp = &hr->next;
  }

  if ( changed )
    tl->changed |= CHG_CHANGED;
  tl->autolink_hash = 0;
}

static void
rlc_autolink_strip(RlcData b, int head, int tail)
{ for(int line=head; ; line = NextLine(b, line))
  { rlc_autolink_strip_line(b, &b->lines[line]);
    if ( line == tail )
      break;
  }
}

/* A match is not linked if any of its characters already is, or the
 * character on either side of it.  The first keeps OSC 8 links and the
 * patterns earlier in <-auto_links ahead of later ones.  The second
 * keeps links apart: two hrefs that touch would read as one run of
 * link cells.
 */

static bool
rlc_autolink_taken(RlcData b, const rlc_pos *pos, size_t len,
		   size_t from, size_t to)
{ if ( from > 0 )
    from--;
  if ( to < len )
    to++;

  for(size_t i=from; i<to; i++)
  { RlcTextLine tl = &b->lines[pos[i].line];

    if ( pos[i].cell < tl->size && tl->text[pos[i].cell].flags.link )
      return true;
  }

  return false;
}

/* The target of a match: `template` with \0 .. \9 replaced by what the
 * registers matched and \\ by a backslash, or the match itself if there
 * is no template.  NULL if it is too long to be a link.
 */

static uchar_t *
rlc_autolink_target(Regex re, const uchar_t *text, Any template)
{ uchar_t buf[ANSI_MAX_LINK];
  size_t o = 0;
  size_t so, eo;

#define ADD(c) do { if ( o+1 >= ANSI_MAX_LINK ) return NULL; \
		    buf[o++] = (c); } while(0)

  if ( isDefault(template) )
  { regex_register(re, 0, &so, &eo);
    for(size_t i=so; i<eo; i++)
      ADD(text[i]);
  } else
  { PceString s = &((CharArray)template)->data;

    for(size_t i=0; i<s->s_size; i++)
    { int c = str_fetch(s, i);

      if ( c == '\\' && i+1 < s->s_size )
      { int c2 = str_fetch(s, i+1);

	if ( c2 >= '0' && c2 <= '9' )
	{ if ( regex_register(re, c2-'0', &so, &eo) )
	  { for(size_t j=so; j<eo; j++)
	      ADD(text[j]);
	  }
	  i++;
	  continue;
	} else if ( c2 == '\\' )
	{ i++;
	}
      }
      ADD(c);
    }
  }
#undef ADD

  buf[o] = 0;
  uchar_t *url = rlc_malloc((o+1)*sizeof(*url));
  memcpy(url, buf, (o+1)*sizeof(*url));
  return url;
}

/* Link characters `from` .. `to` of the text, an href per line they
 * cover.
 */

static void
rlc_autolink_add(RlcData b, const rlc_pos *pos, size_t from, size_t to,
		 const uchar_t *url)
{ for(size_t i=from; i<to; )
  { int line  = pos[i].line;
    int first = pos[i].cell;
    int last  = first;

    while( i < to && pos[i].line == line )
    { last = pos[i].cell + 1;
      i++;
    }
    RlcTextLine tl = &b->lines[line];
    last = rlc_snap_end(tl, last);	/* combining marks, wide chars */

    for(int c=first; c<last; c++)
      tl->text[c].flags.link = 1;
    rlc_add_link(tl, url, first, last-first, true);
    tl->changed |= CHG_CHANGED;
  }
}

static void
rlc_autolink_scan(RlcData b, int head, int tail)
{ TerminalImage ti = b->object;
  size_t len;
  rlc_pos *pos;
  uchar_t *text = rlc_text_between(b, head, tail, &len, &pos);
  Cell cell;

  if ( !text )
    return;

  for_cell(cell, ti->auto_links)
  { Any template = DEFAULT;
    Regex re = cell->value;

    if ( instanceOfObject(re, ClassTuple) )
    { template = ((Tuple)re)->second;
      re = ((Tuple)re)->first;
    }

    size_t here = 0;
    while( here < len && search_ucs_regex(re, text, len, here) )
    { size_t so, eo;

      regex_register(re, 0, &so, &eo);
      if ( eo == so )			/* empty match: try the next char */
      { here = so+1;
	continue;
      }
      here = eo;

      if ( !rlc_autolink_taken(b, pos, len, so, eo) )
      { uchar_t *url = rlc_autolink_target(re, text, template);

	if ( url )
	{ rlc_autolink_add(b, pos, so, eo, url);
	  rlc_free(url);
	}
      }
    }
  }

  rlc_free(text);
  rlc_free(pos);
}

/* Bring the auto links of the logical line that starts at `head` up to
 * date.  Returns false if it is too long to look at, and leaves it to
 * the caller to strip the lines of it that it shows.
 */

static bool
rlc_autolink_line(RlcData b, int head, int caret_head)
{ int tail = head;
  int count = 1;

  while( tail != b->last && b->lines[tail].softreturn )
  { if ( ++count > AUTOLINK_MAX_LINES )
      return false;
    tail = NextLine(b, tail);
  }

  if ( head == caret_head || rlc_alt_screen(b) )
  { rlc_autolink_strip(b, head, tail);
    return true;
  }

  uint32_t h = rlc_autolink_hash(b, head, tail);
  for(int line=head; ; line = NextLine(b, line))
  { if ( b->lines[line].autolink_hash != h )
      break;
    if ( line == tail )
      return true;			/* links are up to date */
  }

  rlc_autolink_strip(b, head, tail);
  rlc_autolink_scan(b, head, tail);
  for(int line=head; ; line = NextLine(b, line))
  { b->lines[line].autolink_hash = h;
    if ( line == tail )
      break;
  }

  return true;
}

static void
rlc_autolink_page(RlcData b)
{ TerminalImage ti = b->object;

  if ( !ti || isNil(ti->auto_links) || emptyChain(ti->auto_links) )
    return;

  int caret_head = rlc_logical_start(b, b->caret_y);
  int line = b->window_start;
  int prev = -1;
  bool oversized = false;

  for(int row=0; row < b->window_size; row++)
  { if ( prev < 0 ||
	 !(b->lines[prev].softreturn && NextLine(b, prev) == line) )
      oversized = !rlc_autolink_line(b, rlc_logical_start(b, line),
				     caret_head);
    if ( oversized )
      rlc_autolink_strip(b, line, line);

    if ( line == b->last )
      break;
    prev = line;
    line = rlc_view_next(b, line);
  }
}

/* Forget all auto links, as the patterns changed.  Lines off the page
 * would be put right when they come into view, but the saved screen
 * comes back with the links it had.
 */

static void
rlc_autolink_reset(RlcData b)
{ for(int line=b->first; ; line = NextLine(b, line))
  { rlc_autolink_strip_line(b, &b->lines[line]);
    if ( line == b->last )
      break;
  }
  for(int i=0; i<b->saved.height; i++)
    rlc_autolink_strip_line(b, &b->saved.lines[i]);
}

static ssize_t
ucs_find(RlcData b, const uchar_t *text, size_t len, ssize_t here,
	 PceString s, ssize_t times, char az, bool exact_case, bool word)
{ ssize_t where = -1;
  int step = times < 0 ? -1 : 1;

  if ( times == 0 )
    return here;

  for( ; times != 0; times -= step )
  { bool hit = false;

    for( ; here >= 0 && (size_t)here <= len; here += step )
    { if ( ucs_match(b, text, len, here, s, exact_case, word) )
      { where = here;
	hit = true;
	break;
      }
    }
    if ( !hit )
      return -1;
    here += step;			/* else the repeat finds this again */
  }

  return az == 'a' ? where : where + (ssize_t)s->s_size;
}

		 /*******************************
		 *           REPAINT		*
		 *******************************/

static bool
rlc_caret_xy(RlcData b, int *x, int *y)
{ int line = rlc_view_count(b, b->window_start, b->caret_y);

  if ( line < b->window_size )
  { *y = line * b->ch;
    /* The cursor position must agree with the cell model used by
     * click-translation, selection, and ANSI caret commands — all of
     * which treat `caret_x` as a cell index and the visible column as
     * the sum of tc_display_width() over cells [0, caret_x).  Using
     * Pango's str_advance_utf8() here instead (for proportional fonts)
     * would land the cursor at the pixel Pango happens to advance to,
     * which for wide emoji with font-fallback can disagree with our
     * 2-column logical width, making the caret drift one or more
     * columns away from where the next character would be inserted. */
    RlcTextLine tl = &b->lines[b->caret_y];
    int cols = 0;
    int lim = b->caret_x < tl->size ? b->caret_x : tl->size;
    for(int i=0; i<lim; i++)
      cols += tc_display_width(&tl->text[i]);
    if ( b->caret_x > tl->size )
      cols += b->caret_x - tl->size;	/* virtual cells past end */
    *x = (cols + 1) * b->cw;
    return true;
  }

  return false;
}

/* The area of the caret, relative to the terminal.  The caret is
 * drawn using the style of class text_cursor.
 */

static Name
rlc_caret_style(RlcData b)
{ return text_caret_style(b->object->font);
}

static void
rlc_caret_area(RlcData b, Name style,
	       double *ax, double *ay, double *aw, double *ah)
{ text_caret_area(style, b->object->font,
		  b->caret_px, b->caret_py, b->cw, b->ch, b->cb,
		  ax, ay, aw, ah);
}

static void
rlc_draw_caret(RlcData b, int x, int y)
{ if ( b->caret_is_shown && !b->hide_caret &&
       !(b->has_focus && caret_blink_hidden((Graphical)b->object)) )
  { Name style = rlc_caret_style(b);
    double ax, ay, aw, ah;

    rlc_caret_area(b, style, &ax, &ay, &aw, &ah);
    DEBUG(NAME_caret, Cprintf("Drawing caret at %.1f,%.1f\n", ax, ay));
    draw_text_caret(style, x+ax, y+ay, aw, ah, b->has_focus,
		    text_caret_colour(b->has_focus));
  }
}


/* change the image area where the caret is.  The margin covers
 * anti-aliasing.
 */
static void
changed_caret(RlcData b)
{ if (  b->caret_is_shown )
  { double ax, ay, aw, ah;

    rlc_caret_area(b, rlc_caret_style(b), &ax, &ay, &aw, &ah);
    changedImageGraphical(b->object,
			  toNum(ax-1), toNum(ay-1), toNum(aw+2), toNum(ah+2));
  }
}

/* Redraw the caret for blinking
 */
static void
blink_changed_caret(Graphical gr)
{ changed_caret(((TerminalImage)gr)->data);
}

static void
rlc_place_caret(RlcData b)
{ int x, y;

  if ( rlc_caret_xy(b, &x, &y) )
  { DEBUG(NAME_caret, Cprintf("Caret at %d,%d\n", x, y));
    if ( b->caret_is_shown && b->caret_px == x && b->caret_py == y )
    { return;
    } else if ( b->caret_is_shown )
    { changed_caret(b);
    }
    b->caret_is_shown = true;
    b->caret_px = x;
    b->caret_py = y;
    if ( b->has_focus )
      caret_blink_reset((Graphical)b->object);
    changed_caret(b);
  } else if ( b->caret_is_shown )
  { changed_caret(b);
    b->caret_is_shown = false;
  }
}


static void
rlc_update_scrollbar(RlcData b)
{ TerminalImage ti = b->object;
  if ( notNil(ti->scroll_bar) )
    requestComputeGraphical(ti->scroll_bar, DEFAULT);
}

static void
rlc_scroll_bubble(RlcData b, int *length, int *start, int *view)
{ if ( rlc_alt_screen(b) )		/* no scrollback: fill the bar */
  { *length = *view = b->window_size;
    *start  = 0;
    return;
  }

  int nsb_lines = rlc_view_count(b, b->first, b->last);
  int nsb_start = rlc_view_count(b, b->first, b->window_start);
  int nsb_view  = rlc_view_count(b, b->window_start, b->last);
  if ( nsb_view > b->window_size )
    nsb_view = b->window_size;
  if ( rlc_scroll_past_end(b) )		/* room for the last line at */
  { nsb_lines += b->window_size-1;	/* the top */
    nsb_view = b->window_size;
  }

  *length = nsb_lines;
  *start  = nsb_start;
  *view   = nsb_view;
}

static void
rlc_scroll_lines(RlcData b, int lines)
{ if ( lines == 0 )
    return;

  rlc_set_view(b, rlc_clamp_window_start(b,
		    rlc_view_add(b, b->window_start, lines)));

  b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
  rlc_request_redraw(b);
}

/** Paint a same-flags run, splitting on every grapheme-cluster boundary
 *  that involves zero-width followers (combining marks or wide-char
 *  right-half placeholders) so each such cluster is drawn in its own
 *  Pango call at a column-grid x0.  Plain narrow base characters are
 *  batched into a single call as long as the run is uninterrupted.
 *
 *  Two reasons for the per-cluster split:
 *
 *  1. Wide glyphs.  Pango's natural advance for an emoji tends to exceed
 *     2*cw by a pixel or two; handing it a long "😀😀😀…" span as one
 *     call lets each emoji nudge the baseline rightward, so the text
 *     drifts past the column-grid cursor.
 *
 *  2. Complex-script clusters (Thai, Hangul, NFD).  Pango applies
 *     contextual shaping inside a single layout, so the per-glyph
 *     positions inside a Thai run depend on the run's neighbours.  When
 *     the line is split into three chunks at a selection boundary
 *     (rlc_redraw paints before-sel / sel / after-sel separately) the
 *     two sides reshape independently and the visible glyph positions
 *     no longer match what the unselected line drew.  Visible as the
 *     "drift" reported when extending a selection over Thai สวัสดี.
 *
 *  Drawing each cluster on its own at a column-grid x0 makes each
 *  cluster's shaping local — so split-at-selection produces the same
 *  per-cluster Pango calls as no-selection, and the column grid stays
 *  authoritative.
 *
 *  `cells` is the array of text_char cells for the run; `utf8`/`ulen` is
 *  the matching UTF-8 span (with wide-char placeholders already skipped).
 *  `x0` is the left edge; the run is expected to span
 *  chars_columns(cells, n) * cw pixels.  Underline is re-applied per
 *  cluster so it still joins visually.
 */
/* The Block Elements, U+2580..U+259F, drawn as rectangles of the cell
 * rather than as glyphs of the font.
 *
 * A font lays its glyphs out in its own em box, which is not the cell:
 * the box is placed by the baseline and is shorter than the line height
 * a terminal gives a row.  A full block then leaves a strip of the cell
 * background above it, a quadrant sits below the top of its cell, and
 * what the client drew as one solid shape comes out of the screen in
 * stripes -- visible wherever the client also set a background colour,
 * and as a gap between the rows of a picture built out of quadrants.
 * Every terminal draws these itself for that reason.
 *
 * block_element_rects() answers the rectangles of `code' in eighths of
 * the cell, 0 if it is not one we draw.  The three shades (U+2591..93)
 * are left to the font: they are a texture rather than a shape, and a
 * rectangle is not what they are made of.
 */

static int
block_element_rects(int code, cell_rect *r)
{ switch(code)
  { case 0x2580:			/* upper half */
      r[0] = (cell_rect){0, 0, 8, 4};
      return 1;
    case 0x2581: case 0x2582: case 0x2583: case 0x2584: /* lower n/8, */
    case 0x2585: case 0x2586: case 0x2587: case 0x2588: /* full block */
    { int n = code - 0x2580;
      r[0] = (cell_rect){0, 8-n, 8, n};
      return 1;
    }
    case 0x2589: case 0x258a: case 0x258b: case 0x258c: /* left n/8 */
    case 0x258d: case 0x258e: case 0x258f:
    { int n = 0x2590 - code;
      r[0] = (cell_rect){0, 0, n, 8};
      return 1;
    }
    case 0x2590:			/* right half */
      r[0] = (cell_rect){4, 0, 4, 8};
      return 1;
    case 0x2594:			/* upper one eighth */
      r[0] = (cell_rect){0, 0, 8, 1};
      return 1;
    case 0x2595:			/* right one eighth */
      r[0] = (cell_rect){7, 0, 1, 8};
      return 1;
    case 0x2596: case 0x2597: case 0x2598: case 0x2599: /* the quadrants */
    case 0x259a: case 0x259b: case 0x259c: case 0x259d:
    case 0x259e: case 0x259f:
    { /* Which quadrants each of them lights, as upper-left,
       * upper-right, lower-left, lower-right.
       */
      static const unsigned char quadrants[] =
      { 0x4, 0x8, 0x1, 0xd, 0x9, 0x7, 0xb, 0x2, 0x6, 0xe };
      int bits = quadrants[code - 0x2596];
      int n = 0;

      for(int q=0; q<4; q++)
      { if ( bits & (1<<q) )
	  r[n++] = (cell_rect){ (q&1) ? 4 : 0, (q&2) ? 4 : 0, 4, 4 };
      }
      return n;
    }
  }

  return 0;
}

/* Round to the pixel the cell edge nearest `v'.  Both sides of a shared
 * edge round the same way, so neither a seam nor an overlap can appear
 * between two of these rectangles or between one and the cell next to
 * it.
 */

static int
round_edge(double v)
{ return (int)(v < 0.0 ? v - 0.5 : v + 0.5);
}

static void
paint_block_element(const cell_rect *r, int n,
		    int x, int y, int w, int h)
{ for(int i=0; i<n; i++)
  { int x0 = round_edge(x + (double)r[i].x           * w / 8.0);
    int x1 = round_edge(x + (double)(r[i].x+r[i].w)  * w / 8.0);
    int y0 = round_edge(y + (double)r[i].y           * h / 8.0);
    int y1 = round_edge(y + (double)(r[i].y+r[i].h)  * h / 8.0);

    r_fill(x0, y0, x1-x0, y1-y0, NAME_foreground);
  }
}

static void
paint_chunks(const text_char *cells, int n,
	     const char *utf8, int ulen,
	     int x0, int ty, int ctop, int ch, int cw, FontObj font,
	     int underline, Name underline_texture,
	     int strike, Name strike_texture)
{ const text_char *c = cells;
  const char *u = utf8;
  int i = 0;

  while (i < n)
  { int chunk_i = i;
    const char *chunk_u = u;

    /* Consume one grapheme cluster: base cell at i, plus any width-0
     * followers (wide-char right-half placeholder with code 0,
     * combining marks with width 0 and code != 0, variation selectors). */
    if (c[i].code != 0)
    { int chr;
      u = utf8_get_char((char *)u, &chr);
    }
    i++;
    while (i < n && c[i].flags.width == 0)
    { if (c[i].code != 0)
      { int chr;
	u = utf8_get_char((char *)u, &chr);
      }
      i++;
    }

    /* Fast path: if the cluster was a single ASCII base with no
     * followers, batch subsequent ASCII bases into the same chunk so
     * plain English text stays one Pango call.  ASCII has no contextual
     * shaping, so a batched run lays out at the column grid regardless
     * of context.  Anything beyond ASCII (e.g., Thai, Hangul, Arabic)
     * needs per-cluster painting because the system fixed-width font
     * usually has no glyphs for those scripts and Pango falls back to a
     * proportional font; a multi-char Pango call there has natural
     * advance < n*cw, and each chunk reshape (e.g., on selection)
     * would shift the after-cluster glyphs by a different amount than
     * the unselected line did. */
    if (i - chunk_i == 1 && c[chunk_i].flags.width == 1 && c[chunk_i].code < 128)
    { while (i < n &&
	     c[i].flags.width == 1 &&
	     c[i].code < 128 &&
	     !(i+1 < n && c[i+1].flags.width == 0 && c[i+1].code != 0))
      { if (c[i].code != 0)
	{ int chr;
	  u = utf8_get_char((char *)u, &chr);
	}
	i++;
      }
    }

    int chunk_ulen = (int)(u - chunk_u);
    int chunk_cols = chars_columns(c + chunk_i, i - chunk_i);
    int chunk_w    = chunk_cols * cw;

    cell_rect rects[MAX_CELL_RECTS];
    int nrects;

    if ( i - chunk_i == 1 &&
	 (nrects=block_element_rects(c[chunk_i].code, rects)) > 0 )
    { paint_block_element(rects, nrects, x0, ctop, chunk_w, ch);
    } else
    { /* A font may draw a glyph wider than the columns Unicode gives
	 it: on macOS U+23BF and friends resolve to a symbol face that
	 draws them at ~1.6 cells, and a character the font has no glyph
	 for comes back as a "missing glyph" box that is wider still.  The
	 grid may not grow to accommodate that -- it is shared with the
	 client, which cannot see our font; see terminal_char_cells().
	 Condense the glyph into its own cells instead, which keeps all of
	 it, where clipping would cut the right off a great many symbols.
	 c_width() is the font's cached per-code-point advance, so the
	 measurement costs nothing after the first time we see the
	 character.  ASCII is excluded up front: it is the common case and
	 always fits.  So is everything above the BMP: the width cache does
	 not hold those, so asking would mean a Pango round-trip on every
	 repaint, and what is up there is emoji, which the font draws at
	 the two cells they are classified as. */
      double xscale = 1.0;

      if ( c[chunk_i].code >= 0x80 && c[chunk_i].code <= 0xFFFF )
      { double aw = c_width(c[chunk_i].code, font);

	if ( aw > chunk_w )
	  xscale = (double)chunk_w / aw;
      }

      s_print_utf8_scaled(chunk_u, chunk_ulen, x0, ty, font, xscale);
    }
    if (underline)
      r_underline(font, x0, ty, chunk_w, DEFAULT, underline_texture);
    if (strike)
      r_strikethrough(font, x0, ty, chunk_w, DEFAULT, strike_texture);

    x0 += chunk_w;
  }
  (void)utf8; (void)ulen;
}

		 /*******************************
		 *     TERMINAL COLOR PALETTE	*
		 *******************************/

/* The palette is a per-buffer dynamic array of COLORRGBA values.  Indices
 * 0..15 (PAL_ANSI_RESERVED) are reserved: those cells live in the
 * user-settable ti->ansi_colours Vector — slots in palette[] for those
 * indices are unused, but counted in palette_size so the allocator never
 * hands them out for truecolor.  Indices >= 16 hold interned 256-color
 * cube/grayscale entries and SGR 38;2/48;2 truecolor entries.
 *
 * Lookup is by COLORRGBA via an open-addressed hashtable so SGR runs that
 * repeatedly select the same color don't grow the palette.  Once the
 * palette fills (PAL_LIMIT entries), new requests fall back to the
 * nearest existing color by Euclidean distance in RGB space.
 */

struct pal_hash
{ uint32_t  cap;			/* power of 2, > 0 */
  uint32_t  mask;			/* cap - 1 */
  uint16_t *slots;			/* index+1 stored; 0 = empty */
};

#define PAL_INITIAL_ALLOC 64		/* covers ANSI 0..15 + first 48 */
#define PAL_HASH_INITIAL  64

static uint32_t
pal_hash_mix(COLORRGBA c)
{ uint32_t h = (uint32_t)c;
  h ^= h >> 16;
  h *= 0x7feb352dU;
  h ^= h >> 15;
  h *= 0x846ca68bU;
  h ^= h >> 16;
  return h;
}

static void
palette_hash_grow(struct pal_hash *h, const COLORRGBA *pal)
{ uint32_t new_cap = h->cap ? h->cap * 2 : PAL_HASH_INITIAL;
  uint16_t *old = h->slots;
  uint32_t  old_cap = h->cap;

  h->slots = rlc_malloc(new_cap * sizeof(*h->slots));
  memset(h->slots, 0, new_cap * sizeof(*h->slots));
  h->cap   = new_cap;
  h->mask  = new_cap - 1;
  if ( old )
  { for(uint32_t i=0; i<old_cap; i++)
    { uint16_t enc = old[i];
      if ( !enc )
	continue;
      uint32_t idx = enc - 1;
      uint32_t p = pal_hash_mix(pal[idx]) & h->mask;
      while ( h->slots[p] )
	p = (p + 1) & h->mask;
      h->slots[p] = enc;
    }
    rlc_free(old);
  }
}

/* Look up an RGB value in the palette.  Returns the index if present,
 * else (uint32_t)-1.  Does not allocate.
 */
static uint32_t
palette_hash_lookup(const struct pal_hash *h, const COLORRGBA *pal, COLORRGBA c)
{ if ( h->cap == 0 )
    return (uint32_t)-1;
  uint32_t p = pal_hash_mix(c) & h->mask;
  for(;;)
  { uint16_t enc = h->slots[p];
    if ( !enc )
      return (uint32_t)-1;
    if ( pal[enc - 1] == c )
      return enc - 1;
    p = (p + 1) & h->mask;
  }
}

static void
palette_init(RlcData b)
{ b->palette       = rlc_malloc(PAL_INITIAL_ALLOC * sizeof(*b->palette));
  b->palette_obj   = rlc_malloc(PAL_INITIAL_ALLOC * sizeof(*b->palette_obj));
  memset(b->palette_obj, 0, PAL_INITIAL_ALLOC * sizeof(*b->palette_obj));
  b->palette_alloc = PAL_INITIAL_ALLOC;
  b->palette_size  = PAL_ANSI_RESERVED;	/* reserve 0..15 for ANSI */
  b->palette_hash  = rlc_malloc(sizeof(*b->palette_hash));
  memset(b->palette_hash, 0, sizeof(*b->palette_hash));
  /* Slots 0..15 are sentinel placeholders; nothing to write yet. */
}

/* Own and let go of a Colour of the palette.
 *
 * ->lock_object would do, were F_LOCKED a count.  It is a flag, and
 * ws_pixel_to_colour() interns: every terminal that resolves an RGBA
 * value gets the same Colour, so the first of them to let go took the
 * protection of all the others with it.  Deleting a second Epilog
 * window left the first painting with a freed Colour.  A reference
 * counts.  Taking the Colour off the answer stack is what
 * ->lock_object did on our behalf; without it the Colour is freed when
 * the goal that painted it ends.
 */

static void
palette_own_colour(Colour c)
{ deleteAnswerObject(c);
  addRefObj(c);
}

static void
palette_disown_colour(Colour c)
{ delRefObj(c);
  freeableObj(c);
}

static void
palette_destroy(RlcData b)
{ if ( b->palette_obj )
  { for(uint32_t i = PAL_ANSI_RESERVED; i < b->palette_size; i++)
    { if ( b->palette_obj[i] )
	palette_disown_colour(b->palette_obj[i]);
    }
    rlc_free(b->palette_obj);
    b->palette_obj = NULL;
  }
  if ( b->palette )
  { rlc_free(b->palette);
    b->palette = NULL;
  }
  if ( b->palette_hash )
  { if ( b->palette_hash->slots )
      rlc_free(b->palette_hash->slots);
    rlc_free(b->palette_hash);
    b->palette_hash = NULL;
  }
  b->palette_alloc = b->palette_size = 0;
}

/* Insert `c` at a fresh slot.  Caller has already verified !lookup.
 * Returns the new index, or (uint32_t)-1 if the palette is full and
 * cannot grow further.
 */
static uint32_t
palette_append(RlcData b, COLORRGBA c)
{ if ( b->palette_size >= PAL_LIMIT )
    return (uint32_t)-1;
  if ( b->palette_size >= b->palette_alloc )
  { uint32_t new_alloc = b->palette_alloc * 2;
    if ( new_alloc > PAL_LIMIT )
      new_alloc = PAL_LIMIT;
    b->palette = rlc_realloc(b->palette, new_alloc * sizeof(*b->palette));
    b->palette_obj = rlc_realloc(b->palette_obj,
				 new_alloc * sizeof(*b->palette_obj));
    memset(b->palette_obj + b->palette_alloc, 0,
	   (new_alloc - b->palette_alloc) * sizeof(*b->palette_obj));
    b->palette_alloc = new_alloc;
  }
  if ( !b->palette_hash || b->palette_hash->cap == 0 ||
       b->palette_size * 2 >= b->palette_hash->cap )
    palette_hash_grow(b->palette_hash, b->palette);

  uint32_t idx = b->palette_size++;
  b->palette[idx] = c;
  uint32_t p = pal_hash_mix(c) & b->palette_hash->mask;
  while ( b->palette_hash->slots[p] )
    p = (p + 1) & b->palette_hash->mask;
  b->palette_hash->slots[p] = (uint16_t)(idx + 1);
  return idx;
}

/* Find the nearest existing palette entry to (r,g,b) by RGB Euclidean
 * distance.  Used as fallback once the palette is full.  Slots 0..15
 * (ANSI) are excluded because their COLORRGBA isn't stored in
 * b->palette[]; the fallback only weighs interned colors.
 */
static uint32_t
palette_nearest(const RlcData b, int r, int g, int b_)
{ uint32_t best = PAL_ANSI_RESERVED;	/* falls back to first interned slot */
  long best_d = -1;
  for(uint32_t i = PAL_ANSI_RESERVED; i < b->palette_size; i++)
  { COLORRGBA c = b->palette[i];
    long dr = (long)((c >> 16) & 0xff) - r;
    long dg = (long)((c >>  8) & 0xff) - g;
    long db = (long)( c        & 0xff) - b_;
    long d  = dr*dr + dg*dg + db*db;
    if ( best_d < 0 || d < best_d )
    { best_d = d;
      best = i;
    }
  }
  return best;
}

/* Intern an opaque RGB color in the palette and return its index.  Full
 * palette: nearest-fallback (log once at DEBUG).
 */
static uint32_t
palette_intern_rgb(RlcData b, int r, int g, int b_)
{ COLORRGBA rgba = RGBA(r, g, b_, 0xff);
  uint32_t idx = palette_hash_lookup(b->palette_hash, b->palette, rgba);
  if ( idx != (uint32_t)-1 )
    return idx;
  idx = palette_append(b, rgba);
  if ( idx != (uint32_t)-1 )
    return idx;
  if ( !b->palette_full )
  { b->palette_full = true;
    DEBUG(NAME_term, Cprintf("Terminal palette full at %u entries; "
			     "falling back to nearest color\n",
			     b->palette_size));
  }
  return palette_nearest(b, r, g, b_);
}

/* Map an xterm 256-color number to a palette index.  0..15 alias the
 * ANSI palette; 16..231 are the 6x6x6 RGB cube; 232..255 the 24-step
 * grayscale ramp.  Cube and grayscale entries are interned on first
 * use, so a session that only uses a handful gets a small palette.
 */
static uint32_t
palette_for_xterm256(RlcData b, int n)
{ if ( n < 0 || n > 255 )
    return PAL_DEFAULT;
  if ( n < 16 )
    return (uint32_t)n;
  if ( n < 232 )			/* 6x6x6 cube */
  { static const int levels[6] = { 0, 95, 135, 175, 215, 255 };
    int x = n - 16;
    int r = levels[(x / 36) % 6];
    int g = levels[(x /  6) % 6];
    int bl = levels[ x       % 6];
    return palette_intern_rgb(b, r, g, bl);
  }
  /* grayscale ramp: 8, 18, 28, ..., 238 */
  int v = 8 + (n - 232) * 10;
  return palette_intern_rgb(b, v, v, v);
}

/* Resolve a palette index to an xpce Colour object.  PAL_DEFAULT yields
 * NULL — callers fall back to the terminal/style default.  Slots 0..15
 * read from ti->ansi_colours so theme changes take effect immediately;
 * higher slots come from the interned COLORRGBA palette, with each
 * Colour created lazily and referenced so it survives between paints
 * (RevColourTable holds Colours with refer=none).  See
 * palette_own_colour().
 */
static Colour
palette_colour(RlcData b, unsigned idx)
{ if ( idx >= PAL_DEFAULT )
    return NULL;
  if ( idx < PAL_ANSI_RESERVED )
  { TerminalImage ti = b->object;
    if ( ti->ansi_colours )
      return getElementVector(ti->ansi_colours, toInt(idx+1));
    return NULL;
  }
  if ( idx >= b->palette_size )		/* defensive: shouldn't happen */
    return NULL;
  if ( !b->palette_obj[idx] )
  { Colour c = ws_pixel_to_colour(b->palette[idx]);
    if ( c )
      palette_own_colour(c);
    b->palette_obj[idx] = c;
  }
  return b->palette_obj[idx];
}

/* Resolved render parameters for a same-flags run of cells.  Encodes
 * what to actually paint: NULL fg/bg mean "inherit the surrounding
 * default".  The result already reflects any link_style overlay so the
 * paint loop doesn't have to special-case hyperlinks.
 */
typedef struct
{ Colour fg;
  Colour bg;
  Name   underline_texture;		/* NAME_none, NAME_dotted, ... */
  Name   strike_texture;
  bool   underline;
  bool   strike;
  bool   bold;
  bool   italic;
} effective_style;

static effective_style
effective_style_for(RlcData b, text_flags flags, bool armed)
{ TerminalImage ti = b->object;
  effective_style es =
    { .fg                = palette_colour(b, flags.fg),
      .bg                = palette_colour(b, flags.bg),
      .underline         = flags.underline,
      .underline_texture = NAME_none,
      .strike            = flags.strike,
      .strike_texture    = NAME_none,
      .bold              = flags.bold,
      .italic            = flags.italic
    };

  /* Link overlay: only slots that the user explicitly set (neither nil
   * nor @default) replace the cell's own values.  An application can
   * still embed colored, bold, or unstyled links by leaving link_style
   * slots at @default — the cell's flags win where the style is silent.
   * The colours of the resting link_style only apply if the client did
   * not colour the label itself: a client that colours its links (`rg`
   * does) knows better what its output means than we do, and the
   * underline marks the link anyway.  The hover (armed) variant does
   * replace them: that is transient feedback which must be visible on a
   * coloured link as well.  It overrides link_style on a per-link basis;
   * cells outside the hovered href keep using the resting link_style.
   *
   * Style->underline historically was "Bool or Colour" (we ignore the
   * Colour shade for now since the line is drawn in the current fg).
   * We additionally accept a texture Name from the line-texture
   * vocabulary (solid, dotted, dashed, dashdot, dashdotted, longdash).
   */
  if ( flags.link )
  { bool hover = (armed &&
		  notNil(ti->link_armed_style) &&
		  !isDefault(ti->link_armed_style));
    Style ls = hover ? ti->link_armed_style : ti->link_style;
    if ( notNil(ls) && !isDefault(ls) )
    { if ( (hover || flags.fg == PAL_DEFAULT) &&
	   notDefault(ls->colour) && notNil(ls->colour) )
	es.fg = ls->colour;
      if ( (hover || flags.bg == PAL_DEFAULT) &&
	   notDefault(ls->background) && notNil(ls->background) )
	es.bg = ls->background;
      Any uls = ls->underline;
      if ( notDefault(uls) && notNil(uls) && uls != OFF )
      { es.underline = true;
	if ( instanceOfObject(uls, ClassName) )
	  es.underline_texture = uls;
      }
      Any sts = ls->strikethrough;
      if ( notDefault(sts) && notNil(sts) && sts != OFF )
      { es.strike = true;
	if ( instanceOfObject(sts, ClassName) )
	  es.strike_texture = sts;
      }
      if ( ls->attributes & TXT_BOLDEN )
	es.bold = true;
      if ( ls->attributes & TXT_ITALIC )
	es.italic = true;
    }
  }
  return es;
}

/* The font a run is painted in.  <-font, <-bold_font, <-italic_font and
 * <-bold_italic_font are a 2x2 over bold and italic, but any of the
 * three variants may be @nil -- the client never named it, or it was
 * dropped for having the wrong pitch.  Fall back through the variants
 * that are left rather than losing the attribute entirely: bold italic
 * shown as italic still says more than bold italic shown as neither.
 */

static FontObj
variant_font_for(TerminalImage ti, const effective_style *es)
{ if ( es->bold && es->italic && notNil(ti->bold_italic_font) )
    return ti->bold_italic_font;
  if ( es->italic && notNil(ti->italic_font) )
    return ti->italic_font;
  if ( es->bold && notNil(ti->bold_font) )
    return ti->bold_font;

  return ti->font;
}


/** Draw a line of the terminal
 */

/** Draw the visual columns [from, to) of a line.  `overlay' is a style
 *  to paint the whole span in -- the selection, the hit of a search or
 *  one of its other matches -- or NULL to draw each cell as its own
 *  flags and any hyperlink under it say.
 */

static void
rlc_paint_text(RlcData b,
	       RlcTextLine tl, int from, int to,
	       int ty, int *cx, Style overlay)
{ TerminalImage ti = b->object;
  text_char *chars, *s;
  text_char buf[MAXLINE];
  char text[MAXLINE*4];		/* UTF-8 */
  int i;

  if ( to <= from )
    return;

  /* `from`/`to` are VISUAL-COLUMN indices (b->width, sel_{start,end}_char
   * are all visual columns).  tl->text[] is a cell array where combining
   * marks and wide-char right-half placeholders take their own slots —
   * for NFD content a single visual column can span several cells.  Convert
   * the visual-column range to a cell range before indexing into tl->text. */
  int cell_from = rlc_vcol_to_cell(tl, from);
  int cell_to   = rlc_vcol_to_cell(tl, to);
  int len = cell_to - cell_from;

  if ( tl->text && cell_to <= tl->size )
  { chars = &tl->text[cell_from];
  } else
  { text_char *o;
    int copy;

    o = chars = buf;
    copy = (tl->text && cell_from < tl->size) ? tl->size - cell_from : 0;
    if ( copy > len )
      copy = len;
    if ( copy > 0 )
    { s = &tl->text[cell_from];
      for(i=0; i<copy; i++)
	*o++ = *s++;
    } else
    { i = 0;
    }
    text_flags pad = rlc_eol_flags(tl);	/* background colour erase */
    for(; i<len; i++, o++)
    { o->code  = ' ';
      o->flags = pad;
      o->flags.width = 1;
    }
  }

  /* Build UTF-8 string, skipping zero-code wide-char right-half placeholders.
     Combining characters (width=0, code!=0) are included normally — Pango
     will render them attached to their base character. */
  char *t;
  for(t=text, s=chars, i=0; i < len; i++, s++)
  { if ( s->code != 0 )
      t = utf8_put_char(t, s->code);
  }
  *t = 0;

  /* If the hovered href lives on this line, compute its range within the
   * `chars` window (cell indices, half-open).  Otherwise leave the range
   * empty so every cell renders unarmed.  Walking tl->links is O(links)
   * per visible line; trivial. */
  int armed_from = 0, armed_to = 0;
  if ( b->armed_href && tl->text )
  { for(href *hr = tl->links; hr; hr = hr->next)
    { if ( rlc_href_armed(b, (int)(tl - b->lines), hr) )
      { int f = hr->start - cell_from;
	int e = f + hr->length;
	if ( f < 0   ) f = 0;
	if ( e > len ) e = len;
	if ( e > f )
	{ armed_from = f;
	  armed_to   = e;
	}
	break;
      }
    }
  }

  if ( overlay )				/* TBD: Cache */
  { Any ofg = r_colour(overlay->colour);
    Any obg = r_background(overlay->background);
    int x0 = *cx;
    *cx += chars_columns(chars, len) * b->cw;
    r_clear(x0, ty-b->cb, *cx-x0, b->ch);
    paint_chunks(chars, len, text, (int)(t-text), x0, ty,
		 ty-b->cb, b->ch, b->cw, ti->font,
                 0, NAME_none, 0, NAME_none);
    r_colour(ofg);
    r_background(obg);
  } else
  { int start, segment, ulen;

    for(start=0, s=chars, t=text;
	start<len;
	start+=segment, s+=segment, t+=ulen)
    { text_flags flags = s->flags;
      int left = len-start;
      bool armed0 = (start >= armed_from && start < armed_to);

      /* Count characters in this same-flags + same-armed segment and build
	 its UTF-8 span.  Wide-char placeholders (code==0) inherit the
	 preceding cell's flags and are skipped in the UTF-8 output.  We
	 walk both the char array (segment) and the UTF-8 bytes (ut)
	 together.  Armed status flips at the href's edge, splitting an
	 otherwise-uniform link run when only part of it is hovered. */
      char *ut = t;
      for(segment=0; segment<left; segment++)
      { const text_char *cell = &s[segment];
	/* Followers (width-0 combining marks, code-0 wide-char placeholders)
	   inherit the preceding base's flags and armed status; keep them in
	   the current segment so a wide glyph and its placeholder share one
	   r_clear + paint_chunks call — otherwise the placeholder's r_clear
	   wipes the right half of the just-painted glyph. */
	if ( cell->flags.width != 0 && cell->code != 0 )
	{ if ( cell->flags.raw != flags.raw )
	    break;
	  bool cell_armed = (start + segment >= armed_from &&
			     start + segment <  armed_to);
	  if ( cell_armed != armed0 )
	    break;
	}
	if ( cell->code != 0 )
	{ int chr;
	  ut = utf8_get_char(ut, &chr);
	}
      }
      ulen = ut-t;

      effective_style es = effective_style_for(b, flags, armed0);
      Colour ofg = DEFAULT;
      Colour obg = DEFAULT;
      if ( es.fg )
	ofg = r_colour(es.fg);
      if ( es.bg )
	obg = r_background(es.bg);
      if ( flags.inverse )
	r_swap_background_and_foreground();
      FontObj font = variant_font_for(ti, &es);

      int x0 = *cx;
      *cx += chars_columns(s, segment) * b->cw;
      r_clear(x0, ty-b->cb, *cx-x0, b->ch);
      if ( notNil(ti->nfd_style) && !isDefault(ti->nfd_style) )
      { Colour nfd_bg = ti->nfd_style->background;
	if ( notDefault(nfd_bg) )
	{ int col = 0;
	  for(int ci = 0; ci < segment; )
	  { if ( s[ci].code == 0 ) { ci++; continue; } /* skip wide-char right-half: col advanced by base */
	    int base_col = col;
	    int base_width = (s[ci].flags.width == 2) ? 2 : 1;
	    col += base_width; ci++;
	    bool has_combining = false;
	    while ( ci < segment && s[ci].flags.width == 0 && s[ci].code != 0 )
	    { has_combining = true; ci++; }
	    if ( has_combining )
	      r_fill(x0 + base_col*b->cw, ty-b->cb,
		     base_width*b->cw, b->ch, nfd_bg);
	  }
	}
      }
      paint_chunks(s, segment, t, ulen, x0, ty,
		   ty-b->cb, b->ch, b->cw, font,
                   es.underline, es.underline_texture,
                   es.strike, es.strike_texture);
      if ( flags.inverse )
	r_swap_background_and_foreground();
      if ( notDefault(ofg) )
	r_colour(ofg);
      if ( notDefault(obg) )
	r_background(obg);
    }
  }
}

/* Which style, if any, is painted over each visual column of a line.
 * The other matches go in first and the selection over them, so the hit
 * the user is on wins where they meet -- and so the occurrence that is
 * the selection keeps the selection style rather than becoming one of
 * its own matches.
 *
 * The selection is a range over lines rather than within one, so a line
 * wholly inside it takes the style throughout; `insel' says whether the
 * line the caller is about to fill in starts inside the selection.
 */

static int
rlc_overlay_width(RlcData b)
{ return b->width < MAXLINE ? b->width : MAXLINE;
}

/* Does the selection cover the whole of this line?  True for the lines
 * between its ends; the ends themselves are covered from or up to a
 * column and rlc_line_overlay() works those out for itself.
 */

static bool
rlc_line_in_selection(RlcData b, int line)
{ int n = rlc_count_lines(b, b->first, line);

  return ( rlc_count_lines(b, b->first, b->sel_start_line) < n &&
	   rlc_count_lines(b, b->first, b->sel_end_line)   > n );
}

static void
rlc_line_overlay(RlcData b, int line, RlcTextLine tl, bool insel,
		 const rlc_span *spans, int nspans, Style *overlay)
{ TerminalImage ti = b->object;
  Style sel = ( rlc_isearching(b) && notNil(ti->isearch_style)
		? ti->isearch_style : ti->selection_style );
  Style other = ti->isearch_other_style;
  int width = rlc_overlay_width(b);
  int from, to;				/* the selected columns */

  if ( line == b->sel_start_line || line == b->sel_end_line )
  { from = ( line == b->sel_start_line
	     ? rlc_cell_to_vcol(tl, b->sel_start_char) : 0 );
    to   = ( line == b->sel_end_line
	     ? rlc_cell_to_vcol(tl, b->sel_end_char) : width );
  } else if ( insel )			/* a line the selection spans whole */
  { from = 0;
    to   = width;
  } else
  { from = to = 0;
  }

  for(int c=0; c<width; c++)
    overlay[c] = NULL;

  if ( notNil(other) )
  { for(int i=0; i<nspans; i++)
    { if ( spans[i].line != line )
	continue;
      int f = rlc_cell_to_vcol(tl, spans[i].from);
      int t = rlc_cell_to_vcol(tl, spans[i].to);
      for(int c=f; c<t && c<width; c++)
	overlay[c] = other;
    }
  }

  for(int c=from; c<to && c<width; c++)
    overlay[c] = sel;
}

/* The marker of a fold, in the one column of margin the paint loop
 * clears anyway.  It is drawn rather than written: a glyph would be a
 * cell of the buffer, and everything that reads the buffer back --
 * <-contents, <-selected, a search -- would find it there.  Pointing
 * down it says there is something it can hide; pointing right, that it
 * is hiding it.
 */

static Any
rlc_fold_colour(TerminalImage ti)
{ Style st = ti->fold_style;

  if ( isNil(st) || isDefault(st) )
    return NULL;

  return ( notDefault(st->colour) && notNil(st->colour) ) ? st->colour
							 : ti->colour;
}


static void
rlc_draw_fold_marker(RlcData b, int line, int x, int ty)
{ TerminalImage ti = b->object;
  TerminalBlock tb;
  Any colour;

  if ( !(colour=rlc_fold_colour(ti)) ||
       !(tb=rlc_fold_head_block(b, line)) )
    return;

  /* As wide as the column it is drawn in, and as tall as that is wide:
   * a marker small enough to be mistaken for a speck of dirt is worse
   * than none.  Only a cell shorter than it is wide makes it smaller.
   */
  double cx = x + b->cw/2.0;
  double cy = ty - b->cb + b->ch/2.0;
  double w  = b->cw*0.9;
  double h  = w*0.87;

  if ( h > b->ch*0.8 )
  { h = b->ch*0.8;
    w = h/0.87;
  }

  r_fillpattern(colour, NAME_foreground);
  if ( isOn(tb->folded) )		/* pointing at what it is hiding */
    r_fill_triangle(cx-h/2, cy-w/2, cx+h/2, cy, cx-h/2, cy+w/2);
  else					/* and at what it can hide */
    r_fill_triangle(cx-w/2, cy-h/2, cx+w/2, cy-h/2, cx, cy+h/2);
}


/* What a closed fold hides, said after the command that produced it.
 * Also not written into the buffer, and for the same reason.
 */

static void
rlc_draw_fold_tally(RlcData b, int line, int cx, int ty)
{ TerminalImage ti = b->object;
  TerminalBlock tb;
  Any colour, ofg;
  char tally[64];

  if ( !(colour=rlc_fold_colour(ti)) ||
       !(tb=rlc_fold_head_block(b, line)) ||
       !isOn(tb->folded) )
    return;

  int n = tb->anchors->hidden_lines;
  snprintf(tally, sizeof(tally), "  ⋯ %d line%s", n, n == 1 ? "" : "s");

  ofg = r_colour(colour);
  s_print_utf8(tally, (int)strlen(tally), cx, ty, ti->font);
  r_colour(ofg);
}


/* rlc_redraw() paints all lines of the window, but what reaches the
 * screen is clipped to `a`, the area being repainted.  The changes of a
 * line are therefore only forgotten if the line lies inside `a`, and
 * those of the terminal as a whole, including that the caret moved,
 * only if all lines do.  A repaint of a part of the terminal, e.g., one
 * that ran between parsing output and rlc_update() (a callback to
 * Prolog while parsing releases the xpce lock), otherwise made the
 * changes that had not yet been turned into damage disappear: that text
 * and the caret stayed unpainted until something repainted all of it.
 */

static bool
rlc_line_painted(int lt, int lb, int y, int h, bool full_width,
		 int ay, int ah)
{ if ( lt < y )   lt = y;		/* the part inside the terminal */
  if ( lb > y+h ) lb = y+h;
  if ( lb <= lt )
    return true;			/* not visible: nothing to paint */

  return full_width && lt >= ay && lb <= ay+ah;
}

static void
rlc_redraw(RlcData b, int x, int y, int w, int h, Area a)
{ TerminalImage ti = b->object;
  int ax = valInt(a->x), ay = valInt(a->y);
  int aw = valInt(a->w), ah = valInt(a->h);
  bool full_width = ( ax <= x && ax+aw >= x+w );
  bool all_painted = true;
  int sl = 0;
  int el = b->window_size;
  int l = b->window_start;
  int pl = sl;				/* physical line */
  rlc_span spans[MAX_MATCH_SPANS];
  int nspans = rlc_match_spans(b, spans, MAX_MATCH_SPANS);
  Style overlay[MAXLINE];

  r_background(ti->background);

  for(; pl <= el; pl++)
  { RlcTextLine tl = &b->lines[l];
    int ty = y + b->cb + b->ch * pl;
    int cx = x + b->cw;

    r_clear(x, ty-b->cb, b->cw, b->ch); /* clear margin */
    if ( tl->fold_head )
      rlc_draw_fold_marker(b, l, x, ty);

    /* The selection and the matches of a search are ranges of CELLS
     * (consistent with caret_x and tl->text[] indexing in
     * rlc_set_selection / rlc_read_from_window) while rlc_paint_text
     * takes VISUAL-COLUMN bounds, so rlc_line_overlay() converts.
     * Without the conversion, NFD combining marks (own cell, width 0)
     * make the cell index drift past the visual column, and what is
     * painted extends past what was picked.
     */
    rlc_line_overlay(b, l, tl, rlc_line_in_selection(b, l),
		     spans, nspans, overlay);

    int width = rlc_overlay_width(b);
    for(int from=0; from<width; )	/* one call per run of one style */
    { int to = from+1;

      while( to < width && overlay[to] == overlay[from] )
	to++;
      rlc_paint_text(b, tl, from, to, ty, &cx, overlay[from]);
      from = to;
    }

					/* clear remainder of line */
    if ( cx < x+b->width * (b->cw+1) )
    { r_clear(cx, y+b->ch*pl, x+w-cx, b->ch);
    }
    if ( tl->fold_head )
      rlc_draw_fold_tally(b, l, cx, ty);

    if ( rlc_line_painted(y+b->ch*pl, y+b->ch*(pl+1), y, h,
			  full_width, ay, ah) )
      tl->changed = CHG_RESET;
    else
      all_painted = false;

    if ( l == b->last )			/* clear to end of window */
    { int yb = y+b->ch * (pl+1);	/* both in window coordinates */

      if ( y+h > yb )
	r_clear(x, yb, w, y+h-yb);
      break;
    }
    l = rlc_view_next(b, l);		/* a closed fold is walked over */
  }
  rlc_draw_caret(b, x, y);

  if ( all_painted )
    b->changed = CHG_RESET;

  rlc_update_scrollbar(b);
}


static void
rlc_request_redraw(RlcData b)
{ TerminalImage ti = b->object;

  /* Here rather than in rlc_set_selection(): the text under a selection
   * can change without the selection itself moving -- an erase, or a
   * client that repaints the screen -- and the matches must be of what
   * is selected now, not of what was selected when it was made.  This
   * runs before the damage is looked at, so what it finds is painted in
   * the same pass.  It costs nothing while nothing is selected.
   */
  rlc_update_selection_string(b);
  rlc_autolink_page(b);		/* marks the lines it (un)links changed */

  if ( b->hover_valid || b->armed_href || isOn(ti->armed_fold) ||
       notNil(ti->hover_link) )
  { bool link_changed;			/* the text may have moved under */
    if ( rlc_update_hover(ti, &link_changed) )	/* the pointer */
    { PceWindow sw = getWindowGraphical((Graphical)ti);
      if ( sw )
	updateCursorWindow(sw);
    }
    if ( link_changed )
      b->changed |= CHG_CHANGED;	/* repaint old + new armed run */
  }

  if ( b->changed & CHG_CHANGED )
  { changedEntireImageGraphical(ti);
    rlc_place_caret(b);
  } else
  { int i = b->window_start;
    int y = 0;
    int ymin=0, ymax;
    bool first = true;

    for(; y < b->window_size; y++, i = rlc_view_next(b, i))
    { RlcTextLine l = &b->lines[i];

      if ( l->changed & CHG_CHANGED )
      { // Cprintf("Line %p is changed\n", l);
	if ( first )
	{ ymin = y * b->ch;
	  ymax = ymin + b->ch;
	  first = false;
	} else
	{ ymax = (y+1) * b->ch;
	}
      }
      if ( i == b->last )
	break;
    }

    if ( !first )
    { changedImageGraphical(ti, ZERO, toInt(ymin),
			    ti->area->w, toInt(ymax-ymin));
    }
    if ( b->changed & CHG_CARET )
    { rlc_place_caret(b);
    }
  }
}


static bool
rlc_normalise(RlcData b)
{ if ( rlc_view_count(b, b->window_start, b->caret_y) >= b->window_size )
  { b->window_start = rlc_view_add(b, b->caret_y, -(b->window_size-1));
    b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
    rlc_request_redraw(b);
    return true;
  }

  return false;
}


/* Pixels the caret reaches below its character cell.  The xpce caret
 * is a triangle hanging from the baseline that is taller than the
 * descent of most fonts.  One more pixel covers anti-aliasing.
 */

static int
rlc_caret_below_cell(RlcData b)
{ double ax, ay, aw, ah;

  text_caret_area(rlc_caret_style(b), b->object->font,
		  0, 0, b->cw, b->ch, b->cb,
		  &ax, &ay, &aw, &ah);
  double below = ay + ah - b->ch;
  int px = (int)below;

  if ( below <= 0 )
    return 0;
  if ( px < below )
    px++;

  return px + 1;
}


/* Columns and rows that fit in `w' by `h' pixels.  The rows leave room
 * for the caret below the last row, which is otherwise truncated if
 * `h' is (just over) a multiple of the row height.
 */

static void
rlc_pixels_to_cells(RlcData b, int w, int h, int *cols, int *rows)
{ *cols = max(20, w/b->cw)-2;		/* 1 character space for margins */
  *rows = max(1, (h - rlc_caret_below_cell(b))/b->ch);
}


static void
rlc_resize_pixel_units(RlcData b, int w, int h)
{ int nw, nh;

  rlc_pixels_to_cells(b, w, h, &nw, &nh);

  DEBUG(NAME_term,
	Cprintf("rlc_resize_pixel_units(%p, %d, %d) (%dx%d)\n",
		b, w, h, nw, nh));

  if ( b->width == nw && b->window_size == nh )
    return;				/* no real change */

  rlc_resize(b, nw, nh);
  rlc_request_redraw(b);
  rlc_resize_pty(b, nw, nh);
}


/* Size to give a pty we are about to create.  The pty is created lazily,
 * after the window has been laid out, so it must be told the size the
 * terminal already has: the resize that would tell it comes only when
 * the size changes again, and a client asking the tty for its size
 * (tty_size/2) does so long before that.
 */

static void
rlc_pty_size(RlcData b, int *cols, int *rows)
{ *cols = b->width       > 0 ? b->width       : 80;
  *rows = b->window_size > 0 ? b->window_size : 25;
}

		 /*******************************
		 *	       FONT		*
		 *******************************/

/* Note: the terminal uses a monospace cell model.  `cw` is treated as
 * the pixel width of one visual column, and every cell spans an integer
 * number of columns (0 for combining marks and wide-char placeholders,
 * 1 for narrow chars, 2 for wide chars).  Click translation, selection,
 * ANSI cursor positioning, caret rendering, and paint all assume
 * col × cw pixel geometry.  A proportional font will therefore draw
 * glyphs at their natural widths but the underlying grid stays
 * monospace — supporting truly variable-width glyphs would require
 * per-cell pixel widths and reworking all of the above in tandem.
 */
static void
rlc_init_text_dimensions(RlcData b, FontObj font)
{ b->cw = valNum(getAvgCharWidthFont(font));
  b->cb = s_ascent(font);
  b->ch = s_height(font);
}


/**
 * Determine the x-advance of printing `text`
 *
 * @param ulen is the length in bytes
 * @param len is the number of UTF-8 characters, __not__ bytes!
 */

/* Sum display column widths for `len` text_char cells.  Used by the
   paint loop for fixed-font line segments where each cell may have a
   stored width (0 for combining/placeholder, 1 for normal, 2 for wide).
*/
static int
chars_columns(const text_char *chars, int len)
{ int cols = 0;
  for(int i=0; i<len; i++)
    cols += tc_display_width(&chars[i]);
  return cols;
}

		 /*******************************
		 *     BUFFER INITIALISATION	*
		 *******************************/

static RlcData
rlc_make_buffer(int h)
{ RlcData b = rlc_malloc(sizeof(rlc_data));
  int i;

  memset(b, 0, sizeof(*b));
  b->magic = RLC_MAGIC;

  b->height         = h;
  b->width          = 80;		/* until we know the pixel size */
  b->window_size    = 25;
  b->scroll_top     = 0;
  b->scroll_bottom  = b->window_size-1;
  b->autowrap       = true;
  b->alt_scroll     = true;
  b->mouse_col      = -1;		/* no cell reported yet */
  b->mouse_row      = -1;
  rlc_init_tabs(b);
  b->lines          = rlc_malloc(sizeof(rlc_text_line) * h);
  b->cmdstat	    = CMD_INITIAL;
  b->changed	    = CHG_CARET|CHG_CHANGED|CHG_CLEAR;
  b->sgr_flags	    = TF_DEFAULT;
  palette_init(b);

  memset(b->lines, 0, sizeof(rlc_text_line) * h);
  for(i=0; i<h; i++)
    b->lines[i].adjusted = true;

  return b;
}

		 /*******************************
		 *	 DEBUG OUTPUT LOOPS	*
		 *******************************/

/* In swipl-win, debug output of the xpce thread (debugpce/1) goes to
 * the console.  Writing it changes the console, so its frame is laid
 * out and painted again, which prints more debug output: the console
 * would trace itself forever.  We therefore drop debug output aimed at
 * a console while xpce is updating the frame that shows this console.
 * Debug output about other frames still goes to the console.  Trace a
 * console itself by sending the output of the xpce thread to a file.
 *
 * client_terminals lists the terminals that have client streams.  The
 * client thread adds to it, without the xpce lock: the xpce thread may
 * hold that lock while it waits for the client to connect.  Hence the
 * list has a lock of its own.  Cprintf() releases the xpce lock before
 * it writes, so setUpdatingFrame(), which runs with the xpce lock held,
 * marks the consoles of the frame and isUpdatingConsoleStream() only
 * compares stream pointers.  These are never dereferenced, so a stream
 * that has been closed does no harm.
 */

static FrameObj UpdatingFrame;		/* frame being laid out or painted */
static RlcData	 client_terminals;	/* terminals with client streams */
static SDL_Mutex *client_terminals_lock;

static void
init_client_terminals(void)
{ client_terminals_lock = SDL_CreateMutex();
}

static void
add_client_terminal(RlcData b, IOSTREAM *out, IOSTREAM *err)
{ SDL_LockMutex(client_terminals_lock);
  b->client_out = out;
  b->client_err = err;
  if ( !b->next_client && client_terminals != b )
  { b->next_client = client_terminals;
    client_terminals = b;
  }
  SDL_UnlockMutex(client_terminals_lock);
}

static void
remove_client_terminal(RlcData b)
{ SDL_LockMutex(client_terminals_lock);
  for(RlcData *p = &client_terminals; *p; p = &(*p)->next_client)
  { if ( *p == b )
    { *p = b->next_client;
      b->next_client = NULL;
      break;
    }
  }
  SDL_UnlockMutex(client_terminals_lock);
}

/**
 * Tell that xpce starts or stops updating `fr` (NULL: none).
 *
 * @return The frame that was being updated, to be restored.
 */

FrameObj
setUpdatingFrame(FrameObj fr)
{ FrameObj old = UpdatingFrame;

  if ( fr != old )
  { UpdatingFrame = fr;
    SDL_LockMutex(client_terminals_lock);
    for(RlcData b = client_terminals; b; b = b->next_client)
      b->in_updating_frame = ( fr && b->object &&
			       getFrameGraphical((Graphical)b->object) == fr );
    SDL_UnlockMutex(client_terminals_lock);
  }

  return old;
}

/**
 * Is `s` the output of a console in the frame xpce is updating?
 */

bool
isUpdatingConsoleStream(IOSTREAM *s)
{ bool rc = false;

  if ( !PCEdebugging || !UpdatingFrame )
    return false;

  SDL_LockMutex(client_terminals_lock);
  for(RlcData b = client_terminals; b; b = b->next_client)
  { if ( s == b->client_out || s == b->client_err )
    { rc = b->in_updating_frame;
      break;
    }
  }
  SDL_UnlockMutex(client_terminals_lock);

  return rc;
}


static void
rlc_destroy_buffer(RlcData b)
{ b->magic = 42;			/* so next gets errors */

  remove_client_terminal(b);

  if ( b->lines )
  { int i;

    for(i=0; i<b->height; i++)
    { RlcTextLine tl = &b->lines[i];
      if ( tl->text )
	rlc_free(tl->text);
      href *links = tl->links;
      if ( links )
	rlc_free_links(b, links);
    }

    rlc_free(b->lines);
  }

  if ( b->link_url )
    rlc_free(b->link_url);
  if ( b->ellipsis )
    rlc_free(b->ellipsis);
  osc_string_reset(&b->hidden);
  osc_string_reset(&b->osc52);
  rlc_destroy_saved_screen(b);
  rlc_close_connection(b);
  palette_destroy(b);

  free(b);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Copy all lines one `back' (i.e.  towards   older  lines).  If the oldest
(first) line is adjacent to the last, throw it away.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
rlc_shift_lines_down(RlcData b, int line)
{ int i = b->first;
  int p = PrevLine(b, i);

  if ( p != b->last )			/* move first (oldest line) */
  { b->first = p;
    b->lines[p] = b->lines[i];
  } else				/* delete first (oldest) line */
    rlc_free_line(b, b->first);
					/* copy the lines */
  for(p=i, i = NextLine(b, i); p != line; p=i, i = NextLine(b, i))
  { b->lines[p] = b->lines[i];
    b->lines[p].line_no = p;
  }

  b->lines[line].text       = NULL;	/* make this one `free' */
  b->lines[line].links      = NULL;
  b->lines[line].autolink_hash = 0;	/* the links were those of the text */
  b->lines[line].size       = 0;
  b->lines[line].adjusted   = true;
  b->lines[line].softreturn = false;
}


static void
rlc_shift_lines_up(RlcData b, int line)
{ int prev = PrevLine(b, line);

  while(line != b->first)
  { b->lines[line] = b->lines[prev];
    b->lines[line].line_no = line;
    line = prev;
    prev = PrevLine(b, prev);
  }

  rlc_reinit_line(b, b->first);
  b->first = NextLine(b, b->first);

  /* rlc_check_assertions requires `first == last` only at first == 0
   * (the 0/1-line "origin" state).  If the shift leaves a single-line
   * buffer parked at a non-zero index — e.g. merging two lines down
   * from (first=0, last=1) produces (first=last=1) — compact it back
   * to index 0 so the invariant holds and downstream caret/window
   * arithmetic doesn't drift.
   */
  if (b->first == b->last && b->first != 0) {
    RlcTextLine src = &b->lines[b->first];
    b->lines[0] = *src;
    b->lines[0].line_no = 0;
    memset(src, 0, sizeof(*src));
    src->line_no = b->first;
    if (b->window_start == b->first)
      b->window_start = 0;
    if (b->caret_y == b->first)
      b->caret_y = 0;
    b->first = 0;
    b->last = 0;
  }
}

static void
unlink_href(RlcTextLine from, href *hr)
{ for(href **hp = &from->links; *hp; hp = &(*hp)->next)
  { if ( *hp == hr )
    { *hp = hr->next;
      return;
    }
  }
  assert(0);
}

static void
move_href(href *hr, RlcTextLine from, RlcTextLine to)
{ unlink_href(from, hr);
  hr->next = to->links;
  to->links = hr;
}

/* Update  links after  `moved` chars  were moved  from `l1`  to `l2`.
 * `l1` has all the links, `l2` has none as it is a fresh line.
 */
static void
update_links(RlcTextLine l1, RlcTextLine l2, int moved)
{ href *next;

  DEBUG(NAME_term,
	Dprint_links(l1, "l1");
	Dprint_links(l2, "l2"));
  for(href *hr = l1->links; hr; hr=next)
  { next = hr->next;

    if ( hr->start >= l1->size )	/* move completely */
    { move_href(hr, l1, l2);
      hr->start -= l1->size;
    } else if ( hr->start + hr->length > l1->size )
    { rlc_add_link(l2, hr->link, 0, hr->start + hr->length - l1->size,
		   hr->autolink);
      hr->length = l1->size - hr->start;
    }
  }
  DEBUG(NAME_term,
	Dprint_links(l1, "l1 (after)");
	Dprint_links(l2, "l2 (after)"));

  rlc_check_links(l1);
  rlc_check_links(l2);
}

static void
move_link_positions(RlcTextLine tl, int offset)
{ for(href *hr = tl->links; hr; hr=hr->next)
    hr->start += offset;
}

/* Remove the first `drop` cells of `line`, and the links that lived in
 * them.  Rewrapping the oldest line of a full ring has nowhere to put
 * the part that no longer fits (see rlc_resize()), so there the head of
 * the line is what scrolls off.
 */

static void
rlc_drop_line_head(RlcData b, int line, int drop)
{ RlcTextLine tl = &b->lines[line];
  href *next;

  assert(drop > 0 && drop <= tl->size);

  memmove(tl->text, &tl->text[drop], (tl->size-drop)*sizeof(text_char));
  tl->size -= drop;
  tl->text  = rlc_realloc(tl->text, tl->size == 0
				      ? sizeof(text_char)
				      : tl->size*sizeof(text_char));
  tl->adjusted = true;

  for(href *hr = tl->links; hr; hr=next)
  { next = hr->next;

    if ( hr->start + hr->length <= drop )	/* gone with the head */
    { unlink_href(tl, hr);
      rlc_free_link(b, hr);
    } else if ( hr->start < drop )		/* partly gone */
    { hr->length -= drop - hr->start;
      hr->start   = 0;
    } else
      hr->start -= drop;
  }

  rlc_check_links(tl);
}

/* When two hrefs merge, retarget b->armed_href so hover survives the
 * splice.  Anything else that frees an href will fall back to clearing
 * armed_href in rlc_free_link. */
static inline void
retarget_armed(RlcData b, href *from_hr, href *to_hr)
{ if ( b->armed_href == from_hr )
    b->armed_href = to_hr;
}

static void
move_links(RlcData b, RlcTextLine from, RlcTextLine to)
{ href *next;

  DEBUG(NAME_term,
	Cprintf("Move links from %p to %p\n", from, to);
	Dprint_links(from, "On from");
	Dprint_links(to, "On to"));
  for(href *hr = from->links; hr; hr=next)
  { next = hr->next;
    unlink_href(from, hr);
    for(href *hr2 = to->links; hr2; hr2=hr2->next)
    { if ( hr->start+hr->length == hr2->start &&
	   hr->autolink == hr2->autolink &&
	   ucscmp(hr->link, hr2->link) == 0 )
      {	DEBUG(NAME_term, Cprintf("Rejoin split link\n"));
	hr2->start = hr->start;
	hr2->length += hr->length;
	retarget_armed(b, hr, hr2);
	rlc_free_link(b, hr);
	goto next_link;
      }
    }
    DEBUG(NAME_term, Cprintf("Moved %p\n", hr));
    hr->next = to->links;
    to->links = hr;
  next_link:
    ;
  }

  DEBUG(NAME_term, Dprint_links(to, "After move"));
}

static void
move_links_soft(RlcData b, RlcTextLine from, RlcTextLine to)
{ href *next;

  DEBUG(NAME_term,
	Cprintf("Move links from %p to %p\n", from, to);
	Dprint_links(from, "On from");
	Dprint_links(to, "On to"));
  for(href *hr = from->links; hr; hr=next)
  { next = hr->next;
    if ( hr->start >= from->size )
    { unlink_href(from, hr);
      hr->start -= from->size;
      for(href *hr2 = to->links; hr2; hr2=hr2->next)
      { if ( hr->start+hr->length == hr2->start &&
	     hr->autolink == hr2->autolink &&
	     ucscmp(hr->link, hr2->link) == 0 )
	{ DEBUG(NAME_term, Cprintf("Rejoin split link\n"));
	  hr2->start = hr->start;
	  hr2->length += hr->length;
	  retarget_armed(b, hr, hr2);
	  rlc_free_link(b, hr);
	  goto next_link;
	}
      }
      DEBUG(NAME_term, Cprintf("Moved %p\n", hr));
      hr->next = to->links;
      to->links = hr;
    } else if ( hr->start + hr->length > from->size )
    { int moved = hr->start + hr->length - from->size;
      href *hr2;

      for(hr2 = to->links; hr2; hr2=hr2->next)
      { if ( hr2->start == moved && hr->autolink == hr2->autolink &&
	     ucscmp(hr->link, hr2->link) == 0 )
	  break;
      }
      if ( hr2 )			/* `to` holds the rest of the link */
      { hr2->start = 0;
	hr2->length += moved;
      } else
	rlc_add_link(to, hr->link, 0, moved, hr->autolink);
      hr->length = from->size - hr->start;
    }
  next_link:
    ;
  }

  DEBUG(NAME_term,
	Dprint_links(from, "From after move");
	Dprint_links(to, "To after move"));
}


/* Rewrapping moves text between the lines of the ring, so afterwards a
 * line index names different text.  Describe a position as (logical
 * lines back from the last, cell offset from the start of that logical
 * line) and put it back once the ring has been rebuilt.  A logical line
 * is a hard line plus its soft continuations -- exactly what rewrapping
 * preserves.
 */

typedef struct
{ int	lines_back;			/* logical lines before the last */
  int	offset;				/* cells from the logical start */
} rlc_textpos;

static rlc_textpos
rlc_save_textpos(RlcData b, int line, int chr)
{ rlc_textpos pos = { -1, chr };
  int i;

  if ( !rlc_between(b, b->first, b->last, line) )
    return pos;				/* stale index; leave it alone */

  for(i=line; i != b->first && b->lines[PrevLine(b, i)].softreturn; )
  { i = PrevLine(b, i);
    pos.offset += b->lines[i].size;
  }

  pos.lines_back = 0;
  for(; i != b->last; i = NextLine(b, i))
  { if ( !b->lines[i].softreturn )
      pos.lines_back++;
  }

  return pos;
}

static void
rlc_restore_textpos(RlcData b, rlc_textpos pos, int *line, int *chr)
{ int i = b->last;
  int n, off;

  if ( pos.lines_back < 0 )
    return;

  while ( i != b->first && b->lines[PrevLine(b, i)].softreturn )
    i = PrevLine(b, i);
  for(n=pos.lines_back; n > 0 && i != b->first; n--)
  { i = PrevLine(b, i);			/* end of the logical line above */
    while ( i != b->first && b->lines[PrevLine(b, i)].softreturn )
      i = PrevLine(b, i);
  }

  /* Walk the continuations.  A position at the end of a full line stays
   * there rather than moving to the next: rlc_put() leaves the caret on
   * the right margin and wraps only when the next character arrives.
   */
  for(off=pos.offset;
      off > b->lines[i].size && b->lines[i].softreturn && i != b->last;
      i = NextLine(b, i))
    off -= b->lines[i].size;

  if ( off > b->lines[i].size )
    off = b->lines[i].size;

  *line = i;
  *chr  = off;
}


/* Carry the marks of the blocks across a rewrap, as the caret and the
 * selection are carried: a ring position says nothing once the lines
 * under it have been broken up differently, but the offset into the
 * logical line it sits on survives.  Four positions per block, in the
 * order the chain has them.
 */

static rlc_textpos *
rlc_save_block_anchors(RlcData b, int *np)
{ TerminalImage ti = b->object;
  rlc_textpos *saved;
  Cell cl;
  int n = 0, i = 0;

  *np = 0;
  if ( !ti || isNil(ti->blocks) || emptyChain(ti->blocks) )
    return NULL;
  n = valInt(getSizeChain(ti->blocks));
  if ( !(saved=rlc_malloc(n*4*sizeof(*saved))) )
    return NULL;

  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;
    RlcAnchors a = tb->anchors;
    static const rlc_textpos none = { -1, 0 };
    int lines[4];
    int chars[4];

    lines[0] = a ? a->prompt_line : ANCHOR_NONE;
    chars[0] = a ? a->prompt_char : 0;
    lines[1] = a ? a->input_line  : ANCHOR_NONE;
    chars[1] = a ? a->input_char  : 0;
    lines[2] = a ? a->output_line : ANCHOR_NONE;
    chars[2] = a ? a->output_char : 0;
    lines[3] = a ? a->end_line    : ANCHOR_NONE;
    chars[3] = a ? a->end_char    : 0;

    for(int k=0; k<4; k++, i++)
      saved[i] = lines[k] == ANCHOR_NONE ? none
	       : rlc_save_textpos(b, lines[k], chars[k]);
  }

  *np = n;
  return saved;
}


static void
rlc_restore_block_anchors(RlcData b, rlc_textpos *saved, int n)
{ TerminalImage ti = b->object;
  Cell cl;
  int i = 0;

  if ( !saved )
    return;
  if ( ti && notNil(ti->blocks) )
  { for_cell(cl, ti->blocks)
    { TerminalBlock tb = cl->value;
      RlcAnchors a = tb->anchors;

      if ( i/4 >= n )
	break;
      if ( a )
      { rlc_restore_textpos(b, saved[i+0], &a->prompt_line, &a->prompt_char);
	rlc_restore_textpos(b, saved[i+1], &a->input_line,  &a->input_char);
	rlc_restore_textpos(b, saved[i+2], &a->output_line, &a->output_char);
	rlc_restore_textpos(b, saved[i+3], &a->end_line,    &a->end_char);
      }
      i += 4;
    }
  }

  rlc_free(saved);
  rlc_restamp_folds(b);
}


/* The positions in the text that must survive rewrapping: these and the
 * ones of the blocks.
 */

#define TEXT_POSITIONS(b) \
	{ { &(b)->caret_y,		   &(b)->caret_x }, \
	  { &(b)->sel_org_line,		   &(b)->sel_org_char }, \
	  { &(b)->sel_start_line,	   &(b)->sel_start_char }, \
	  { &(b)->sel_end_line,		   &(b)->sel_end_char }, \
	  { &(b)->isearch.origin_line,	   &(b)->isearch.origin_char }, \
	  { &(b)->isearch.base_line,	   &(b)->isearch.base_char }, \
	  { &(b)->isearch.held_start_line, &(b)->isearch.held_start_char }, \
	  { &(b)->isearch.held_end_line,   &(b)->isearch.held_end_char } \
	}
#define N_TEXT_POSITIONS 8

typedef struct
{ int *line;
  int *chr;
} rlc_position_ref;

typedef struct
{ rlc_textpos  text[N_TEXT_POSITIONS];
  rlc_textpos *blocks;			/* 4 per block */
  int	       nblocks;
} rlc_positions;

static void
rlc_save_positions(RlcData b, rlc_positions *p)
{ const rlc_position_ref refs[N_TEXT_POSITIONS] = TEXT_POSITIONS(b);

  for(int i=0; i<N_TEXT_POSITIONS; i++)
    p->text[i] = rlc_save_textpos(b, *refs[i].line, *refs[i].chr);
  p->blocks = rlc_save_block_anchors(b, &p->nblocks);
}

static void
rlc_restore_positions(RlcData b, rlc_positions *p)
{ const rlc_position_ref refs[N_TEXT_POSITIONS] = TEXT_POSITIONS(b);

  for(int i=0; i<N_TEXT_POSITIONS; i++)
    rlc_restore_textpos(b, p->text[i], refs[i].line, refs[i].chr);
  rlc_restore_block_anchors(b, p->blocks, p->nblocks);
}


/* `del' cells at `at' were replaced by `ins' cells */

static void
rlc_move_textpos(rlc_textpos *pos, rlc_textpos at, int del, int ins)
{ if ( pos->lines_back == at.lines_back && pos->offset > at.offset )
  { if ( pos->offset >= at.offset+del )
      pos->offset += ins-del;
    else
      pos->offset = at.offset;
  }
}

static void
rlc_move_positions(rlc_positions *p, rlc_textpos at, int del, int ins)
{ for(int i=0; i<N_TEXT_POSITIONS; i++)
    rlc_move_textpos(&p->text[i], at, del, ins);
  if ( p->blocks )
  { for(int i=0; i<p->nblocks*4; i++)
      rlc_move_textpos(&p->blocks[i], at, del, ins);
  }
}


/* Break and join the lines from `i' such that they fit the width of the
 * terminal.  Does all lines if `all' is true and the logical line that
 * starts at `i' otherwise.  Returns the last line processed.
 */

static int
rlc_rewrap(RlcData b, int i, bool all)
{ int w = b->width;

  for(;; i = NextLine(b, i))
  { RlcTextLine tl = &b->lines[i];
    bool more = tl->softreturn || tl->size > w;

    if ( tl->text && tl->adjusted == false )
      rlc_adjust_line(b, i);

    DEBUG(NAME_term, Cprintf("%03d: sz=%d %s\n", i, tl->size,
			     tl->softreturn ? "(soft)" : ""));
    if ( tl->size > w )
    { DEBUG(NAME_term, Cprintf("  Truncate\n"));
      if ( !tl->softreturn && i == b->first && PrevLine(b, i) == b->last )
      { /* The oldest line must be wrapped, but the ring is full: the only
	 * line rlc_shift_lines_down() can give up is this one, and it
	 * would throw away the very text we are rewrapping.  The line the
	 * wrap needs is the line we do not have, so the head of the line
	 * scrolls off, leaving what its last wrapped line would hold.
	 */
	DEBUG(NAME_term, Cprintf("    drop head of oldest line\n"));
	rlc_drop_line_head(b, i, tl->size - w);
      } else if ( !tl->softreturn )	/* hard --> soft */
      { DEBUG(NAME_term,
	      Cprintf("    hard -> soft\n");
	      Dprint_lines(b, i, i));
	rlc_shift_lines_down(b, i);
	DEBUG(NAME_term,
	      Cprintf("b->first = %d, b->last = %d\n", b->first, b->last));
	RlcTextLine pl = &b->lines[PrevLine(b, i)]; /* this is the moved line */
	int moved = pl->size - w;
	tl->text = rlc_malloc(moved*sizeof(text_char));
	memmove(tl->text, &pl->text[w], moved*sizeof(text_char));
	DEBUG(NAME_term,
	      Cprintf("Copied %d chars from line %d to %d\n",
		      moved, pl - b->lines, i));
	tl->size = moved;
	tl->adjusted = true;
	tl->softreturn = false;
	pl->softreturn = true;
	pl->text = rlc_realloc(pl->text, w * sizeof(text_char));
	pl->size = w;
	pl->adjusted = true;
	i = (int)(pl - b->lines);
	update_links(pl, tl, moved);
      } else				/* put in next line */
      { RlcTextLine nl;
	int move = tl->size - w;

	DEBUG(NAME_term, Cprintf("    soft\n"));
	if ( i == b->last )
	  rlc_add_line(b);
	nl = &b->lines[NextLine(b, i)];
	nl->text = rlc_realloc(nl->text, (nl->size + move)*sizeof(text_char));
	memmove(&nl->text[move], nl->text, nl->size*sizeof(text_char));
	memmove(nl->text, &tl->text[w], move*sizeof(text_char));
	nl->size += move;
	tl->size = w;
	move_link_positions(nl, move);
	move_links_soft(b, tl, nl);
      }
    } else if ( tl->text && tl->softreturn && tl->size < w )
    { RlcTextLine nl;

      DEBUG(NAME_term, Cprintf("  Merge\n"));
      if ( i == b->last )
	rlc_add_line(b);
      nl = &b->lines[NextLine(b, i)];

      nl->text = rlc_realloc(nl->text,
			     (nl->size + tl->size)*sizeof(text_char));
      memmove(&nl->text[tl->size], nl->text, nl->size*sizeof(text_char));
      move_link_positions(nl, tl->size);
      memmove(nl->text, tl->text, tl->size*sizeof(text_char));
      move_links(b, tl, nl);

      nl->size += tl->size;
      nl->adjusted = true;
      rlc_check_links(nl);

      rlc_shift_lines_up(b, i);
    }

    if ( i == b->last || (!all && !more) )
      break;
  }

  return i;
}


static void
rlc_resize(RlcData b, int w, int h)
{ int i;

  if ( b->width == w && b->window_size == h )
    return;				/* no real change */
  rlc_attach_view(b);			/* the client redraws its screen */

  DEBUG(NAME_term,
	Cprintf("Resizing %dx%d --> %dx%d\n",
		b->width, b->window_size, w, h));

  /* An alternate screen is up over lines we are about to rewrap.  Give
   * the normal screen back first, so that it is rewrapped with the rest
   * of the buffer and the blocks that name it follow their text, and
   * take it again at the new size below.  The saved copies cannot be
   * rewrapped where they are; the application redraws what it had on the
   * screen when it sees the SIGWINCH this sends it.
   */
  bool alt = rlc_alt_screen(b);
  if ( alt )
  { rlc_erase_display(b);
    rlc_restore_screen(b);
  }

  rlc_positions saved;
  rlc_save_positions(b, &saved);

  b->window_size = h;
  b->width = w;
  b->scroll_top = 0;			/* the region does not survive a */
  b->scroll_bottom = h-1;		/* screen of a different size */

  i = rlc_rewrap(b, b->first, true);
  for(i = NextLine(b, i); i != b->first; i = NextLine(b, i))
    rlc_free_line(b, i);

  if ( rlc_count_lines(b, b->first, b->last) < h )
    b->window_start = b->first;
  else
    b->window_start = rlc_add_lines(b, b->last, -(h-1));

  /* Follow the text: the caret and the selection were indices into the
   * ring we just rebuilt. */
  rlc_restore_positions(b, &saved);
  b->window_start = rlc_last_window_start(b);	/* in rows: the folds are
						   back on the lines */

  /* Clamp caret_x: typing at 80 cols can leave caret_x up to 80 in
   * the pending-wrap position; after shrinking to 25 cols the cap
   * is 3*25+1 = 76 and rlc_check_assertions would otherwise abort. */
  if ( b->caret_x > LINE_CELL_CAPACITY(b) - 1 )
    b->caret_x = LINE_CELL_CAPACITY(b) - 1;

  if ( alt )				/* the application gets its screen */
  { rlc_save_screen(b);			/* back at the new size */
    rlc_erase_display(b);
  }

  b->changed |= CHG_CARET|CHG_CHANGED|CHG_CLEAR;

  rlc_check_assertions(b);
}


static void
rlc_reinit_line(RlcData b, int line)
{ RlcTextLine tl = &b->lines[line];
  memset(tl, 0, sizeof(*tl));
  tl->line_no = line;
  tl->adjusted = true;
}

static void
rlc_free_link(RlcData b, href *hr)
{ if ( b->armed_href == hr )
    b->armed_href = NULL;
  rlc_free(hr->link);
  rlc_free(hr);
}

static void
rlc_free_links(RlcData b, href *links)
{ href *next;

  for(; links; links=next)
  { next = links->next;
    rlc_free_link(b, links);
  }
}

static href*
rlc_copy_links(const href *links)
{ href *copy = NULL;
  href **tail = &copy;

  for( ; links; links = links->next )
  { href *new = rlc_malloc(sizeof(href));
    *tail = new;
    new->next = NULL;
    tail = &new->next;
    new->start = links->start;
    new->length = links->length;
    new->autolink = links->autolink;
    new->link = rlc_malloc((ucslen(links->link)+1)*sizeof(*new->link));
    ucscpy(new->link, links->link);
  }

  return copy;
}


/* Let go of a line.  This resets it also if it has no text: a line an
 * insert (IL) or a scroll opened has none, but an erase with a background
 * colour (see rlc_erase_line()) records that on it, and a line that kept
 * it painted the next text written in its slot over that background.
 */

static void
rlc_free_line(RlcData b, int line)
{ RlcTextLine tl = &b->lines[line];
  href *links = tl->links;

  if ( tl->text )
    rlc_free(tl->text);
  rlc_reinit_line(b, line);
  if ( links )
    rlc_free_links(b, links);
}


static void
rlc_adjust_line(RlcData b, int line)
{ RlcTextLine tl = &b->lines[line];

  if ( tl->text && !tl->adjusted )
  { tl->text = rlc_realloc(tl->text, tl->size == 0
				? sizeof(text_char)
				: tl->size * sizeof(text_char));
    tl->adjusted = true;
  }
}


static void
rlc_unadjust_line(RlcData b, int line)
{ RlcTextLine tl = &b->lines[line];

  if ( tl->text )
  { if ( tl->adjusted )
    { tl->text = rlc_realloc(tl->text,
			     LINE_CELL_CAPACITY(b)*sizeof(text_char));
      tl->adjusted = false;
      /* zero-initialize new tail if any (realloc may grow the buffer) */
    }
  } else
  { tl->text = rlc_malloc(LINE_CELL_CAPACITY(b)*sizeof(text_char));
    memset(tl->text, 0, LINE_CELL_CAPACITY(b)*sizeof(text_char));
    tl->adjusted = false;
    tl->size = 0;
  }
}


static void
rlc_open_line(RlcData b)
{ int i = b->last;

  if ( i == b->sel_start_line )
    rlc_set_selection(b, 0, 0, 0, 0);	/* clear the selection */
  if ( i == b->first )
  { rlc_expire_blocks(b, b->first);	/* the marks on it say nothing now */
    rlc_free_line(b, b->first);
    b->first = NextLine(b, b->first);
    if ( b->in_output && b->detached && b->view_start == i )
      b->view_start = b->first;		/* the view loses its top line */
  }

  b->lines[i].text       = rlc_malloc(LINE_CELL_CAPACITY(b)*sizeof(text_char));
  memset(b->lines[i].text, 0, LINE_CELL_CAPACITY(b)*sizeof(text_char));
  b->lines[i].adjusted   = false;
  b->lines[i].size       = 0;
  b->lines[i].softreturn = false;
  b->lines[i].eol_erased = false;
  b->lines[i].folded     = false;
  b->lines[i].fold_head  = false;
  b->lines[i].line_no    = i;
}


static void
rlc_add_line(RlcData b)
{ b->last = NextLine(b, b->last);
  rlc_open_line(b);
}

		 /*******************************
		 *	   CALCULATIONS		*
		 *******************************/

static int
rlc_count_lines(RlcData b, int from, int to)
{ if ( to >= from )
    return to-from;

  return to + b->height - from;
}


static int
rlc_add_lines(RlcData b, int here, int add)
{ here += add;
  while ( here < 0 )
    here += b->height;
  while ( here >= b->height )
    here -= b->height;

  return here;
}


		 /*******************************
		 *        THE FOLDED VIEW       *
		 *******************************/

/* The ring arithmetic above counts every line there is.  What the window
 * shows is not every line: a closed fold hides the output of a command,
 * and the rows below it move up.  Where a row of the window is meant, the
 * three below take the place of NextLine(), rlc_count_lines() and
 * rlc_add_lines(); where the text itself is meant -- the selection, the
 * search, <-contents -- the plain ones stay, because a fold hides text
 * from the eye and not from the buffer.
 *
 * b->folds counts the closed folds, so a terminal that has none (which is
 * every terminal until someone folds something) pays a single test.
 */

static bool
rlc_folded(RlcData b, int line)
{ return b->folds && b->lines[line].folded;
}


/** The visible line after `line', skipping what a closed fold hides.
 * Never walks past b->last, which is always visible.
 */

static int
rlc_view_next(RlcData b, int line)
{ do
  { if ( line == b->last )
      return line;
    line = NextLine(b, line);
  } while ( rlc_folded(b, line) );

  return line;
}


/** Rows between `from' and `to', i.e. rlc_count_lines() over the lines
 * the window would show.
 */

static int
rlc_view_count(RlcData b, int from, int to)
{ int steps = rlc_count_lines(b, from, to);

  if ( !b->folds )
    return steps;

  int n = 0;
  for(int l=from; steps-- > 0; )
  { l = NextLine(b, l);
    if ( !rlc_folded(b, l) )
      n++;
  }

  return n;
}


/** `add' visible lines on from `here'.  A negative `add' walks back.
 * Clamps at the ends of the buffer rather than wrapping round them, as
 * the window cannot show what is not there.
 */

static int
rlc_view_add(RlcData b, int here, int add)
{ for( ; add > 0 && here != b->last; add-- )
    here = rlc_view_next(b, here);

  for( ; add < 0 && here != b->first; add++ )
  { do
    { here = PrevLine(b, here);
    } while ( here != b->first && rlc_folded(b, here) );
  }

  return here;
}


/** The line shown on row `row' of the window.  Past the last line there
 * is nothing to show, and the ring slots beyond it are what <-row and
 * <-cell_style report as the blank rest of the window; rlc_view_add()
 * stops at b->last, so those rows are counted out from there.
 */

static int
rlc_view_line_at_row(RlcData b, int row)
{ int last = rlc_view_count(b, b->window_start, b->last);

  if ( row <= last )
    return rlc_view_add(b, b->window_start, row);

  return rlc_add_lines(b, b->last, row-last);
}


/** Write the fold bits of every line from what the blocks say.  They are
 * a cache the paint loop can afford to ask; this is the only thing that
 * writes them, so anything that moves lines about calls it afterwards
 * rather than trying to keep them up to date.
 */

/* The lines a fold covers: `head' is the logical line the command is on
 * -- the one showing `?- foo.' -- and [from,to] is what folding hides,
 * which is the output and not the command that produced it.  The output
 * starts where `C' landed, at the start of the line below the command,
 * unless the client wrote it without a newline of its own, in which case
 * that line carries both and stays.  It ends where `D' landed, which is
 * the line the next prompt goes on.
 *
 * Fails for a block that has nothing to hide: one still running, one
 * that printed nothing, one whose lines have scrolled away.
 */

static bool
rlc_fold_lines(RlcData b, TerminalBlock tb, int *headp, int *fromp, int *top)
{ int sl, sc, el, ec, head, from, to;

  if ( isOn(tb->running) ||
       !block_range(tb, NAME_all, &head, &sc, &el, &ec) ||
       !block_range(tb, NAME_output, &sl, &sc, &el, &ec) )
    return false;

  head = rlc_logical_start(b, head);
  from = sc == 0 ? sl : NextLine(b, sl);
  to   = ec == 0 ? PrevLine(b, el) : el;

  if ( from == b->last || from == head ||
       rlc_count_lines(b, b->first, from) > rlc_count_lines(b, b->first, to) )
    return false;			/* it printed nothing to hide */

  *headp = head;
  *fromp = from;
  *top   = to;

  return true;
}


/** Open the fold that hides `line', if one does.  A search whose hit is
 * inside a fold, or a ->scroll_to that lands in one, means to be shown
 * what it found rather than the fold that covers it.
 */

static bool
rlc_unfold_line(RlcData b, int line)
{ TerminalImage ti = b->object;
  Cell cl;

  if ( !b->folds || !ti || isNil(ti->blocks) || !rlc_folded(b, line) )
    return false;

  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;
    int head, from, to;

    if ( isOn(tb->folded) && rlc_fold_lines(b, tb, &head, &from, &to) &&
	 rlc_between(b, from, to, line) )
      return !!send(tb, NAME_unfold, EAV);
  }

  return false;
}


/** The block whose marker belongs on `line'.  Only asked about a line
 * the stamp says is a fold head, so the walk over the blocks is paid for
 * once per marker rather than once per row.
 */

static TerminalBlock
rlc_fold_head_block(RlcData b, int line)
{ TerminalImage ti = b->object;
  Cell cl;

  if ( !ti || isNil(ti->blocks) )
    return NULL;

  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;
    int head, from, to;

    if ( rlc_fold_lines(b, tb, &head, &from, &to) && head == line )
      return tb;
  }

  return NULL;
}


static void
rlc_restamp_folds(RlcData b)
{ TerminalImage ti = b->object;
  Cell cl;
  int folds = 0;

  for(int l=0; l<b->height; l++)
  { if ( b->lines[l].folded || b->lines[l].fold_head )
      b->lines[l].changed |= CHG_CHANGED;   /* it may not be marked now */
    b->lines[l].folded    = false;
    b->lines[l].fold_head = false;
  }

  /* Nothing is folded while the alternate screen is up.  The window is
   * the application's, and the lines under it are the normal screen's:
   * an anchor that names one of them says where a fold goes there and
   * not here.  The lines the application writes reach those slots as it
   * fills the window, and stamping its own rows as hidden took them off
   * the screen under it, which is `less' on a session with folds coming
   * up scrambled.  The blocks keep <-folded, so rlc_restore_screen()
   * closes the folds again over the lines it gives back.
   */
  if ( !ti || isNil(ti->blocks) || rlc_alt_screen(b) )
  { b->folds = 0;
    return;
  }

  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;
    int head, from, to, hidden = 0;

    if ( !rlc_fold_lines(b, tb, &head, &from, &to) )
      continue;

    b->lines[head].fold_head = true;	/* it can be folded, so it is */
    b->lines[head].changed |= CHG_CHANGED;  /* marked whether it is or not */
    if ( !isOn(tb->folded) )
      continue;

    for(int l=from; ; l=NextLine(b, l))
    { if ( l == head || l == b->last )	/* never the caret's own line */
	break;
      b->lines[l].folded = true;
      b->lines[l].changed |= CHG_CHANGED;
      hidden++;
      if ( l == to )
	break;
    }

    if ( hidden > 0 )
    { tb->anchors->hidden_lines = hidden;
      folds++;
    } else
      assign(tb, folded, OFF);
  }

  b->folds = folds;

  /* The window must start on a line it can show, and so must the
     screen the view was scrolled away from. */
  while ( rlc_folded(b, b->window_start) && b->window_start != b->first )
    b->window_start = PrevLine(b, b->window_start);
  while ( b->detached &&
	  rlc_folded(b, b->screen_start) && b->screen_start != b->first )
    b->screen_start = PrevLine(b, b->screen_start);
}


/** Keep the end of the buffer on the bottom row.  Closing a fold takes
 * rows out of the window and everything under it moves up, so a window
 * that was showing that end has to go on showing it, or the last line
 * walks off the bottom and leaves the blank rest of the buffer behind
 * it; opening one is the same the other way about.
 *
 * `at_end' says whether the window was showing the end, and has to be
 * asked before the fold bits are rewritten.  Only a change the user made
 * to the folds wants this: erasing the display or dropping blocks
 * rewrites the bits too, and there the window is the caller's own to
 * place.
 */

/** The line the window may start on at the furthest it can be scrolled:
 * the one that puts the end of the buffer on the bottom row.  There is
 * nothing under the last line to show, so scrolling past this only walks
 * the text off the top and ends with an empty window.
 */

static int
rlc_last_window_start(RlcData b)
{ int start;

  if ( rlc_view_count(b, b->first, b->last) < b->window_size )
    start = b->first;			/* it all fits */
  else
    start = rlc_view_add(b, b->last, -(b->window_size-1));

  while ( rlc_folded(b, start) && start != b->first )
    start = PrevLine(b, start);

  return start;
}


/** True if the user may scroll past rlc_last_window_start(), up to the
 * window starting at the last line.  See ->scroll_past_end.
 */

static bool
rlc_scroll_past_end(RlcData b)
{ TerminalImage ti = b->object;

  return ( !rlc_alt_screen(b) &&
	   get(ti, NAME_scrollPastEnd, EAV) == ON );
}


/** The furthest the user may scroll: rlc_last_window_start() or, with
 * ->scroll_past_end, the last line at the top of the window.
 */

static int
rlc_max_window_start(RlcData b)
{ if ( rlc_scroll_past_end(b) )
  { int start = b->last;

    while ( rlc_folded(b, start) && start != b->first )
      start = PrevLine(b, start);

    return start;
  }

  return rlc_last_window_start(b);
}


/** Do not scroll further than that.  Fewer lines than the window holds
 * are all of them, so `here' is only ever pulled back.
 */

static int
rlc_clamp_window_start(RlcData b, int here)
{ int last = rlc_max_window_start(b);

  if ( rlc_view_count(b, b->first, here) >
       rlc_view_count(b, b->first, last) )
    return last;

  return here;
}


/* Change the number of lines the ring holds: ->save_lines.  The text
 * keeps its width, so nothing is rewrapped: the newest lines move to
 * the start of a new ring in the order they had, and those that no
 * longer fit scroll off, as the oldest lines do when output pushes
 * them out (see rlc_open_line()).  Everything that names a line of the
 * ring is moved with it.  The ring holds at least the window and one
 * line more, so the window, and with it an alternate screen that is up,
 * survives.
 */

#define LINE_DROPPED (-1)		/* == ANCHOR_NONE */

static int
rlc_remap_line(RlcData b, int line, int drop)
{ if ( line < 0 || line >= b->height ||
       !rlc_between(b, b->first, b->last, line) )
    return LINE_DROPPED;

  int n = rlc_count_lines(b, b->first, line) - drop;
  return n >= 0 ? n : LINE_DROPPED;
}

static int
rlc_remap_kept(RlcData b, int line, int drop)
{ int n = rlc_remap_line(b, line, drop);

  return n == LINE_DROPPED ? 0 : n;	/* the oldest line we keep */
}

static void
rlc_set_height(RlcData b, int h)
{ TerminalImage ti = b->object;
  int count = rlc_count_lines(b, b->first, b->last) + 1;

  if ( h < b->window_size+1 )
    h = b->window_size+1;
  if ( h == b->height )
    return;
  rlc_attach_view(b);

  int keep = count < h ? count : h;
  int drop = count - keep;
  RlcTextLine lines = rlc_malloc(sizeof(rlc_text_line) * h);

  if ( !lines )
    return;
  memset(lines, 0, sizeof(rlc_text_line) * h);
  for(int i=0; i<h; i++)
  { lines[i].adjusted = true;
    lines[i].line_no  = i;
  }

  bool at_end = b->window_start == rlc_last_window_start(b);
  for(int i=0, l=b->first; i<drop; i++, l=NextLine(b, l))
    rlc_expire_blocks(b, l);		/* oldest first, as it wants */

  if ( rlc_remap_line(b, b->sel_start_line, drop) == LINE_DROPPED ||
       rlc_remap_line(b, b->sel_end_line,   drop) == LINE_DROPPED )
  { b->sel_org_line = b->sel_start_line = b->sel_end_line = b->first;
    b->sel_org_char = b->sel_start_char = b->sel_end_char = 0;
    b->sel_anchored = false;
  }
  b->sel_org_line   = rlc_remap_kept(b, b->sel_org_line,   drop);
  b->sel_start_line = rlc_remap_kept(b, b->sel_start_line, drop);
  b->sel_end_line   = rlc_remap_kept(b, b->sel_end_line,   drop);
  b->caret_y        = rlc_remap_kept(b, b->caret_y,        drop);
  b->window_start   = rlc_remap_kept(b, b->window_start,   drop);
  b->input_line     = rlc_remap_line(b, b->input_line,     drop);
  b->isearch.origin_line     = rlc_remap_kept(b, b->isearch.origin_line,
						drop);
  b->isearch.base_line       = rlc_remap_kept(b, b->isearch.base_line,
						drop);
  b->isearch.window_start    = rlc_remap_kept(b, b->isearch.window_start,
						drop);
  b->isearch.held_start_line = rlc_remap_kept(b, b->isearch.held_start_line,
						drop);
  b->isearch.held_end_line   = rlc_remap_kept(b, b->isearch.held_end_line,
						drop);
  b->caret_asked.valid = false;		/* only during a mouse gesture */

  if ( ti && notNil(ti->blocks) )
  { Cell cl;

    for_cell(cl, ti->blocks)
    { RlcAnchors a = ((TerminalBlock)cl->value)->anchors;

      if ( a )
      { a->prompt_line = rlc_remap_line(b, a->prompt_line, drop);
	a->input_line  = rlc_remap_line(b, a->input_line,  drop);
	a->output_line = rlc_remap_line(b, a->output_line, drop);
	a->end_line    = rlc_remap_line(b, a->end_line,    drop);
      }
    }
  }

  int l = b->first;			/* move the lines */
  for(int i=0; i<count; i++, l=NextLine(b, l))
  { if ( i < drop )
    { rlc_free_line(b, l);
    } else
    { lines[i-drop] = b->lines[l];
      lines[i-drop].line_no = i-drop;
      memset(&b->lines[l], 0, sizeof(b->lines[l]));
    }
  }
  for(int i=0; i<b->height; i++)	/* the slots outside the ring */
    rlc_free_line(b, i);
  rlc_free(b->lines);

  b->lines  = lines;
  b->height = h;
  b->first  = 0;
  b->last   = keep-1;
  b->window_start = ( at_end ? rlc_last_window_start(b)
			     : rlc_clamp_window_start(b, b->window_start) );
  b->changed |= CHG_CARET|CHG_CHANGED|CHG_CLEAR;

  rlc_check_assertions(b);
}


static void
rlc_keep_end_in_view(RlcData b, bool at_end)
{ if ( at_end )
    b->window_start = rlc_last_window_start(b);
}


		 /*******************************
		 *     THE VIEW AND THE SCREEN	*
		 *******************************/

/* The window shows the screen of the client -- the rows it addresses
 * with cursor motion -- unless the user scrolled the view away from it.
 * Then b->detached is true and b->screen_start is where the screen
 * starts.  Output always goes to the screen: while it is processed,
 * b->window_start is the screen and b->view_start holds the view, which
 * rlc_end_output() puts back.  Without this, a client that positions
 * the cursor wrote into the scroll back the user was reading, and
 * erasing the display dropped the lines below the view.
 *
 * ->scroll_on_output says whether output brings a view the user
 * scrolled back to the screen.  Scrolling back to the bottom or sending
 * input to the client does so anyway.
 */

/* Rows from the start of the buffer to `line', to compare positions */

static int
rlc_view_pos(RlcData b, int line)
{ return rlc_view_count(b, b->first, line);
}


static void
rlc_attach_view(RlcData b)
{ if ( b->detached )
  { b->detached = false;
    b->window_start = b->screen_start;
    b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
  }
}


/** The user moves the view to `start'.  Moving it onto the screen, or
 * as far down as it goes, attaches it to the screen again.
 */

static void
rlc_set_view(RlcData b, int start)
{ if ( !b->detached )
    b->screen_start = b->window_start;
  b->window_start = start;
  b->detached = true;

  int view   = rlc_view_pos(b, start);
  int screen = rlc_view_pos(b, b->screen_start);
  if ( view == screen ||
       (view < screen && start == rlc_max_window_start(b)) )
    rlc_attach_view(b);
}


/** Input for the client brings a view the user scrolled back to the
 * screen, where the client echoes it.  A view past the end of the
 * screen (->scroll_past_end) already shows where the input goes.
 */

static void
rlc_input_to_screen(RlcData b)
{ if ( b->detached && !b->in_output &&
       rlc_view_pos(b, b->window_start) < rlc_view_pos(b, b->screen_start) )
  { rlc_attach_view(b);
    rlc_request_redraw(b);
    rlc_update_scrollbar(b);
  }
}


static void
rlc_begin_output(RlcData b)
{ if ( b->in_output )
    return;
  b->in_output = true;

  if ( rlc_isearching(b) && !b->detached )
  { b->screen_start = b->window_start;	/* the user is driving the view */
    b->detached = true;
  }
  if ( b->detached )
  { TerminalImage ti = b->object;

    if ( ti->scroll_on_output == ON && !rlc_isearching(b) )
    { rlc_attach_view(b);
    } else
    { b->view_start = b->window_start;
      b->window_start = b->screen_start;
    }
  }
}


/** Put back the view the user was looking at.  It goes if the output
 * took it away: a full screen application started, or its lines
 * dropped out of the scroll back.  A view past the end of the screen
 * stays as long as it shows the caret.  Returns true if the window
 * must be painted again.
 */

static bool
rlc_end_output(RlcData b)
{ if ( !b->in_output )
    return false;
  b->in_output = false;
  if ( !b->detached )
    return false;

  int view = b->view_start;

  b->screen_start = b->window_start;
  if ( rlc_alt_screen(b) || !rlc_between(b, b->first, b->last, view) )
  { b->detached = false;
  } else
  { int vpos = rlc_view_pos(b, view);
    int spos = rlc_view_pos(b, b->screen_start);

    if ( vpos < spos )
    { b->window_start = rlc_clamp_window_start(b, view);
      b->detached = (b->window_start != b->screen_start);
    } else if ( vpos > spos &&
	      rlc_view_count(b, view, b->caret_y) < b->window_size )
      b->window_start = view;
    else
      b->detached = false;
  }

  b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
  return true;
}


		 /*******************************
		 *    ANSI SEQUENCE HANDLING	*
		 *******************************/

/** Row of `line' counted from the top of the window.
 *
 * Lines above the window (i.e., in the scroll back) give a number well
 * past the last row rather than a negative one, so a single test
 * against the height of the window rejects both.
 */

static int
rlc_window_row(RlcData b, int line)
{ return rlc_view_count(b, b->window_start, line);
}


/** First line of the scrolling region (DECSTBM, `CSI r').  The region
 * is rows of the window, and a closed fold takes lines off those: all
 * that has to do with the region counts rows.
 */

static int
rlc_region_start(RlcData b)
{ return rlc_view_line_at_row(b, b->scroll_top);
}


/** True if the scrolling region is a part of the window rather than
 * all of it.  Text reaching the bottom of such a region scrolls the
 * region alone; the window as a whole scrolls into the scroll back.
 */

static bool
rlc_has_region(RlcData b)
{ return b->scroll_top > 0 || b->scroll_bottom < b->window_size-1;
}


/** Last line of the scrolling region.
 *
 * Lines below `b->last' do not exist yet: when the region is not
 * filled, `grow' asks for up to that many new lines at the end so
 * content scrolled down has somewhere to go.  The result is the last
 * line that may be written, which is the last line of the region if
 * the buffer reaches that far and `b->last' otherwise.
 */

static int
rlc_region_bottom(RlcData b, int grow)
{ int rows = rlc_window_row(b, b->last)+1;

  for(int room = b->scroll_bottom+1 - rows; grow > 0 && room > 0; grow--, room--)
  { rlc_add_line(b);
    rows++;
  }

  if ( rows > b->scroll_bottom )
    return rlc_view_add(b, b->window_start, b->scroll_bottom);

  return b->last;
}


/** Number of lines from `line' to `bottom', or 0 if `line' is not in
 * the scrolling region.
 */

static int
rlc_region_size(RlcData b, int line, int bottom)
{ int row = rlc_window_row(b, line);

  if ( row < b->scroll_top || row > b->scroll_bottom )
    return 0;
  int rows = rlc_view_count(b, line, bottom)+1;

  return rows > b->window_size ? 0 : rows;	/* `line' past `bottom' */
}


/* A row up or down: the line before or after `line' that is not in a
 * closed fold.
 */

static int
rlc_view_step(RlcData b, int line, int step)
{ return step > 0 ? rlc_view_next(b, line) : rlc_view_add(b, line, -1);
}

/* Clear a line of the scrolling region, keeping the fold marker of its
 * slot (see rlc_scroll_region()).
 */

static void
rlc_region_clear_line(RlcData b, int line, bool free)
{ bool head = b->lines[line].fold_head;

  if ( free )
    rlc_free_line(b, line);
  else
    rlc_reinit_line(b, line);
  b->lines[line].fold_head = head;
}


/** Scroll the part of the screen from `line' to the bottom of the
 * scrolling region.
 *
 * If `shift' is positive, insert that many empty lines at `line',
 * moving the content down and discarding what is pushed past the
 * bottom (ANSI IL).  If it is negative, delete that many lines at
 * `line', moving the content below up and leaving empty lines at the
 * bottom (ANSI DL).  Both are the same walk over the region, run from
 * opposite ends: copying towards the end content moves to means each
 * line is read before it is overwritten.
 *
 * As in xterm, the empty lines take the current background colour
 * (`bce'), as does a line a line feed scrolls into the window (see
 * rlc_caret_down()).
 *
 * What moves is the rows.  The lines a closed fold hides between them
 * stay where they are, and so do the fold bits: they belong to the
 * slot, which is what the anchors of a block name, and not to the text
 * that passes through it.  Moving lines rather than rows scrolled what
 * a fold hides into the window.
 */

static void
rlc_scroll_region(RlcData b, int line, int shift)
{ int bottom = rlc_region_bottom(b, shift);
  int rows   = rlc_region_size(b, line, bottom);
  int count  = shift > 0 ? shift : -shift;

  if ( rows == 0 )
    return;
  if ( count > rows )
    count = rows;
  int move = rows - count;		/* lines that survive */
  int from = shift > 0 ? bottom : line;	/* end we copy towards */
  int step = shift > 0 ? -1 : 1;
  int off  = shift > 0 ? -count : count;	/* destination to source */

  int l = from;
  for(int i=0; i<count; i++)		/* lines that leave the region */
  { rlc_region_clear_line(b, l, true);
    l = rlc_view_step(b, l, step);
  }

  int dst = from;
  int src = rlc_view_add(b, from, off);
  for(int i=0; i<move; i++)
  { bool head = b->lines[dst].fold_head;

    b->lines[dst] = b->lines[src];
    b->lines[dst].line_no = dst;
    b->lines[dst].fold_head = head;
    b->lines[dst].changed |= CHG_CHANGED;
    dst = rlc_view_step(b, dst, step);
    src = rlc_view_step(b, src, step);
  }
  for(int i=0; i<count; i++)		/* the new empty lines */
  { rlc_region_clear_line(b, dst, false);
    rlc_erase_tail(b, &b->lines[dst], true); /* bce: takes the background */
    dst = rlc_view_step(b, dst, step);
  }

  b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
}


/** Scroll the region up (SU, `CSI Ps S').
 *
 * The caret does not move.  Scrolling the whole window pushes the
 * lines that leave the top into the scroll back, as a line feed on the
 * last row does; a region, or the alternate screen, has nowhere to put
 * them and drops them.
 */

static void
rlc_scroll_up(RlcData b, int count)
{ if ( rlc_has_region(b) || b->saved.lines ||
       rlc_window_row(b, b->last)+1 < b->window_size )
  { rlc_scroll_region(b, rlc_region_start(b), -count);
  } else
  { int row = rlc_window_row(b, b->caret_y);
    int x = b->caret_x;

    b->caret_y = rlc_view_add(b, b->window_start, b->window_size-1);
    rlc_caret_down(b, count);		/* scrolls the window along */
    b->caret_y = rlc_view_add(b, b->window_start, row);
    b->caret_x = x;
    b->changed |= CHG_CARET;
  }
}


/** Scroll the region down (SD, `CSI Ps T').  What leaves the bottom is
 * gone; a terminal does not pull the scroll back onto the screen.
 */

static void
rlc_scroll_down(RlcData b, int count)
{ rlc_scroll_region(b, rlc_region_start(b), count);
}


/** Soft terminal reset (DECSTR, `CSI ! p').  Puts the modes, the
 * attributes and the character sets back to their defaults, leaving
 * the screen and the tab stops alone.  It is part of terminfo's `is2',
 * so this runs whenever a full screen application starts.
 *
 * DEC resets autowrap here; xterm leaves it on, and so do we: `am' is
 * what its terminfo entry promises and an application that sends `is2'
 * does not expect to have lost it.
 */

static void
rlc_soft_reset(RlcData b)
{ rlc_link_end(b);
  rlc_ellipsis_end(b);
  b->scroll_top       = 0;
  b->scroll_bottom    = b->window_size-1;
  b->sgr_flags        = TF_DEFAULT;
  b->insert_mode      = false;
  b->autowrap         = true;
  b->app_escape       = false;
  b->app_keypad_mode  = false;
  b->G0               = G_ASCII;
  b->G1               = G_ASCII;
  b->shift_in         = false;
  b->cursor.saved     = false;
  b->hide_caret       = false;
  changed_caret(b);
}


/** Hard terminal reset (RIS, `ESC c').  As DECSTR, but it also gives
 * back the normal screen, the default tab stops and an empty window.
 */

static void
rlc_reset(RlcData b)
{ if ( b->saved.lines )
    rlc_restore_screen(b);
  rlc_soft_reset(b);
  rlc_init_tabs(b);
  b->bracketed_paste_mode = false;
  b->prompt_marks         = false;
  b->input_active         = false;
  b->input_continued      = false;
  rlc_drop_blocks(b);
  b->focus_inout_events   = false;
  b->alt_scroll           = true;
  b->mouse_tracking       = 0;
  b->mouse_encoding       = 0;
  b->mouse_col            = -1;
  b->mouse_row            = -1;
  b->last_char            = 0;
  rlc_erase_display(b);
}


static void
rlc_need_arg(RlcData b, int arg, int def)
{ if ( b->argc < arg )
  { b->argv[arg-1] = def;
    b->argc = arg;
  }
}


static void
rlc_caret_up(RlcData b, int arg)
{ if ( arg > 0 )			/* in rows, as rlc_caret_down() */
    b->caret_y = rlc_view_add(b, b->caret_y, -arg);

  b->changed |= CHG_CARET;
}


/** Move caret up.  When already on first line, push screen down
 *  one line and clean first line.  Bound to `\eM`
 */

static void
rlc_reverse_index(RlcData b)
{ if ( rlc_window_row(b, b->caret_y) == b->scroll_top )
  { rlc_scroll_region(b, b->caret_y, 1);
  } else
  { b->caret_y = rlc_view_add(b, b->caret_y, -1);
    b->changed |= CHG_CARET;
  }
}


static void
rlc_caret_down(RlcData b, int arg)
{ while ( arg-- > 0 )
  { if ( rlc_has_region(b) &&
	 rlc_window_row(b, b->caret_y) == b->scroll_bottom )
    { rlc_scroll_region(b, rlc_region_start(b), -1);
      continue;				/* the caret stays where it is */
    }
    if ( b->caret_y == b->last )
    { rlc_add_line(b);			/* rlc_open_line() clears its flags */
      if ( rlc_window_row(b, b->last) >= b->window_size )
	rlc_erase_tail(b, &b->lines[b->last], true); /* scrolls in: bce */
    }
    /* A row down, not a line: the lines a closed fold hides are not on
     * the screen the client writes to.  Stepping into them is what
     * `top' did, which homes the caret and writes its rows with a
     * newline after each: everything below the first row went into
     * the fold and the window kept showing the session under it.
     */
    b->caret_y = rlc_view_next(b, b->caret_y);
    /* Do NOT clear softreturn here.  Moving the caret says nothing
     * about how the line it lands on ends, and a client that walks
     * down its input with newlines -- libedit going to the end of a
     * wrapped line, or from one display row to the next -- would turn
     * every continuation into a hard break.  Rewrapping on the next
     * resize then reflows the pieces separately and leaves parts of
     * the old layout on the screen.  The flag belongs to the content:
     * rlc_put() sets it when a line wraps, rlc_erase_line() clears it
     * when the tail that wrapped is erased.
     */
  }
  b->changed |= CHG_CARET;
					/* scroll?  In rows: a closed fold
					   takes lines off the window and
					   counting them scrolled a window
					   that still had room for the
					   caret */
  int row = rlc_window_row(b, b->caret_y);
  if ( row >= b->window_size )
  { if ( b->saved.lines )
    { rlc_shift_up(b, row-(b->window_size-1));
      b->caret_y = rlc_add_lines(b, b->window_start, b->window_size-1);
    } else				/* the screen: see rlc_begin_output() */
    { b->window_start = rlc_view_add(b, b->caret_y, -(b->window_size-1));
      b->changed |= CHG_CHANGED|CHG_CLEAR;
    }
  }

  rlc_check_assertions(b);
}


/* The visual column the caret is on, with a pending wrap resolved.
 *
 * A character written in the last column leaves the caret one column
 * past the right margin, so that a combining mark still attaches to it
 * and the wrap happens only when the next base arrives -- see rlc_put().
 * That position is not one the client can be told about or move from:
 * to everything below, the caret is on the last column.  ECMA-48 says
 * so as well, which is why cursor motion cancels the pending wrap:
 * `CSI C' at the right margin stays there rather than stepping over it.
 */

static int
rlc_caret_vcol(RlcData b)
{ int vcol = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);

  return vcol >= b->width ? b->width-1 : vcol;
}


/* Put the caret on a visual column of the line it is on.  Cells and
 * columns only match 1:1 for plain narrow content, so moving between
 * lines is a matter of columns: the same column is a different cell on
 * a line that holds combining marks or wide characters.
 */

static void
rlc_caret_to_vcol(RlcData b, int vcol)
{ b->caret_x = rlc_vcol_to_cell(&b->lines[b->caret_y],
				Bounds(vcol, 0, b->width-1));
  if ( b->caret_x > LINE_CELL_CAPACITY(b) - 1 )
    b->caret_x = LINE_CELL_CAPACITY(b) - 1;

  b->changed |= CHG_CARET;
}


/* Cursor motion stops at the edge of the line.
 *
 * Only writing a character wraps: ECMA-48 has CUF not pass the last
 * column, and a terminal without `bw' does not take a backspace in
 * column 0 to the line above.
 *
 * Wrapping on a cursor motion also marked the row it left as
 * soft-wrapped, so a later rewrap read two rows as one line and the
 * screen filled with duplicated text.
 *
 * Motion is by VISUAL columns, not cells.  An NFD cluster takes
 * several cells but one visual column, so cell-indexed arithmetic
 * would move the caret by a fraction of a column for combining
 * content.  Wide-char right-half placeholders are their own visual
 * column (a `\b` steps through a wide char in two halves).
 */

static void
rlc_cursor_forward(RlcData b, int arg)
{ b->caret_x = rlc_vcol_to_cell(&b->lines[b->caret_y], rlc_caret_vcol(b));

  while(arg-- > 0)
  { RlcTextLine tl = &b->lines[b->caret_y];
    int cur_vcol = rlc_cell_to_vcol(tl, b->caret_x);
    int new_vcol = cur_vcol + 1;

    if ( new_vcol >= b->width )
      break;				/* at the right edge; stay there */
    b->caret_x = rlc_vcol_to_cell(tl, new_vcol);
  }

  b->changed |= CHG_CARET;
}


static void
rlc_caret_backward(RlcData b, int arg)
{ tlog("rlc_caret_backward(arg=%d) entry caret_x=%d caret_y=%d\n",
       arg, b->caret_x, b->caret_y);
  while(arg-- > 0)
  { RlcTextLine tl = &b->lines[b->caret_y];
    int cur_vcol = rlc_cell_to_vcol(tl, b->caret_x);
    if ( cur_vcol == 0 )
      break;				/* at the left edge; stay there */
    b->caret_x = rlc_vcol_to_cell(tl, cur_vcol - 1);
  }

  b->changed |= CHG_CARET;
  tlog("rlc_caret_backward exit  caret_x=%d caret_y=%d\n",
       b->caret_x, b->caret_y);
}


static void
rlc_cariage_return(RlcData b)
{ b->caret_x = 0;

  b->changed |= CHG_CARET;
}


		 /*******************************
		 *	     TAB STOPS		*
		 *******************************/

#define TAB_MAP_COLS ((int)sizeof(((RlcData)0)->tabs)*8)

static bool
rlc_is_tab_stop(RlcData b, int col)
{ if ( col < 0 || col >= TAB_MAP_COLS )
    return col%8 == 0;			/* past the map: the default */

  return (b->tabs[col/8] & (1<<(col%8))) != 0;
}


static void
rlc_init_tabs(RlcData b)
{ memset(b->tabs, 0, sizeof(b->tabs));
  for(int col=0; col<TAB_MAP_COLS; col += 8)
    b->tabs[col/8] |= 1<<(col%8);
}


static void
rlc_set_tab(RlcData b, int col, bool set)
{ if ( col >= 0 && col < TAB_MAP_COLS )
  { if ( set )
      b->tabs[col/8] |=  (1<<(col%8));
    else
      b->tabs[col/8] &= ~(1<<(col%8));
  }
}


/** Move the caret to a visual column of the current line.  `fill' says
 * to write out the columns it passes over as spaces, which is what a
 * tab does: the text it moved over is on the screen, and the caret can
 * only sit where the line reaches.
 */

static void
rlc_caret_to_column(RlcData b, int col, bool fill)
{ RlcTextLine tl = &b->lines[b->caret_y];

  b->caret_x = rlc_vcol_to_cell(tl, col);
  if ( fill && tl->size < b->caret_x )
  { rlc_unadjust_line(b, b->caret_y);
    tl = &b->lines[b->caret_y];

    while ( tl->size < b->caret_x )
    { text_char *tc = &tl->text[tl->size++];

      tc->code  = ' ';
      tc->flags = b->sgr_flags;
      tc->flags.width = 1;
    }
    tl->changed |= CHG_CHANGED;
  }

  b->changed |= CHG_CARET;
}


/** The next tab stop after `col', never past the last column. */

static int
rlc_next_tab_stop(RlcData b, int col)
{ int to = col+1;

  while( to < b->width-1 && !rlc_is_tab_stop(b, to) )
    to++;

  return to > b->width-1 ? b->width-1 : to;
}


/** Horizontal tab: write out the columns up to the next tab stop.
 */

static void
rlc_tab(RlcData b)
{ int col = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);

  rlc_caret_to_column(b, rlc_next_tab_stop(b, col), true);
}


/** Cursor forward tabulation (CHT) and backward tabulation (CBT) move
 * the caret over the same stops without writing anything.
 */

static void
rlc_forward_tabs(RlcData b, int count)
{ int col = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);

  while(count-- > 0)
    col = rlc_next_tab_stop(b, col);

  rlc_caret_to_column(b, col, false);
}


static void
rlc_back_tabs(RlcData b, int count)
{ int col = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);

  while(count-- > 0 && col > 0)
  { col--;
    while( col > 0 && !rlc_is_tab_stop(b, col) )
      col--;
  }

  rlc_caret_to_column(b, col, false);
}


/**
 * @param x is the 0-based column
 * @param y is the 0-based row
 */

static void
rlc_set_caret(RlcData b, int x, int y)
{ int cy = rlc_window_row(b, b->caret_y);

  y = Bounds(y, 0, b->window_size);

  /* The client names a row of the window.  Counting lines put the caret
   * in the text a closed fold hides, where what it wrote next never
   * showed; below the last row there are no lines yet and no fold can
   * be in the way, so getting there is a matter of adding them.
   */
  if ( y <= rlc_window_row(b, b->last) )
    b->caret_y = rlc_view_add(b, b->window_start, y);
  else
    rlc_caret_down(b, y-cy);

  /* ANSI CUP/HVP passes a visual column — map to the cell index that
   * holds the first code point of that visual column's grapheme.
   * Do NOT clamp to b->width-1: cells and visual columns only match
   * 1:1 for plain narrow content; combining marks and wide chars push
   * the cell index past width-1 for the same visual column. */
  int vcol = Bounds(x, 0, b->width-1);
  b->caret_x = rlc_vcol_to_cell(&b->lines[b->caret_y], vcol);
  if ( b->caret_x > LINE_CELL_CAPACITY(b) - 1 )
    b->caret_x = LINE_CELL_CAPACITY(b) - 1;

  b->changed |= CHG_CARET;
}


static void
rlc_set_caret_x(RlcData b, int x)
{ tlog("rlc_set_caret_x(x=%d) entry caret_x=%d width=%d\n",
       x, b->caret_x, b->width);
  /* CSI G (HPA) uses 1-based visual columns.  Map the target visual
     column to a cell index via rlc_vcol_to_cell; do NOT clamp the
     result to b->width-1, because lines with combining marks or wide
     chars legitimately have cell indices that exceed the visual
     width (a base + combining mark takes 2 cells for 1 column). */
  int vcol = Bounds(x-1, 0, b->width-1);
  b->caret_x = rlc_vcol_to_cell(&b->lines[b->caret_y], vcol);
  if ( b->caret_x > LINE_CELL_CAPACITY(b) - 1 )
    b->caret_x = LINE_CELL_CAPACITY(b) - 1;

  b->changed |= CHG_CARET;
  tlog("rlc_set_caret_x exit caret_x=%d\n", b->caret_x);
}


static void
rlc_save_caret_position(RlcData b)
{ b->scaret_y = rlc_window_row(b, b->caret_y);	/* a row, as DECSC */
  /* Save the VISUAL column so rlc_restore_caret_position (which goes
   * through rlc_set_caret) restores to the same visual position even
   * if the line contents have changed meanwhile. */
  b->scaret_x = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);
}


static void
rlc_restore_caret_position(RlcData b)
{ rlc_set_caret(b, b->scaret_x, b->scaret_y);
}


/** Save the cursor (DECSC, `ESC 7').  Where `CSI s' saves the position
 * alone, this also saves the attributes and the character sets, as the
 * VT100 does.
 */

static void
rlc_save_cursor(RlcData b)
{ b->cursor.x        = rlc_cell_to_vcol(&b->lines[b->caret_y], b->caret_x);
  b->cursor.y        = rlc_window_row(b, b->caret_y);
  b->cursor.sgr      = b->sgr_flags;
  b->cursor.G0       = b->G0;
  b->cursor.G1       = b->G1;
  b->cursor.shift_in = b->shift_in;
  b->cursor.saved    = true;
}


/** Restore the cursor (DECRC, `ESC 8').  Without a saved cursor the
 * VT100 goes home with everything at its default, which is also what
 * we do after a reset.
 */

static void
rlc_restore_cursor(RlcData b)
{ if ( b->cursor.saved )
  { rlc_set_caret(b, b->cursor.x, b->cursor.y);
    b->sgr_flags = b->cursor.sgr;
    b->G0        = b->cursor.G0;
    b->G1        = b->cursor.G1;
    b->shift_in  = b->cursor.shift_in;
  } else
  { rlc_set_caret(b, 0, 0);
    b->sgr_flags = TF_DEFAULT;
    b->G0        = G_ASCII;
    b->G1        = G_ASCII;
    b->shift_in  = false;
  }
  b->sgr_flags.link = rlc_in_link(b);	/* OSC 8 is not part of the cursor */
}


/** Put the window back on the oldest slots of the ring.
 *
 * The slots still hold whatever was written in them, and the redraw
 * paints a whole window from `window_start' without stopping at
 * `last': emptying the buffer means emptying its lines.
 */

static void
rlc_restart_buffer(RlcData b)
{ b->window_start = b->first = b->last = 0;
  b->detached = false;

  rlc_drop_blocks(b);
  for(int i=0; i<b->height; i++)
    rlc_free_line(b, i);
}


/** Erase saved lines (ED 3): let go of the scroll back.  If that leaves
 * nothing on the screen either we start the ring over, which is what
 * `clear' hit: it sends ED 2 before ED 3, so the window was already
 * empty here and the old text of the slots we land on came back.
 */

static void
rlc_erase_saved_lines(RlcData b)
{ if ( rlc_alt_screen(b) )		/* the scroll back is the normal
					   screen's, and this one has none */
    return;

  if ( b->last == b->window_start )
  { int row = rlc_window_row(b, b->caret_y);

    rlc_restart_buffer(b);
    b->caret_y = rlc_add_lines(b, b->window_start, row);
    b->changed |= CHG_CHANGED|CHG_CLEAR|CHG_CARET;
  } else
  { b->first = b->window_start;
    rlc_sweep_blocks(b);
  }
}

/** Drop the lines from `line' to the last one of the buffer.
 *
 * A line beyond `b->last' does not exist, but it is still in the ring
 * and both the painter and <-row walk the ring: unless we let go of
 * its text it stays on the screen.
 */

static void
rlc_drop_lines_below(RlcData b, int line)
{ while( line != b->last )
  { line = NextLine(b, line);
    rlc_free_line(b, line);
  }
}


static void
rlc_erase_display(RlcData b)
{ rlc_drop_lines_below(b, b->window_start);
  rlc_free_line(b, b->window_start);
  b->last = b->window_start;

  if ( rlc_alt_screen(b) )
  { /* The erase of an application on the alternate screen, over lines the
     * normal screen is coming back to.  Starting the ring over would move
     * them and sweeping would let go of the blocks that name them; only
     * the folds go, having nothing left to hide.
     */
    rlc_restamp_folds(b);
  } else
  { if ( b->first == b->window_start )	/* no saved lines: start over */
      rlc_restart_buffer(b);		/* this is what `cls' hit: ED 3
					 * leaves no saved lines, so ED 2
					 * takes this branch and the
					 * banner of the session came
					 * back with the next prompt
					 * written over it. */
    rlc_sweep_blocks(b);		/* the marks on the lines it erased
					   have nothing left to name */
  }

  b->changed |= CHG_CHANGED|CHG_CLEAR|CHG_CARET;

  rlc_set_caret(b, 0, 0);
}


/** Overwrite the cells [from,to) with spaces in the current SGR flags.
 *
 * A cell that stays on the line takes the background colour along
 * (`bce'), which the cells dropped by truncation cannot: this terminal
 * holds lines of the length they were written to, so that copying a
 * row does not pick up the blanks to the right of its text.
 */

static void
rlc_blank_cells(RlcData b, RlcTextLine tl, int from, int to)
{ if ( to > tl->size )
    to = tl->size;

  for(int i=from; i<to; i++)
  { text_char *tc = &tl->text[i];

    tc->code  = ' ';
    tc->flags = b->sgr_flags;
    tc->flags.width = 1;
  }

  tl->changed |= CHG_CHANGED;
}


/** Record the erase of the tail of a line, which has been truncated
 * already.  If `bce' holds and a background colour is in effect, the
 * cells to the right of the text are painted in it.
 */

static void
rlc_erase_tail(RlcData b, RlcTextLine tl, bool bce)
{ if ( bce && b->sgr_flags.bg != PAL_DEFAULT )
  { tl->eol_flags       = b->sgr_flags;
    tl->eol_flags.width = 1;
    tl->eol_flags.link  = 0;		/* no href covers the padding */
    tl->eol_erased      = true;
  } else
  { tl->eol_erased      = false;
  }

  tl->softreturn = false;		/* what wrapped is gone */
  tl->changed |= CHG_CHANGED|CHG_CLEAR;
}


/** Erase in line (EL): 0 erases from the caret to the end of the line,
 * 1 from the start of the line up to and including the caret and 2 the
 * whole line.  The caret does not move.
 *
 * If a background colour is in effect the erased cells take it along
 * (_background colour erase_, `bce'), which is how a coloured block is
 * made to extend to the right margin.  The cells dropped by truncation
 * cannot carry it: this terminal holds lines of the length they were
 * written to, so that copying a row does not pick up the blanks to the
 * right of its text.  We therefore record the erase on the line and let
 * rlc_paint_text() apply it to the padding it generates.  See
 * rlc_eol_flags().
 */

static void
rlc_erase_line(RlcData b, int mode)
{ RlcTextLine tl = &b->lines[b->caret_y];
  bool bce;				/* does the tail take the colour? */

  switch(mode)
  { case 0:
      /* If the caret sits beyond the text, the cells in between keep
	 what they show: the background of an earlier erase or the
	 default.  The single colour we record for the tail cannot
	 express both, so we write out these cells if they differ. */
      if ( b->caret_x > tl->size &&
	   (tl->eol_erased || b->sgr_flags.bg != PAL_DEFAULT) )
	tl = rlc_prepare_line(b, b->caret_y);
      bce = b->caret_x <= tl->size;
      if ( b->caret_x < tl->size )
	tl->size = b->caret_x;
      break;
    case 1:
      rlc_blank_cells(b, tl, 0,
		      rlc_cluster_next(tl, rlc_snap_start(tl, b->caret_x)));
      return;				/* the tail of the line stays */
    case 2:
      bce = true;
      tl->size = 0;
      break;
    default:
      return;
  }

  rlc_erase_tail(b, tl, bce);
}

/** Flags to paint the cells to the right of the text of a line with.
 *
 * These cells are not stored in the line (see rlc_erase_line()), so they
 * are generated by rlc_paint_text() and are invisible to
 * rlc_read_from_window(), i.e., copying a row yields its text without
 * trailing blanks.
 */

static text_flags
rlc_eol_flags(const RlcTextLine tl)
{ if ( tl->eol_erased )
    return tl->eol_flags;

  return TF_DEFAULT;
}


/** Erase in display (ED) 1: from the top of the screen up to and
 * including the caret.
 */

static void
rlc_erase_above(RlcData b)
{ for(int line = b->window_start; line != b->caret_y; line = NextLine(b, line))
  { RlcTextLine tl = &b->lines[line];

    tl->size = 0;
    rlc_erase_tail(b, tl, true);
    if ( line == b->last )		/* the caret is off screen */
      return;
  }

  rlc_erase_line(b, 1);
  b->changed |= CHG_CHANGED|CHG_CLEAR;
}


/** Erase characters (ECH): blank `count' columns at the caret without
 * moving what follows them.  Erasing whole grapheme clusters can free
 * cells (the combining marks of an erased cluster are gone), so the
 * tail of the line moves up to keep the columns aligned.
 */

static void
rlc_erase_chars(RlcData b, int count)
{ RlcTextLine tl = rlc_prepare_line(b, b->caret_y);
  int cx = rlc_snap_start(tl, b->caret_x);
  int cells = 0;			/* cells the erased clusters take */
  int cols = 0;				/* and the columns they occupy */
  int p = cx;

  while ( cols < count && p < tl->size )
  { int next = rlc_cluster_next(tl, p);

    for(int i=p; i<next; i++)
      cols += tc_display_width(&tl->text[i]);
    cells = next - cx;
    p = next;
  }
					/* a cluster erases as a whole, so
					   `cols' can pass `count' */
  if ( cells > cols )			/* the marks we erased freed cells */
  { for(int i=cx+cols; i<tl->size-(cells-cols); i++)
      tl->text[i] = tl->text[i+cells-cols];
    tl->size -= cells-cols;
  }
  rlc_blank_cells(b, tl, cx, cx+cols);
  b->caret_x = cx;
}


static void
rlc_clear_from_cursor(RlcData b)
{ rlc_erase_line(b, 0);
  rlc_drop_lines_below(b, b->caret_y);
  b->last = b->caret_y;
  /* If we just collapsed the buffer to a single line parked at a
   * non-zero ring-position, compact to line 0 so the origin
   * invariant (first == last implies first == 0) holds.  Otherwise
   * rlc_check_assertions aborts on the next escape.  Move the text
   * pointer by shallow copy and zero the source to avoid a
   * double-free; move window_start / caret_y along with it. */
  if (b->first == b->last && b->first != 0) {
    RlcTextLine src = &b->lines[b->first];
    b->lines[0] = *src;
    b->lines[0].line_no = 0;
    memset(src, 0, sizeof(*src));
    src->line_no = b->first;
    if (b->window_start == b->first)
      b->window_start = 0;
    if (b->caret_y == b->first)
      b->caret_y = 0;
    b->first = 0;
    b->last = 0;
  }
  if ( !rlc_alt_screen(b) )
    rlc_sweep_blocks(b);		/* the lines below the caret are
					 * gone; a block that lived only
					 * there has nothing left to name.
					 * This is the `cl' of a Windows
					 * client: libedit's fake termcap
					 * clears with CUP home + ED 0.
					 *
					 * Not on the alternate screen: what
					 * it erases is its own, and the
					 * blocks name the normal screen's
					 * lines under it, which are coming
					 * back.  Sweeping them there is
					 * `less' losing the folds of the
					 * session it was started from. */
  b->changed |= CHG_CHANGED|CHG_CLEAR|CHG_CARET;
}

static void
rlc_sgr(RlcData b, int sgr)
{ if ( sgr == 0 )
  { b->sgr_flags = TF_DEFAULT;
    b->sgr_flags.link = rlc_in_link(b);	/* OSC 8 is not an SGR attribute */
  } else if ( sgr >= 30 && sgr <= 39 )
  { b->sgr_flags.fg = sgr == 39 ? PAL_DEFAULT : sgr-30;
  } else if ( sgr >= 40 && sgr <= 49 )
  { b->sgr_flags.bg = sgr == 49 ? PAL_DEFAULT : sgr-40;
  } else if ( sgr >= 90 && sgr <= 99 )
  { b->sgr_flags.fg = sgr == 99 ? PAL_DEFAULT : sgr-90+8;
  } else if ( sgr >= 100 && sgr <= 109 )
  { b->sgr_flags.bg = sgr == 109 ? PAL_DEFAULT : sgr-100+8;
  } else if ( sgr == 1 )
  { b->sgr_flags.bold = 1;
  } else if ( sgr == 3 )
  { b->sgr_flags.italic = 1;
  } else if ( sgr == 4 )
  { b->sgr_flags.underline = 1;
  } else if ( sgr == 7 )
  { b->sgr_flags.inverse = 1;
  } else if ( sgr == 9 )
  { b->sgr_flags.strike = 1;
  } else if ( sgr == 22 )	/* also clears "faint" */
  { b->sgr_flags.bold = 0;
  } else if ( sgr == 23 )	/* also clears "fraktur", which we never set */
  { b->sgr_flags.italic = 0;
  } else if ( sgr == 24 )
  { b->sgr_flags.underline = 0;
  } else if ( sgr == 27 )
  { b->sgr_flags.inverse = 0;
  } else if ( sgr == 29 )
  { b->sgr_flags.strike = 0;
  }
}

static void
rlc_24bit_colour(RlcData b, bool fg, int red, int green, int blue)
{ uint32_t idx = palette_intern_rgb(b, red & 0xff, green & 0xff, blue & 0xff);
  if ( fg )
    b->sgr_flags.fg = idx;
  else
    b->sgr_flags.bg = idx;
}

static void
rlc_256_colour(RlcData b, bool fg, int n)
{ uint32_t idx = palette_for_xterm256(b, n);
  if ( fg )
    b->sgr_flags.fg = idx;
  else
    b->sgr_flags.bg = idx;
}

/** Extend the current line with spaces up to the caret.  The cells it
 * adds were never written, so they get what is painted to the right of
 * the text: the background of an erase (see rlc_eol_flags()) or the
 * default.
 */

static RlcTextLine
rlc_prepare_line(RlcData b, int y)
{ RlcTextLine tl = &b->lines[b->caret_y];
  text_flags pad = rlc_eol_flags(tl);
  text_char *tc;

  pad.width = 1;
  pad.link  = 0;			/* no href covers padding */
  rlc_unadjust_line(b, b->caret_y);
  while( tl->size < b->caret_x )
  { tc = &tl->text[tl->size++];

    tc->code  = ' ';
    tc->flags = pad;
  }

  return tl;
}


/* Open `slots` cells at the caret, shifting the rest of the line right.
 * Used by ICH (\e[<n>@) and by a write in insert mode (IRM).
 */

static void
rlc_open_cells(RlcData b, RlcTextLine tl, int slots)
{ /* Bound tl->size by the line's physical cell capacity (which
     allows for combining marks), NOT by b->width: a row holding NFD
     content can legitimately have more cells than visual columns, and
     clamping to b->width would trim its trailing combining marks. */
  int cap = LINE_CELL_CAPACITY(b);

  if ( tl->size + slots <= cap )
    tl->size += slots;
  else if ( tl->size < cap )
    tl->size = cap;
  for(int i=tl->size-1; i>=(int)(b->caret_x+slots); i--)
    tl->text[i] = tl->text[i-slots];
}


/* Content shifted past the right edge is discarded rather than wrapped.
 * Trim any tail clusters whose visual column would fall past b->width so
 * the stored content matches what is visible on-screen.  The walk is
 * cluster-aware: a wide cluster's base + placeholder go or stay
 * together, and a base with attached combining marks is not sliced
 * through.
 */

static void
rlc_trim_past_margin(RlcData b, RlcTextLine tl)
{ int vcol = 0;
  int keep = tl->size;

  for(int i=0; i<tl->size; )
  { int next = rlc_cluster_next(tl, i);
    int cw = 0;
    for(int j=i; j<next; j++)
      cw += tc_display_width(&tl->text[j]);
    if ( vcol + cw > b->width )
    { keep = i;
      break;
    }
    vcol += cw;
    i = next;
  }
  tl->size = keep;
}


static void
rlc_put(RlcData b, int chr)
{ RlcTextLine tl = rlc_prepare_line(b, b->caret_y);
  int dw = terminal_char_cells((uchar_t)chr);
  tlog("rlc_put(0x%X) entry caret_x=%d width=%d\n",
       chr, b->caret_x, dw);
  if ( dw == 0 )
  { /* Combining character: attach to the preceding base's cluster by
       storing in its own cell at caret_x.  Pango will render base +
       combiner as a single grapheme.  If there is no preceding cell on
       this line (caret_x == 0 with nothing before) the combiner would
       orphan; drop it in that case — a real terminal typically folds
       such a stray mark onto an implicit space, which we leave to the
       next base write.

       Mid-line writes (caret_x inside existing content) must NOT
       overwrite the cell at caret_x, because that cell's visual column
       is unchanged by a width-0 insertion — the combiner simply
       attaches to the preceding base.  Shift cells right by 1 to make
       room for the combiner's own cell without destroying the content.
       This matches what a classic xterm does when a combiner arrives
       at a non-end cursor: it updates the preceding glyph, leaving the
       cursor's cell content intact. */
    if ( b->caret_x == 0 )
      return;				/* orphan: no base to attach to */
    /* Shift only if we're writing into a cell that currently holds a
       BASE (or wide placeholder), not if the cell already contains a
       combiner.  The latter case is a re-render overwriting the same
       code point; shifting there would duplicate the combiner every
       refresh. */
    if ( b->caret_x < tl->size &&
	 tl->size < LINE_CELL_CAPACITY(b) &&
	 !(tl->text[b->caret_x].flags.width == 0 &&
	   tl->text[b->caret_x].code != 0) )
    { for(int i=tl->size; i>b->caret_x; i--)
	tl->text[i] = tl->text[i-1];
      tl->size++;
    }
    text_char *tc = &tl->text[b->caret_x];
    tc->code  = chr;
    tc->flags = b->sgr_flags;
    tc->flags.width = 0;
    if ( tl->size <= b->caret_x )
      tl->size = b->caret_x + 1;
    if ( rlc_in_link(b) )
      rlc_link_cells(b, tl, b->caret_x, 1);
    tl->changed |= CHG_CHANGED;
    /* Advance the cell index (not the visual column) so the next char
       doesn't overwrite this combiner.  Cap at the physical line
       capacity (a visual column can hold a base + several combiners). */
    if ( b->caret_x < LINE_CELL_CAPACITY(b) - 1 )
      b->caret_x++;
  } else
  { /* Wrap in terms of VISUAL columns, not cell indices.  NFD content
       can consume multiple cells per column, so comparing caret_x to
       b->width would wrap too early.  We also use "delayed wrap": when
       a base lands in the last column we leave the caret at vcol ==
       width so a following combiner can still attach; the wrap happens
       when the next base arrives. */
    int cur_vcol = rlc_cell_to_vcol(tl, b->caret_x);

    /* If the caret is past the right edge (pending wrap), or a wide
       char's second half won't fit, wrap to the next line first.  When
       wrapping for a wide char at the last column, pad that column so
       the rendered glyph and the cell array stay in sync. */
    if ( (cur_vcol >= b->width ||
	  (dw == 2 && cur_vcol + 1 >= b->width)) && !b->autowrap )
    { /* DECAWM is off: the character goes into the last column, over
	 whatever is there, and the caret stays with it. */
      b->caret_x = rlc_vcol_to_cell(tl, b->width > dw ? b->width-dw : 0);
      tl = rlc_prepare_line(b, b->caret_y);
    } else if ( cur_vcol >= b->width ||
	 (dw == 2 && cur_vcol + 1 >= b->width) )
    { if ( dw == 2 && cur_vcol < b->width &&
	   b->caret_x < LINE_CELL_CAPACITY(b) )
      { text_char *pad = &tl->text[b->caret_x];
	pad->code  = ' ';
	pad->flags = b->sgr_flags;
	pad->flags.width = 1;
	if ( tl->size <= b->caret_x )
	  tl->size = b->caret_x + 1;
	tl->changed |= CHG_CHANGED;
      }
      b->lines[b->caret_y].softreturn = true;
      b->caret_x = 0;
      rlc_caret_down(b, 1);
      tl = rlc_prepare_line(b, b->caret_y);
    }

    /* Insert mode (IRM, \e[4h): open the cells this character needs and
       push the rest of the row right rather than writing over it.  What
       is pushed past the right edge is discarded, not wrapped.  A
       combining mark is not a new cluster and takes no column, so it
       does not open a cell -- the width-0 branch above already makes
       room for it. */
    if ( b->insert_mode )
      rlc_open_cells(b, tl, dw == 2 ? 2 : 1);

    text_char *tc = &tl->text[b->caret_x];
    tc->code  = chr;
    tc->flags = b->sgr_flags;
    tc->flags.width = (unsigned)dw;
    if ( tl->size <= b->caret_x )
      tl->size = b->caret_x + 1;

    if ( dw == 2 )
    { /* Wide character: place a zero-code placeholder in the next column so
         that the cell array stays aligned with visual columns. */
      text_char *ph = &tl->text[b->caret_x + 1];
      ph->code  = 0;
      ph->flags = b->sgr_flags;
      ph->flags.width = 0;
      if ( tl->size <= b->caret_x + 1 )
	tl->size = b->caret_x + 2;
    }

    if ( b->insert_mode )
      rlc_trim_past_margin(b, tl);

    if ( rlc_in_link(b) )
      rlc_link_cells(b, tl, b->caret_x, dw == 2 ? 2 : 1);

    tl->changed |= CHG_CHANGED;
    /* Advance caret_x by the character's cell width directly — do NOT go
       through the visual-column motion of rlc_cursor_forward, which skips
       zero-width cells and would double-advance for wide chars whose
       placeholder is 0-width.  We DO NOT skip existing combining marks
       following the new base: when a client re-echoes a grapheme cluster
       (e.g. libedit re-writing a base to move the cursor), it sends base +
       combiners in sequence.  Skipping here would advance past a combiner
       that the very next rlc_put is about to re-write, causing that write
       to land one cell too far right and clobber the following cluster's
       base.  Do NOT wrap here either:
       delayed wrap above handles the end-of-line transition on the next
       base, which lets a trailing combiner still attach to this base. */
    b->caret_x += dw;
    if ( !b->autowrap &&		/* no delayed wrap: the caret stays */
	 rlc_cell_to_vcol(tl, b->caret_x) > b->width-1 )
      b->caret_x = rlc_vcol_to_cell(tl, b->width-1);
    b->changed |= CHG_CARET;
  }
  b->last_char = chr;			/* what REP repeats */
  tlog("rlc_put exit  caret_x=%d size=%d\n", b->caret_x, tl->size);
}

static void
rlc_insert(RlcData b, int chr)
{ RlcTextLine tl = rlc_prepare_line(b, b->caret_y);
  int dw = uchar_display_width((uchar_t)chr);
  tlog("rlc_insert(0x%X) entry caret_x=%d width=%d size=%d\n",
       chr, b->caret_x, dw, tl->size);
  int cap = LINE_CELL_CAPACITY(b);

  rlc_open_cells(b, tl, (dw == 2) ? 2 : 1);
  text_char *tc = &tl->text[b->caret_x];
  tc->code  = chr;
  tc->flags = b->sgr_flags;
  tc->flags.width = (unsigned)dw;
  if ( dw == 2 && b->caret_x + 1 < cap )
  { text_char *ph = &tl->text[b->caret_x + 1];
    ph->code  = 0;
    ph->flags = b->sgr_flags;
    ph->flags.width = 0;
  }
  rlc_trim_past_margin(b, tl);
  tl->changed |= CHG_CHANGED;
}

static void
rlc_delete_chars(RlcData b, int count)
{ RlcTextLine tl = rlc_prepare_line(b, b->caret_y);
  tlog("rlc_delete_chars(count=%d) entry caret_x=%d size=%d\n",
       count, b->caret_x, tl->size);
  for(int i = 0; i < tl->size && i < 16; i++)
    tlog("  cell %2d: code=0x%05X width=%d flags=0x%X\n",
	 i, (unsigned)tl->text[i].code, tl->text[i].flags.width,
	 (unsigned)tl->text[i].flags.raw);
  /* ANSI DCH takes a VISUAL COLUMN count.  Snap the caret back to the
     start of its grapheme cluster (in case it lands on a combining mark
     or a wide-char right-half placeholder) so the erase begins at a
     cluster boundary. */
  int cx = rlc_snap_start(tl, b->caret_x);
  tlog("  rlc_snap_start(%d) -> %d\n", b->caret_x, cx);

  /* Walk forward `count` visual columns, accumulating the number of
     cells to delete.  A cluster's visual width is the SUM of per-cell
     display widths: 1 for a narrow base, 2 for a wide base (its cell
     contributes 1 plus the placeholder cell's 1), 0 for any trailing
     combining marks.  Using only the base cell's width would count a
     wide cluster as 1 column and leave the placeholder behind. */
  int del_cells = 0;
  int p = cx;
  while ( count > 0 && p < tl->size )
  { int next = rlc_cluster_next(tl, p);
    int cluster_vcols = 0;
    for(int i=p; i<next; i++)
      cluster_vcols += tc_display_width(&tl->text[i]);
    if ( cluster_vcols == 0 )
      cluster_vcols = 1;			/* stray combiner: count as 1 */
    del_cells += next - p;
    count    -= cluster_vcols;
    p         = next;
  }

  if ( del_cells > tl->size - cx )
    del_cells = tl->size - cx;
  tl->size -= del_cells;
  for(int i=cx; i<tl->size; i++)
    tl->text[i] = tl->text[i+del_cells];

  /* If we snapped caret back to cluster start, reflect that in the
     terminal's caret position. */
  b->caret_x = cx;

  tl->changed |= CHG_CHANGED;
  tlog("rlc_delete_chars exit  caret_x=%d size=%d del_cells=%d\n",
       b->caret_x, tl->size, del_cells);
}

static void
rlc_check_links(RlcTextLine tl)
{
#if _DEBUG
  int links = 0;

  for(int x=0; x<tl->size; x++)
  { if ( tl->text[x].flags.link )
    { int start = x;
      links++;
      for(; x<tl->size && tl->text[x].flags.link; x++)
	;
      int len = x-start;
      href *hr;
      for(hr = tl->links; hr; hr=hr->next)
      { if ( hr->start == start && hr->length == len )
	  break;
      }
      if ( !hr )
      { Cprintf("CHECK: %03d could not find href for %d(%d); got: ",
		tl->line_no, start, len);
	for(hr = tl->links; hr; hr=hr->next)
	  Cprintf(" %d(%d)", hr->start, hr->length);
	Cprintf("\n");
      }
    }
  }

  int refs = 0;
  for(href *hr = tl->links; hr; hr=hr->next)
    refs++;
  if ( refs != links )
  { Cprintf("CHECK: %03d found %d links; expected %d\n",
	    tl->line_no, links, refs);
    Dprint_line(tl, true);
  }
#endif
}

static href *
rlc_add_link(RlcTextLine tl, const uchar_t *link, int start, int len,
	     bool autolink)
{ href *hr = rlc_malloc(sizeof(*hr));

  hr->link = rlc_malloc((ucslen(link)+1)*sizeof(*link));
  ucscpy(hr->link, link);
  hr->start = start;
  hr->length = len;
  hr->autolink = autolink;
  hr->next = tl->links;
  tl->links = hr;
  return hr;
}

/* An OSC 8 hyperlink is a _state_ rather than a self contained sequence:
 * everything written between `ESC ] 8 ; <params> ; <URL> ST` and the same
 * sequence with an empty URL belongs to the link.  That includes the SGR
 * sequences a colouring client such as ripgrep emits inside the label, so
 * we cannot collect the label as text.  Instead, rlc_put() adds the cells
 * it writes to the link while it is open.
 */

static void
rlc_link_start(RlcData b, const uchar_t *url)
{ if ( b->link_url )
    rlc_free(b->link_url);
  b->link_url = rlc_malloc((ucslen(url)+1)*sizeof(*url));
  ucscpy(b->link_url, url);
  b->sgr_flags.link = 1;
}


static void
rlc_link_end(RlcData b)
{ if ( b->link_url )
  { rlc_free(b->link_url);
    b->link_url = NULL;
  }
  b->sgr_flags.link = rlc_in_link(b);
}


/* Add `len` cells starting at `start` of `tl` to the open link.  The href
 * of the previous write is the head of the line's list, so a run of
 * characters extends a single href.  Moving to a new line, jumping the
 * caret or a new URL starts a new one.
 */

static void
rlc_link_cells(RlcData b, RlcTextLine tl, int start, int len)
{ href *hr = tl->links;
  const uchar_t *link = b->ellipsis ? b->ellipsis : b->link_url;

  if ( hr && !hr->autolink && hr->start + hr->length == start &&
       ucscmp(hr->link, link) == 0 )
    hr->length += len;
  else
    rlc_add_link(tl, link, start, len, false);
}

		 /*******************************
		 *	  SOFT ELLIPSES		*
		 *******************************/

/* write_term/2 can hide the text for which it writes an ellipsis (see
 * pl-write.c):
 *
 *   ESC ] 8230 ; <hidden> ESC \ <label> ESC ] 8230 ; ESC \
 *
 * We show the label.  Clicking it replaces it by the hidden text, which
 * may contain ellipses itself, written as
 *
 *   SO <hidden> US <label> SI
 *
 * The cells of the label carry an href, so wrapping, hovering, etc. are
 * the same as for hyperlinks.  To tell them apart, the `link' of such an
 * href is
 *
 *   SO <url> US <hidden>
 *
 * where <url> is the hyperlink the ellipsis is part of, or empty.  The
 * hidden text becomes part of this link.  A URL has no control
 * characters.
 */

#define OSC_ELLIPSIS	8230		/* Unicode for the ellipsis */
#define ELLIPSIS_OPEN	0x0e		/* SO */
#define ELLIPSIS_LABEL	0x1f		/* US */
#define ELLIPSIS_CLOSE	0x0f		/* SI */
#define ELLIPSIS_MAX	1000000		/* max characters to hide */

static bool
href_is_ellipsis(const href *hr)
{ return hr->link[0] == ELLIPSIS_OPEN;
}


static void
rlc_ellipsis_end(RlcData b)
{ if ( b->ellipsis )
  { rlc_free(b->ellipsis);
    b->ellipsis = NULL;
  }
  b->sgr_flags.link = rlc_in_link(b);
}


/* Create the `link' for an ellipsis from `len' characters of `hidden' */

static uchar_t *
ellipsis_link(const uchar_t *url, size_t ulen,
	      const uchar_t *hidden, size_t len)
{ uchar_t *link = rlc_malloc((ulen+len+3)*sizeof(*link));

  if ( link )
  { uchar_t *o = link;

    *o++ = ELLIPSIS_OPEN;
    if ( ulen )
      memcpy(o, url, ulen*sizeof(*o));
    o += ulen;
    *o++ = ELLIPSIS_LABEL;
    memcpy(o, hidden, len*sizeof(*o));
    o[len] = 0;
  }

  return link;
}


/* Add `chr' to the hidden text being received.  True if it ended the
 * text.  Empty text ends the label.  If we cannot hold the text, the
 * label is written as normal text.
 */

static bool
hidden_char(RlcData b, int chr)
{ if ( osc_string_ends(&b->hidden, chr) )
  { rlc_ellipsis_end(b);
    if ( !b->hidden.discard && b->hidden.len > 0 )
    { b->ellipsis = ellipsis_link(b->link_url,
				  b->link_url ? ucslen(b->link_url) : 0,
				  b->hidden.data, b->hidden.len);
      b->sgr_flags.link = rlc_in_link(b);
    }
    osc_string_reset(&b->hidden);
    return true;
  }

  osc_string_add(&b->hidden, chr, chr != 0, ELLIPSIS_MAX);

  return false;
}


typedef struct
{ text_char   *cells;
  int	       size;
  int	       allocated;
  text_flags   flags;			/* flags for the new cells */
  rlc_text_line line;			/* gets the links */
} cell_buffer;

static bool
add_cell(cell_buffer *cb, uchar_t c, int width, bool link)
{ if ( cb->size == cb->allocated )
  { int size = cb->allocated ? cb->allocated*2 : 256;
    text_char *cells = rlc_realloc(cb->cells, size*sizeof(*cells));

    if ( !cells )
      return false;
    cb->cells     = cells;
    cb->allocated = size;
  }

  text_char *tc = &cb->cells[cb->size++];
  tc->code	  = c;
  tc->flags	  = cb->flags;
  tc->flags.width = width;
  tc->flags.link  = link;

  return true;
}

/* Add `len' characters as rlc_put() does */

static bool
add_cells(cell_buffer *cb, const uchar_t *s, size_t len, bool link)
{ for(size_t i=0; i<len; i++)
  { uchar_t c = s[i] < ' ' || s[i] == DEL ? ' ' : s[i];
    int dw = terminal_char_cells(c);

    if ( dw == 0 && cb->size == 0 )	/* orphan: no base to attach to */
      continue;
    if ( !add_cell(cb, c, dw, link) ||
	 (dw == 2 && !add_cell(cb, 0, 0, link)) )
      return false;
  }

  return true;
}


/* Turn hidden text into cells and links for the ellipses inside it.
 * The other cells are part of the link `url' (`ulen' characters).
 */

static bool
hidden_to_cells(cell_buffer *cb, const uchar_t *s,
		const uchar_t *url, size_t ulen)
{ while( *s )
  { const uchar_t *e = s;
    int here = cb->size;

    while( *e && *e != ELLIPSIS_OPEN )
      e++;
    if ( !add_cells(cb, s, e-s, ulen > 0) )
      return false;
    if ( ulen > 0 && cb->size > here )
    { uchar_t *link = rlc_malloc((ulen+1)*sizeof(*link));

      if ( !link )
	return false;
      memcpy(link, url, ulen*sizeof(*link));
      link[ulen] = 0;
      rlc_add_link(&cb->line, link, here, cb->size-here, false);
      rlc_free(link);
    }
    if ( !*e )
      break;

    const uchar_t *label = NULL;	/* at 'SO hidden US label SI' */
    int nested = 0;

    for(s = ++e; *e; e++)
    { if ( *e == ELLIPSIS_OPEN )
      { nested++;
      } else if ( *e == ELLIPSIS_LABEL && nested == 0 )
      { label = e+1;
      } else if ( *e == ELLIPSIS_CLOSE && nested-- == 0 )
      { break;
      }
    }
    if ( !*e || !label )		/* malformed */
      return true;

    size_t len = label-1-s;
    uchar_t *link = ellipsis_link(url, ulen, s, len);
    int start = cb->size;

    if ( !link )
      return false;
    bool rc = add_cells(cb, label, e-label, true);
    if ( rc )
      rlc_add_link(&cb->line, link, start, cb->size-start, false);
    rlc_free(link);
    if ( !rc )
      return false;
    s = e+1;
  }

  return true;
}


/* True if the cells of `hr' are still there.  Erasing or overwriting
 * cells does not remove the href.
 */

static bool
href_is_intact(RlcTextLine tl, const href *hr)
{ if ( hr->start < 0 || hr->start + hr->length > tl->size )
    return false;
  for(int i=0; i<hr->length; i++)
  { if ( !tl->text[hr->start+i].flags.link )
      return false;
  }

  return true;
}


/* Replace `del' cells of `tl' at `start' by those of `cb' */

static bool
rlc_splice_cells(RlcTextLine tl, int start, int del, cell_buffer *cb)
{ int ins  = cb ? cb->size : 0;
  int size = tl->size - del + ins;
  text_char *text = rlc_malloc((size ? size : 1)*sizeof(*text));

  if ( !text )
    return false;
  memcpy(text, tl->text, start*sizeof(*text));
  if ( ins )
    memcpy(&text[start], cb->cells, ins*sizeof(*text));
  memcpy(&text[start+ins], &tl->text[start+del],
	 (tl->size-start-del)*sizeof(*text));
  rlc_free(tl->text);
  tl->text     = text;
  tl->size     = size;
  tl->adjusted = true;
  tl->changed |= CHG_CHANGED;

  for(href *hr = tl->links; hr; hr = hr->next)
  { if ( hr->start >= start+del )
      hr->start += ins-del;
  }
  if ( cb )
  { while( cb->line.links )
    { href *hr = cb->line.links;

      hr->start += start;
      move_href(hr, &cb->line, tl);
    }
  }

  return true;
}


/* Join hrefs of the same hyperlink that touch each other */

static void
rlc_join_links(RlcData b, RlcTextLine tl)
{ for(href *hr = tl->links; hr; hr = hr->next)
  { href *next;

    if ( hr->autolink || href_is_ellipsis(hr) )
      continue;
    for(href *h2 = tl->links; h2; h2 = next)
    { next = h2->next;

      if ( h2 != hr && !h2->autolink &&
	   h2->start == hr->start + hr->length &&
	   ucscmp(h2->link, hr->link) == 0 )
      { hr->length += h2->length;
	retarget_armed(b, h2, hr);
	unlink_href(tl, h2);
	rlc_free_link(b, h2);
	next = tl->links;		/* may touch another one */
      }
    }
  }
}


/* Replace the ellipsis `hr' on `line' by the text it hides.  The text
 * grows downwards from the ellipsis, so if there is no room for this and
 * the screen of the client, the view stays where it is and thus gets
 * detached from the screen.
 */

static bool
rlc_expand_ellipsis(RlcData b, int line, href *hr)
{ cell_buffer cb = {0};
  rlc_positions saved;
  href *h;

  if ( rlc_alt_screen(b) )		/* the application owns the screen */
    return false;

  while( (h=rlc_href_continued(b, &line, hr, -1)) )
    hr = h;
  int l = line;
  for(h = hr; h; h = rlc_href_continued(b, &l, h, 1))
  { if ( !href_is_intact(&b->lines[l], h) )
      return false;
  }

  cb.flags = b->lines[line].text[hr->start].flags;
  const uchar_t *url = hr->link+1;
  size_t ulen = 0;
  while( url[ulen] != ELLIPSIS_LABEL )
    ulen++;
  if ( !hidden_to_cells(&cb, &url[ulen+1], url, ulen) )
  { rlc_free_links(b, cb.line.links);
    rlc_free(cb.cells);
    return false;
  }

  int head = rlc_logical_start(b, line);
  int tail = line;
  while( tail != b->last && b->lines[tail].softreturn )
    tail = NextLine(b, tail);
  rlc_autolink_strip(b, head, tail);	/* found again when painted */

  rlc_textpos at     = rlc_save_textpos(b, line, hr->start);
  rlc_textpos view   = rlc_save_textpos(b, b->window_start, 0);
  rlc_textpos screen = rlc_save_textpos(b, b->detached ? b->screen_start
						       : b->window_start, 0);
  l = line;
  int del = 0;

  rlc_save_positions(b, &saved);
  for(h=hr; h; )			/* first drop what it wrapped to */
  { int hl = l;
    href *next = rlc_href_continued(b, &l, h, 1);
    int start = h->start;
    int len = h->length;
    RlcTextLine tl = &b->lines[hl];

    del += len;
    unlink_href(tl, h);
    rlc_free_link(b, h);
    rlc_splice_cells(tl, start, len, hl == line ? &cb : NULL);
    rlc_join_links(b, tl);
    h = next;
  }

  rlc_move_positions(&saved, at, del, cb.size);
  rlc_move_textpos(&view,   at, del, cb.size);
  rlc_move_textpos(&screen, at, del, cb.size);
  rlc_rewrap(b, line, false);
  rlc_restore_positions(b, &saved);

  int l0, chr;
  bool detached = b->detached;
  rlc_restore_textpos(b, at, &line, &chr);
  rlc_restore_textpos(b, view, &l0, &chr);
  rlc_restore_textpos(b, screen, &b->window_start, &chr);
  if ( rlc_view_count(b, b->window_start, b->last) > b->window_size )
    b->window_start = rlc_last_window_start(b);
  b->detached = false;
  if ( detached ||
       rlc_view_pos(b, line) < rlc_view_pos(b, b->window_start) )
    rlc_set_view(b, l0);

  rlc_free(cb.cells);
  b->changed |= CHG_CARET|CHG_CLEAR|CHG_CHANGED;
  rlc_check_assertions(b);
  rlc_request_redraw(b);
  rlc_update_scrollbar(b);

  return true;
}


/* A link that wraps has an href on each line it covers.  Find the href
 * on the line before (dir < 0) or after (dir > 0) `*line` that continues
 * `hr` across the soft return, updating `*line`, or NULL.
 */

static href *
rlc_href_continued(RlcData b, int *line, href *hr, int dir)
{ RlcTextLine tl = &b->lines[*line];
  int l;

  if ( dir < 0 )
  { if ( hr->start != 0 || *line == b->first )
      return NULL;
    l = PrevLine(b, *line);
    RlcTextLine pl = &b->lines[l];
    if ( !pl->softreturn )
      return NULL;
    for(href *h = pl->links; h; h = h->next)
    { if ( h->start + h->length == pl->size &&
	   ucscmp(h->link, hr->link) == 0 )
      { *line = l;
	return h;
      }
    }
  } else
  { if ( !tl->softreturn || hr->start + hr->length != tl->size ||
	 *line == b->last )
      return NULL;
    l = NextLine(b, *line);
    for(href *h = b->lines[l].links; h; h = h->next)
    { if ( h->start == 0 && ucscmp(h->link, hr->link) == 0 )
      { *line = l;
	return h;
      }
    }
  }

  return NULL;
}

/* True if `hr` on `line` is part of the hovered link: the href under the
 * mouse or one that continues it on the lines it wraps over.
 */

static bool
rlc_href_armed(RlcData b, int line, href *hr)
{ if ( !b->armed_href )
    return false;

  for(int dir = -1; dir <= 1; dir += 2)
  { int l = line;

    for(href *h = hr; h; h = rlc_href_continued(b, &l, h, dir))
    { if ( h == b->armed_href )
	return true;
    }
  }

  return false;
}

		 /*******************************
		 *     SAVED SCREEN SUPPORT     *
		 *******************************/

/**
 * Handle scrolling up on a cursor down in saved-screen-mode.  In that
 * case we  do not push  the lines to the  saved lines, but  we simply
 * remove them.
 */

static void
rlc_shift_up(RlcData b, int shift)
{ rlc_scroll_region(b, rlc_region_start(b), -shift);
}


static void
rlc_destroy_saved_line(RlcData b, RlcTextLine tl)
{ if ( tl->text )
    rlc_free(tl->text);
  href *links = tl->links;
  if ( links )
    rlc_free_links(b, links);
}

static void
rlc_destroy_saved_screen(RlcData b)
{ RlcTextLine tls = b->saved.lines;

  if ( tls )
  { int count = b->saved.height;
    b->saved.lines = NULL;
    b->saved.height = 0;
    for(int i=0; i<count; i++)
      rlc_destroy_saved_line(b, &tls[i]);
    rlc_free(tls);
  }
}

static void
rlc_copy_line(RlcTextLine dst, const RlcTextLine src)
{ memset(dst, 0, sizeof(*dst));
  if ( src->size )
  { size_t bytes = src->size * sizeof(text_char);
    dst->text = rlc_malloc(bytes);
    dst->size = src->size;
    memcpy(dst->text, src->text, bytes);
    dst->changed = false;
    dst->adjusted = true;		/* the copy holds exactly `size` cells */
    dst->softreturn = src->softreturn;
  }
  dst->eol_erased = src->eol_erased;	/* the background colour erase of */
  dst->eol_flags  = src->eol_flags;	/* the tail is part of the line */
  if ( src->links )
    dst->links = rlc_copy_links(src->links);
}

/** Save the window the alternate screen takes over.
 *
 * What the application takes over is the rows of the window; what it
 * writes over is the lines under them, and those are not the same
 * number: a closed fold hides lines the window does not show and the
 * erase below takes them away with the rest.  So the span is measured in
 * rows and saved in lines.  Saving `window_size' lines instead gave back
 * what the folds hid and dropped the rows below it, which is the screen
 * a `help/0' left behind on a session with a folded command on it.
 *
 * The blocks that name these lines stay: rlc_erase_display() does not
 * sweep them while the alternate screen is up, so their anchors name the
 * same slots again once the lines come back and the folds close again.
 *
 * The walk stops at the last line of the buffer, which is a line like
 * any other and on the screen with the rest: counting to it and not
 * saving it dropped the text a client had written without a newline
 * after it, which is the prompt of the session `less' was started from.
 */

static void
rlc_save_screen(RlcData b)
{ rlc_destroy_saved_screen(b);
  int end   = rlc_view_add(b, b->window_start, b->window_size);
  int lines = rlc_count_lines(b, b->window_start, end);
  if ( end == b->last )
    lines++;
  b->saved.height = lines;
  b->saved.lines = rlc_malloc(sizeof(rlc_text_line) * lines);
  b->saved.caret_x = b->caret_x;
  b->saved.caret_y = rlc_count_lines(b, b->window_start, b->caret_y);
  int src = b->window_start;
  for(int i=0; i<lines; i++)
  { rlc_copy_line(&b->saved.lines[i], &b->lines[src]);
    src = NextLine(b, src);
  }
}


static void
rlc_restore_screen(RlcData b)
{ RlcTextLine tls = b->saved.lines;

  if ( tls )
  { int line = b->window_start;
    int count = b->saved.height;
    b->saved.lines = NULL;
    b->saved.height = 0;

    for(int i=0; i<count; i++)
    { if ( i < b->height-1 )		/* it came out of the ring, so it
					   fits; only a shrink could not */
      { rlc_free_line(b, line);
	RlcTextLine nl = &b->lines[line];
	*nl = tls[i];
	nl->line_no = line;
	nl->changed = CHG_CHANGED;
	if ( nl->size > b->width ) /* TODO: we should re-flush */
	{ nl->size = b->width;
	  nl->softreturn = false;
	  nl->adjusted = false;		/* the buffer is still the old size */
	  rlc_adjust_line(b, line);
	}
	line = NextLine(b, line);
      } else
      { rlc_destroy_saved_line(b, &tls[i]);
      }
    }
    rlc_free(tls);

    /* The last line saved is the last line of the buffer: its text came
     * back with the rest, so it is not freed here.
     */
    if ( rlc_count_lines(b, b->window_start, b->last) < count-1 )
      b->last = rlc_add_lines(b, b->window_start, count-1);
    b->caret_x = Bounds(b->saved.caret_x, 0, b->width-1);
    b->caret_y = rlc_add_lines(b, b->window_start,
			       Bounds(b->saved.caret_y, 0, count-1));
    rlc_sweep_blocks(b);		/* the folds close again over the lines
					   that came back; a block below the
					   window, whose lines the erase took
					   away, goes */
  }
}

		 /*******************************
		 *           ANSI MODES         *
		 *******************************/

/** Set/clear an ANSI mode: CSI <n> h and CSI <n> l, without the `?'
 *  that marks the DEC private modes below.
 */

static void
rlc_set_ansi_mode(RlcData b, int mode, bool set)
{ switch(mode)
  { case 4:				/* IRM: insert/replace mode */
      b->insert_mode = set;
      break;
    default:
      DEBUG(NAME_term, Cprintf("stub: ANSI mode %d %s\n",
			       mode, set ? "set" : "reset"));
      break;
  }
}


		 /*******************************
		 *      DEC PRIVATE MODES       *
		 *******************************/

/** Set/clear DEC primate modes.
 */
static void
rlc_set_dec_mode(RlcData b, int mode)
{ switch(mode)
  { case 1:
      b->app_escape = true;
      break;
    case 5:				/* DECSCNM: reverse video.  Used by
					   terminfo's `flash', which sets and
					   clears it around a delay; we take
					   the set as the flash itself */
      send(b->object, NAME_flash, EAV);
      break;
    case 7:				/* DECAWM: wrap at the margin */
      b->autowrap = true;
      break;
    case 12:
      DEBUG(NAME_term, Cprintf("stub: enable blinking cursor\n"));
      break;
    case 25:
      b->hide_caret = false;
      changed_caret(b);
      break;
    case 9:				/* X10: presses only */
    case 1000:				/* VT200: presses and releases */
    case 1002:				/* ... and drags */
    case 1003:				/* ... and motion without buttons */
      b->mouse_tracking = mode;		/* see rlc_mouse_event() */
      break;
    case 1005:				/* coordinates as UTF-8 */
    case 1006:				/* SGR */
    case 1015:				/* urxvt */
      b->mouse_encoding = mode;		/* see rlc_mouse_report() */
      break;
    case 1004:
      b->focus_inout_events = true;
      break;
    case 1007:				/* alternate scroll, see rlc_alt_scroll() */
      b->alt_scroll = true;
      break;
    case 1049:
      /* Ignore it while the alternate screen is already up, as xterm
       * does.  Saving again would save the alternate screen over the
       * normal one, which is then gone for good.
       */
      if ( !rlc_alt_screen(b) )
      { /* The lines an application replaces leave the ring, so there is
	 * nothing left for a running search to find or scroll to.
	 */
	if ( rlc_isearching(b) )
	  endIsearchTerminalImage(b->object, OFF);
	rlc_drop_selection(b);		/* its text goes as well */
	rlc_save_screen(b);
	rlc_erase_display(b);
      }
      break;
    case 2004:
      b->bracketed_paste_mode = true;
      b->prompt_marks         = false;	/* until this prompt marks itself */
      b->input_active         = false;
      b->input_continued      = false;
      break;
    default:
      DEBUG(NAME_term, Cprintf("Set unknown DEC private mode %d\n", mode));
  }
}

static void
rlc_clear_dec_mode(RlcData b, int mode)
{ switch(mode)
  { case 1:
      b->app_escape = false;
      break;
    case 5:				/* DECSCNM: see rlc_set_dec_mode() */
      break;
    case 7:				/* DECAWM */
      b->autowrap = false;
      break;
    case 12:
      DEBUG(NAME_term, Cprintf("stub: enable static cursor\n"));
      break;
    case 25:
      b->hide_caret = true;
      changed_caret(b);
      break;
      /* We keep the tracking mode and the encoding as one value each
	 rather than as a flag per mode.  Clearing one that is not in
	 effect is then a no-op, which is what an application that
	 turns off 1000, 1002 and 1003 together expects to happen.
       */
    case 9:
    case 1000:
    case 1002:
    case 1003:
      if ( b->mouse_tracking == mode )
	b->mouse_tracking = 0;
      break;
    case 1005:
    case 1006:
    case 1015:
      if ( b->mouse_encoding == mode )
	b->mouse_encoding = 0;
      break;
    case 1004:
      b->focus_inout_events = false;
      break;
    case 1007:
      b->alt_scroll = false;
      break;
    case 1049:
      /* Only when there is a screen to come back to.  Erasing first and
       * finding nothing saved leaves the window blank with nothing that
       * can bring it back, which is what a stray or repeated rmcup did:
       * one comes out of a pseudo console as its client goes away.
       */
      if ( rlc_alt_screen(b) )
      { rlc_drop_selection(b);		/* made over the application's text */
	rlc_erase_display(b);
	rlc_restore_screen(b);
      }
      break;
    case 2004:
      b->bracketed_paste_mode = false;
      break;
    default:
      DEBUG(NAME_term, Cprintf("Clear unknown DEC private mode %d\n", mode));
  }
}

/* Return the 0xRRGGBB / alpha-packed COLORRGBA of an xpce graphical
   "fill" attribute (Colour, @default, @nil, or Pattern).  Non-Colour or
   unresolved fills fall back to opaque black; that keeps OSC 10 / 11
   replies meaningful even when the foreground is the inherited class
   default.
 */
static COLORRGBA
fill_rgba(Any c)
{ if ( !c || isNil(c) || isDefault(c) ||
       !instanceOfObject(c, ClassColour) )
    return RGBA(0, 0, 0, 0xff);
  Colour col = c;
  if ( isDefault(col->rgba) )
    ws_named_colour(col);
  if ( isDefault(col->rgba) )
    return RGBA(0, 0, 0, 0xff);
  return (COLORRGBA)valInt(col->rgba);
}

/* Parse an xterm "rgb:R/G/B" colour spec, where each component is 1-4
   hex digits, into a COLORRGBA.  Each component is scaled to 8 bits per
   the xterm convention (replicate or truncate as needed).
 */
static bool
parse_rgb_spec(const uchar_t *s, COLORRGBA *out)
{ if ( s[0] != 'r' || s[1] != 'g' || s[2] != 'b' || s[3] != ':' )
    return false;
  s += 4;
  unsigned ch[3];
  for(int i=0; i<3; i++)
  { unsigned v = 0;
    int n = 0;
    while ( n < 4 && ((s[0] >= '0' && s[0] <= '9') ||
		      (s[0] >= 'a' && s[0] <= 'f') ||
		      (s[0] >= 'A' && s[0] <= 'F')) )
    { unsigned d = (s[0] <= '9') ? s[0]-'0'
		 : (s[0] <= 'F') ? s[0]-'A'+10
		 : s[0]-'a'+10;
      v = (v<<4) | d;
      s++;
      n++;
    }
    if ( n == 0 )
      return false;
    switch(n)			/* normalise to 8 bits */
    { case 1: v = v*0x11; break;		/* 0xF  -> 0xFF */
      case 2: break;				/* already 8-bit */
      case 3: v = (v*0xff + 0x7ff) / 0xfff; break;
      case 4: v = (v*0xff + 0x7fff) / 0xffff; break;
    }
    ch[i] = v & 0xff;
    if ( i < 2 )
    { if ( *s != '/' )
	return false;
      s++;
    }
  }
  if ( *s != 0 )
    return false;
  *out = RGBA(ch[0], ch[1], ch[2], 0xff);
  return true;
}

static bool
uc_prefix(const uchar_t *s, const char *prefix)
{ for( ; *prefix; prefix++, s++)
  { if ( *s != (uchar_t)*prefix )
      return false;
  }

  return true;
}

static int
hexdigit(uchar_t c)
{ if ( c >= '0' && c <= '9' ) return c-'0';
  if ( c >= 'a' && c <= 'f' ) return c-'a'+10;
  if ( c >= 'A' && c <= 'F' ) return c-'A'+10;

  return -1;
}

/* Is `host' of an OSC 7 URL this machine?  Emitters use the empty host,
   "localhost" or some spelling of our own name, so we compare the first
   label and leave the domain out of it.
 */

static bool
osc7_local_host(const char *host)
{ if ( !host[0] || strcmp(host, "localhost") == 0 )
    return true;

  Name me = getHostnamePce(PCE);
  if ( !me || !isstrA(&me->data) )
    return false;

  const char *my = strName(me);
  size_t hl = strcspn(host, ".");
  size_t ml = strcspn(my, ".");

  return hl == ml && strncmp(host, my, hl) == 0;
}

/**
 * Decode the URL of an OSC 7 report, `file://<host>/<path>`, where the
 * path is percent-encoded UTF-8.
 *
 * @param host is set to the host of the URL, or NIL if that is us.  A
 * host means the client sits at the far end of an ssh connection and
 * the directory it names is one over there.
 * @return the directory as a Name, or NIL if the URL is unusable.
 */

static Name
osc7_directory(const uchar_t *url, Name *host)
{ char hostname[256];
  char path[ANSI_MAX_LINK];
  size_t hlen = 0;

  *host = NIL;
  if ( !uc_prefix(url, "file://") )
    return NIL;
  url += 7;

  for( ; *url && *url != '/'; url++)
  { if ( hlen < sizeof(hostname)-1 && *url < 0x80 )
      hostname[hlen++] = (char)*url;
    else
      return NIL;
  }
  hostname[hlen] = 0;

  char *o = path;
  char *e = path+sizeof(path)-8;	/* room for a char and the 0 */
  for( ; *url; url++)
  { uchar_t c = *url;

    if ( c == '%' )			/* a percent-encoded UTF-8 byte */
    { int d1 = hexdigit(url[1]);
      int d2 = hexdigit(url[2]);

      if ( d1 < 0 || d2 < 0 || (d1 == 0 && d2 == 0) )
	return NIL;
      c = d1*16+d2;
      url += 2;
    } else if ( c >= 0x80 )		/* not encoded; encode it now */
    { if ( o >= e )
	return NIL;
      o = utf8_put_char(o, c);
      continue;
    }

    if ( o >= e )
      return NIL;
    *o++ = (char)c;
  }
  *o = 0;

#ifdef __WINDOWS__
  if ( path[0] == '/' && isalpha(path[1]) && path[2] == ':' )
    memmove(path, path+1, strlen(path));	/* /C:/... --> C:/... */
#endif
  if ( !path[0] )
    return NIL;

  if ( !osc7_local_host(hostname) )
    *host = CtoName(hostname);

  return UTF8ToName(path);
}

/**
 * Decode an OSC 9;9 report, `ESC ] 9 ; 9 ; <path> ST`.  This is what
 * Windows shells emit: a plain path, neither a URL nor encoded, and
 * always one on this machine.  Other OSC 9 commands are notifications
 * we have no use for.
 *
 * @return the directory as a Name, or NIL if this is not a report.
 */

static Name
osc9_directory(const uchar_t *link)
{ char path[ANSI_MAX_LINK];

  if ( !uc_prefix(link, "9;") )
    return NIL;

  char *o = path;
  char *e = path+sizeof(path)-8;
  for(const uchar_t *s = link+2; *s; s++)
  { if ( o >= e )
      return NIL;
    o = utf8_put_char(o, *s);
  }
  *o = 0;

  if ( !path[0] )
    return NIL;

  return UTF8ToName(path);
}

/**
 * Tell the terminal where its client is, but only when that is news:
 * a shell reports its directory on every prompt, and ->working_directory
 * may be trapped to update a label or a file dialog.
 */

static void
report_directory(RlcData b, Name dir, Name host)
{ TerminalImage ti = b->object;

  if ( ti->working_directory != dir || ti->host != host )
    send(ti, NAME_workingDirectory, dir, host, EAV);
}

/** OSC 133, the "semantic prompt" marks of FinalTerm that iTerm2,
 * kitty, WezTerm and VS Code speak: `A' starts a prompt, `B' ends the
 * prompt and starts the line the user edits, `C' ends that line and
 * starts the output of what was entered, and `D' ends the output.
 * Everything after the mark letter is a parameter list we have no use
 * for.
 *
 * What they add up to is one terminal_block per command, kept in
 * <-blocks of the terminal, which is what lets a block be copied, jumped
 * to or folded away long after it was printed.  The mouse takes its own
 * two things from the same marks: whether the client is reading a line
 * right now and where that line starts.  See rlc_caret_to_position().
 *
 * The marks arrive more often than the commands do.  `A' and `B' live
 * inside the prompt string of the client, so it emits them again every
 * time it redraws its prompt -- after a completion listing, after ^L,
 * after every keystroke of an incremental search.  A repeat is therefore
 * not a new command but the same one saying where it has moved to, and
 * the block it belongs to is re-anchored rather than replaced.  What
 * settles it is `C': once the line has been entered, the next `A' is a
 * new prompt.
 *
 * A command can also take more than one line to type.  The client asks
 * for each of them separately -- a Prolog term is read a line at a time
 * until its full stop, a shell keeps reading while a quote is open --
 * and marks all but the first with `A;k=s', the secondary prompt.  Those
 * lines are one command, and the block spans all of them.
 */

/** The newest block, or NULL if the client has marked nothing yet. */

static TerminalBlock
rlc_last_block(RlcData b)
{ TerminalImage ti = b->object;

  if ( ti && notNil(ti->blocks) )
  { TerminalBlock tb = getTailChain(ti->blocks);

    if ( tb && tb->anchors )
      return tb;
  }

  return NULL;
}


/** Let go of every block.  Called where the text they point at is gone
 * as a whole: a reset, and a scroll-back that was cleared.
 */

static void
rlc_drop_blocks(RlcData b)
{ TerminalImage ti = b->object;

  if ( ti && notNil(ti->blocks) )
  { Cell cl;

    for_cell(cl, ti->blocks)
      assign((TerminalBlock)cl->value, terminal, NIL);
    clearChain(ti->blocks);
  }
  b->folds = 0;
}


/** Line `dying' is about to be recycled.  Clear the anchors that named
 * it and let go of the blocks that have nothing left.
 *
 * Only the oldest blocks can be affected -- the marks of a later command
 * landed on later lines -- so this stops at the first block that keeps
 * something, which is what makes it affordable to call for every line
 * that scrolls out.
 */

static void
rlc_expire_blocks(RlcData b, int dying)
{ TerminalImage ti = b->object;

  if ( !ti || isNil(ti->blocks) || emptyChain(ti->blocks) )
    return;

  for(;;)
  { TerminalBlock tb = getHeadChain(ti->blocks);
    RlcAnchors a;

    if ( !tb || !(a=tb->anchors) )
      return;

    if ( a->prompt_line == dying ) a->prompt_line = ANCHOR_NONE;
    if ( a->input_line  == dying ) a->input_line  = ANCHOR_NONE;
    if ( a->output_line == dying ) a->output_line = ANCHOR_NONE;
    if ( a->end_line    == dying ) a->end_line    = ANCHOR_NONE;

    if ( a->prompt_line != ANCHOR_NONE || a->input_line  != ANCHOR_NONE ||
	 a->output_line != ANCHOR_NONE || a->end_line    != ANCHOR_NONE )
      return;				/* it keeps something, and so do
					   the blocks after it */

    if ( isOn(tb->folded) )
      b->folds--;
    assign(tb, terminal, NIL);
    deleteChain(ti->blocks, tb);
    if ( emptyChain(ti->blocks) )
      return;
  }
}


/** Is there still a block here?
 *
 * Two ways for one to end.  Everything it named is gone, which is the
 * plain case.  Or it still names a line but no longer the mark that
 * closed it: an erase takes the lines below the caret and leaves the
 * ones above, so a block can keep its prompt and lose its end.  It
 * cannot say how far it reaches any more, and a mark that is gone is
 * not a mark that never arrived -- that is a command still running,
 * which reaches to the caret.  See block_range().
 */

static bool
block_alive(RlcData b, TerminalBlock tb)
{ RlcAnchors a = tb->anchors;

  if ( !a )
    return false;

  if ( !block_anchor(b, a->prompt_line) && !block_anchor(b, a->input_line) &&
       !block_anchor(b, a->output_line) && !block_anchor(b, a->end_line) )
    return false;

  if ( a->end_line != ANCHOR_NONE && !block_anchor(b, a->end_line) )
    return false;

  return true;
}


/** Let go of the blocks whose lines have left the buffer.  The
 * incremental path above sees every line that is recycled; this is for
 * the wholesale ones, where the scroll-back is dropped in one go.
 */

static void
rlc_sweep_blocks(RlcData b)
{ TerminalImage ti = b->object;
  Chain gone;
  Cell cl;

  if ( !ti || isNil(ti->blocks) || emptyChain(ti->blocks) )
    return;

  gone = answerObject(ClassChain, EAV);
  for_cell(cl, ti->blocks)
  { TerminalBlock tb = cl->value;

    if ( !block_alive(b, tb) )
      appendChain(gone, tb);
  }

  for_cell(cl, gone)
  { TerminalBlock tb = cl->value;

    assign(tb, terminal, NIL);
    deleteChain(ti->blocks, tb);
  }
  doneObject(gone);

  rlc_restamp_folds(b);
}


/** Where the marks of the block being built go. */

static void
osc133_open_block(RlcData b)
{ TerminalImage ti = b->object;
  TerminalBlock tb;

  if ( !ti || isNil(ti->blocks) )
    return;

  if ( (tb=newObject(ClassTerminalBlock, ti, EAV)) )
  { assign(tb, id, toInt(b->next_block_id++));
    appendChain(ti->blocks, tb);
  }
}


/** The value of a `k=' parameter of a mark, or 0.  Everything after the
 * mark letter is a list of key=value parameters; `k' says what kind of
 * prompt an `A' is, `s' for the secondary prompt of an input the client
 * is still collecting.  See ->prompt_mark.
 */

static int
osc133_kind(const uchar_t *param)
{ for(const uchar_t *s = param; *s; s++)
  { if ( s[0] == ';' && s[1] == 'k' && s[2] == '=' )
      return (int)s[3];
  }

  return 0;
}


/** What a client says with an OSC 133 mark, and what the terminal makes of
 * it: where a prompt starts (`prompt'), where the line the user edits
 * starts (`input'), where that line was entered and its output begins
 * (`output'), and where the output ends (`end').  `continuation' is the
 * `k=s' of a secondary prompt, i.e. the client is asking for another line
 * of an input it has not finished collecting.
 *
 * A subclass may refine this to act on what its client is doing -- see
 * class prolog_terminal, which folds the command before the one being
 * entered.  A refinement must not write to the terminal or destroy it:
 * the escape sequence this arrived in is still being parsed, and output
 * of its own would move the very lines and blocks that parse is holding.
 */

static status
promptMarkTerminalImage(TerminalImage ti, Name kind, BoolObj continuation)
{ RlcData b = ti->data;
  TerminalBlock tb;
  RlcAnchors a;

  if ( !b )
    fail;
  if ( rlc_alt_screen(b) )
    succeed;				/* What an application on the
					   alternate screen marks is not a
					   command of the client, and the
					   lines it would name are given
					   back when the screen is. */
  tb = rlc_last_block(b);
  a  = tb ? tb->anchors : NULL;

  b->prompt_marks = true;

  if ( kind == NAME_prompt )
  { b->input_active    = false;
    b->input_continued = isOn(continuation); /* see rlc_first_input() */
    if ( a && isOn(continuation) )
    { /* A secondary prompt: the client is asking for another line of
       * an input it has not finished collecting, which is one command
       * to whoever is typing it.  The block stays open, and with it the
       * prompt of the line the command started on, which is where its
       * marker belongs.
       *
       * If nothing was printed between the last two marks there is no
       * output yet, only a line of the command; let go of it so that
       * the `output' after this prompt anchors the real output.  If
       * something was printed, this is a read from inside a command
       * that is running, and its output stands.
       */
      a->continued = true;
      if ( a->output_line != ANCHOR_NONE &&
	   a->output_line == a->end_line && a->output_char == a->end_char )
      { a->output_line = a->output_char = ANCHOR_NONE;
	a->end_line    = a->end_char    = ANCHOR_NONE;
	assign(tb, running, OFF);
      }
      succeed;
    }
    if ( !a || a->output_line != ANCHOR_NONE )
    { if ( a && a->end_line == ANCHOR_NONE )
      { a->end_line = b->caret_y;	/* a client that marks no `D' ends */
	a->end_char = b->caret_x;	/* its output where the next one starts */
	assign(tb, running, OFF);
	rlc_restamp_folds(b);		/* it can be folded now */
      }
      osc133_open_block(b);
      if ( !(tb=rlc_last_block(b)) )
	succeed;
      a = tb->anchors;
    }
    a->prompt_line = b->caret_y;	/* the same prompt, drawn again */
    a->prompt_char = b->caret_x;
  } else if ( kind == NAME_input )
  { b->input_active = true;
    b->input_line   = b->caret_y;
    b->input_char   = b->caret_x;
    if ( !a )				/* a read that marked no prompt */
    { osc133_open_block(b);
      if ( !(tb=rlc_last_block(b)) )
	succeed;
      a = tb->anchors;
    }
    if ( !a->continued )		/* the command starts on its first */
    { a->input_line = b->caret_y;	/* line, not on the one being added */
      a->input_char = b->caret_x;
    } else if ( a->cont_char == ANCHOR_NONE )
    { a->cont_char = b->caret_x;	/* where its later lines start, past
					   the continuation prompt */
    }
  } else if ( kind == NAME_output )	/* the line was entered */
  { b->input_active = false;
    if ( a && a->output_line == ANCHOR_NONE )
    { a->output_line = b->caret_y;
      a->output_char = b->caret_x;
      assign(tb, running, ON);
    }
  } else				/* NAME_end: its output is over */
  { b->input_active = false;
    if ( a && a->output_line != ANCHOR_NONE )
    { a->end_line = b->caret_y;
      a->end_char = b->caret_x;
      assign(tb, running, OFF);
      rlc_restamp_folds(b);		/* it can be folded now */
    }
  }

  succeed;
}


		 /*******************************
		 *	  OSC 52: CLIPBOARD	*
		 *******************************/

/* OSC 52 lets the client set the clipboard: ESC ] 52 ; <targets> ;
 * <base64> ST.  Full screen applications that take the mouse, and
 * therefore make their own selection, copy this way, as do vim, neovim
 * and tmux.  The payload is the text copied, so it is not limited to
 * the length of a URL as the other OSC strings are: it is collected
 * separately, and dropped as a whole if it exceeds OSC52_MAX.
 *
 * Asking for the clipboard (a payload of `?') is refused: any program
 * that writes to the terminal could read the clipboard otherwise.
 * Setting it can be disabled using the class variable
 * terminal_image.clipboard_write.
 */

static void
osc_string_reset(osc_string *os)
{ if ( os->data )
    rlc_free(os->data);
  memset(os, 0, sizeof(*os));
}

/* True if `chr' completes BEL or ST (ESC \), which end an OSC string */

static bool
osc_string_ends(const osc_string *os, int chr)
{ return chr == '\a' || (chr == '\\' && os->esc);
}

/* Add `chr'.  Discard the entire string if it is not `valid' or there are
 * more than `max' characters.
 */

static void
osc_string_add(osc_string *os, int chr, bool valid, size_t max)
{ if ( os->esc )			/* ESC that did not start ST */
    os->discard = true;
  os->esc = (chr == ESC);
  if ( os->esc || os->discard )
    return;

  if ( !valid || os->len >= max )
  { os->discard = true;
    return;
  }

  if ( os->len+1 >= os->size )
  { size_t size = os->size ? os->size*2 : 256;
    uchar_t *data = rlc_realloc(os->data, size*sizeof(*data));

    if ( !data )
    { os->discard = true;
      return;
    }
    os->data = data;
    os->size = size;
  }
  os->data[os->len++] = chr;
  os->data[os->len] = 0;
}

static int
base64_value(int c)
{ if ( c >= 'A' && c <= 'Z' ) return c-'A';
  if ( c >= 'a' && c <= 'z' ) return c-'a'+26;
  if ( c >= '0' && c <= '9' ) return c-'0'+52;
  if ( c == '+' ) return 62;
  if ( c == '/' ) return 63;
  return -1;
}

/* Decode `len` bytes of base64 into a malloced, 0-terminated string.
 * Padding is optional.  Returns NULL if `in` is not base64.
 */

static char *
base64_decode(const char *in, size_t len)
{ char *out = rlc_malloc(len/4*3 + 4);
  char *o = out;

  if ( !out )
    return NULL;
  unsigned int acc = 0;
  int bits = 0;
  size_t i;

  for(i=0; i<len && in[i] != '='; i++)
  { int v = base64_value(in[i]);

    if ( v < 0 )
    { rlc_free(out);
      return NULL;
    }
    acc = (acc<<6)|v;
    if ( (bits += 6) >= 8 )
    { bits -= 8;
      *o++ = (char)((acc>>bits)&0xff);
    }
  }
  for(; i<len; i++)			/* only padding may follow */
  { if ( in[i] != '=' )
    { rlc_free(out);
      return NULL;
    }
  }
  *o = EOS;

  return out;
}

static void
osc52_command(RlcData b, const char *data, size_t len)
{ TerminalImage ti = b->object;
  const char *sep = memchr(data, ';', len);

  if ( !sep )
    return;

  const char *payload = sep+1;
  size_t plen = len - (size_t)(payload-data);

  if ( plen == 1 && payload[0] == '?' )
  { DEBUG(NAME_term, Cprintf("OSC 52: refused to report the clipboard\n"));
    return;
  }
  if ( plen == 0 ||
       !isOn(getClassVariableValueObject(ti, NAME_clipboardWrite)) )
    return;

  bool clipboard = (sep == data);	/* no targets: the clipboard */
  bool primary = false;
  for(const char *t=data; t<sep; t++)
  { switch(*t)
    { case 'c': clipboard = true; break;
      case 'p':
      case 's': primary = true; break;
    }					/* q and 0-7 we do not have */
  }
  if ( !clipboard && !primary )
    return;

  char *text = base64_decode(payload, plen);
  if ( !text )
  { DEBUG(NAME_term, Cprintf("OSC 52: payload is not base64\n"));
    return;
  }

  DisplayObj d = CurrentDisplay(ti);
  AnswerMark mark;
  markAnswerStack(mark);
  StringObj str = UTF8ToString(text);
  addCodeReference(str);
  if ( clipboard )
    send(d, NAME_selection, NAME_clipboard, str, EAV);
  if ( primary )
    send(d, NAME_selection, NAME_primary, str, EAV);
  delCodeReference(str);
  freeableObj(str);
  rewindAnswerStack(mark, NIL);
  rlc_free(text);
}

/* Add `chr` to the OSC 52 string being received.  True if it ended the
 * string, which is then acted on.  The string ends at BEL or at ST
 * (ESC \).
 */

static bool
osc52_char(RlcData b, int chr)
{ osc_string *os = &b->osc52;

  if ( osc_string_ends(os, chr) )
  { if ( !os->discard && os->data )
    { char *data = (char*)os->data;	/* ASCII, so we can do this in place */

      for(size_t i=0; i<os->len; i++)
	data[i] = (char)os->data[i];
      osc52_command(b, data, os->len);
    }
    osc_string_reset(os);
    return true;
  }
					/* base64 and targets are ASCII */
  osc_string_add(os, chr, chr >= 0x20 && chr <= 0x7e, OSC52_MAX);

  return false;
}


static void
osc_command(RlcData b, int param, const uchar_t *link)
{ switch(param)
  { case 0:			/* should set title and icon name */
    case 2:			/* only sets title */
    { AnswerMark mark;
      StringObj s = TCHAR2String(link);
      markAnswerStack(mark);
      addCodeReference(s);
      send(b->object, NAME_windowLabel, s, EAV);
      delCodeReference(s);
      freeableObj(s);
      rewindAnswerStack(mark, NIL);
      break;
    }
    case 7:			/* working directory of the client */
    { Name host;
      Name dir = osc7_directory(link, &host);
      report_directory(b, dir, host);
      break;
    }
    case 8:			/* 8;<params>;<URL>: hyperlink */
    { const uchar_t *url = link;

      while(*url && *url != ';')	/* we have no use for the params */
	url++;
      if ( *url != ';' )		/* malformed: no URL at all */
	break;
      url++;
      DEBUG(NAME_term, Cprintf("Link: \"%ls\"\n", url));
      if ( *url )
	rlc_link_start(b, url);
      else
	rlc_link_end(b);
      break;
    }
    case 9:			/* 9;<path>: the same, Windows style */
    { Name dir = osc9_directory(link);
      if ( notNil(dir) )
	report_directory(b, dir, NIL);
      break;
    }
    case 10:			/* default foreground colour */
    case 11:			/* default background colour */
    { TerminalImage ti = b->object;
      if ( link[0] == '?' && link[1] == 0 )
      { COLORRGBA rgba = fill_rgba(param == 10 ? ti->colour : ti->background);
	char buf[64];
	/* Four hex digits per channel, the 8 bit value doubled, as
	 * xterm reports them.  Two would be just as valid an X colour
	 * name, but termenv, which is what a Go client asks with, only
	 * accepts a reply of the length xterm's has.
	 */
	snprintf(buf, sizeof(buf),
		 S_ESC"]%d;rgb:%02x%02x/%02x%02x/%02x%02x"S_ESC"\\",
		 param,
		 (unsigned)ColorRValue(rgba), (unsigned)ColorRValue(rgba),
		 (unsigned)ColorGValue(rgba), (unsigned)ColorGValue(rgba),
		 (unsigned)ColorBValue(rgba), (unsigned)ColorBValue(rgba));
	rlc_send(b, buf, strlen(buf));
      } else
      { COLORRGBA rgba;
	if ( parse_rgb_spec(link, &rgba) )
	{ AnswerMark mark;
	  markAnswerStack(mark);
	  Colour nc = ws_pixel_to_colour(rgba);
	  if ( nc )
	  { addCodeReference(nc);
	    send(ti, param == 10 ? NAME_colour : NAME_background, nc, EAV);
	    delCodeReference(nc);
	    freeableObj(nc);
	  }
	  rewindAnswerStack(mark, NIL);
	}
      }
      break;
    }
    case 133:			/* semantic prompt marks */
    { Name kind = NULL;

      switch(link[0])
      { case 'A': kind = NAME_prompt; break;
	case 'B': kind = NAME_input;  break;
	case 'C': kind = NAME_output; break;
	case 'D': kind = NAME_end;    break;
      }
      if ( kind )
	send(b->object, NAME_promptMark, kind,
	     osc133_kind(link) == 's' ? ON : OFF, EAV);
      break;
    }
    default:
      DEBUG(NAME_term, Cprintf("Unknown OSC command: %d\n", param));
  }
}

#ifdef _DEBUG
#define CMD(c) do {cmd = #c; c;} while(0)
#else
#define CMD(c) do {c;} while(0)
#endif

static void
rlc_putansi(RlcData b, int chr)
{
#ifdef _DEBUG
  const char *cmd;
#endif

#ifdef XPCE_TERM_TRACE
  { static const char *names[] = {		/* must track ansi_state */
      "INITIAL", "ESC", "G0", "G1", "ANSI", "OSC", "OSCARG", "OSCTEXT",
      "DEC_PRIVATE", "CSI_INTERMEDIATE", "DCS", "DCS_ESC"
    };
    const char *st = (b->cmdstat >= 0 && b->cmdstat < (int)(sizeof(names)/sizeof(*names)))
		    ? names[b->cmdstat] : "?";
    tlog("rlc_putansi state=%s 0x%X%s\n", st, chr,
	 (chr >= 0x20 && chr < 0x7F) ? "" : " (control)");
  }
#endif
  switch(b->cmdstat)
  { case CMD_INITIAL:
      switch(chr)
      { case '\b':
	  CMD(rlc_caret_backward(b, 1));
	  break;
        case 0x7:			/* BEL */
	  send(b->object, NAME_alert, EAV);
	  break;
	case '\r':
	  CMD(rlc_cariage_return(b));
	  break;
	case '\n':
	  CMD(rlc_caret_down(b, 1));
	  break;
	case '\t':
	  CMD(rlc_tab(b));
	  break;
	case 27:			/* ESC */
	  b->cmdstat = CMD_ESC;
	  break;
	case 0:				/* NUL */
	case 0x7F:			/* DEL */
	  break;			/* ignored, as on a VT100 */
	case 0x0F:			/* SI (Shift In) */
	  b->shift_in = true;
	  break;
	case 0x0E:			/* SO (Shift Out */
	  b->shift_in = false;
	  break;
	default:
	  if ( chr < 0x20 )		/* unhandled C0 control: ignore */
	    break;			/* (e.g. \001/\002 from a bash PS0) */
	  CMD(rlc_put(b, chr));
	  break;
      }
      break;
    case CMD_ESC:
      switch(chr)
      { case '[':
	  b->cmdstat = CMD_ANSI;
	  b->argc    = 0;
	  b->argstat = 0;		/* no arg */
	  b->csi_private = 0;
	  b->csi_intermediate = 0;
	  break;
	case ']':
	  b->cmdstat = CMD_OSC;
	  break;
	case '(':
	  b->cmdstat = CMD_G0;
	  break;
	case ')':
	  b->cmdstat = CMD_G1;
	  break;
	case 'M':			/* RI: reverse index */
	  CMD(rlc_reverse_index(b));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case 'D':			/* IND: index */
	  CMD(rlc_caret_down(b, 1));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case 'E':			/* NEL: next line */
	  CMD(rlc_cariage_return(b));
	  CMD(rlc_caret_down(b, 1));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case 'c':			/* RIS: reset to initial state */
	  CMD(rlc_reset(b));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case 'H':			/* HTS: set a tab stop */
	  CMD(rlc_set_tab(b, rlc_cell_to_vcol(&b->lines[b->caret_y],
					      b->caret_x), true));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case '7':			/* DECSC: save cursor */
	  CMD(rlc_save_cursor(b));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case '8':			/* DECRC: restore cursor */
	  CMD(rlc_restore_cursor(b));
	  b->cmdstat = CMD_INITIAL;
	  break;
	case '=':			/* DECKPAM: application keypad */
	  b->app_keypad_mode = true;
	  b->cmdstat = CMD_INITIAL;
	  break;
	case '>':			/* DECKPNM: numeric keypad */
	  b->app_keypad_mode = false;
	  b->cmdstat = CMD_INITIAL;
	  break;
	case 'P':			/* DCS introducer */
	  b->cmdstat = CMD_DCS;
	  break;
	case '\\':			/* stray ST without a string */
	  b->cmdstat = CMD_INITIAL;
	  break;
	default:
	  DEBUG(NAME_term, Cprintf("Unknown escape: ESC%c\n", chr));
	  b->cmdstat = CMD_INITIAL;
	  break;
      }
      break;
    case CMD_DCS:
      /* Device Control String body.  Swallow until BEL or ESC '\\' (ST).
	 We do not parse XTGETTCAP / DECRQSS; vim treats no reply as
	 "capability unknown" and falls back to its compiled terminfo.
       */
      if ( chr == '\a' )
	b->cmdstat = CMD_INITIAL;
      else if ( chr == ESC )
	b->cmdstat = CMD_DCS_ESC;
      break;
    case CMD_DCS_ESC:
      /* '\\' closes the DCS (ST = ESC '\\'); anything else continues the
	 body.
       */
      b->cmdstat = (chr == '\\') ? CMD_INITIAL : CMD_DCS;
      break;
    case CMD_G0:
      switch(chr)
      { case 'B':
	  b->G0 = G_ASCII;
	  break;
	case '0':
	  b->G0 = G_GRAPHICS;
	  break;
      }
      b->cmdstat = CMD_INITIAL;
      break;
    case CMD_G1:
      switch(chr)
      { case 'B':
	  b->G1 = G_ASCII;
	  break;
	case '0':
	  b->G1 = G_GRAPHICS;
	  break;
      }
      b->cmdstat = CMD_INITIAL;
      break;
    case CMD_OSC:
      if ( chr >= '0' && chr <= '9' )
      { b->cmdstat = CMD_OSCARG;
	b->argc    = 0;
	b->argstat = 1;
	b->argv[b->argc] = (chr - '0');
      } else
      { b->cmdstat = CMD_INITIAL;
      }
      break;
    case CMD_OSCTEXT:
      if ( b->argv[0] == 52 )		/* may be far longer than a URL */
      { if ( osc52_char(b, chr) )
	  b->cmdstat = CMD_INITIAL;
	break;
      }
      if ( b->argv[0] == OSC_ELLIPSIS )	/* idem */
      { if ( hidden_char(b, chr) )
	  b->cmdstat = CMD_INITIAL;
	break;
      }
      if ( b->link_len < ANSI_MAX_LINK-1 )
      { bool end = false;
	b->link[b->link_len++] = chr;
	b->link[b->link_len] = 0;
	if ( chr == '\a' )
	{ b->link_len--;
	  end = true;
	} else if ( chr == '\\' && b->link_len >= 2 &&
		    b->link[b->link_len-2] == ESC )
	{ b->link_len -= 2;
	  end = true;
	}
	if ( end )
	{ b->link[b->link_len] = 0;
	  osc_command(b, b->argv[0], b->link);
	  b->cmdstat = CMD_INITIAL;
	}
	break;
      } else			/* too long, emit as text */
      { b->cmdstat = CMD_INITIAL;
	b->link[b->link_len] = 0;
	for(uchar_t *split=b->link; *split; split++)
	  rlc_put(b, *split);
      }
      break;
    case CMD_CSI_INTERMEDIATE:
      /* Consume further intermediates (0x20-0x2F).  A final byte
	 (0x40-0x7E) terminates the sequence; of those we act on DECSTR
	 (CSI ! p) and discard the rest.  Any other byte aborts
	 (treated as end of sequence) per ECMA-48.
       */
      if ( chr >= 0x20 && chr <= 0x2F )
      { b->csi_intermediate = 0;	/* more than one: none of ours */
	return;
      }
      if ( b->csi_intermediate == '!' && chr == 'p' )
	CMD(rlc_soft_reset(b));
      b->cmdstat = CMD_INITIAL;
      break;
    case CMD_ANSI:			/* ESC [ */
    case CMD_DEC_PRIVATE:		/* ESC [ ? */
    case CMD_OSCARG:			/* ESC ] <digit> */
      if ( chr >= '0' && chr <= '9' )
      { if ( !b->argstat )
	{ b->argv[b->argc] = (chr - '0');
	  b->argstat = 1;		/* positive */
	} else if ( b->argv[b->argc] <= (INT_MAX - 9)/10 )
	{ b->argv[b->argc] = b->argv[b->argc] * 10 + (chr - '0');
	} else				/* saturate rather than overflow */
	{ b->argv[b->argc] = INT_MAX;
	}

	break;
      }
      if ( !b->argstat && chr == '-' )
      { b->argstat = -1;		/* negative */
	break;
      }
      if ( b->argstat )
      { b->argv[b->argc] *= b->argstat;
	if ( b->argc < (ANSI_MAX_ARGC-1) )
	  b->argc++;			/* silently discard more of them */
	b->argstat = 0;
      }
      /* ECMA-48: zero or more intermediate bytes (0x20-0x2F) may appear
	 between the parameter bytes and the final byte (0x40-0x7E).
	 Of the combinations xterm/vim use -- CSI ! p (DECSTR), " p
	 (DECSCL), $ p (DECRQM), % q (XTQMODKEYS) -- we act on DECSTR
	 and consume the rest of the sequence silently.  OSC arg state
	 has its own terminator handling and is excluded.
       */
      if ( b->cmdstat != CMD_OSCARG && chr >= 0x20 && chr <= 0x2F )
      { b->cmdstat = CMD_CSI_INTERMEDIATE;
	b->csi_intermediate = chr;
	return;
      }
      switch(chr)
      { case ';':
	  if ( b->cmdstat == CMD_OSCARG )
	  { b->cmdstat = CMD_OSCTEXT;
	    b->link_len = 0;
	  }
	  return;			/* wait for more args */
	case 'H':
	case 'f':
	{ rlc_need_arg(b, 1, 1); /* row */
	  rlc_need_arg(b, 2, 1); /* col */
	  int row = Bounds(b->argv[0], 1, b->window_size)-1;
	  int col = Bounds(b->argv[1], 1, b->width)-1;
	  CMD(rlc_set_caret(b, col, row));
	  break;
	}
	case 'd':		/* CSI Ps d — Line Position Absolute (VPA) */
	{ rlc_need_arg(b, 1, 1); /* row */
	  int row = Bounds(b->argv[0], 1, b->window_size)-1;
	  int col = rlc_caret_vcol(b);	/* the column, not the cell */
	  CMD(rlc_set_caret(b, col, row));
	  break;
	}
	case 'r':		/* CSI Ps ; Ps r — scrolling region (DECSTBM) */
	{ rlc_need_arg(b, 1, 1);		/* top row */
	  rlc_need_arg(b, 2, b->window_size);	/* bottom row */
	  int top = Bounds(b->argv[0], 1, b->window_size)-1;
	  int bottom = Bounds(b->argv[1], 1, b->window_size)-1;

	  if ( top < bottom )		/* a region holds at least two rows */
	  { b->scroll_top    = top;
	    b->scroll_bottom = bottom;
	    DEBUG(NAME_term, Cprintf("Scroll region %d..%d\n", top, bottom));
	    CMD(rlc_set_caret(b, 0, 0));	/* DECSTBM homes the caret */
	  }
	  break;
	}
	case 'A':
	{ rlc_need_arg(b, 1, 1);
	  int vcol = rlc_caret_vcol(b);	/* CUU moves within a column */
	  CMD(rlc_caret_up(b, b->argv[0]));
	  rlc_caret_to_vcol(b, vcol);
	  break;
	}
	case 'B':
	{ rlc_need_arg(b, 1, 1);
	  int vcol = rlc_caret_vcol(b);	/* CUD moves within a column */
	  /* rlc_caret_down() adds a line for each row below the last:
	     more than a screenful only costs time and memory */
	  int n = Bounds(b->argv[0], 0, b->window_size);
	  CMD(rlc_caret_down(b, n));
	  rlc_caret_to_vcol(b, vcol);
	  break;
	}
	case 'C':
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_cursor_forward(b, b->argv[0]));
	  break;
	case 'D':
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_caret_backward(b, b->argv[0]));
	  break;
	case 'G':
	  rlc_need_arg(b, 1, 0);
	  CMD(rlc_set_caret_x(b, b->argv[0]));
	  break;
	case 's':		/* CSI s — save the caret (SCOSC) */
	  if ( b->csi_private )	/* CSI ? Pm s is XTSAVE */
	    Dprint_csi(b, chr);
	  else
	    CMD(rlc_save_caret_position(b));
	  break;
	case 'u':		/* CSI u — restore the caret (SCORC) */
	  if ( b->csi_private )	/* CSI < u and friends are the kitty */
	    Dprint_csi(b, chr);	/* keyboard protocol */
	  else
	    CMD(rlc_restore_caret_position(b));
	  break;
	case 'J':
	  rlc_need_arg(b, 1, 0);
	  if ( b->argv[0] == 0 )
	    CMD(rlc_clear_from_cursor(b));
	  else if ( b->argv[0] == 1 )
	    CMD(rlc_erase_above(b));
	  else if ( b->argv[0] == 2 )
	    CMD(rlc_erase_display(b));
	  else if ( b->argv[0] == 3 )
	    CMD(rlc_erase_saved_lines(b));
	  else
	    Dprint_csi(b, chr);
	  break;
	case 'K':		/* CSI Ps K — Erase in Line (EL) */
	  rlc_need_arg(b, 1, 0);
	  CMD(rlc_erase_line(b, b->argv[0]));
	  break;
	case 'X':		/* CSI Ps X — Erase Character(s) (ECH) */
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_erase_chars(b, b->argv[0]));
	  break;
	case 'b':		/* CSI Ps b — Repeat (REP) */
	  rlc_need_arg(b, 1, 1);
	  if ( b->last_char )
	  { int n = Bounds(b->argv[0], 1, b->width);

	    for(int i=0; i<n; i++)
	      CMD(rlc_put(b, b->last_char));
	  }
	  break;
	case 'I':		/* CSI Ps I — Cursor Forward Tab (CHT) */
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_forward_tabs(b, Bounds(b->argv[0], 1, b->width)));
	  break;
	case 'Z':		/* CSI Ps Z — Cursor Backward Tab (CBT) */
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_back_tabs(b, Bounds(b->argv[0], 1, b->width)));
	  break;
	case 'g':		/* CSI Ps g — Tab Clear (TBC) */
	  rlc_need_arg(b, 1, 0);
	  if ( b->argv[0] == 0 )
	    CMD(rlc_set_tab(b, rlc_cell_to_vcol(&b->lines[b->caret_y],
						b->caret_x), false));
	  else if ( b->argv[0] == 3 )
	    memset(b->tabs, 0, sizeof(b->tabs));
	  else
	    Dprint_csi(b, chr);
	  break;
	case 'S':		/* CSI Ps S — Scroll Up (SU) */
	  if ( b->csi_private )			/* CSI ? Pi ; ... S is XTSMGRAPHICS */
	  { Dprint_csi(b, chr);
	    break;
	  }
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_scroll_up(b, Bounds(b->argv[0], 1, b->window_size)));
	  break;
	case 'T':		/* CSI Ps T — Scroll Down (SD) */
	  if ( b->argc > 1 )	/* mouse tracking takes five parameters */
	  { Dprint_csi(b, chr);
	    break;
	  }
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_scroll_down(b, Bounds(b->argv[0], 1, b->window_size)));
	  break;
	case 'm':
	  { if ( b->csi_private )	/* CSI > Pm m is XTMODKEYS, not SGR */
	    { Dprint_csi(b, chr);
	      break;
	    }
	    rlc_need_arg(b, 1, 0);

	    /* Walk the SGR parameter list.  Most codes are atomic (handled
	     * by rlc_sgr); 38/48 introduce a sub-sequence for extended
	     * color: 38;5;N or 48;5;N selects an xterm-256 color, and
	     * 38;2;R;G;B or 48;2;R;G;B selects a 24-bit color.  Anything
	     * malformed (too few following args, unknown mode) is dropped. */
	    for(int i=0; i<b->argc; )
	    { int code = b->argv[i];
	      if ( (code == 38 || code == 48) && i+1 < b->argc )
	      { bool fg = (code == 38);
		int mode = b->argv[i+1];
		if ( mode == 5 && i+2 < b->argc )
		{ CMD(rlc_256_colour(b, fg, b->argv[i+2]));
		  i += 3;
		  continue;
		} else if ( mode == 2 && i+4 < b->argc )
		{ CMD(rlc_24bit_colour(b, fg,
				       b->argv[i+2], b->argv[i+3], b->argv[i+4]));
		  i += 5;
		  continue;
		}
	      }
	      CMD(rlc_sgr(b, code));
	      i++;
	    }
	    break;
	  }
	case '@':		/* \e[<n>@: insert <n> spaces */
	{ rlc_need_arg(b, 1, 1);
	  int n = Bounds(b->argv[0], 1, b->width); /* more is the line */

	  for(int i=0; i<n; i++)
	    rlc_insert(b, ' ');
	  break;
	}
	case 'P':		/* CSI Ps P — Delete Character(s) (DCH) */
	  rlc_need_arg(b, 1, 1);
	  CMD(rlc_delete_chars(b, b->argv[0]));
	  break;
	case 'L':		/* CSI Ps L — Insert Line(s) (IL) */
	case 'M':		/* CSI Ps M — Delete Line(s) (DL) */
	{ rlc_need_arg(b, 1, 1);
	  int count = b->argv[0] < 1 ? 1 : b->argv[0];
	  /* The caret keeps the column it is on.  ECMA-48 takes it to the
	   * line home position, but no terminal a client is written
	   * against does that -- xterm and tmux both leave the column
	   * alone -- and an editor that opens a line in the middle of one
	   * and writes on it landed at the left margin here.  The column
	   * rather than the cell: the lines moved under the caret and the
	   * one it lands on may hold a different number of cells before
	   * that column.
	   */
	  int vcol = rlc_caret_vcol(b);
	  CMD(rlc_scroll_region(b, b->caret_y, chr == 'L' ? count : -count));
	  rlc_caret_to_vcol(b, vcol);
	  break;
	}
	/* The parameter prefixes of ECMA-48, 0x3c..0x3f.  A sequence
	 * carrying one is private and means nothing without it: `?' is
	 * the DEC modes, `>' the xterm extensions, `<' and `=' the
	 * kitty keyboard protocol.  Remembering the prefix is what
	 * keeps `CSI < u', which pops that protocol's flags, from
	 * being read as the `CSI u' that restores the caret -- and its
	 * `u' from being printed as text.
	 */
	case '<':
	case '=':
	case '>':
	case '?':
	  b->cmdstat = CMD_DEC_PRIVATE;
	  b->csi_private = chr;
	  return;
	case 'l':
	  if ( b->cmdstat == CMD_DEC_PRIVATE )
	  { rlc_need_arg(b, 1, 0);
	    rlc_clear_dec_mode(b, b->argv[0]);
	  } else
	  { rlc_need_arg(b, 1, 0);
	    rlc_set_ansi_mode(b, b->argv[0], false);
	  }
	  break;
	case 'h':
	  if ( b->cmdstat == CMD_DEC_PRIVATE )
	  { rlc_need_arg(b, 1, 0);
	    rlc_set_dec_mode(b, b->argv[0]);
	  } else
	  { rlc_need_arg(b, 1, 0);
	    rlc_set_ansi_mode(b, b->argv[0], true);
	  }
	  break;
	case 't':
	  if ( b->argv[0] == 22 )
	  { DEBUG(NAME_term, Cprintf("ESC[22;0;0t: un-minimize\n"));
	  } else if ( b->argv[0] == 23 )
	  { DEBUG(NAME_term, Cprintf("ESC[23;0;0t: minimize\n"));
	  } else if ( b->argv[0] == 8 )
	  { DEBUG(NAME_term, Cprintf("ESC[8;rows;colst: set size\n"));
	  } else
	    Dprint_csi(b, chr);
	  break;
	case 'n':
	  /* \e[6n: report row and column */
	  if ( b->argc == 1 && b->argv[0] == 6 )
	  { int row = rlc_window_row(b, b->caret_y)+1; /* not lines: folds */
	    int col = rlc_caret_vcol(b)+1;	/* the column, not the cell */
	    char buf[100];
	    snprintf(buf, sizeof(buf), S_ESC"[%d;%dR", row, col);
	    rlc_send(b, buf, strlen(buf));
	  } else
	  { Dprint_csi(b, chr);
	  }
	  break;
	case 'c':		/* CSI c — Device Attributes (DA) */
	{ const char *id = NULL;

	  if ( b->csi_private == 0 )		/* primary: VT100 with AVO */
	    id = S_ESC"[?1;2c";
	  else if ( b->csi_private == '>' )	/* secondary: VT100, no ROM */
	    id = S_ESC"[>0;10;0c";
	  if ( id )
	    rlc_send(b, id, strlen(id));
	  break;
	}
	default:
	  Dprint_csi(b, chr);
      }
      b->cmdstat = CMD_INITIAL;
  }

  rlc_check_assertions(b);
#ifdef _DEBUG
  (void)cmd;
#endif
}


static void
rlc_update(rlc_console c)
{ RlcData b = rlc_get_data(c);
  bool scrolled = rlc_normalise(b);

  if ( rlc_end_output(b) )
  { rlc_request_redraw(b);		/* relative to the view */
    rlc_update_scrollbar(b);
  } else if ( !scrolled )
    rlc_request_redraw(b);
}

static status
processClientOutputTerminalImage(TerminalImage ti,
				 char *buf, ssize_t count)
{ RlcData b = ti->data;
  bool debug = false;
  DEBUG(NAME_term, debug = true);

  if ( count > 0 )
  { if ( b->incomplete_cnt )
    { assert(b->incomplete_cnt <= MAX_INCOMPLETE);
      buf -= b->incomplete_cnt;
      count += b->incomplete_cnt;
      memcpy(buf, b->incomplete, b->incomplete_cnt);
      b->incomplete_cnt = 0;
    }

    const char *i = buf;
    const char *end = &buf[count];
    if ( debug ) Cprintf("Received (%d bytes): ", count);
    rlc_begin_output(b);
    while( i < end )
    { char c = *i;
      int sz = UTF8_FBN(c);
      if ( sz < 0 )		 /* Invalid UTF-8 */
      { if ( i < end )
	{ int chr = (*i++)&0xff; /* Send as single char */
	  rlc_putansi(b, chr);
	  if ( debug ) Dprint_chr(chr);
	} else
	{ break;
	}
      } else if ( i+sz >= end )	/* Incomplete UTF-8 */
      { size_t ic = end-i;
	b->incomplete_cnt = ic;
	memcpy(b->incomplete, i, ic);
	break;
      } else			/* Normal UTF-8 */
      { int chr;
	i = utf8_get_char(i, &chr);
	rlc_putansi(b, chr);
	if ( debug ) Dprint_chr(chr);
      }
    }
    if ( debug ) Cprintf("\n");
    rlc_update(b);
    succeed;
  } else if ( count == 0 )
  { if ( debug )
      Cprintf("%s: EOF\n", pp(ti));
  } else
  { if ( debug )
      Cprintf("%s: Error\n", pp(ti));
  }

  rlc_close_connection(b);
  fail;
}

/**
 * Prepare  the terminal's  client  streams by  setting the  encoding,
 * buffering and claim them to be tty streams.
 */

static void
set_stream_flags(IOSTREAM *s, unsigned int flags)
{ const unsigned int SIO_ABUF = (SIO_FBUF|SIO_LBUF|SIO_NBUF);
  s->flags &= ~SIO_ABUF;
  s->flags |= flags;
}

static void
set_stream_properties(IOSTREAM *i, IOSTREAM *o, IOSTREAM *e)
{ i->encoding = ENC_UTF8;
  o->encoding = ENC_UTF8;
  e->encoding = ENC_UTF8;

  i->flags &= ~(SIO_BOM);
  i->flags |= SIO_ISATTY;

  set_stream_flags(o, SIO_LBUF|SIO_ISATTY);
  set_stream_flags(e, SIO_NBUF|SIO_ISATTY);
}

#if HAVE_POSIX_OPENPT
		 /*******************************
		 *           PTY CODE           *
		 *******************************/

#include <fcntl.h>
#include <termios.h>
#include <sys/ioctl.h>
#include <signal.h>
#ifdef HAVE_STROPTS_H
#include <stropts.h>
#endif

/* Getting SIGWINCH  on MacOS seems  to depend on  _POSIX_C_SOURCE and
   _DARWIN_C_SOURCE, but there seem to be no combination that actually
   gives the symbol.   Time for a hack :(
 */
#if !defined(SIGWINCH) && defined(__APPLE__)
#define SIGWINCH 28
#endif

/**
 * Neither  side may  survive an  exec().   The client  hands its  own
 * descriptors to  a process it  starts -- a  shell of shell/0  or of
 * process_create/3 -- as  stdin, stdout and stderr,  and those it is
 * welcome to.  A copy of ours is  another matter: as long as a child
 * holds the master, the pty never  hangs up, so the child outlives us
 * rather than being sent  the SIGHUP that closing the  master owes it
 * when Prolog halts.
 */

static void
set_cloexec(int fd)
{ int flags;

  if ( fd >= 0 && (flags=fcntl(fd, F_GETFD)) != -1 )
    fcntl(fd, F_SETFD, flags|FD_CLOEXEC);
}

/**
 * Open the client side of our pty.
 *
 * O_CLOEXEC is POSIX 2008.  Asking for _XOPEN_SOURCE 600 rather than
 * 700 at the  top of this file hides it on  glibc, and the resulting
 * error names  the symbol rather  than the cause;  hence the check
 * below.
 */

#ifndef O_CLOEXEC
#error "O_CLOEXEC undeclared: check _XOPEN_SOURCE at the top of this file"
#endif

static int
open_pty_slave(RlcData b)
{ int fd = open(b->pty.slave_name, O_RDWR|O_NOCTTY|O_CLOEXEC);

#ifdef I_PUSH
/* On STREAMS systems (illumos, Solaris) a new pty slave is not a
   terminal until the terminal emulation and line discipline modules
   are pushed.  The modules belong to the device, not to the
   descriptor, so rlc_reclaim_pty() reopening it must not push them a
   second time.  I_FIND fails where STREAMS is absent, as on Linux
   with an old glibc that still has <stropts.h>.
*/
  if ( fd >= 0 && ioctl(fd, I_FIND, "ldterm") == 0 )
  { ioctl(fd, I_PUSH, "ptem");		/* see unx/process.c */
    ioctl(fd, I_PUSH, "ldterm");
    ioctl(fd, I_PUSH, "ttcompat");
  }
#endif

  return fd;
}

/**
 * Open one of the three client streams on the slave side of our pty.
 *
 * The descriptor is read-write whichever direction the stream itself
 * runs in.  A terminal is one device that a program both reads and
 * writes, and on a real one stdin, stdout and stderr are the same
 * read-write description; code that asks the terminal a question
 * relies on that.  Writing the query to stdout and reading the answer
 * from it is what termenv does (the OSC 10/11 colour queries of every
 * Go TUI, `gh' among them), and a write-only stdout makes that read
 * fail with EBADF.  The answer then stays in the input queue and the
 * next program to read stdin finds an escape sequence it never asked
 * for.
 *
 * Unlike the descriptor, the stream keeps the direction asked for:
 * only the client's stdin is an input stream.  The descriptor is the
 * part a child process inherits, and the part that has to look like a
 * terminal.
 */

static IOSTREAM *
open_pty_client_stream(RlcData b, const char *mode)
{ int fd = open(b->pty.slave_name, O_RDWR|O_NOCTTY);

  if ( fd < 0 )
    return NULL;

  IOSTREAM *s = Sfdopen(fd, mode);
  if ( !s )
    close(fd);

  return s;
}

/**
 * Establish  a pty  pair between  the xpce  terminal and  the client.
 * Normally,  the client  is a  Prolog  thread, but  this design  also
 * allows  forking and  attaching  an arbitrary  process  to our  xpce
 * terminal.
 */

static bool
rlc_open_pty_pair(RlcData b)
{ int cols, rows;

  memset(&b->pty, 0, sizeof(b->pty));
  for(int i=0; i<3; i++)
    b->pty.client_fd[i] = -1;

  b->pty.master_fd = posix_openpt(O_RDWR | O_NOCTTY);
  if ( b->pty.master_fd < 0 )
    return errorPce(b->object, NAME_cannotOpenPty);
  set_cloexec(b->pty.master_fd);

  if ( grantpt(b->pty.master_fd) < 0 )
  { close(b->pty.master_fd);
    return errorPce(b->object, NAME_cannotGrantPty);
  }

  if ( unlockpt(b->pty.master_fd) < 0 )
  { close(b->pty.master_fd);
    return errorPce(b->object, NAME_cannotUnlockPty);
  }

  char *slave = ptsname(b->pty.master_fd);
  if ( !slave )
  { close(b->pty.master_fd);
    return errorPce(b->object, NAME_cannotPtsname);
  }

  strncpy(b->pty.slave_name, slave, sizeof(b->pty.slave_name) - 1);
  b->pty.slave_fd = open_pty_slave(b);
  if ( b->pty.slave_fd < 0 )
  { close(b->pty.master_fd);
    return errorPce(b->object, NAME_cannotOpenPty);
  }
  b->pty.open = true;
  b->pty.watch = add_fd_to_watch(b->pty.master_fd, FD_READY_TERMINAL, b->object);
  pceRegisterConsole(b->pty.slave_fd, CON_DRAIN_TCFLUSH);
  rlc_pty_size(b, &cols, &rows);
  rlc_resize_pty(b, cols, rows);

  return true;
}

/**
 * Reconnect the client side of the pty after the kernel revoked it.
 *
 * A process that made this pty its  controlling terminal -- a child of
 * shell/1 or process_create/3 -- is the session leader of a session
 * that owns a terminal, and on BSD systems, MacOS among them, the
 * kernel revokes such a terminal when its session leader exits.  It
 * detaches every descriptor on the slave side from the device, in
 * this process as well: the fds stay open, but read() and write() on
 * them fail with EIO and the master sees end of file.  Linux does not
 * do this and never reaches the reconnect below.
 *
 * The device itself survives, so opening it again gives a working
 * terminal, which we dup2() back onto the descriptors we and our
 * client hold.  The fd numbers stay as they were, which is what makes
 * this repairable at all: the client's Prolog streams and the console
 * we registered both remember the descriptor rather than the device.
 *
 * shell/1 does the same for its caller as soon as the child is gone
 * (restore_ctty() in src/os/pl-os.c), because the calling thread is
 * back and writing before we get to see the end of file here.  This
 * catches what it cannot: a process the client left running.
 *
 * @return true if the pty was revoked and is now usable again.
 */

static bool
rlc_reclaim_pty(RlcData b)
{ struct termios tio;

  if ( !b->pty.open || b->pty.slave_fd < 0 ||
       tcgetattr(b->pty.slave_fd, &tio) == 0 )
    return false;			/* not revoked */

  int fd = open_pty_slave(b);
  if ( fd < 0 )
    return false;

  int fds[4] = { b->pty.slave_fd,	/* Ours and the client's three */
		 b->pty.client_fd[0],
		 b->pty.client_fd[1],
		 b->pty.client_fd[2]
	       };

  for(int i=0; i<4; i++)		/* leave what shell/1 already did */
  { if ( fds[i] >= 0 && fds[i] != fd && tcgetattr(fds[i], &tio) < 0 )
    { dup2(fd, fds[i]);
      set_cloexec(fds[i]);		/* dup2() does not carry it over */
    }
  }
  close(fd);
  if ( b->pty.watch )			/* the revoke was not the end */
    watch_clear_eof(b->pty.watch);

  DEBUG(NAME_term, Cprintf("%s: reclaimed revoked pty %s\n",
			   pp(b->object), b->pty.slave_name));
  return true;
}

static void
rlc_close_connection(RlcData b)
{ if ( b->pty.open )
  { if ( b->pty.watch )		/* the watcher closes master_fd */
    { remove_fd_watch_and_close(b->pty.watch);
      b->pty.watch = NULL;
      b->pty.master_fd = -1;
    }
    if ( b->pty.master_fd >= 0 )
    { close(b->pty.master_fd);
      b->pty.master_fd = -1;
    }
    if ( b->pty.slave_fd >= 0 )	/* leave to the client? */
    { pceUnregisterConsole(b->pty.slave_fd);
      close(b->pty.slave_fd);
      b->pty.slave_fd = -1;
    }
    for(int i=0; i<3; i++)
      b->pty.client_fd[i] = -1;
    b->pty.open = false;
  }
}

/* Zero if we never opened a pty, -1 once we closed it, and both mean
 * there is no client to send to.
 */

static ssize_t
rlc_send(RlcData b, const char *buffer, size_t count)
{ if ( b->pty.master_fd > 0 )
  { if ( memchr(buffer, '\r', count) || memchr(buffer, '\n', count) )
      rlc_expect_foreground_change(b);
    return write(b->pty.master_fd, buffer, count);
  } else
  { Cprintf("Nowhere to send data\n");
    return -1;
  }
}

/**
 * Does the line discipline echo what we send to the pty?
 *
 * Returns -1 if we cannot tell.  Echo off says a client put the tty in
 * raw mode, which is how we know it reads and displays by itself.
 */

static int
rlc_tty_echo(RlcData b)
{ struct termios tio;

  if ( b->pty.open && b->pty.slave_fd >= 0 &&
       tcgetattr(b->pty.slave_fd, &tio) == 0 )
    return (tio.c_lflag & ECHO) != 0;

  return -1;
}

/**
 * Process group that owns the pty, or 0 if there is none.
 *
 * A pty only has a foreground process group once a process made it
 * its controlling terminal.  Our own client, a Prolog thread, cannot
 * do so: it shares this process, which has a terminal of its own and
 * may run several of these windows.  A process started from that
 * thread does, though.  See adopt_ctty() in pl-os.c and process.c.
 *
 * This makes the kernel answer whether an external process is running
 * in this terminal, without either side telling us about it.
 */

static int
rlc_foreground_process(RlcData b)
{ if ( b->pty.open )
  { pid_t pgid = tcgetpgrp(b->pty.master_fd);

    if ( pgid > 0 && pgid != getpgrp() )
      return pgid;
  }

  return 0;
}

static bool
rlc_client_owns_terminal(RlcData b)
{ return rlc_foreground_process(b) > 0;
}

#if defined(__APPLE__) || defined(KERN_PROC_CWD)
/**
 * Copy a path from a fixed size field of an OS struct into `buf`.  The
 * field need not be terminated, so we bound the length by its size.
 *
 * @return false if the path does not fit; a truncated path is a
 * different directory and thus worse than none.
 */

static bool
rlc_copy_path(char *buf, size_t size, const char *path, size_t pathlen)
{ size_t len = strnlen(path, pathlen);

  if ( len >= size )
    return false;

  memcpy(buf, path, len);
  buf[len] = 0;

  return true;
}
#endif

/**
 * Working directory of the process that owns the pty.
 *
 * The foreground process group is named after its leader, so its pid is
 * the pgid we get from the kernel.  Asking the OS where that process is
 * needs no cooperation from the client, unlike OSC 7, but there is no
 * portable way to do it and some systems provide none at all.  OpenBSD
 * is one; there, and on Windows, OSC 7 is all we have.
 *
 * @return true if `buf` was filled with the directory.
 */

static bool
rlc_foreground_directory(RlcData b, char *buf, size_t size)
{ pid_t pid = rlc_foreground_process(b);

  if ( pid <= 0 )
    return false;

#if defined(__linux__) || defined(__NetBSD__) || defined(__sun)
  char procfile[64];

#ifdef __sun
  snprintf(procfile, sizeof(procfile), "/proc/%d/path/cwd", (int)pid);
#else
  snprintf(procfile, sizeof(procfile), "/proc/%d/cwd", (int)pid);
#endif

  ssize_t len = readlink(procfile, buf, size-1);
  if ( len > 0 )
  { buf[len] = 0;
    return true;
  }
#elif defined(__APPLE__)
  struct proc_vnodepathinfo vpi;

  if ( proc_pidinfo(pid, PROC_PIDVNODEPATHINFO, 0, &vpi, sizeof(vpi)) ==
       sizeof(vpi) )
    return rlc_copy_path(buf, size, vpi.pvi_cdir.vip_path,
			 sizeof(vpi.pvi_cdir.vip_path));
#elif defined(KERN_PROC_CWD)		/* FreeBSD and friends */
  struct kinfo_file kf;
  int mib[4] = { CTL_KERN, KERN_PROC, KERN_PROC_CWD, (int)pid };
  size_t len = sizeof(kf);

  if ( sysctl(mib, 4, &kf, &len, NULL, 0) == 0 && len >= sizeof(kf) )
    return rlc_copy_path(buf, size, kf.kf_path, sizeof(kf.kf_path));
#else
  (void)buf;
  (void)size;
#endif

  return false;
}

/**
 * Name of the program that owns the pty: what the OS calls the leader
 * of the foreground process group.  Like rlc_foreground_directory()
 * this needs no cooperation from the client.  The name is the one the
 * kernel keeps for the process, which is short (15 bytes on Linux) and
 * for a script is the name of the script rather than of its
 * interpreter.
 *
 * @return true if `buf` was filled with the name.
 */

static bool
rlc_foreground_command(RlcData b, char *buf, size_t size)
{ pid_t pid = rlc_foreground_process(b);

  if ( pid <= 0 || size == 0 )
    return false;

#if defined(__linux__)
  char procfile[64];
  int fd;

  snprintf(procfile, sizeof(procfile), "/proc/%d/comm", (int)pid);
  if ( (fd=open(procfile, O_RDONLY)) >= 0 )
  { ssize_t len = read(fd, buf, size-1);

    close(fd);
    if ( len > 0 && buf[len-1] == '\n' )
      len--;
    if ( len > 0 )
    { buf[len] = 0;
      return true;
    }
  }
#elif defined(__APPLE__)
  if ( proc_name(pid, buf, (uint32_t)size) > 0 )
    return true;
#elif defined(__FreeBSD__) && defined(KERN_PROC_PID)
  struct kinfo_proc kp;
  int mib[4] = { CTL_KERN, KERN_PROC, KERN_PROC_PID, (int)pid };
  size_t len = sizeof(kp);

  if ( sysctl(mib, 4, &kp, &len, NULL, 0) == 0 && len >= sizeof(kp) )
    return rlc_copy_path(buf, size, kp.ki_comm, sizeof(kp.ki_comm));
#else
  (void)buf;
#endif

  return false;
}

/**
 * Send ->foreground_changed if another program holds the terminal than
 * when we last looked.
 */

static void
rlc_check_foreground(RlcData b)
{ int pgid = rlc_foreground_process(b);

  if ( pgid != b->pty.foreground && b->object )
  { b->pty.foreground = pgid;
    send(b->object, NAME_foregroundChanged, EAV);
  }
}

/**
 * A line was sent, which may make the client start a program.  It
 * takes the terminal some time after the line arrives, and need not
 * write anything when it does, so we look again a little later.
 */

#define FOREGROUND_DELAY 0.25		/* seconds */

static void
rlc_expect_foreground_change(RlcData b)
{ TerminalImage ti = b->object;

  if ( !ti )
    return;
  if ( isNil(ti->foreground_timer) )
    assign(ti, foreground_timer,
	   newObject(ClassTimer, toNum(FOREGROUND_DELAY),
		     newObject(ClassMessage, ti, NAME_checkForeground, EAV),
		     EAV));
  startTimer(ti->foreground_timer, NAME_once, DEFAULT);
}

/**
 * Character that makes the line discipline raise `which` (VINTR,
 * VSUSP, ...) in the client, or -1 if the client turned signal
 * generation off.  The master side reports the settings of the slave.
 */

static int
rlc_signal_char(RlcData b, int which)
{ struct termios tio;

  if ( b->pty.open &&
       tcgetattr(b->pty.master_fd, &tio) == 0 &&
       (tio.c_lflag&ISIG) )
    return tio.c_cc[which];

  return -1;
}

static int
rlc_interrupt_char(RlcData b)
{ return rlc_signal_char(b, VINTR);
}

static int
rlc_suspend_char(RlcData b)
{ return rlc_signal_char(b, VSUSP);
}

#define PTY_READ_CHUNK 4096
#define PTY_DRAIN_MS	 20		/* see receiveTerminalImage() */

/* Process what the client wrote.  Each event used to take one chunk, so
 * a client that writes a lot had us redraw after every 4K: the event
 * loop paints whenever it finds nothing queued.  Instead, take all the
 * watcher has buffered, for at most PTY_DRAIN_MS so that the screen
 * still moves and keys get through while output pours in.  What is
 * left raises another event; see processed_fd_watch().
 */

status
receiveTerminalImage(TerminalImage ti)
{ char buf[PTY_READ_CHUNK+MAX_INCOMPLETE];
  RlcData b = ti->data;
  int64_t start = mclock();

  for(;;)
  { ssize_t count;

    /* The watcher thread has already read this; see watch_fill().  Doing
       the read here would make the main thread the only drainer of the
       pty, so a main-thread write that fills it could never complete. */
    count = read_watch(b->pty.watch, buf+MAX_INCOMPLETE, PTY_READ_CHUNK);
    if ( count < 0 )
      break;				/* nothing buffered right now */
    if ( count == 0 && rlc_reclaim_pty(b) )
      succeed;				/* revoked rather than closed */
    TRY(processClientOutputTerminalImage(ti, buf+MAX_INCOMPLETE, count));
    if ( mclock() - start >= PTY_DRAIN_MS )
      break;
  }

  if ( ti->data )			/* the output may have closed us */
    rlc_check_foreground(ti->data);

  succeed;
}

static void
rlc_resize_pty(RlcData b, int cols, int rows)
{ if ( b->pty.open && b->pty.slave_name[0] )
  { int fd = open(b->pty.slave_name, O_RDWR|O_NOCTTY);
    if ( fd >= 0 )
    { struct winsize ws = {
        .ws_row = rows,
        .ws_col = cols,
        .ws_xpixel = valInt(b->object->area->w),
        .ws_ypixel = valInt(b->object->area->h)
      };
      if ( ioctl(fd, TIOCSWINSZ, &ws) == 0 )
      { DEBUG(NAME_term, Cprintf("Updated size to %dx%d\n", cols, rows));
      }
      close(fd);
#ifdef SIGWINCH
      /* EPILOG_NO_SIGWINCH keeps the signal in: that is the path a
       * Windows console is always on, and the one a lost signal leaves
       * us on, where libedit has to notice the new size by polling it
       * (see terminal_size_changed() in packages/libedit/libedit4pl.c).
       * The terminal test suite runs itself over it that way.
       */
      if ( b->pty.has_client_thread && !getenv("EPILOG_NO_SIGWINCH") )
	pthread_kill(b->pty.client_thread, SIGWINCH);
#else
#warning "Could not find SIGWINCH.  Please investigate"
#endif
    }
  }
}

/**
 * Used by pce_open_terminal_image/4 to get  the IO streams of the PTY
 * client side.
 */

bool
getPrologStreamTerminalImage(Any obj,
			     IOSTREAM **in, IOSTREAM **out, IOSTREAM **err)
{ TerminalImage ti = obj;

  if ( instanceOfObject(ti, ClassTerminalImage) )
  { RlcData b = ti->data;
    IOSTREAM *i = NULL;
    IOSTREAM *o = NULL;
    IOSTREAM *e = NULL;

    if ( !b->pty.open &&
	 !rlc_open_pty_pair(b) )
      return false;

    i = open_pty_client_stream(b, "r");
    o = open_pty_client_stream(b, "w");
    e = open_pty_client_stream(b, "w");

    if ( i && o && e )
    { set_stream_properties(i,o,e);

      *in = i; *out = o; *err = e;
      b->pty.client_fd[0] = Sfileno(i);	/* to reclaim after a revoke */
      b->pty.client_fd[1] = Sfileno(o);
      b->pty.client_fd[2] = Sfileno(e);
      b->pty.client_thread = pthread_self();
      b->pty.has_client_thread = true;
      add_client_terminal(b, o, e);
      DEBUG(NAME_term,
	    Cprintf("Registered client thread %d (%p)\n",
		    PL_thread_self(), b->pty.client_thread));
      return true;
    }

    if ( i ) Sclose(i);
    if ( o ) Sclose(o);
    if ( e ) Sclose(e);
  }

  return false;
}



#elif __WINDOWS__
#include <msw/mswin.h>
#define PIPE_SIZE 8192

static bool
rlc_create_pipes(RlcData b)
{ if ( b->ptycon.hIn && b->ptycon.hOut )
    return true;

  if ( !CreatePipeEx(&b->ptycon.hIn, &b->ptycon.hTaskOut, NULL,
		     PIPE_SIZE, FILE_FLAG_OVERLAPPED, 0) ||
       !CreatePipeEx(&b->ptycon.hTaskIn, &b->ptycon.hOut,  NULL,
		     PIPE_SIZE, FILE_FLAG_OVERLAPPED, FILE_FLAG_OVERLAPPED) )
  { Cprintf("Failed to create ptyCon pipes\n");
    return false;
  }

  b->ptycon.watchIn  = add_pipe_to_watch(b->ptycon.hIn, FD_READY_TERMINAL,
					 b->object);
  b->ptycon.watchOut = add_out_pipe_to_watch(b->ptycon.hOut);

  return true;
}

static bool
rlc_open_pty_pair(RlcData b)
{ int cols, rows;

  if ( !rlc_create_pipes(b) )
    return false;

  rlc_pty_size(b, &cols, &rows);
  COORD size = { (SHORT)cols, (SHORT)rows };
  if ( CreatePseudoConsole(size, b->ptycon.hTaskIn, b->ptycon.hTaskOut,
			   0, &b->ptycon.hPC) != S_OK )
  { Cprintf("Failed to create PtyCon\n");
    return false;
  }

  DEBUG(NAME_term, Cprintf("Created PtyCon for %s\n", pp(b->object)));
  return true;
}

		 /*******************************
		 *     PSEUDO CONSOLE CLIENTS   *
		 *******************************/

/**
 * A  process started  by the  Prolog  thread of  this terminal  --  by
 * shell/1 or process_create/3 -- must run on the terminal rather than
 * on a  redirected pipe.  It  does so by  attaching to our  pseudo
 * console, which it reaches through Swinpseudoconsole() on the streams
 * it was handed.  See System() in src/pl-nt.c.
 *
 * The console cannot simply stay open:  it reads b->ptycon.hTaskIn, the
 * same end of the  pipe the Prolog thread reads, so  the two would race
 * for the terminal's input.  It therefore lives no longer than the
 * clients that asked for it, which is safe because the Prolog thread is
 * inside System() the whole time.
 *
 * The streams  are made by  Swin_open_handle() and so carry  the plain
 * file  functions.   We  hand   them  a  control  function  that  adds
 * SIO_[GET|REL]WINPSEUDOCONSOLE  and passes  everything  else on.   It
 * receives the stream's handle, an fd, hence the registry below.
 */

typedef struct pty_client
{ int		     fd;		/* fd of the client stream */
  RlcData	     data;		/* terminal it belongs to */
  struct pty_client *next;
} pty_client;

static pty_client   *pty_clients;
static IOFUNCTIONS   pty_functions;	/* file functions + our control */
static IOFUNCTIONS  *pty_saved_functions;

static RlcData
pty_client_data(void *handle)
{ for(pty_client *c = pty_clients; c; c = c->next)
  { if ( c->fd == (int)(intptr_t)handle )
      return c->data;
  }

  return NULL;
}

/**
 * Claim the pseudo console, creating it if we are the first.
 */

static int
claim_pseudo_console(RlcData b, HANDLE *hpc)
{ if ( !b->ptycon.hPC )
  { COORD size = { b->width, b->window_size };	/* the visible window */

    if ( CreatePseudoConsole(size, b->ptycon.hTaskIn, b->ptycon.hTaskOut,
			     0, &b->ptycon.hPC) != S_OK )
    { Cprintf("Failed to create PtyCon for a client\n");
      return -1;
    }
    b->ptycon.hPC_ours = true;
  }

  b->ptycon.hPC_refs++;
  *hpc = b->ptycon.hPC;
  DEBUG(NAME_term, Cprintf("Claimed PtyCon of %s (%d refs)\n",
			   pp(b->object), b->ptycon.hPC_refs));

  return 0;
}

/**
 * End of a console session.
 *
 * A real console owns the screen buffer the application draws on: when
 * the application goes away the buffer dies with it and the one
 * underneath comes back, which is why `less' leaves a Windows console
 * as it found it without sending anything.  A pseudo console does not
 * do that for us, and once it is closed there is nobody left to send
 * the sequences either, so the terminal sends them to itself.
 *
 * Everything here is a no-op unless the client changed it, and it goes
 * through the Prolog thread's own output stream rather than through the
 * screen model: the model belongs to the thread that reads the pipe.
 */

static void
end_console_session(RlcData b)
{ static const char *reset =
    S_ESC"[?25h"			/* caret visible */
    S_ESC"[0m"				/* default attributes */
    S_ESC"[r"				/* the whole screen scrolls */
    S_ESC"[?1l"				/* normal cursor keys */
    S_ESC"[?9l"S_ESC"[?1000l"		/* no mouse reports */
    S_ESC"[?1002l"S_ESC"[?1003l"
    S_ESC"[?2004l"			/* no bracketed paste */
    S_ESC"[?1049l";			/* the normal screen, and last of all: it
					   brings the caret back with it, and
					   DECSTBM above homes the caret */
  IOSTREAM *out = b->ptycon.pl_streams[1];

  if ( out )
  { Sfputs(reset, out);
    Sflush(out);
  }
}

static bool
release_pseudo_console(RlcData b)
{ if ( b->ptycon.hPC_refs > 0 && --b->ptycon.hPC_refs == 0 &&
       b->ptycon.hPC_ours )
  { ClosePseudoConsole(b->ptycon.hPC);	/* give the pipe back to Prolog */
    b->ptycon.hPC = NULL;
    b->ptycon.hPC_ours = false;
    DEBUG(NAME_term, Cprintf("Closed PtyCon of %s\n", pp(b->object)));
    end_console_session(b);		/* ... and the screen with it */
  }

  return 0;
}

static int
pty_control(void *handle, int action, void *arg)
{ RlcData b;

  switch(action)
  { case SIO_GETWINPSEUDOCONSOLE:
      if ( (b=pty_client_data(handle)) )
	return claim_pseudo_console(b, arg);
      return -1;
    case SIO_RELWINPSEUDOCONSOLE:
      if ( (b=pty_client_data(handle)) )
	return release_pseudo_console(b);
      return -1;
    default:
      if ( pty_saved_functions->control )
	return (*pty_saved_functions->control)(handle, action, arg);
      return -1;
  }
}

static void
register_client_stream(RlcData b, IOSTREAM *s)
{ int fd = Sfileno(s);
  pty_client *c;

  if ( fd < 0 || !(c=rlc_malloc(sizeof(*c))) )
    return;

  if ( !pty_saved_functions )
  { pty_saved_functions = s->functions;
    pty_functions	= *s->functions;
    pty_functions.control = pty_control;
  }
  s->functions = &pty_functions;

  c->fd	     = fd;
  c->data    = b;
  c->next    = pty_clients;
  pty_clients = c;
}

static void
register_client_streams(RlcData b, IOSTREAM *i, IOSTREAM *o, IOSTREAM *e)
{ register_client_stream(b, i);
  register_client_stream(b, o);
  register_client_stream(b, e);
}

static void
unregister_client_streams(RlcData b)
{ pty_client **p = &pty_clients;

  while(*p)
  { pty_client *c = *p;

    if ( c->data == b )
    { *p = c->next;
      rlc_free(c);
    } else
      p = &c->next;
  }
}

/**
 * Get the Prolog streams for the terminal I/O.
 */

bool
getPrologStreamTerminalImage(Any obj,
			     IOSTREAM **in, IOSTREAM **out, IOSTREAM **err)
{ TerminalImage ti = obj;

  if ( instanceOfObject(ti, ClassTerminalImage) )
  { RlcData b = ti->data;
    IOSTREAM *i = NULL;
    IOSTREAM *o = NULL;
    IOSTREAM *e = NULL;

    if ( !rlc_create_pipes(b) )
      return false;

    if ( !b->ptycon.hTaskError )
    { if ( !DuplicateHandle(GetCurrentProcess(), b->ptycon.hTaskOut,
			    GetCurrentProcess(), &b->ptycon.hTaskError,
			    0, true, DUPLICATE_SAME_ACCESS) )
      { Cprintf("Failed to dup out to error\n");
	return false;
      }

      i = Swin_open_handle(b->ptycon.hTaskIn,    "r");
      o = Swin_open_handle(b->ptycon.hTaskOut,   "w");
      e = Swin_open_handle(b->ptycon.hTaskError, "w");

      if ( i && o && e )
      { int cols, rows;

	set_stream_properties(i,o,e);
	rlc_pty_size(b, &cols, &rows);	/* the window may have its size */
	Ssetttysize(o, cols, rows);	/* already; resizes come later */
	b->ptycon.pl_streams[0] = i;
	b->ptycon.pl_streams[1] = o;
	b->ptycon.pl_streams[2] = e;
	register_client_streams(b, i, o, e);
	add_client_terminal(b, o, e);

	*in = i; *out = o; *err = e;
	return true;
      }
    }

    if ( i ) Sclose(i);
    if ( o ) Sclose(o);
    if ( e ) Sclose(e);
  }

  return false;
}


static void
closeHandlePtr(HANDLE *ph)
{ HANDLE h = *ph;
  if ( h )
  { *ph = NULL;
    CloseHandle(h);
  }
}

static void
rlc_close_connection(RlcData b)
{ HANDLE h;
  if ( b->ptycon.watchIn )
  { remove_fd_watch(b->ptycon.watchIn);
    b->ptycon.watchIn = NULL;
  }
  if ( b->ptycon.watchOut )
  { remove_fd_watch(b->ptycon.watchOut);
    b->ptycon.watchOut = NULL;
  }
  if ( (h=b->ptycon.hPC) )
  { b->ptycon.hPC = NULL;
    b->ptycon.hPC_refs = 0;
    b->ptycon.hPC_ours = false;
    ClosePseudoConsole(h);
  }
  unregister_client_streams(b);
  closeHandlePtr(&b->ptycon.hIn);
  closeHandlePtr(&b->ptycon.hOut);
  closeHandlePtr(&b->ptycon.hTaskIn);
  closeHandlePtr(&b->ptycon.hTaskOut);
  closeHandlePtr(&b->ptycon.hTaskError);
  b->ptycon.pl_streams[0] = NULL;
  b->ptycon.pl_streams[1] = NULL;
  b->ptycon.pl_streams[2] = NULL;
}

static ssize_t
rlc_send(RlcData b, const char *buffer, size_t count)
{ DEBUG(NAME_term, Cprintf("Sending %zd bytes to %p\n",
			   count, b->ptycon.hOut));
  if ( b->ptycon.hOut )
  { return write_watch(b->ptycon.watchOut, buffer, count);
  } else
  { Cprintf("%s: nowhere to send data\n", pp(b->object));
    return -1;
  }
}

/**
 * A pseudo console has no foreground process group to ask about, and no
 * process id to report either: the console is made here, but the process
 * put on it is created by whoever claimed it.  What we do know is that
 * somebody holds the console, which is what the keyboard has to go by.
 */

static int
rlc_foreground_process(RlcData b)
{ (void)b;
  return 0;			/* no pid to give; see <-foreground_process */
}

/* Without a pid there is nobody to ask about, and Windows has no
 * supported way to read another process' directory anyway.  Here OSC 7
 * or OSC 9;9 is the only route; see <-working_directory.
 */

static bool
rlc_foreground_directory(RlcData b, char *buf, size_t size)
{ (void)b;
  (void)buf;
  (void)size;

  return false;
}

static bool
rlc_foreground_command(RlcData b, char *buf, size_t size)
{ (void)b;
  (void)buf;
  (void)size;

  return false;
}

/* No process groups, so nothing ever changes; see rlc_foreground_process() */

static void
rlc_check_foreground(RlcData b)
{ (void)b;
}

static bool
rlc_client_owns_terminal(RlcData b)
{ return b->ptycon.hPC_refs > 0;
}

/* The echo belongs to the console mode of the client that attached to
 * the pseudo console.  We hold no handle on it.
 */

static int
rlc_tty_echo(RlcData b)
{ (void)b;
  return -1;
}

/* The console turns this into a Ctrl+C for whatever runs on it, the same
 * way the line discipline raises SIGINT on POSIX.
 */

static int
rlc_interrupt_char(RlcData b)
{ return rlc_client_owns_terminal(b) ? 3 : -1;
}

static int
rlc_suspend_char(RlcData b)
{ (void)b;
  return -1;
}

status
receiveTerminalImage(TerminalImage ti)
{ char buf[PIPE_READ_CHUNK+MAX_INCOMPLETE];
  RlcData b = ti->data;
  ssize_t rc = read_watch(b->ptycon.watchIn,
			  buf+MAX_INCOMPLETE, PIPE_READ_CHUNK);

  if ( rc == -2 )			/* nothing, but not EOF */
    succeed;

  return processClientOutputTerminalImage(ti, buf+MAX_INCOMPLETE, rc);
}

static void
rlc_resize_pty(RlcData b, int cols, int rows)
{ if ( b->ptycon.hPC )
  { COORD size = { cols, rows };
    ResizePseudoConsole(b->ptycon.hPC, size);
  } else
  { if ( b->ptycon.pl_streams[1] )
      Ssetttysize(b->ptycon.pl_streams[1], cols, rows);
    DEBUG(NAME_term, Cprintf("%s: resized to %dx%d\n",
			     pp(b->object), cols, rows));
  }
}

static status
launchTerminalImage(TerminalImage ti, CharArray cmdline)
{ RlcData b = ti->data;
  STARTUPINFOEXW siEx = { .StartupInfo = { .cb = sizeof(siEx) } };
  SIZE_T attrSize = 0;

  if ( !b->ptycon.hPC &&
       !rlc_open_pty_pair(b) )
    fail;

  InitializeProcThreadAttributeList(NULL, 1, 0, &attrSize);
  siEx.lpAttributeList = HeapAlloc(GetProcessHeap(), 0, attrSize);
  if ( !InitializeProcThreadAttributeList(siEx.lpAttributeList,
					  1, 0, &attrSize) )
  { Cprintf("Failed to create thread attribute list\n");
    fail;
  }
  if ( !UpdateProcThreadAttribute(
	 siEx.lpAttributeList,
	 0,
	 PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE,
	 b->ptycon.hPC,
	 sizeof(b->ptycon.hPC),
	 NULL,
	 NULL))
  { Cprintf("Failed to set hPC in thread attribute list\n");
    fail;
  }

  PROCESS_INFORMATION piClient;
  BOOL ok = CreateProcessW(
    NULL,
    charArrayToWC(cmdline, NULL),
    NULL, NULL, true,
    EXTENDED_STARTUPINFO_PRESENT,
    NULL, NULL,
    &siEx.StartupInfo,
    &piClient);

  DeleteProcThreadAttributeList(siEx.lpAttributeList);
  DEBUG(NAME_term, Cprintf("Started process %s on %s\n",
			   pp(cmdline), pp(ti)));
  return ok;
}

#endif

		 /*******************************
		 *         DEBUG PRINT          *
		 *******************************/

static void
Dprint_links(RlcTextLine tl, const char *msg)
{ if ( tl->links )
  { Cprintf("%03d %s:", tl->line_no, msg);
    for(href *hr = tl->links; hr; hr=hr->next)
      Cprintf(" %p = %d(%d) -> %ls", hr, hr->start, hr->length, hr->link);
    Cprintf("\n");
  }
}

static void
Dprint_line(RlcTextLine tl, bool links)
{ char buf[4096];
  char *o = buf;

  for(int x=0; x<tl->size && o<buf+sizeof(buf)-1; x++)
    o = utf8_put_char(o, tl->text[x].code);
  *o = EOS;
  Cprintf("%03d: (%03d) \"%s\"\n", tl->line_no, tl->size, buf);
  if ( links && tl->links )
    Dprint_links(tl, "  links");
}

static void
Dprint_lines(RlcData b, int from, int to)
{ for( ; ; from = NextLine(b, from))
  { Dprint_line(&b->lines[from], true);

    if ( from == to )
      break;
  }
}

static void
Dprint_chr(int chr)
{ if ( chr >= ' ' && chr <= 127 )
    Cprintf("%c", chr);
  else if ( chr == ESC )
    Cprintf("\\\\e");
  else if ( chr == 13 )
    Cprintf("\\\\r");
  else if ( chr == 10 )
    Cprintf("\\\\n");
  else if ( chr == 9 )
    Cprintf("\\\\t");
  else
    Cprintf("\\\\u%04x", chr);
}

/* Report a sequence we parsed but do not act on.  A terminal is
   expected to ignore what it does not know, quietly: the stream
   belongs to the application, and writing our own notes into it
   corrupts the screen we are trying to paint.
*/

static void
Dprint_csi(RlcData b, int chr)
{ DEBUG(NAME_term,
	Cprintf("Unknown ANSI CSI: \\\\e[");
	for(int i=0; i<b->argc; i++)
	  Cprintf("%s%d", i==0?"":";", b->argv[i]);
	Cprintf("%c\n", chr));
}
