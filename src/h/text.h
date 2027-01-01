/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org/packages/xpce/
    Copyright (c)  1985-2025, University of Amsterdam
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

#ifndef _PCE_TXT_INCLUDED
#define _PCE_TXT_INCLUDED

#include <h/graphics.h>

		/********************************
		*          TEXT CLASSES		*
		********************************/


#define TXT_X_MARGIN 5		/* Margin between text and box of textimage */
#define TXT_Y_MARGIN 2

#define TXT_HIGHLIGHTED	0x1	/* highlighted character (inverse video) */
#define TXT_GREYED	0x2	/* greyed character */
#define TXT_BOLDEN	0x4	/* bold character */
#define TXT_HIDDEN	0x8	/* invisible fragment */
#define TXT_ITALIC	0x10	/* slanted character */

NewClass(text_buffer)
  ABSTRACT_SOURCE_SINK
  Fragment	first_fragment;		/* first fragment */
  Fragment	last_fragment;		/* last fragment */
  Chain		editors;		/* editors associated buffer */
  BoolObj	modified;		/* has textbuffer been modified? */
  Int		undo_buffer_size;	/* Size of the undo-buffer */
  SyntaxTable	syntax;			/* Syntax description */
  BoolObj	indent_tabs;		/* Indent with tabs? */
  Int		generation;		/* Increments on each change */
  Chain		lsp_changes;		/* Collect change events */
  Chain		annotations;		/* annotation_fragments or @nil */
					/* start private data */
  intptr_t	changed_start;		/* start of changed region */
  intptr_t	changed_end;		/* end of changed region */
  intptr_t	gap_start;		/* first location of the gap */
  intptr_t	gap_end;		/* last location of the gap */
  intptr_t	size;			/* # characters in buffer */
  intptr_t	lines;			/* total number of lines */
  intptr_t	allocated;		/* allocated size */
  UndoBuffer	undo_buffer;		/* Undo log */
  string	buffer;			/* Actual buffer (with gap) */
  intptr_t	lsp_line;		/* <-lsp_offset cache: line */
  intptr_t	lsp_sol;		/* <-lsp_offset cache: its start */
End;

#define tb_bufferA buffer.text_union.textA
#define tb_bufferW buffer.text_union.textW

#define FRAG_INCLUDES_START	0x1	/* <-start is included */
#define FRAG_INCLUDES_END	0x2	/* <-end is included */

#define ABSTRACT_FRAGMENT \
  TextBuffer	textbuffer;		/* text buffer fragment associated */ \
  Fragment	next;			/* next fragment */ \
  Fragment	prev;			/* previous fragment */ \
  Name		style;			/* style of fragment (via editor) */ \
  intptr_t	start;			/* start of fragment */ \
  intptr_t	length;			/* length of fragment (> 0) */ \
  intptr_t	attributes;		/* FRAG_... */

NewClass(fragment)
  ABSTRACT_FRAGMENT
End;

NewClass(annotation_fragment)
  ABSTRACT_FRAGMENT
  CharArray	markup;			/* Shown behind the line */
  FontObj	font;			/* Font or @default */
  Colour	colour;			/* Colour or @default */
  Any		background;		/* Colour, @nil or @default */
End;

NewClass(style)
  FontObj	font;			/* font of fragment */
  Colour	colour;			/* colour of fragment */
  Any		background;		/* Background for drawing */
  Any		underline;		/* Bool, texture name, or colour */
  Any		strikethrough;		/* Bool, texture name, or colour */
  Image		icon;			/* margin marker */
  Int		left_margin;		/* left margin in pixels */
  Int		right_margin;		/* right margin in pixels */
  intptr_t	attributes;		/* style attributes */
End;

typedef struct
{ enum
  { TXT_FRAGMENT_START,
    TXT_FRAGMENT_END,
    TXT_FRAGMENT_CHAR
  } type;

  union
  { Fragment fragment;
    int	     character;
  } value;
} text_event;

typedef int (*TextEventFunction)(text_event *event);


typedef struct fragment_cache *FragmentCache;
typedef struct isearch_cache  *ISearchCache;

NewClass(editor)
  ABSTRACT_DEVICE			/* abstract super class device */
  TextBuffer	text_buffer;		/* Buffer editor operates on */
  TextImage	text_image;		/* The text area */
  ScrollBar	scroll_bar;		/* The scrollbar */
  TextMargin	margin;			/* The margin */
  TextCursor	text_cursor;		/* The cursor */
  MarkupText	label_text;		/* Markup text for the label */
  FontObj	font;			/* editors default font */
  FontObj	bold_font;		/* editors default bold font */
  Size		size;			/* Size in characters */
  Int		caret;			/* position of the caret */
  Int		mark;			/* position of the marker */
  Name		mark_status;		/* active,inactive,highlight */
  Vector	mark_ring;		/* ring of old marks */
  Int		tab_distance;		/* distance between tabs */
  Style		selection_style;	/* style for the <-selection */
  Style		nfd_style;		/* Style for NFD grapheme clusters */
  Fragment	selected_fragment;	/* Currently selected fragment */
  Style		selected_fragment_style; /* style of selected_fragment */
  Sheet		styles;			/* Style-name --> Style-object */
  KeyBinding	bindings;		/* Key bindings */
  Name		focus_function;		/* Function in focus */
  BoolObj	fill_mode;		/* Auto fill */
  BoolObj	exact_case;		/* Search and replace do exact case */
  Name		kill_location;		/* Processing kill sequences */
  Name		search_direction;	/* direction of the search */
  StringObj	search_string;		/* Target of search */
  Int		search_origin;		/* Incremental search started here */
  Int		search_base;		/* Currently searching from here */
  Name		search_wrapped;		/* Whether search is wrapped */
  BoolObj	search_wrapped_warned;	/* ISearch hit end of buffer */
  Name		selection_unit;		/* Selection unit (char, word, line) */
  Name		selection_origin;	/* Original start of selection */
  BoolObj	editable;		/* Text may be changed by user */
  Code		error_message;		/* Forward error messages */
  Code		modified_message;	/* Forward <->modified changed */
  Int		left_margin;		/* Left margin indentation */
  Int		right_margin;		/* Right margin */
  Int		indent_increment;	/* Steps taken by region in/undent1 */
  BoolObj	auto_newline;		/* Auto newline on ->append */
  SourceSink	file;			/* Name of file or NIL */
  Name		dabbrev_target;		/* Base of the dabbrev expansion */
  Chain		dabbrev_reject;		/* Hits rejected by dabbrev */
  Int		dabbrev_pos;		/* Current search position */
  Int		dabbrev_origin;		/* Start of dabbrev word */
  Name		dabbrev_mode;		/* Current dabbrev mode */
  Chain		dabbrev_candidates;	/* Dabbrev user candidates */
  CharArray	placeholder;		/* Shown while I hold no text */
  BoolObj	focus_border;		/* Field look: rounded, focus border */
					/* Private data */
  intptr_t	internal_mark;		/* Internally used mark */
  FragmentCache fragment_cache;		/* Cache to compute frament overlap */
  ISearchCache  isearch_cache;		/* Cache for highlighting search hits */
End;

NewClass(text_cursor)
  ABSTRACT_GRAPHICAL			/* Abstract class graphical */
  Name		style;			/* Block, arrow, bitmap */
  FontObj	font;			/* Font for style and size */
  Image		image;			/* If there is an image; this is it */
  Point		hot_spot;		/* Hot spot of the bitmap image */
End;

NewClass(text_margin)
  ABSTRACT_GRAPHICAL			/* Abstract class graphical */
  Editor	editor;			/* Editor we are associated with */
  Size		gap;			/* X and Y distance between icons */
  Size		icon_size;		/* Size for scaling icons */
  Any		background;		/* background of the margin */
  Fragment	armed;			/* Hovering (armed) fragment */
End;

NewClass(text_change)
  Int		start_line;		/* 0-based start of change */
  Int		start_position;		/* 0-based UTF-16 location of change */
  Int		end_line;		/* Corresponding end */
  Int		end_position;
  Int		length;			/* UTF-16 length of range */
  StringObj	replacement;		/* Replacement text */
End;

typedef struct lsp_pos
{ unsigned int line;			/* 0-based line */
  unsigned int pos;			/* 0-based line pos (UTF-16 units)  */
} lsp_pos;


		/********************************
		*            TEXTIMAGE		*
		********************************/

#define EOB	(-1)			/* end-of-buffer */

#define TEXT_SCAN_FOR	0
#define TEXT_SKIP_OVER	1

typedef struct text_screen	* TextScreen;
typedef struct text_char	* TextChar;
typedef struct text_line	* TextLine;

typedef void (*SeekFunction)(Any, long);
typedef long (*ScanFunction)(Any, long, int, int, int, int *);
typedef long (*FetchFunction)(Any, TextChar);
typedef void (*MarginFunction)(Any, int *, int*);
typedef void (*RewindFunction)(Any);

#define CHAR_ASCII	(0)		/* ASCII character */
#define CHAR_GRAPHICAL	(1)		/* graphical object */
#define CHAR_IMAGE	(2)		/* image object */

struct text_char
{ union
  { int		c;			/* character at pos */
    Graphical	graphical;		/* graphical at pos */
    Image	image;			/* image at pos */
  } value;
  FontObj	font;			/* Font of this character */
  Colour	colour;			/* Colour of this character */
  Any		background;		/* Background for the characters */
  Any		underline;		/* Underline style (bool|colour*) */
  intptr_t	index;			/* Index in line (relative) */
  float		x;			/* X-position in line (pixels) */
  short		vcol;			/* Visual column (0-based); 0 for combiners */
  short		gap;			/* Pixels of space after an image */
  unsigned char attributes;		/* Its attributes */
  unsigned	type : 2;		/* type of character */
};

struct text_line
{ intptr_t	start;			/* Start index (relative) */
  intptr_t	end;			/* Last index (relative) */
  short		y;			/* Y-position in pixels */
  short		h;			/* Height in pixels */
  short		w;			/* Width of displayed text */
  short		base;			/* Baseline (relative to y) */
  short		length;			/* Number of characters displayed */
  short		allocated;		/* Size of chars array */
  int		changed;		/* Line has been changed? */
  int		ends_because;		/* END_WRAP; END_EOF; END_NL */
  bool		annotated;		/* Line shows annotations */
  TextChar	chars;			/* Character descriptions */
};

struct text_screen
{ short		skip;			/* Skip this many screen lines */
  short		length;			/* Number of lines displayed */
  short		allocated;		/* Allocated entries of the array */
  TextLine	lines;			/* The actual line structure */
};


NewClass(text_image)			/* TBD: subclass of bitmap? */
  ABSTRACT_GRAPHICAL
  Any		text;			/* Text we are operation on */
  Any		background;		/* Background of text */
  Int		start;			/* Start offset */
  Int		end;			/* First non-visible character */
  Name		wrap;			/* Wrap mode in effect */
  Int		tab_distance;		/* Tab distance in pixels */
  Vector	tab_stops;		/* Vector of tab-stops (pixels) */
  Graphical	pointed;		/* Graphical under the pointer */
  BoolObj	eof_in_window;		/* EOF is in the window */
  Elevation	elevation;		/* Box elevation */
					/* start private data */
  intptr_t	w;			/* Used width in pixels */
  intptr_t	h;			/* Used height in pixels */
  intptr_t	change_start;		/* Start of changes */
  intptr_t	change_end;		/* End of changes */
  intptr_t	inserted;		/* Number of chars inserted/deleted */
  SeekFunction  seek;			/* Seek to position */
  ScanFunction	scan;			/* Scan for character type */
  FetchFunction fetch;			/* Function to fetch characters */
  MarginFunction margin;		/* Function to fetch margins */
  RewindFunction rewind;		/* Rewind (prepare) input */
  TextScreen	map;			/* Describes the text object */
End;

NewClass(terminal_image)
  ABSTRACT_GRAPHICAL
  KeyBinding	bindings;		/* Key bindings */
  FontObj	font;			/* Basic font */
  FontObj	bold_font;		/* Boldened font */
  FontObj	italic_font;		/* Slanted font */
  FontObj	bold_italic_font;	/* Boldened slanted font */
  Colour	background;		/* Background colour */
  Style		selection_style;	/* Style for selected text  */
  Style		isearch_style;		/* ... while searching for it */
  Style		isearch_other_style;	/* ... and its other matches */
  Style		nfd_style;		/* Style for NFD grapheme clusters */
  Style		link_style;		/* Style for hyperlinks  */
  Style		link_armed_style;	/* Style for the hovered link  */
  Style		fold_style;		/* Style for the fold marker */
  Vector	ansi_colours;		/* The 16 ANSI colour codes */
  BoolObj	armed_link;		/* Hovering over link */
  BoolObj	armed_fold;		/* Hovering over a fold marker */
  Code		link_message;		/* Handle a clicked link */
  Code		hover_message;		/* Pointer moved on/off a link */
  Name		hover_link;		/* Link last reported to it */
  Chain		auto_links;		/* Patterns that make links */
  ScrollBar	scroll_bar;		/* Associated scrollbar */
  Int		save_lines;		/* # saved lines */
  BoolObj	scroll_past_end;	/* Last line may scroll to the top */
  BoolObj	scroll_on_output;	/* Output scrolls a scrolled back view */
  SyntaxTable	syntax;			/* Word description */
  Name		focus_function;		/* Function in focus */
  StringObj	search_string;		/* Target of the search */
  StringObj	selection_string;	/* Selection we highlight matches of */
  Name		search_direction;	/* Direction of the search */
  BoolObj	search_wrapped_warned;	/* Search hit the end of the buffer */
  BoolObj	exact_case;		/* Search is case sensitive */
  BoolObj	search_word;		/* Search matches whole words */
  Name		working_directory;	/* Directory the client reported */
  Name		host;			/* ... and the host it is on */
  Chain		blocks;			/* terminal_block objects, oldest first */
  Timer		drag_scroll_timer;	/* Scrolls while dragging outside */
  Timer		foreground_timer;	/* Looks again for a new program */
  struct rlc_data *data;		/* The buffered data */
End;

/* One command the client ran, as its OSC 133 marks describe it: the
 * prompt (`A'), the line the user edited (`B'), the output of running it
 * (`C') and the end of that output (`D', or the prompt after it).  The
 * block outlives the marks it was made from but not the lines it points
 * at: once those are pushed out of the scroll-back its <-terminal is
 * @nil and every method that needs the text fails.
 */

NewClass(terminal_block)
  TerminalImage	terminal;		/* Terminal it belongs to, or @nil */
  Int		id;			/* Handle that survives scrolling */
  BoolObj	folded;			/* Its output is collapsed */
  BoolObj	running;		/* `C' seen, no `D' yet */
  struct rlc_anchors *anchors;		/* Where its marks landed */
End;

COMMON(void)	update_lsp_pos_text_buffer(TextBuffer tb, size_t from, size_t to,
					   lsp_pos *pos);
COMMON(size_t)	u16_range_length(TextBuffer tb, size_t from, size_t len);
COMMON(void)    room_text_buffer(TextBuffer, intptr_t, intptr_t);

#endif /* _PCE_TXT_INCLUDED */
