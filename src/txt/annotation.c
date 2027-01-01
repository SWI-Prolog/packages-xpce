/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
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


#include <h/kernel.h>
#include <h/text.h>
#include <txt/annotation.h>
#include <txt/fragment.h>
#include <txt/string.h>
#include <txt/textbuffer.h>

/* Class `annotation_fragment' is a fragment that shows markup behind the
 * line that holds the (end of the) fragment.  The markup is not part of
 * the text.  The text_buffer has a chain of its annotations, such that
 * there is no need to look at all fragments, of which there are many if
 * the text has syntax highlighting.  Painting is done by class
 * text_image, see paint_annotations() in textimage.c.
 */

/* Repaint the line that shows the annotation.  If the line is wrapped, the
 * annotation is behind the last part.
 */

static status
changed_annotation(AnnotationFragment a)
{ TextBuffer tb = a->textbuffer;

  if ( notNil(tb) )
  { intptr_t from = annotation_index(a);
    intptr_t to = from;

    while( to < tb->size && fetch_textbuffer(tb, to) != '\n' )
      to++;

    return ChangedRegionTextBuffer(tb, toInt(from), toInt(to+1));
  }

  succeed;
}


/**
 * Index of the character that defines the line: the last character of the
 * fragment.
 */

intptr_t
annotation_index(AnnotationFragment a)
{ return a->length > 0 ? a->start+a->length-1 : a->start;
}


static status
initialiseAnnotationFragment(AnnotationFragment a, TextBuffer tb,
			     Int start, Int len, CharArray markup, Name style)
{ assign(a, markup, CtoString(""));
  assign(a, font,   DEFAULT);
  assign(a, colour, DEFAULT);
  assign(a, background, DEFAULT);

  if ( !ws_parse_markup(markup, NULL, NULL) )
    return markupAnnotationFragment(a, markup); /* prints the error */

  TRY(initialiseFragment((Fragment)a, tb, start, len, style));
  if ( isNil(tb->annotations) )
    assign(tb, annotations, newObject(ClassChain, a, EAV));
  else
    appendChain(tb->annotations, a);

  return markupAnnotationFragment(a, markup);
}


static status
unlinkAnnotationFragment(AnnotationFragment a)
{ if ( notNil(a->textbuffer) )
  { TextBuffer tb = a->textbuffer;

    if ( notNil(tb->annotations) )
      deleteChain(tb->annotations, a);
    changed_annotation(a);
  }

  return unlinkFragment((Fragment)a);
}


status
markupAnnotationFragment(AnnotationFragment a, CharArray markup)
{ StringObj error;

  if ( !ws_parse_markup(markup, NULL, &error) )
    return errorPce(a, NAME_syntaxError, error);

  assign(a, markup, markup);
  return changed_annotation(a);
}


static status
fontAnnotationFragment(AnnotationFragment a, FontObj font)
{ assign(a, font, font);
  return changed_annotation(a);
}


static status
colourAnnotationFragment(AnnotationFragment a, Colour colour)
{ assign(a, colour, colour);
  return changed_annotation(a);
}


static status
backgroundAnnotationFragment(AnnotationFragment a, Colour background)
{ assign(a, background, background);
  return changed_annotation(a);
}


static StringObj
getTextAnnotationFragment(AnnotationFragment a)
{ StringObj plain;

  if ( ws_parse_markup(a->markup, &plain, NULL) )
    answer(plain);

  fail;
}


/* The text we tell something about is gone. */

static status
emptiedAnnotationFragment(AnnotationFragment a)
{ return freeObject(a);
}


		 /*******************************
		 *	 CLASS DECLARATION	*
		 *******************************/

static char *T_initialise[] =
	{ "text=text_buffer", "start=int", "length=int",
	  "markup=char_array", "style=[name]" };

static vardecl var_annotation_fragment[] =
{ SV(NAME_markup, "char_array", IV_GET|IV_STORE, markupAnnotationFragment,
     NAME_contents, "Pango markup shown behind the line"),
  SV(NAME_font, "[font]", IV_GET|IV_STORE, fontAnnotationFragment,
     NAME_appearance, "Font.  @default uses the font of the text"),
  SV(NAME_colour, "[colour]", IV_GET|IV_STORE, colourAnnotationFragment,
     NAME_appearance, "Colour of text without a colour in the markup"),
  SV(NAME_background, "[colour]*", IV_GET|IV_STORE,
     backgroundAnnotationFragment,
     NAME_appearance, "Background of the annotation")
};

static senddecl send_annotation_fragment[] =
{ SM(NAME_initialise, 5, T_initialise, initialiseAnnotationFragment,
     DEFAULT, "Create from text_buffer, start, length, markup, style"),
  SM(NAME_unlink, 0, NULL, unlinkAnnotationFragment,
     DEFAULT, "Remove from the text_buffer"),
  SM(NAME_emptied, 0, NULL, emptiedAnnotationFragment,
     NAME_virtual, "Text is deleted: destroy the annotation")
};

static getdecl get_annotation_fragment[] =
{ GM(NAME_text, 0, "string", NULL, getTextAnnotationFragment,
     NAME_contents, "The annotation without the markup")
};

#define rc_annotation_fragment NULL

static Name annotation_fragment_termnames[] =
	{ NAME_textBuffer, NAME_start, NAME_length, NAME_markup, NAME_style };

ClassDecl(annotation_fragment_decls,
	  var_annotation_fragment, send_annotation_fragment,
	  get_annotation_fragment, rc_annotation_fragment,
	  5, annotation_fragment_termnames);

status
makeClassAnnotationFragment(Class class)
{ return declareClass(class, &annotation_fragment_decls);
}
