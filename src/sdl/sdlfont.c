/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2025, SWI-Prolog Solutions b.v.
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
#include <h/graphics.h>
#include <gra/font.h>
#include <txt/i18n.h>
#include <txt/str.h>
#include <stdbool.h>
#include <math.h>
#include "sdlfont.h"
#include "sdldisplay.h"

static bool ttf_initialized = false;
static PangoFontMap *fontmap;	/* Per surface type (screen, PDF, ... */
static PangoContext *context;	/* For fontmap */
static double font_scale = 1.0;

static void clean_width_cache(charwidth_cache *wcache);

static status
ws_init_fonts(void)
{ if ( !ttf_initialized )
  { ttf_initialized = true;
    fontmap = pango_cairo_font_map_get_default();
    // fontmap = pango_ft2_font_map_new();
    context = pango_font_map_create_context(fontmap);
    pango_cairo_context_set_resolution(context, 96.0); /* 1pt = 4/3 px */
    g_object_ref(context);
    ws_reset_font_scale();
  }

  succeed;
}


/* A new layout using the font's description, created from the same
 * context as the layouts of ws_text_layout(), so text has the same
 * metrics.  The caller must g_object_unref() it.
 */

PangoLayout *
ws_new_layout(FontObj f)
{ WsFont wsf = ws_get_font(f);

  if ( !wsf )
    return NULL;

  PangoLayout *layout = pango_layout_new(context);
  pango_layout_set_font_description(layout, wsf->desc);

  return layout;
}


/* (Re-)read font.scale, the factor for the size of all fonts.  Fonts
 * created afterwards use the new value: see reloadFonts().
 */

void
ws_reset_font_scale(void)
{ Any r = getClassVariableValueClass(ClassFont, NAME_scale);

  if ( r && (isInteger(r) || isNum(r) || instanceOfObject(r, ClassReal)) )
  { double s = instanceOfObject(r, ClassReal) ? valReal(r) : valNum(r);

    if ( s > 0.0 )
      font_scale = s;
  }
}

/* The scale used for the current fonts
 */

double
ws_font_scale(void)
{ return font_scale;
}

#define TRUST_PANGO_METRICS 0

static void
set_ex_font(FontObj f)
{ WsFont wsf = f->ws_ref;
  PangoGlyphString *glyphs = pango_glyph_string_new();
  PangoAnalysis analysis = {0};
  PangoRectangle ink;
  const char *sample = "x";
  double ex;

  analysis.font = wsf->font;
  pango_shape(sample, -1, &analysis, glyphs);

  if ( glyphs->num_glyphs == 1 )
  { PangoGlyphInfo *gi = &glyphs->glyphs[0];
    pango_font_get_glyph_extents(wsf->font, gi->glyph, &ink, NULL);

    ex = P2D(ink.height);
  } else
  { ex = (valNum(f->ascent) + valNum(f->descent))/2.0; /* approximated "x" */
  }

  assign(f, ex, toNum(ex));
}

#if !TRUST_PANGO_METRICS

static void
dynamic_metrics(FontObj f)
{ WsFont wsf = f->ws_ref;
  PangoGlyphString *glyphs = pango_glyph_string_new();
  PangoAnalysis analysis = {0};
  PangoRectangle ink;
  const char *sample = "blpqgyÉÂ";

  analysis.font = wsf->font;
  pango_shape(sample, -1, &analysis, glyphs);

  int max_ascent = 0;
  int max_descent = 0;

  for (int i = 0; i < glyphs->num_glyphs; ++i)
  { PangoGlyphInfo *gi = &glyphs->glyphs[i];
    pango_font_get_glyph_extents(wsf->font, gi->glyph, &ink, NULL);

    int a = -ink.y;
    int d = (ink.y + ink.height);

    if ( a > max_ascent ) max_ascent = a;
    if ( d > max_descent ) max_descent = d;
  }

  DEBUG(NAME_font,
	Cprintf("%s: Ascent = %.1f; descent = %.1f\n",
		pp(f), P2D(max_ascent), P2D(max_descent)));

  pango_glyph_string_free(glyphs);
  assign(f, ascent,  toNum(P2D(max_ascent)  + 1.0));
  assign(f, descent, toNum(P2D(max_descent) + 1.0));
}

#endif/*TRUST_PANGO_METRICS*/

typedef struct
{ PangoWeight pango;
  Name        name;
} weight_name;

static const weight_name weight_names[] =
{ { PANGO_WEIGHT_THIN,       NAME_thin },
  { PANGO_WEIGHT_ULTRALIGHT, NAME_ultralight },
  { PANGO_WEIGHT_LIGHT,      NAME_light },
  { PANGO_WEIGHT_SEMILIGHT,  NAME_semilight },
  { PANGO_WEIGHT_BOOK,       NAME_book },
  { PANGO_WEIGHT_NORMAL,     NAME_normal },
  { PANGO_WEIGHT_MEDIUM,     NAME_medium },
  { PANGO_WEIGHT_BOLD,       NAME_bold },
  { PANGO_WEIGHT_ULTRABOLD,  NAME_ultrabold },
  { PANGO_WEIGHT_HEAVY,      NAME_heavy },
  { PANGO_WEIGHT_ULTRAHEAVY, NAME_ultraheavy },
  { 0, (Name)NULL }
};


/**
 * Create a native font resource associated with the specified FontObj
 * on the given display.
 *
 * @param f Pointer to the FontObj to be created.
 * @param d Pointer to the DisplayObj representing the display context.
 * @return SUCCEED on successful creation; otherwise, FAIL.
 */
status
ws_create_font(FontObj f)
{ BoolObj fixed = DEFAULT;

  if ( f->ws_ref )		/* already done */
    succeed;

  ws_init_fonts();

  PangoFontDescription *desc = pango_font_description_new();
  PangoStyle   slant = PANGO_STYLE_NORMAL;
  PangoWeight weight = PANGO_WEIGHT_NORMAL;
  const char *family;

  if ( f->style == NAME_normal )
    slant = PANGO_STYLE_NORMAL;
  else if ( f->style == NAME_italic )
    slant = PANGO_STYLE_ITALIC;
  else if ( f->style == NAME_oblique )
    slant = PANGO_STYLE_OBLIQUE;

  if ( isName(f->weight) )
  { weight = PANGO_WEIGHT_NORMAL;
    for(const weight_name *wn = weight_names; wn->name; wn++)
    { if ( wn->name == f->weight )
      { weight = wn->pango;
	break;
      }
    }
  } else
  { weight = valInt(f->weight);
  }

  Name fam = pangoFamilyFont(f->family);
  family = nameToUTF8(fam);

  DEBUG(NAME_font, Cprintf("Creating %s using Pango font %s\n",
			   pp(f), family));
  pango_font_description_set_family(desc, family);
  pango_font_description_set_style(desc, slant);
  pango_font_description_set_weight(desc, weight);
  pango_font_description_set_size(desc, valNum(f->points)*PANGO_SCALE*font_scale);

  PangoFont *pf = pango_font_map_load_font(fontmap, context, desc);
  PangoFontMetrics *metrics = pango_font_get_metrics(pf, NULL);

  if ( notDefault(fixed) )
    assign(f, fixed_width, fixed);

  WsFont wsf = alloc(sizeof(ws_font));
  memset(wsf, 0, sizeof(ws_font));
  wsf->references = 1;
  wsf->font       = pf;
  wsf->desc       = desc;
  f->ws_ref = wsf;

#if TRUST_PANGO_METRICS
  wsf->ascent  = P2D(pango_font_metrics_get_ascent(metrics));
  wsf->descent = P2D(pango_font_metrics_get_descent(metrics));
#else
  dynamic_metrics(f);
#endif

  wsf->ul_thickness = P2D(pango_font_metrics_get_underline_thickness(metrics));
  wsf->ul_position  = P2D(pango_font_metrics_get_underline_position(metrics));
  wsf->st_thickness = P2D(pango_font_metrics_get_strikethrough_thickness(metrics));
  wsf->st_position  = P2D(pango_font_metrics_get_strikethrough_position(metrics));
  set_ex_font(f);
  pango_font_metrics_unref(metrics);

  succeed;
}


/**
 * The xpce font for `desc', a variant of `base' as found by Pango for
 * text with markup.  A family that is the Pango family of `base' or of
 * `mono' maps back to that xpce family.
 *
 * @return `base' if `desc' does not change it.
 */
FontObj
ws_font_from_description(FontObj base, const PangoFontDescription *desc)
{ WsFont wsf = ws_get_font(base);

  if ( !wsf || pango_font_description_equal(desc, wsf->desc) )
    return base;

  Name family = base->family;
  const char *pf = pango_font_description_get_family(desc);
  if ( pf && !streq(pf, nameToUTF8(pangoFamilyFont(base->family))) )
    family = ( streq(pf, nameToUTF8(pangoFamilyFont(NAME_mono)))
		 ? NAME_mono : UTF8ToName(pf) );

  PangoStyle slant = pango_font_description_get_style(desc);
  Name style = ( slant == PANGO_STYLE_ITALIC  ? NAME_italic :
		 slant == PANGO_STYLE_OBLIQUE ? NAME_oblique :
						NAME_normal );

  PangoWeight pw = pango_font_description_get_weight(desc);
  Any weight = toInt(pw);
  for(const weight_name *wn = weight_names; wn->name; wn++)
  { if ( wn->pango == pw )
    { weight = wn->name;
      break;
    }
  }

  double points = P2D(pango_font_description_get_size(desc))/font_scale;
  FontObj f = newObject(ClassFont, family, style, toInt(lround(points)),
			weight, EAV);

  return f ? f : base;
}

		 /*******************************
		 *	  SHAPED TEXT CACHE	*
		 *******************************/

/* Laying out a text with Pango shapes it (harfbuzz), which is most of
 * what drawing a short text costs.  Drawing used to put each text into
 * the one layout of its font, throwing away the shaping of the text
 * before it, so each repaint shaped every text again: in a graph of a
 * thousand labels some 60% of a repaint.  We keep the layouts of the
 * most recently used texts.
 *
 * All layouts share `context`.  pango_cairo_update_layout() puts the
 * matrix and font options of the cairo context drawn on into it, and a
 * layout shapes its text again only if that changed since it was
 * shaped.  Repainting at the same scale thus shapes nothing.
 */

#define TEXT_LAYOUT_CACHE_SIZE 8192

typedef struct text_layout
{ WsFont	wsf;			/* font of the text */
  char	       *text;			/* UTF-8, owned */
  size_t	len;			/* bytes in text */
  guint		hash;			/* of wsf and text */
  PangoLayout  *layout;			/* text laid out in wsf */
  GList		lru;			/* in text_layout_lru, data is me */
} text_layout;

static GHashTable *text_layouts;	/* text_layout -> itself */
static GQueue	   text_layout_lru = G_QUEUE_INIT;	/* head: most recent */

static guint
text_layout_hash_key(WsFont wsf, const char *u, size_t len)
{ guint h = (guint)((uintptr_t)wsf>>4) ^ 2166136261u;

  for(size_t i=0; i<len; i++)
  { h ^= (unsigned char)u[i];
    h *= 16777619u;			/* FNV-1a */
  }

  return h;
}

static guint
text_layout_hash(gconstpointer p)
{ return ((const text_layout*)p)->hash;
}

static gboolean
text_layout_equal(gconstpointer p1, gconstpointer p2)
{ const text_layout *t1 = p1;
  const text_layout *t2 = p2;

  return ( t1->wsf == t2->wsf &&
	   t1->len == t2->len &&
	   memcmp(t1->text, t2->text, t1->len) == 0 );
}

static void
free_text_layout(text_layout *tl)
{ g_queue_unlink(&text_layout_lru, &tl->lru);
  g_object_unref(tl->layout);
  g_free(tl->text);
  g_free(tl);
}

/**
 * The layout of u[0..len) in font f, laid out (and thus shaped) once
 * for as long as it stays in the cache.  The layout belongs to the
 * cache: the caller must not change it and must not keep it beyond
 * the next call.
 */

PangoLayout *
ws_text_layout(FontObj f, const char *u, size_t len)
{ WsFont wsf = ws_get_font(f);

  if ( !wsf )
    return NULL;

  if ( !text_layouts )
    text_layouts = g_hash_table_new(text_layout_hash, text_layout_equal);

  text_layout probe = { .wsf = wsf, .text = (char*)u, .len = len,
			.hash = text_layout_hash_key(wsf, u, len) };
  text_layout *tl = g_hash_table_lookup(text_layouts, &probe);

  if ( tl )
  { if ( text_layout_lru.head != &tl->lru )
    { g_queue_unlink(&text_layout_lru, &tl->lru);
      g_queue_push_head_link(&text_layout_lru, &tl->lru);
    }
    return tl->layout;
  }

  if ( g_hash_table_size(text_layouts) >= TEXT_LAYOUT_CACHE_SIZE )
  { text_layout *old = text_layout_lru.tail->data;

    g_hash_table_remove(text_layouts, old);
    free_text_layout(old);
  }

  tl = g_new0(text_layout, 1);
  tl->wsf    = wsf;
  tl->text   = g_memdup2(u, len);
  tl->len    = len;
  tl->hash   = probe.hash;
  tl->layout = pango_layout_new(context);
  tl->lru.data = tl;
  pango_layout_set_font_description(tl->layout, wsf->desc);
  pango_layout_set_text(tl->layout, u, len);
  g_hash_table_add(text_layouts, tl);
  g_queue_push_head_link(&text_layout_lru, &tl->lru);

  return tl->layout;
}

static gboolean
text_layout_of_font(gpointer key, gpointer value, gpointer wsf)
{ text_layout *tl = key;

  if ( tl->wsf == wsf )
  { free_text_layout(tl);
    return TRUE;
  }

  return FALSE;
}

static void
flush_text_layouts(WsFont wsf)
{ if ( text_layouts )
    g_hash_table_foreach_remove(text_layouts, text_layout_of_font, wsf);
}

/**
 * Destroy the native font resource associated with the specified
 * FontObj on the given display.
 *
 * @param f Pointer to the FontObj to be destroyed.
 * @param d Pointer to the DisplayObj representing the display context.
 */
void
ws_destroy_font(FontObj f)
{ WsFont wsf = f->ws_ref;
  if ( wsf )
  { f->ws_ref = NULL;
    if ( --wsf->references == 0 )
    { flush_text_layouts(wsf);
      clean_width_cache(&wsf->wcache);
      g_object_unref(wsf->font);
      pango_font_description_free(wsf->desc);
      unalloc(sizeof(ws_font), wsf);
    }
  }
}

/**
 * Check if any font in the family/fallback chain for `f` covers
 * character `c`.  Whereas s_has_char() consults only the primary
 * PangoFont, this helper loads a PangoFontset for the font's
 * description and lets Pango pick the best font for `c` — matching
 * the fallback behaviour seen during shaping.
 */
bool
s_has_char_family(FontObj f, unsigned int c)
{ if ( c > 0x10ffff )
    return false;
  WsFont wsf = ws_get_font(f);
  if ( !wsf || !wsf->desc )
    return false;

  PangoFontset *fs = pango_font_map_load_fontset(fontmap, context,
						 wsf->desc,
						 pango_language_get_default());
  if ( !fs )
    return false;

  PangoFont *fb = pango_fontset_get_font(fs, c);
  bool ok = fb && pango_font_has_char(fb, c);
  if ( fb )
    g_object_unref(fb);
  g_object_unref(fs);
  return ok;
}

/* Envelope of the coverage of one or more fonts: the lowest and highest
 * code point for which any of them is not PANGO_COVERAGE_NONE.  Fonts
 * are added one by one.  Only the code points outside the envelope so
 * far need to be examined.
 */

typedef struct
{ gunichar first;
  gunichar last;
  bool	   found;
} cov_envelope;

#define covered(cov, wc) (pango_coverage_get(cov, wc) != PANGO_COVERAGE_NONE)

static void
extend_envelope(cov_envelope *e, PangoCoverage *cov)
{ gunichar wc;

  if ( !e->found )
  { for(wc = 0; wc <= 0x10FFFF && !covered(cov, wc); wc++)
      ;
    if ( wc > 0x10FFFF )
      return;				/* covers nothing */
    e->first = e->last = wc;
    e->found = true;
  } else
  { for(wc = 0; wc < e->first; wc++)
    { if ( covered(cov, wc) )
      { e->first = wc;
	break;
      }
    }
  }

  for(wc = 0x10FFFF; wc > e->last; wc--)
  { if ( covered(cov, wc) )
    { e->last = wc;
      break;
    }
  }
}

static void
envelope_domain(const cov_envelope *e, int *a, int *z)
{ if ( e->found )
  { *a = e->first;
    *z = e->last;
  } else
  { *a = 0;
    *z = 0x10ffff;
  }
}

static gboolean
add_font_coverage(PangoFontset *fs, PangoFont *font, gpointer ud)
{ PangoCoverage *cov = pango_font_get_coverage(font, NULL);

  if ( cov )
  { extend_envelope(ud, cov);
    g_object_unref(cov);
  }

  return false;				/* keep iterating */
}

/**
 * Retrieve the range of valid characters for a font.
 *
 * The result is cached on the WsFont; computing it requires walking
 * the full Unicode range against one or more PangoCoverage maps.
 *
 * @param f      The font object.
 * @param family If true, take the union over the PangoFontset (the
 *               primary font plus its fallback chain) — matching the
 *               default behaviour of `font ->member`.  If false, look
 *               only at the primary PangoFont.
 * @param a      Pointer to first valid character.
 * @param z      Pointer to last valid character.
 */
void
f_domain(FontObj f, bool family, int *a, int *z)
{ WsFont wsf = ws_get_font(f);
  if ( !wsf )
  { *a = 0;
    *z = 0x10ffff;
    return;
  }

  font_domain *cache = family ? &wsf->dom_family : &wsf->dom_main;
  if ( cache->computed )
  { *a = cache->first;
    *z = cache->last;
    return;
  }

  if ( family && wsf->desc )
  { PangoFontset *fs = pango_font_map_load_fontset(fontmap, context,
						   wsf->desc,
						   pango_language_get_default());
    cov_envelope e = { .found = false };

    if ( fs )
    { pango_fontset_foreach(fs, add_font_coverage, &e);
      g_object_unref(fs);
    }
    envelope_domain(&e, a, z);
  } else
  { cov_envelope e = { .found = false };
    PangoCoverage *cov = pango_font_get_coverage(wsf->font, NULL);

    extend_envelope(&e, cov);
    g_object_unref(cov);
    envelope_domain(&e, a, z);
  }

  cache->first    = *a;
  cache->last     = *z;
  cache->computed = true;
}

		 /*******************************
		 *            CACHE             *
		 *******************************/

static void
clean_width_cache(charwidth_cache *wcache)
{ for(int page=0; page<256; page++)
  { float *wpage;
    if ( (wpage=wcache->pages[page]) )
    { wcache->pages[page] = NULL;
      unalloc(256*sizeof(*wpage), wpage);
    }
  }
}

bool
s_cwidth(uint32_t c, FontObj font, float *wp)
{ WsFont wsf = font->ws_ref;
  if ( wsf && c <= 0xffff )
  { int page = c/256;
    int idx  = c%256;
    float *wpage = wsf->wcache.pages[page];
    if ( wpage )
    { float w = wpage[idx];
      if ( w >= 0.0 )
      { *wp = w;
	return true;
      }
    }
  }

  return false;
}

bool
s_setcwidth(uint32_t c, FontObj font, float w)
{ WsFont wsf = font->ws_ref;
  if ( wsf && c <= 0xffff )
  { int page = c/256;
    int idx  = c%256;
    float *wpage = wsf->wcache.pages[page];
    if ( !wpage )
    { wpage = wsf->wcache.pages[page] = alloc(256*sizeof(*wpage));
      if ( wpage )
      { for(int i=0; i<256; i++)
	  wpage[i] = -1.0;
      }
    }
    if ( wpage )
    { wpage[idx] = w;
      return true;
    }
  }
  return false;
}

Any
ws_get_pango_property(FontObj f, Name property)
{ WsFont wsf = ws_get_font(f);
  PangoFontDescription *desc = pango_font_describe(wsf->font);
  Any rval = NULL;

  if ( property == NAME_description )
  { char *pname = pango_font_description_to_string(desc);
    rval = UTF8ToName(pname);
    g_free(pname);
  } else if ( property == NAME_family )
  { const char *family = pango_font_description_get_family(desc);
    rval = UTF8ToName(family);
  } else if ( property == NAME_style )
  { PangoStyle style = pango_font_description_get_style(desc);
    switch(style)
    { case PANGO_STYLE_NORMAL:  rval = NAME_normal;  break;
      case PANGO_STYLE_OBLIQUE: rval = NAME_oblique; break;
      case PANGO_STYLE_ITALIC:  rval = NAME_italic;  break;
      default: break;
    }
  } else if ( property == NAME_weight )
  { PangoWeight weight = pango_font_description_get_weight(desc);
    for(const weight_name *wn = weight_names; wn->name; wn++)
    { if ( wn->pango == weight )
      { rval = wn->name;
	break;
      }
    }
    if ( !rval )
      rval = toInt(weight);
  } else if ( property == NAME_size )
  { int size = pango_font_description_get_size(desc);
    bool size_is_absolute = pango_font_description_get_size_is_absolute(desc);

    if ( size_is_absolute )
    { rval = toInt(size);
    } else
    { rval = toNum(P2D(size));
    }
  }
  pango_font_description_free(desc);

  return rval;
}



		 /*******************************
		 *         LIST FONTS           *
		 *******************************/

/**
 * Get information about all available fonts.
 * @return a sheet mapping family names to their properties.  Each
 * family is a sheet with the properties
 *   - monospace: @on
 *     Present if this is a monospace font
 *   - variable: @on
 *     Present if this is a variable font
 *   - faces: sheet
 *     This sheet maps face nams to a face description sheet with
 *     properties
 *     - synthesized: @on
 *       Present if the face is synthesized.
 *     - description: a `name` holding the Pango description
 */

/* Does the font of a family itself, i.e., without the fallback fonts,
 * provide all characters of covers?  This rules out e.g., symbol fonts
 * and fonts for other scripts.
 */

static bool
family_covers(const char *family, CharArray covers)
{ PangoFontDescription *desc = pango_font_description_new();
  bool ok = true;

  pango_font_description_set_family(desc, family);
  pango_font_description_set_size(desc, 12*PANGO_SCALE);
  PangoFont *pf = pango_font_map_load_font(fontmap, context, desc);
  if ( pf )
  { PceString s = &covers->data;

    for(size_t i = 0; i < s->s_size && ok; i++)
      ok = pango_font_has_char(pf, str_fetch(s, i));
    g_object_unref(pf);
  } else
    ok = false;
  pango_font_description_free(desc);

  return ok;
}


Sheet
ws_font_families(BoolObj mono, CharArray covers)
{ Sheet xfonts = answerObject(ClassSheet, EAV);
  PangoFontFamily **families;
  int n_families;

  ws_init_fonts();

  pango_font_map_list_families(fontmap, &families, &n_families);

  for(int i = 0; i < n_families; i++)
  { PangoFontFamily *family = families[i];
    bool is_monospace = pango_font_family_is_monospace(family);

    if ( notDefault(mono) && isOn(mono) != is_monospace )
      continue;

    const char *family_name = pango_font_family_get_name(family);
    if ( notDefault(covers) && !family_covers(family_name, covers) )
      continue;
#if PANGO_VERSION_CHECK(1,44,0)
    bool is_variable = pango_font_family_is_variable(family);
#endif

    Sheet xfaces = newObject(ClassSheet, EAV);
    Sheet xfam = newObject(ClassSheet, EAV);
    valueSheet(xfam, NAME_faces, xfaces);
    valueSheet(xfonts, UTF8ToName(family_name), xfam);

    if ( is_monospace )
      valueSheet(xfam, NAME_monospace, ON);
#if PANGO_VERSION_CHECK(1,44,0)
    if ( is_variable )
      valueSheet(xfam, NAME_variable, ON);
#endif

    PangoFontFace **faces;
    int n_faces;
    pango_font_family_list_faces(family, &faces, &n_faces);

    for(int j = 0; j < n_faces; j++)
    { const char *face_name = pango_font_face_get_face_name(faces[j]);
      bool is_synthesized = pango_font_face_is_synthesized(faces[j]);
      PangoFontDescription *desc = pango_font_face_describe(faces[j]);
      gchar *desc_str = pango_font_description_to_string(desc);

      Sheet xface = newObject(ClassSheet, EAV);
      valueSheet(xfaces, UTF8ToName(face_name), xface);
      valueSheet(xface, NAME_description, UTF8ToName(desc_str));
      if ( is_synthesized )
	valueSheet(xface, NAME_synthesized, ON);

      g_free(desc_str);
      pango_font_description_free(desc);
    }

    g_free(faces);
  }

  g_free(families);
  answer(xfonts);
}
