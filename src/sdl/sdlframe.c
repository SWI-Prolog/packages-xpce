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
#include <h/dialog.h>			/* completer of a text_item */
#include <gra/graphical.h>
#include <men/button.h>
#include <men/textitem.h>
#include <txt/i18n.h>
#include <txt/terminal.h>
#include <win/displaymgr.h>
#include <win/frame.h>
#include <win/tile.h>
#include <win/window.h>
#include "sdldisplay.h"
#include "sdlframe.h"
#include "sdlwindow.h"
#include "sdlcolour.h"
#include "sdlevent.h"
#include "sdluserevent.h"
#include "sdlcursor.h"
#include <math.h>

#define MainWindow(fr)	     ( isNil(fr->members->head) ? (Any) fr : \
			       fr->members->head->value )

bool		ws_draw_frame(FrameObj fr);
static void	ws_restore_text_input(FrameObj fr);


WsFrame
sdl_frame(FrameObj fr, bool create)
{ WsFrame f;

  if ( !(f=fr->ws_ref) && create )
  { f = fr->ws_ref = alloc(sizeof(*f));
    memset(f, 0, sizeof(*f));
  }

  return f;
}


/**
 * Check if the frame has been created.
 *
 * @param fr Pointer to the FrameObj to check.
 * @return SUCCEED if the frame is created; otherwise, FAIL.
 */
status
ws_created_frame(FrameObj fr)
{ WsFrame f = sdl_frame(fr, false);

  return f && f->ws_window;
}

/**
 * Uncreate the windows  in a frame after we unmap  the frame.  We can
 * leave the window  backing in place (we could also  destroy it), but
 * we must delete the SDL texture  as that is connected to the frame's
 * texture.
 */

static void
uncreate_window_frame(PceWindow sw)
{ ASSERT_SDL_MAIN();
  WsWindow wsw = sw->ws_ref;

  if ( wsw && wsw->texture )		/* ws_ref is gone if the window was */
  { SDL_DestroyTexture(wsw->texture);	/* uncreated before the frame */
    wsw->texture = NULL;
  }

  if ( instanceOfObject(sw, ClassWindowDecorator) )
  { WindowDecorator dw = (WindowDecorator)sw;
    uncreate_window_frame(dw->window);
  }
  if ( notNil(sw->subwindows) && !emptyChain(sw->subwindows) )
  { Cell cell;

    for_cell(cell, sw->subwindows)
      uncreate_window_frame(cell->value);
  }
}

static void
uncreate_windows_frame(FrameObj fr)
{ Cell cell;
  for_cell(cell, fr->members)
  { uncreate_window_frame(cell->value);
  }
}

/**
 * Which frame gets the keyboard when `fr`, which had it, goes away?
 *
 * A transient hands it back to the frame it is transient for.  Window
 * managers are supposed to do that themselves, but not all do: GNOME
 * with focus-follows-mouse leaves the owner visible but without the
 * keyboard after a dialog closes, even if the pointer is above it.
 *
 * Otherwise, closing a window is the window system's business: it
 * knows its own focus policy, which on X11 may well be "whatever the
 * pointer is now over", and an application that raises a window of its
 * own on top of that is fighting the user.  AppKit has no such policy
 * to respect -- it activates the next window of the application itself
 * -- but it does not do so for the windows SDL creates, and closing the
 * window opened with Command-N leaves the one it was opened from
 * visible but inactive, with no caret and no keys.  So on MacOS we pick
 * `frame <-next_focus`.
 */

static FrameObj
focus_successor(FrameObj fr)
{ if ( fr->kind == NAME_transient &&
       instanceOfObject(fr->transient_for, ClassFrame) )
  { FrameObj owner = fr->transient_for;

    if ( !onFlag(owner, F_FREED|F_FREEING) &&
	 ws_created_frame(owner) )
      return owner;
  }

#ifdef __APPLE__
  return getNextFocusFrame(fr);
#else
  return NULL;
#endif
}

/**
 * Hand the keyboard to another frame of the same application.
 *
 * Cocoa reports a new key window while SDL_DestroyWindow() is still
 * running, so SDL already knows whether anything took over; leave it
 * alone if it did.  Called only for a frame that had the keyboard: the
 * window the user was working in is the one to give it back to, and
 * closing a background window must raise nothing at all.
 *
 * @param fr Pointer to the FrameObj whose window has just been destroyed.
 */

static void
ws_pass_on_input_focus(FrameObj fr)
{ FrameObj next;

  if ( SDL_GetKeyboardFocus() )		/* the platform found one after all */
    return;

  if ( (next=focus_successor(fr)) )
  { WsFrame wfr = next->ws_ref;

    if ( wfr && wfr->ws_window )
    { DEBUG(NAME_keyboard,
	    Cprintf("%s went away with the keyboard; passing it to %s\n",
		    pp(fr), pp(next)));
      SDL_RaiseWindow(wfr->ws_window);
    }
  }
}

/**
 * Uncreate or destroy the specified frame.
 *
 * @param fr Pointer to the FrameObj to uncreate.
 */
void
ws_uncreate_frame(FrameObj fr)
{ WsFrame f = sdl_frame(fr, false);

  if ( f && f->ws_window )
  { ASSERT_SDL_MAIN();
    bool had_focus = SDL_GetKeyboardFocus() == f->ws_window;
    deleteChain(ChangedFrames, fr);
    sdl_frame_free_textures(fr);
    SDL_DestroyRenderer(f->ws_renderer);
    SDL_DestroyWindow(f->ws_window);
    unalloc(sizeof(*f), f);
    fr->ws_ref = NULL;
    uncreate_windows_frame(fr);
    if ( had_focus )
      ws_pass_on_input_focus(fr);
  }

  ws_event_destroyed_target(fr);
}

static SDL_Window *
sdl_parent_window(FrameObj fr, FrameObj *frp)
{ Any pfr = fr->transient_for;

  if ( isNil(pfr) )
    pfr = getAttributeObject(fr, NAME_parent);
  if ( pfr && instanceOfObject(pfr, ClassFrame) )
  { if ( frp )
      *frp = pfr;
    WsFrame pf = sdl_frame(pfr, false);
    if ( pf )
      return pf->ws_window;
  }

  return NULL;
}

/* Record the position of the frame's window, given in global
 * coordinates, relative to its display.
 */

static void
set_frame_position(FrameObj fr, int x, int y)
{ Area da = fr->display->area;

  assign(fr->area, x, toInt(x - valInt(da->x)));
  assign(fr->area, y, toInt(y - valInt(da->y)));
}


/* Make <-area of the frame reflect where its window is.  The area is
 * updated on SDL_EVENT_WINDOW_MOVED, but a window placed when it is
 * created, e.g., centred on the display, need not generate that event.
 * The position of a popup window is relative to its parent and is
 * maintained by xpce itself.
 */

static void
sync_frame_position(FrameObj fr, SDL_Window *win)
{ int x, y;

  if ( !(SDL_GetWindowFlags(win) & (SDL_WINDOW_POPUP_MENU|SDL_WINDOW_TOOLTIP)) &&
       SDL_GetWindowPosition(win, &x, &y) )
    set_frame_position(fr, x, y);
}


/* The position of `win` on the screen.  SDL gives the position of a
   popup window relative to its parent, so we add the positions of the
   parents up to the first that is not a popup.  False if SDL does not
   know a position, as on Wayland.
*/

bool
sdl_window_screen_position(SDL_Window *win, int *x, int *y)
{ int gx = 0, gy = 0;

  for(SDL_Window *p = win; p; p = SDL_GetWindowParent(p))
  { int px, py;

    if ( !SDL_GetWindowPosition(p, &px, &py) )
      return false;
    gx += px;
    gy += py;
    if ( !(SDL_GetWindowFlags(p) & (SDL_WINDOW_POPUP_MENU|SDL_WINDOW_TOOLTIP)) )
      break;
  }

  *x = gx;
  *y = gy;
  return true;
}


#ifdef __APPLE__
/* SDL's popup constraining is disabled on MacOS (see ws_create_frame()),
   so we must keep popups inside the display ourselves.  Popup positions
   are relative to the parent, so we first translate to global
   coordinates, clamp against the usable bounds of the display holding
   the popup's origin and translate back.
*/

static void
constrain_popup(SDL_Window *parent, int *x, int *y, int w, int h)
{ int px, py;

  if ( !sdl_window_screen_position(parent, &px, &py) )
    return;

  int gx = *x + px, gy = *y + py;
  SDL_Point pt = { gx, gy };
  SDL_DisplayID id = SDL_GetDisplayForPoint(&pt);
  SDL_Rect r;

  if ( !id || !SDL_GetDisplayUsableBounds(id, &r) )
    return;

  int nx = gx, ny = gy;
  if ( nx + w > r.x + r.w ) nx = r.x + r.w - w;
  if ( ny + h > r.y + r.h ) ny = r.y + r.h - h;
  if ( nx < r.x ) nx = r.x;
  if ( ny < r.y ) ny = r.y;

  DEBUG(NAME_popup,
	if ( nx != gx || ny != gy )
	  Cprintf("Constrain popup %dx%d from %d,%d to %d,%d\n",
		  w, h, gx, gy, nx, ny));

  *x += nx - gx;
  *y += ny - gy;
}
#endif

/* Popups have rounded corners (see draw_popup_frame() in men/menu.c),
 * for which their window must be transparent outside the corners.  That
 * needs a compositor.  MacOS and Wayland always have one.  On X11 we ask
 * whether a compositing manager owns _NET_WM_CM_S0.  We have no link to
 * libX11, but SDL has loaded it.  Without a compositor the transparent
 * pixels show black, so popups get square corners.  On Windows, SDL's
 * transparent windows show black too (Windows 11 and Wine), so popups
 * are square there as well.  Windows 11 rounds their corners itself.
 */

static int popups_transparent = -1;	/* unknown */

#if !defined(__APPLE__) && !defined(__WINDOWS__)
#include <dlfcn.h>

static bool
x11_composited(SDL_Window *win)
{ void *dpy = SDL_GetPointerProperty(SDL_GetWindowProperties(win),
				     SDL_PROP_WINDOW_X11_DISPLAY_POINTER, NULL);
  void *lib;
  bool rc = false;

  if ( !dpy || !(lib = dlopen("libX11.so.6", RTLD_LAZY|RTLD_NOLOAD)) )
    return false;

  unsigned long (*intern)(void *, const char *, int) =
    (unsigned long (*)(void *, const char *, int))dlsym(lib, "XInternAtom");
  unsigned long (*owner)(void *, unsigned long) =
    (unsigned long (*)(void *, unsigned long))dlsym(lib, "XGetSelectionOwner");

  if ( intern && owner )
    rc = owner(dpy, intern(dpy, "_NET_WM_CM_S0", 0)) != 0;
  dlclose(lib);

  return rc;
}
#endif

static bool
transparent_popups(SDL_Window *parent)
{ if ( popups_transparent < 0 )
  {
#if defined(__APPLE__)
    popups_transparent = 1;
#elif defined(__WINDOWS__)
    popups_transparent = 0;
#else
    const char *drv = SDL_GetCurrentVideoDriver();

    if ( drv && strcmp(drv, "x11") == 0 )
      popups_transparent = x11_composited(parent);
    else
      popups_transparent = (drv && strcmp(drv, "wayland") == 0);
#endif
  }

  return popups_transparent == 1;
}

/* True if popup windows are transparent and may have rounded corners
 * and a drop shadow.  If this is not yet known, it is found out using
 * the SDL window of `fr' (any frame on the display) if it has one.
 */

bool
ws_rounded_popups(Any fr)
{ if ( popups_transparent < 0 &&
       fr && instanceOfObject(fr, ClassFrame) &&
       ws_created_frame(fr) )
  { WsFrame wfr = ((FrameObj)fr)->ws_ref;

    transparent_popups(wfr->ws_window);
  }

  return popups_transparent == 1;
}


/* Limit the size of a window to the area of its display.  A frame can
 * ask for any size, e.g., `view ->size` takes characters, but too large
 * windows exceed the texture size of the renderer and may crash the
 * graphics driver.  W and H are in SDL window coordinates, as is the
 * <-area of a display.
 */

static bool
constrain_to_display(DisplayObj d, int *w, int *h)
{ bool changed = false;

  if ( d && notNil(d) && notDefault(d) )
  { Area da = d->area;

    if ( valInt(da->w) > 0 && *w > valInt(da->w) )
    { *w = valInt(da->w);
      changed = true;
    }
    if ( valInt(da->h) > 0 && *h > valInt(da->h) )
    { *h = valInt(da->h);
      changed = true;
    }
  }

  return changed;
}


/**
 * Create the specified frame.
 *
 * @param fr Pointer to the FrameObj to create.
 * @return SUCCEED on successful creation; otherwise, FAIL.
 */
static status
ws_create_frame(FrameObj fr)
{ ASSERT_SDL_MAIN();
  SDL_Window *win = NULL;
  FrameObj pfr = NIL;
  SDL_Window *parent = sdl_parent_window(fr, &pfr);
  int x = valInt(fr->area->x);
  int y = valInt(fr->area->y);
  int w = valInt(fr->area->w);
  int h = valInt(fr->area->h);
  bool focusable = true;

  if ( fr->kind == NAME_popup && parent )
  { focusable = false;
#ifdef __APPLE__
    constrain_popup(parent, &x, &y, w, h);
#endif
    SDL_PropertiesID props = SDL_CreateProperties();
    SDL_SetPointerProperty(props, SDL_PROP_WINDOW_CREATE_PARENT_POINTER,
			   parent);
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_MENU_BOOLEAN, true);
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_HIDDEN_BOOLEAN, true);
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_FOCUSABLE_BOOLEAN, false);
    /* A popup may have rounded corners: what is outside them is made
       transparent.  See draw_popup_frame() in men/menu.c. */
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_TRANSPARENT_BOOLEAN,
			   transparent_popups(parent));
#if defined(__APPLE__) && defined(SDL_PROP_WINDOW_CREATE_CONSTRAIN_POPUP_BOOLEAN)
    /* SDL on MacOS does not handle popup placement correctly on secondary displays */
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_CONSTRAIN_POPUP_BOOLEAN, false);
#endif
    SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_X_NUMBER, x);
    SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_Y_NUMBER, y);
    SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_WIDTH_NUMBER, w);
    SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_HEIGHT_NUMBER, h);
#if O_HDP
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_HIGH_PIXEL_DENSITY_BOOLEAN,
			   true);
#endif

    win = SDL_CreateWindowWithProperties(props);
    SDL_DestroyProperties(props);
#ifdef __APPLE__
    if ( win )
      SDL_SetWindowPosition(win, x, y);
#endif
  } else
  {
#if O_HDPX
    float scale = ws_pixel_density_display(fr);
    DEBUG(NAME_sdl, Cprintf("%s: scale = %.2f\n", pp(fr), scale));
    x = x/scale; y = y/scale; w = w/scale; h = h/scale;
#endif

    if ( constrain_to_display(fr->display, &w, &h) )
    { float s = 1.0;			/* not all backends report the */
#if O_HDPX				/* resulting size */
      s = scale;
#endif
      assign(fr->area, w, toInt((int)(w*s)));
      assign(fr->area, h, toInt((int)(h*s)));
    }
    DEBUG(NAME_sdl, Cprintf("Create %s as transient for %p at %d %d %dx%d\n",
			    pp(fr), parent, x, y, w, h));


    SDL_PropertiesID props = SDL_CreateProperties();
    SDL_SetStringProperty(props, SDL_PROP_WINDOW_CREATE_TITLE_STRING,
			  nameToUTF8(fr->label));
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_HIDDEN_BOOLEAN, true);
    SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_WIDTH_NUMBER, w);
    SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_HEIGHT_NUMBER, h);
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_RESIZABLE_BOOLEAN,
			   fr->can_resize == ON);
#if O_HDP
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_HIGH_PIXEL_DENSITY_BOOLEAN,
			   true);
#endif
    if ( parent )
    { SDL_SetPointerProperty(props, SDL_PROP_WINDOW_CREATE_PARENT_POINTER,
			     parent);
    }

    Area da = fr->display->area;	/* work_area is unreliable */

    if ( isOn(fr->placed) )
    {
#ifdef __WINDOWS__
      x += GetSystemMetrics(SM_CXBORDER);
      y += GetSystemMetrics(SM_CYBORDER) + GetSystemMetrics(SM_CYCAPTION);
#endif
      x += valInt(da->x);
      y += valInt(da->y);
      DEBUG(NAME_frame,
	    Cprintf("%s: passing position %d,%d\n", pp(fr), x, y));
      SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_X_NUMBER, x);
      SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_Y_NUMBER, y);
    } else
    { x = valInt(da->x) + (valInt(da->w)-w)/2;
      y = valInt(da->y) + (valInt(da->h)-h)/2;
      SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_X_NUMBER, x);
      SDL_SetNumberProperty(props, SDL_PROP_WINDOW_CREATE_Y_NUMBER, y);
    }
    win = SDL_CreateWindowWithProperties(props);
    SDL_DestroyProperties(props);
  }

  if ( win )
  { SDL_Renderer *renderer = SDL_CreateRenderer(win, NULL);
    assert(renderer);
    SDL_RenderPresent(renderer); /* Probably temporary */

    WsFrame f = sdl_frame(fr, true);
    f->ws_window = win;
    f->ws_renderer = renderer;
    f->ws_id = SDL_GetWindowID(win);
#ifdef __WINDOWS__
    SDL_PropertiesID props = SDL_GetWindowProperties(win);
    f->hwnd = SDL_GetPointerProperty(
      props,
      SDL_PROP_WINDOW_WIN32_HWND_POINTER,
      NULL);
#endif

    DEBUG(NAME_sdl,
	  Cprintf("Registered window %p with id %d\n", win, f->ws_id));

    ws_draw_frame(fr);
    SDL_ShowWindow(win);
    if ( focusable )
      SDL_RaiseWindow(win);

    succeed;
  }

  return errorPce(fr, NAME_xOpen, fr->display);
}

/**
 * Translate a SDL window id into a frame object.  For now this simply
 * walks all frames.  That may  actually be good enough, especially if
 * we would cache the frame that got the last event.
 *
 * @return Frame for id or NULL
 */

FrameObj
wsid_to_frame(SDL_WindowID id)
{ DisplayManager dm = TheDisplayManager();
  Cell c1;

  for_cell(c1, dm->members)
  { DisplayObj d = c1->value;
    Cell c2;

    for_cell(c2, d->frames)
    { FrameObj fr = c2->value;

      if ( onFlag(fr, F_FREED|F_FREEING) )
	continue;
      WsFrame f = sdl_frame(fr, false);
      if ( f && f->ws_id == id )
	return fr;
    }
  }

  fail;
}

static bool
frame_displayed(FrameObj fr, BoolObj val)
{ Cell cell;

  for_cell(cell, fr->members)
  { PceWindow sw = cell->value;
    send(sw, NAME_displayed, val, EAV);
  }

  return true;
}

/**
 * Say that `sub` sits in the <-subwindows of `sw` while its <-device
 * chain says otherwise, naming what it does hang under.  A window that
 * is erased from its device, or moved to one held by another window,
 * should be uncreated and taken out of the chain; that it was not is a
 * bug in whoever moved it, but the drawing code is the wrong place to
 * die over one.  Reported once per window: this runs on every repaint.
 */

static void
report_stray_subwindow(PceWindow sw, PceWindow sub, PceWindow me)
{ static PceWindow reported;

  if ( sub == reported )
    return;
  reported = sub;

  Cprintf("xpce: %s is in the <-subwindows of %s, but its <-device "
	  "chain ends at %s (<-parent = %s).  Not drawing it.\n",
	  pp(sub), pp(sw), pp(me), pp(sub->parent));
  for(Graphical gr = (Graphical)sub; notNil(gr->device); gr = (Graphical)gr->device)
    Cprintf("\t%s is displayed on %s\n", pp(gr), pp(gr->device));
}


/**
 * Find  the x,y  offset of  a window,  possibly the  frame itself,  a
 * direct window, a  window inside a decorator or a  subwindow of some
 * other window, relative to the frame.
 *
 * @returns `false` if `window` is not displayed on `fr`
 * @todo  We   should  unify  the  subwindow   notion  between  window
 * decorators and "normal" subwindows.
 */

static bool
ws_window_frame_position_(Any window, FrameObj fr, float *ox, float *oy)
{ if ( window == fr )
    return true;
  if ( instanceOfObject(window, ClassFrame) )
    return false;

  if ( instanceOfObject(window, ClassWindow) )
  { PceWindow sw = window;
    if ( notNil(sw->frame) )
    { if ( sw->frame == fr )
      { *ox += valNum(sw->area->x);
	*oy += valNum(sw->area->y);
	return true;
      }
      return false;
    }

    if ( notNil(sw->parent) )
    { PceWindow me = DEFAULT;
      Int x, y;
      get_absolute_xy_graphical((Graphical)sw, (Device *)&me, &x, &y);
      if ( me != sw->parent )
      { report_stray_subwindow(sw->parent, sw, me);
	return false;
      }
      *ox += valNum(x);
      *oy += valNum(y);
      return ws_window_frame_position_(sw->parent, fr, ox, oy);
    }

    if ( instanceOfObject(sw->device, ClassWindowDecorator) )
    { *ox += valNum(sw->area->x);
      *oy += valNum(sw->area->y);

      return ws_window_frame_position_(sw->device, fr, ox, oy);
    }

    /* A pane lives on a device inside another window -- see class
     * tab_frame in library(tab_frame) -- and <-parent only says which
     * window it was created inside, which is nothing until it has been.
     * Walk the device chain to the window it is drawn in and go on from
     * there.
     */
    if ( notNil(sw->device) )
    { PceWindow me = DEFAULT;
      Int x, y;

      if ( get_absolute_xy_graphical((Graphical)sw, (Device *)&me, &x, &y) &&
	   instanceOfObject(me, ClassWindow) )
      { *ox += valNum(x);
	*oy += valNum(y);

	return ws_window_frame_position_(me, fr, ox, oy);
      }
    }
  }

  Cprintf("ws_window_frame_position(%s) failed\n", pp(window));
  return false;
}

bool
ws_window_frame_position(Any window, FrameObj fr, float *ox, float *oy)
{ float x = *ox, y = *oy;
  if ( ws_window_frame_position_(window, fr, &x, &y) )
  { *ox = x;
    *oy = y;
    return true;
  }

  return false;
}

#define Area2FRect(a)			\
  { valNum(a->x), valNum(a->y),		\
    valNum(a->w), valNum(a->h)		\
  }
#define AreaSize2FRect(a)		\
  { 0.0f, 0.0f,				\
    valNum(a->w), valNum(a->h)		\
  }

#define scaleFRect(r, scale)		\
  do					\
  { r.x *= scale;			\
    r.y *= scale;			\
    r.w *= scale;			\
    r.h *= scale;			\
  } while(0)


typedef struct
{ float x;
  float y;
} foffset;

typedef struct
{ FrameObj frame;
  Colour   colour;		/* tile.separator_colour */
  float    pen;			/* tile.separator_pen */
} resize_draw_ctx;

static void
set_draw_colour(WsFrame wfr, Colour colour)
{ SDL_Color c = pceColour2SDL_Color(colour);

  SDL_SetRenderDrawColor(wfr->ws_renderer, c.r, c.g, c.b, c.a);
}

/* Draw a line of tile.separator_pen in the middle of the gap.  The gap
 * itself is filled by ws_draw_frame(), see gapColourFrame().
 */

static void*
ws_draw_resize_area_frame(Any ctx, TileObj t, Int x, Int y, Int w, Int h)
{ ASSERT_SDL_MAIN();
  resize_draw_ctx *dc = ctx;
  WsFrame wfr = dc->frame->ws_ref;
  float scale = SDL_GetWindowPixelDensity(wfr->ws_window);
  float pen = rintf(dc->pen*scale);
  SDL_FRect r;

  if ( pen < 1 )
    pen = 1;

  if ( t->super->orientation == NAME_horizontal )
  { r.x = rintf((valNum(x) + valNum(w)/2.0)*scale - pen/2);
    r.y = rintf(valNum(y)*scale);
    r.w = pen;
    r.h = rintf(valNum(h)*scale);
  } else
  { r.x = rintf(valNum(x)*scale);
    r.y = rintf((valNum(y) + valNum(h)/2.0)*scale - pen/2);
    r.w = rintf(valNum(w)*scale);
    r.h = pen;
  }

  set_draw_colour(wfr, dc->colour);
  SDL_RenderFillRect(wfr->ws_renderer, &r);

  return NULL;			/* continue */
}

/* The separators in the gaps between the tiles that can be resized */

static void
ws_draw_resize_frame(FrameObj fr)
{ ASSERT_SDL_MAIN();
  TileObj tile = getTileFrame(fr);

  if ( tile )
  { Any pen    = getClassVariableValueObject(tile, NAME_separatorPen);
    Any colour = getClassVariableValueObject(tile, NAME_separatorColour);

    if ( pen && isInteger(pen) && valNum(pen) > 0 )
    { resize_draw_ctx dc =
	{ .frame  = fr,
	  .pen    = valNum(pen),
	  .colour = ( colour && instanceOfObject(colour, ClassColour)
		      ? colour : fr->display->foreground )
	};

      forResizeAreaTile(tile, ws_draw_resize_area_frame, &dc);
    }
  }
}


/**
 * Where the coordinate system of `sub`, a subwindow of `sw`, starts
 * relative to the origin of `sw`.
 *
 * get_absolute_xy_graphical() answers the position of `sub` itself,
 * which already includes its <-area.  The routines below add the area
 * again when they place the window, so take it out here.  The two are
 * the same only while a subwindow sits in the top-left corner of its
 * device, which is what class window_tab does and class tab_frame (see
 * library(tab_frame)) does not.
 *
 * @param sw  Window holding `sub` in its <-subwindows
 * @param sub The subwindow
 * @return `false` if `sub` does not hang under `sw` after all, in which
 *         case there is no offset to be had and it must not be drawn.
 */

static bool
subwindow_offset(PceWindow sw, PceWindow sub, float *ox, float *oy)
{ PceWindow me = DEFAULT;
  Int x, y;

  get_absolute_xy_graphical((Graphical)sub, (Device *)&me, &x, &y);
  if ( me != sw )
  { report_stray_subwindow(sw, sub, me);
    return false;
  }

  *ox = (float)(valInt(x) - valInt(sub->area->x));
  *oy = (float)(valInt(y) - valInt(sub->area->y));

  return true;
}


/* How far a window and everything drawn inside it is faded.  A window
 * that has scrollbars or a label is wrapped in a window_decorator and
 * the two are one thing to the user, so <-opacity of either fades both:
 * library(pane_frame) sets it on the pane, which is the window inside.
 * See ws_draw_window().
 */

static double
window_group_opacity(PceWindow sw)
{ double op = valNum(sw->opacity);

  if ( instanceOfObject(sw, ClassWindowDecorator) )
    op *= valNum(((WindowDecorator)sw)->window->opacity);

  return op;
}


/**
 * Draw one window of `fr` and the windows it holds.
 *
 * @param off Where the window sits in the frame.
 * @param opacity Alpha to draw this window and its children with; see
 *        window_group_opacity().
 */

static void
ws_draw_window(FrameObj fr, PceWindow sw, foffset *off, double opacity)
{ WsFrame  wfr = fr->ws_ref;
  WsWindow wsw = sw->ws_ref;

  if ( wsw )
  { ASSERT_SDL_MAIN();
    Area a = sw->area;

    /* A window may be laid out with no room at all: a dialog holding
     * only a menu_bar that is shown natively asks for no height -- see
     * the comment at non_empty_tiles() in src/win/tile.c.  It has
     * nothing to show, and drawing it anyway shows something.
     */

    if ( valInt(a->w) <= 0 || valInt(a->h) <= 0 )
      return;

    SDL_FRect dstrect = Area2FRect(a);
    float scale = SDL_GetWindowPixelDensity(wfr->ws_window);

    dstrect.x += off->x;
    dstrect.y += off->y;
    scaleFRect(dstrect, scale);
    DEBUG(NAME_sdl,
	  Cprintf("Draw %s in %s %d %d %d %d\n",
		  pp(sw), pp(fr),
		  valInt(a->x), valInt(a->y), valInt(a->w), valInt(a->h)));

    SDL_Color bg = pceColour2SDL_Color(sw->background);

    cairo_surface_flush(wsw->backing);
    int width    = cairo_image_surface_get_width(wsw->backing);
    int height   = cairo_image_surface_get_height(wsw->backing);
    int stride   = cairo_image_surface_get_stride(wsw->backing);
    Uint8 *data  = cairo_image_surface_get_data(wsw->backing);

    /* Uploading the  backing is  the expensive part  of drawing  a frame.
     * A new texture must be filled completely; an existing one only needs
     * the region the redraw changed.  See ws_dirty_window().
     */

    if ( !wsw->texture )
    { wsw->texture = SDL_CreateTexture(wfr->ws_renderer,
				       SDL_PIXELFORMAT_ARGB8888,
				       SDL_TEXTUREACCESS_STREAMING,
				       width, height);
      SDL_SetTextureBlendMode(wsw->texture, SDL_BLENDMODE_BLEND);
      SDL_UpdateTexture(wsw->texture, NULL, data, stride);
    } else
    { for(int i=0; i<wsw->ndirty; i++)
      { SDL_Rect *r = &wsw->dirty[i];

	SDL_UpdateTexture(wsw->texture, r,
			  data + (size_t)r->y*stride + (size_t)r->x*4,
			  stride);
      }
    }
    wsw->ndirty = 0;

    if ( instanceOfObject(sw, ClassSdlWindow) )	/* GPU layers under Cairo */
      sdl_draw_layers(fr, (SdlWindow)sw, &dstrect, scale, opacity);
    SDL_SetTextureAlphaModFloat(wsw->texture, (float)opacity);
    SDL_RenderTexture(wfr->ws_renderer, wsw->texture, NULL, &dstrect);
    if ( wfr->flash_end_ms && SDL_GetTicks() < wfr->flash_end_ms )
    { int lum = (int)(0.299f*bg.r + 0.587f*bg.g + 0.114f*bg.b);
      Uint8 v = lum > 128 ? 0 : 255;		/* dark on light, light on dark */
      SDL_SetRenderDrawBlendMode(wfr->ws_renderer, SDL_BLENDMODE_BLEND);
      SDL_SetRenderDrawColor(wfr->ws_renderer, v, v, v, 128);
      if ( wfr->flash_rect.w > 0.0f )
      { SDL_FRect isect;
	if ( SDL_GetRectIntersectionFloat(&dstrect, &wfr->flash_rect, &isect) )
	  SDL_RenderFillRect(wfr->ws_renderer, &isect);
      } else
      { SDL_RenderFillRect(wfr->ws_renderer, &dstrect);
      }
      SDL_SetRenderDrawBlendMode(wfr->ws_renderer, SDL_BLENDMODE_NONE);
    }

    if ( instanceOfObject(sw, ClassWindowDecorator) )
    { foffset off2;
      off2.x = off->x + valNum(sw->area->x);
      off2.y = off->y + valNum(sw->area->y);
      WindowDecorator dw = (WindowDecorator)sw;
      ws_draw_window(fr, dw->window, &off2, opacity);
    }
    if ( notNil(sw->subwindows) && !emptyChain(sw->subwindows) )
    { Cell cell;

      for_cell(cell, sw->subwindows)
      { PceWindow sub = cell->value;
	float sx, sy;

	if ( !subwindow_offset(sw, sub, &sx, &sy) )
	  continue;

	foffset off2;
	off2.x = off->x + (float)valInt(sw->area->x) + sx;
	off2.y = off->y + (float)valInt(sw->area->y) + sy;
	DEBUG(NAME_sdl,
	      Cprintf("Drawing subwindow %s of %s at %f,%f\n",
		      pp(sub), pp(sw), off2.x, off2.y));

	ws_draw_window(fr, sub, &off2, opacity*window_group_opacity(sub));
      }
    }
  }
}

/* The renderer lost the contents of its textures
 * (SDL_EVENT_RENDER_TARGETS_RESET) or the device holding them
 * (SDL_EVENT_RENDER_DEVICE_RESET).  We normally upload no more than
 * what a redraw changed, so the textures must be thrown away and
 * filled from the backing surfaces again.
 */

static void
reset_texture_window(PceWindow sw)
{ WsWindow wsw = sw->ws_ref;

  if ( wsw )
  { if ( wsw->texture )
    { ASSERT_SDL_MAIN();
      SDL_DestroyTexture(wsw->texture);
      wsw->texture = NULL;
    }
    ws_dirty_all_window(sw);
  }

  if ( instanceOfObject(sw, ClassWindowDecorator) )
    reset_texture_window(((WindowDecorator)sw)->window);
  if ( notNil(sw->subwindows) )
  { Cell cell;

    for_cell(cell, sw->subwindows)
      reset_texture_window(cell->value);
  }
}


static void
ws_reset_textures(void)
{ DisplayManager dm = TheDisplayManager();
  Cell c1;

  for_cell(c1, dm->members)
  { DisplayObj d = c1->value;
    Cell c2;

    for_cell(c2, d->frames)
    { FrameObj fr = c2->value;
      Cell c3;

      if ( !ws_created_frame(fr) )
	continue;

      sdl_frame_free_textures(fr);
      for_cell(c3, fr->members)
	reset_texture_window(c3->value);

      ws_draw_frame(fr);
    }
  }
}


/* Render the frame without presenting it */

static void
render_frame(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;

  DEBUG(NAME_sdl,
	Cprintf("BEGIN ws_draw_frame(%s)\n", pp(fr)));
  sdl_render_canvases(fr);		/* off-screen first */
  if ( SDL_GetWindowFlags(wfr->ws_window) & SDL_WINDOW_TRANSPARENT )
  { SDL_SetRenderDrawColor(wfr->ws_renderer, 0, 0, 0, 0);
  } else
  { SDL_Color c = pceColour2SDL_Color(borderColourFrame(fr));
    SDL_SetRenderDrawColor(wfr->ws_renderer, c.r, c.g, c.b, c.a);
  }
  SDL_RenderClear(wfr->ws_renderer);
  if ( !(SDL_GetWindowFlags(wfr->ws_window) & SDL_WINDOW_TRANSPARENT) )
  { int x, y, w, h;			/* the gaps inside the border */

    if ( innerAreaFrame(fr, &x, &y, &w, &h) )
    { float scale = SDL_GetWindowPixelDensity(wfr->ws_window);
      SDL_FRect r = { x*scale, y*scale, w*scale, h*scale };

      set_draw_colour(wfr, gapColourFrame(fr));
      SDL_RenderFillRect(wfr->ws_renderer, &r);
    }
  }
  Cell cell;
  for_cell(cell, fr->members)
  { foffset off = {0.0f,0.0f};
    PceWindow sw = cell->value;

    ws_draw_window(fr, sw, &off, window_group_opacity(sw));
  }
  ws_draw_resize_frame(fr);
}


bool
ws_draw_frame(FrameObj fr)
{ if ( !ws_created_frame(fr) )
    return false;

  WsFrame wfr = fr->ws_ref;
  ASSERT_SDL_MAIN();

  FrameObj ofr = setUpdatingFrame(fr);	/* see isUpdatingConsoleStream() */
  render_frame(fr);
  SDL_RenderPresent(wfr->ws_renderer);
  if ( wfr->resized_ns && !wfr->resize_cost_ns )	/* see defer_resize() */
    wfr->resize_cost_ns = SDL_GetTicksNS() - wfr->resized_ns + 1;
  DEBUG(NAME_sdl,
	Cprintf("END ws_draw_frame(%s)\n", pp(fr)));
  setUpdatingFrame(ofr);

  return true;
}


/**
 * What the renderer draws for the frame, read back from it.  Unlike
 * <-image, which composites the windows using Cairo, this shows what
 * goes to the screen, including sdl_layer objects drawn by the GPU.
 * Used for testing.
 */
Image
ws_rendered_image_frame(FrameObj fr)
{ if ( !ws_created_frame(fr) )
    return NULL;

  WsFrame wfr = fr->ws_ref;
  ASSERT_SDL_MAIN();

  render_frame(fr);
  SDL_Surface *s = SDL_RenderReadPixels(wfr->ws_renderer, NULL);
  SDL_RenderPresent(wfr->ws_renderer);
  if ( !s )
  { errorPce(fr, NAME_cannotCreate, CtoName(SDL_GetError()));
    return NULL;
  }

  Image image = newObject(ClassImage, NIL, ONE, ONE, NAME_pixmap, EAV);
  status rc = ws_set_image_pixels(image, s);
  SDL_DestroySurface(s);

  return rc ? image : NULL;
}


Uint32 SDLCALL
flash_end_callback(void *userdata, SDL_TimerID id, Uint32 interval)
{ FrameObj fr = userdata;		/* referenced by ws_flash_area_window() */
  SDL_Event ev;				/* runs in SDL's timer thread: do not */
					/* touch fr here */
  SDL_zero(ev);
  ev.type       = MY_EVENT_FLASH_END;
  ev.user.data1 = fr;
  SDL_PushEvent(&ev);			/* handler releases the reference */
  return 0;				/* one-shot */
}

void
ws_redraw_changed_frames(void)
{ if ( ChangedFrames && !emptyChain(ChangedFrames) )
  { Cell cell;

    for_cell(cell, ChangedFrames)
    { FrameObj fr = cell->value;
#if __WINDOWS__
      WsFrame wfr = fr->ws_ref;
      if ( wfr && wfr->hwnd )
      { DEBUG(NAME_sdl, Cprintf("Invalidate %p\n", wfr->hwnd));
	InvalidateRect(wfr->hwnd, NULL, false);
      }
#else
      ws_draw_frame(fr);
#endif
      deleteChain(ChangedFrames, fr);
    }
  }
}


		 /*******************************
		 *	    LIVE RESIZE		*
		 *******************************/

/* On MacOS and Windows the OS runs a modal event loop while the user
 * drags a window border (Cocoa's resize tracking loop, Win32's
 * WM_ENTERSIZEMOVE loop).  Our main loop is blocked inside
 * SDL_WaitEvent() (see ws_dispatch()) for the whole drag, so the
 * SDL_EVENT_WINDOW_RESIZED and SDL_EVENT_WINDOW_EXPOSED events SDL
 * generates from inside that loop are queued but not processed: the
 * window only gets its new content after the user releases the mouse.
 * MacOS meanwhile stretches the last Metal drawable and Windows pads
 * with black.  X11 and Wayland have no modal loop, so there resizing
 * is immediate.
 *
 * SDL_AddEventWatch() callbacks run at SDL_PushEvent() time, i.e., on
 * the main thread from inside the modal loop, which is our only chance
 * to react.  SDL meets us half way: while a live resize is in progress
 * it runs a ~60Hz timer calling SDL_OnWindowLiveResizeUpdate(), which
 * posts SDL_EVENT_WINDOW_EXPOSED for applications that (like us) do not
 * use the SDL_AppIterate() callback API.
 *
 * Note that events handled here are still added to the queue.  We
 * record the timestamp of the last one we processed in the frame so
 * that sdl_live_resize_handled() can drop them when the main loop gets
 * to run again.  Without that, a three second drag ends in a replay of
 * some 200 full repaints.
 */

static int in_live_resize = 0;		/* do not recurse */

static bool
live_resize_event(const SDL_Event *ev)
{ return ( ev->type == SDL_EVENT_WINDOW_RESIZED ||
	   ev->type == SDL_EVENT_WINDOW_EXPOSED );
}


#if defined(__APPLE__) || defined(__WINDOWS__)
static bool SDLCALL
live_resize_watch(void *closure, SDL_Event *ev)
{ (void)closure;

  /* (*) The watch runs at SDL_PushEvent() time, so an SDL call made
   * while we are painting -- SDL_SetWindowSize() from a `frame ->size'
   * that a ->compute or a ->_redraw_area asks for, say -- arrives here
   * with a drawing context open on a window.  Laying out and painting
   * from under that context paints the window a second time inside its
   * own redraw, clipped to what the outer one was given, and a window
   * that the layout resizes has the backing store its open context
   * draws into destroyed by ws_geometry_window().  The event stays in
   * the queue, so the main loop deals with it when the paint is done.
   *
   * (**) More generally, the modal loop runs from ws_dispatch(), which
   * waits for events without holding the xpce lock.  If we hold it,
   * the event comes from an SDL call made by xpce itself.  On Wayland,
   * SDL_SetWindowTitle() makes libdecor commit the decoration, which
   * posts window events.  `frame ->label` is sent from the callbacks
   * of a terminal_image that parses the output of its client: painting
   * then paints the terminal halfway through, e.g., showing the caret
   * where it was before the prompt.
   */

  if ( !live_resize_event(ev) ||
       !SDL_IsMainThread() ||	/* watches may be called from any thread */
       in_live_resize ||
       getRedrawing() ||	/* we are painting; see (*) */
       (XPCE_mt && pceMTOwnsLock()) ) /* xpce is busy; see (**) */
    return true;

  in_live_resize++;
  if ( pceMTTryLock() )		/* blocking would freeze the modal loop */
  { FrameObj fr = wsid_to_frame(ev->window.windowID);
    WsFrame wfr = fr ? fr->ws_ref : NULL;

    if ( wfr && ws_created_frame(fr) )
    { AnswerMark mark;
      DisplayManager dm = TheDisplayManager();
      BoolObj test_queue = dm->test_queue;

      markAnswerStack(mark);
      if ( ev->type == SDL_EVENT_WINDOW_RESIZED )
	sdl_frame_event(ev);	/* update the area and run the tile layout */
      dm->test_queue = OFF;	/* the queue cannot drain in the modal loop */
      RedrawDisplayManager(dm);
      dm->test_queue = test_queue;
      if ( ChangedFrames )
	deleteChain(ChangedFrames, fr);	/* paint it here and now, rather */
      ws_draw_frame(fr);		/* than through WM_PAINT on Windows */
      ws_redraw_changed_frames();	/* other frames, if any */
      rewindAnswerStack(mark, NIL);
      wfr->live_ts = ev->common.timestamp;
    }
    pceMTUnlock();
  }
  in_live_resize--;

  return true;			/* ignored for event watches */
}
#endif


/* Only for the platforms that have a modal loop.  On X11 and Wayland the
 * watch would run from SDL's own event pump in ws_dispatch(), which
 * runs unlocked.  On Wayland that pump delivers the RESIZED and EXPOSED
 * events of a size change from inside SDL's configure handler, before
 * SDL acknowledges the size.  We then painted the frame twice (once per
 * event) and the throttle below never applied.  With a slow repaint
 * the compositor's resize stalls ("not responding").
 */

void
sdl_start_live_resize_watch(void)
{
#if defined(__APPLE__) || defined(__WINDOWS__)
  SDL_AddEventWatch(live_resize_watch, NULL);
#endif
}


/**
 * Did live_resize_watch() already deal with this event?  Called from
 * the normal dispatch loop with the xpce lock held.
 *
 * @return true if the event may be discarded.
 */

bool
sdl_live_resize_handled(const SDL_Event *ev)
{ if ( live_resize_event(ev) )
  { FrameObj fr = wsid_to_frame(ev->window.windowID);
    WsFrame wfr = fr ? fr->ws_ref : NULL;

    if ( wfr && wfr->live_ts && ev->common.timestamp <= wfr->live_ts )
      return true;
  }

  return false;
}


		 /*******************************
		 *	  RESIZE THROTTLE	*
		 *******************************/

/* While the user drags the edge of a window, the window system sends
 * us its new sizes.  X11 sends them without waiting for us, and we
 * see the most recent one after a slow repaint.  A Wayland compositor
 * waits for a frame of the size it gave us before it gives us the next
 * one (SDL acknowledges only the most recent size, at the next frame
 * callback).  If laying out and painting the window takes longer than
 * a frame of the display, every step of the drag thus waits for it,
 * and the window falls behind the pointer.
 *
 * Therefore, if a size arrives sooner after the previous one we applied
 * than twice the time it took to lay out and paint for that one, we
 * leave the frame as it is: SDL sends an exposure along with the size,
 * for which we present the windows as they are (see ws_draw_frame()),
 * which gives the compositor its frame at once.  A timer applies the
 * size the window has by then.  A window that is cheap to repaint is
 * never deferred; an expensive one follows the pointer at about half
 * of our time.
 *
 * Not from live_resize_watch(): on Windows and MacOS the timer event
 * would only be handled after the user releases the window edge.
 */

static void
window_size(FrameObj fr, int *w, int *h)
{ WsFrame wfr = fr->ws_ref;

#if O_HDPX
  SDL_GetWindowSizeInPixels(wfr->ws_window, w, h);
#else
  SDL_GetWindowSize(wfr->ws_window, w, h);
#endif
}

static bool
apply_window_size(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;
  int new_w, new_h;

  if ( !wfr || !wfr->ws_window )
    return true;
  window_size(fr, &new_w, &new_h);

  if ( new_w != valInt(fr->area->w) ||
       new_h != valInt(fr->area->h) )
  { wfr->resized_ns = SDL_GetTicksNS();
    wfr->resize_cost_ns = 0;		/* set by ws_draw_frame() */
    assign(fr->area, w, toInt(new_w));
    assign(fr->area, h, toInt(new_h));

    send(fr, NAME_resize, EAV);
  }

  return true;
}

static Uint32 SDLCALL
resize_timer_callback(void *userdata, SDL_TimerID id, Uint32 interval)
{ SDL_Event ev;				/* runs in SDL's timer thread */

  SDL_zero(ev);
  ev.type       = MY_EVENT_RESIZE;
  ev.user.data1 = userdata;		/* referenced by defer_resize() */
  SDL_PushEvent(&ev);
  return 0;				/* one-shot */
}

static bool
defer_resize(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;

  if ( !wfr || !wfr->resized_ns )
    return false;
  if ( wfr->resize_timer )
    return true;			/* the timer will apply it */

  Uint64 now  = SDL_GetTicksNS();
  Uint64 cost = wfr->resize_cost_ns;
  Uint64 next = wfr->resized_ns + 2*cost;

  if ( cost == 0 || now >= next )	/* not painted yet: nothing to go by */
    return false;

  Uint32 ms = (Uint32)((next-now+999999)/1000000);
  addCodeReference(fr);			/* released by sdl_deferred_resize() */
  if ( !SDL_AddTimer(ms, resize_timer_callback, fr) )
  { delCodeReference(fr);
    return false;
  }
  wfr->resize_timer = true;
  DEBUG(NAME_sdl, Cprintf("%s: deferred resize by %ums\n", pp(fr), ms));

  return true;
}

/**
 * Handle MY_EVENT_RESIZE: apply the size of the window, which is the
 * last one the window system gave us.
 */

void
sdl_deferred_resize(FrameObj fr)
{ if ( !onFlag(fr, F_FREED|F_FREEING) && instanceOfObject(fr, ClassFrame) )
  { WsFrame wfr = fr->ws_ref;

    if ( wfr )
    { wfr->resize_timer = false;
      pceMTLock();
      apply_window_size(fr);
      pceMTUnlock();
    }
  }
  delCodeReference(fr);
}

/**
 * @see https://wiki.libsdl.org/SDL3/SDL_WindowEvent
 */

bool				/* true when processed */
sdl_frame_event(SDL_Event *ev)
{ if ( ev->type == SDL_EVENT_RENDER_TARGETS_RESET ||
       ev->type == SDL_EVENT_RENDER_DEVICE_RESET )
  { ws_reset_textures();
    return true;
  }

  FrameObj fr = wsid_to_frame(ev->window.windowID);

  if ( fr )
  { switch(ev->type)
    { case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
      { Code msg;

	if ( destroyCompleterFrame(fr) ) /* Wayland closes a popup if the */
	  return true;			/* user clicks outside it */

	if ( (msg = checkType(getValueSheet(fr->wm_protocols,
					    NAME_WM_DELETE_WINDOW),
			      TypeCode, fr)) )
	{ return forwardReceiverCode(msg, fr, MainWindow(fr), EAV);
	} else
	{ return send(fr, NAME_destroy, EAV);
	}
      }
      case SDL_EVENT_WINDOW_SHOWN:
	DEBUG(NAME_sdl, Cprintf("Mapped %s\n", pp(fr)));
	WsFrame wfr = fr->ws_ref;
	if ( wfr )
	{ SDL_DisplayID did = SDL_GetDisplayForWindow(wfr->ws_window);
	  DisplayObj dsp = dsp_id_to_display(did);
	  if ( dsp && dsp != fr->display )
	  { DEBUG(NAME_display, Cprintf("Opened %s on %s\n", pp(fr), pp(dsp)));
	    assign(fr, display, dsp);
	  }
	  sync_frame_position(fr, wfr->ws_window);
	}
	return frame_displayed(fr, ON);
      case SDL_EVENT_WINDOW_HIDDEN:
	//return frame_displayed(fr, OFF);
	return true;
      case SDL_EVENT_WINDOW_EXPOSED:
	RedrawDisplayManager(TheDisplayManager());
	if ( ChangedFrames )		/* painted here; do not paint it */
	  deleteChain(ChangedFrames, fr); /* again from ws_dispatch() */
	return ws_draw_frame(fr);
      case SDL_EVENT_WINDOW_MOVED:
	set_frame_position(fr, ev->window.data1, ev->window.data2);
	return true;
      case SDL_EVENT_WINDOW_RESIZED:
	if ( !in_live_resize && defer_resize(fr) )
	  return true;
	return apply_window_size(fr);
      case SDL_EVENT_WINDOW_FOCUS_GAINED:
      { PceWindow sw = ws_grabbing_window();
	status rc;

	ws_menubar_activate_frame(fr);	/* show this frame's native menu */
	if ( sw )
	{ FrameObj fr2 = getFrameWindow(sw, OFF);

	  DEBUG(NAME_keyboard,
		Cprintf("Input focus on %s (grabbing=%s on %s)\n",
			pp(fr), pp(sw), pp(fr2)));

	  if ( fr2 != fr )
	  { WsFrame wfr = fr->ws_ref;
	    SDL_StartTextInput(wfr->ws_window);
	    return true;
	  }
	} else
	{ DEBUG(NAME_keyboard,
		Cprintf("Input focus on %s (not grabbing)\n",
			pp(fr)));
	}
	rc = send(fr, NAME_inputFocus, ON, EAV);
	ws_restore_text_input(fr);
	return rc;
      }
      case SDL_EVENT_WINDOW_FOCUS_LOST:
      { acceleratorCuesFrame(fr, false); /* Alt-Tab: no Alt release */
	focusLostCompleterFrame(fr);	/* before: it releases the grab */
	PceWindow sw = ws_grabbing_window();
	DEBUG(NAME_keyboard, Cprintf("Input focus lost for %s (grabbing=%s)\n",
				     pp(fr), pp(sw)));
	if ( sw && getFrameWindow(sw, OFF) != fr )
	{ WsFrame wfr = fr->ws_ref;
	  SDL_StopTextInput(wfr->ws_window);
	  return true;
	}
	return send(fr, NAME_inputFocus, OFF, EAV);
      }
      case SDL_EVENT_WINDOW_MOUSE_LEAVE:
	ws_pointer_left_frame(fr);
	return true;
      case SDL_EVENT_WINDOW_DISPLAY_CHANGED:
      { DisplayObj new_display = dsp_id_to_display(ev->window.data1);
	DEBUG(NAME_display, Cprintf("%s moved to %s\n",
				    pp(fr), pp(new_display)));
	if ( !new_display )		/* unknown or removed */
	  return true;
	return send(fr, NAME_display, new_display, EAV);
      }
    }
  }

  return false;
}

/**
 * Raise the specified frame above other windows.
 *
 * @param fr Pointer to the FrameObj to raise.
 */
void
ws_raise_frame(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;
  if ( wfr && wfr->ws_window )
  { ASSERT_SDL_MAIN();
    SDL_RaiseWindow(wfr->ws_window);
  }
}

/**
 * Does the window system consider this frame to have the keyboard?
 *
 * `frame <-input_focus' is kept up to date from the FOCUS_GAINED and
 * FOCUS_LOST events, which can be missed: they are not sent when the
 * window that has the focus already had it.  This is the truth to fall
 * back on.
 *
 * @param fr Pointer to the FrameObj to test.
 * @return true if the frame holds the keyboard focus.
 */
bool
ws_frame_has_input_focus(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;

  if ( !SDL_IsMainThread() )	/* only the main thread may ask; taking */
    return false;		/* our own word for it is the safe answer */

  return ( wfr && wfr->ws_window &&
	   SDL_GetKeyboardFocus() == wfr->ws_window );
}

/**
 * Set the cursor  shape for the specified window. In  SDL, the cursor
 * is global for the application, i.e., it is _not_ set for a window.
 *
 * @param sw Pointer to the PceWindow object.
 * @param cursor The CursorObj representing the new cursor shape.
 */
void
ws_frame_cursor(FrameObj fr, CursorObj cursor)
{ if ( ws_busy_cursor() )               /* covers every frame */
    return;

  ws_set_cursor(cursor);		/* the frame may have none */
}

/**
 * Enable/disable the (virtual) keyboard for the window in
 * which gr is displayed.
 */

status
ws_enable_text_input(Graphical gr, BoolObj enable)
{ FrameObj fr = getFrameGraphical(gr);
  if ( fr )
  { WsFrame wfr = fr->ws_ref;

    if ( wfr && wfr->ws_window )
    { ASSERT_SDL_MAIN();
      DEBUG(NAME_keyboard,
	    Cprintf("ws_enable_text_input() %s -> %s: %s\n",
		    pp(gr), pp(fr), pp(enable)));
      wfr->text_input = isOn(enable);	/* what we must restore below */
      if ( isOn(enable) )
	return SDL_StartTextInput(wfr->ws_window);
      else
	return SDL_StopTextInput(wfr->ws_window);
    }
  }

  fail;
}


/**
 * Put the platform text input state back to what xpce last asked for.
 *
 * Called when the frame regains the keyboard.  `frame ->input_focus' is
 * edge triggered: a frame that already believes it has the focus runs
 * neither ->input_focus nor, through it, ws_enable_text_input(), so
 * nothing re-issues SDL_StartTextInput().  FOCUS_LOST above does stop
 * text input while a window of _another_ frame holds a grab, leaving
 * xpce's idea of the focus alone on purpose.  If that grab is gone when
 * the focus returns -- a confirmer, a popup or a completer that closed
 * while we were away -- the frame is left looking focussed, caret and
 * all, while SDL sends no SDL_EVENT_TEXT_INPUT for it: typing printable
 * characters does nothing, and only taking the focus away and back
 * (which does change ->input_focus) revives it.
 *
 * @param fr Pointer to the FrameObj that just gained the focus.
 */
static void
ws_restore_text_input(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;

  if ( wfr && wfr->ws_window )
  { ASSERT_SDL_MAIN();
    if ( wfr->text_input != SDL_TextInputActive(wfr->ws_window) )
    { DEBUG(NAME_keyboard,
	    Cprintf("ws_restore_text_input() %s: %s\n",
		    pp(fr), wfr->text_input ? "on" : "off"));
      if ( wfr->text_input )
	SDL_StartTextInput(wfr->ws_window);
      else
	SDL_StopTextInput(wfr->ws_window);
    }
  }
}

/**
 * Retrieve the bounding box of the specified frame.
 *
 * @param fr Pointer to the FrameObj.
 * @param x Pointer to store the x-coordinate.
 * @param y Pointer to store the y-coordinate.
 * @param w Pointer to store the width.
 * @param h Pointer to store the height.
 * @return SUCCEED on success; otherwise, FAIL.
 */
status
ws_frame_bb(FrameObj fr, int *x, int *y, int *w, int *h)
{ *x = valInt(fr->area->x);
  *y = valInt(fr->area->y);
  *w = valInt(fr->area->w);
  *h = valInt(fr->area->h);

  succeed;
}

/**
 * Set the geometry  of the frame using a  specification string.  This
 * is used by e.g. class `persistent_frame` for restoring the size and
 * position of a frame.  As SDL does not allow restoring the position,
 * most of this  is worthless and overly complicated.  We  keep it for
 * now.   Eventually  we  should   simplify  this  and  modernise  the
 * interface.
 *
 * @param fr Pointer to the FrameObj.
 * @param spec Name object containing the geometry specification.
 * @param dsp Display object representing the target monitor.
 */
#define MIN_VISIBLE 32			/* pixels that must be visible */
#define WIN_NOMOVE 0x1
#define WIN_NOSIZE 0x2

void
ws_x_geometry_frame(FrameObj fr, Name spec, DisplayObj dsp)
{ char *s = strName(spec);
  int x, y, w, h, w0, h0;
  int eh;
  int dw, dh;
  int flags = 0;
  char signx[10], signy[10];
  bool ok = false;
  Int X,Y,W,H;
  int offX=0;			/* window manager frame offset */

  if ( isDefault(dsp) )
  { char *e = strchr(s, '@');
    int n;

    if ( e )
      n = atoi(e+1);
    else
      n = 1;

    if ( !(dsp=getMemberDisplayManager(TheDisplayManager(), toInt(n))) )
      dsp = fr->display;
  }

  Area a = dsp->area;		/* work-area seems unreliable */
  dw = valInt(a->w);
  dh = valInt(a->h);

  if ( !ws_frame_bb(fr, &x, &y, &w0, &h0) )
    return;

  x -= valInt(a->x);			/* relative to display origin */
  y -= valInt(a->y);
  DEBUG(NAME_geometry,
	Cprintf("%s at %d,%d,%d,%d on %s\n",
		pp(fr), x, y, w0, h0, pp(dsp)));

  w = w0;
  h = h0;
  eh = h - valInt(fr->area->h);		/* height of decorations */

  switch(sscanf(s, "%dx%d%[+-]%d%[+-]%d", &w, &h, signx, &x, signy, &y))
  { case 2:
      /*w += ew; h += eh;*/
      flags |= WIN_NOMOVE;
      ok = true;
      break;
    case 6:
      /*w += ew; h += eh;*/
      if ( signx[1] == '-' )
	x = -x;
      if ( signy[1] == '-' )
	y = -y;
      if ( signx[0] == '-' )
	x = dw - x - w - offX;
      if ( signy[0] == '-' )
	y = dh - y - h - eh;		/* why not offY */
      ok = true;
      break;
    default:				/* [<Sign>]X<Sign>Y */
      if ( sscanf(s, "%[+-]%d%[+-]%d", signx, &x, signy, &y) != 4 )
      { signx[0] = '+';
	if ( sscanf(s, "%d%[+-]%d", &x, signy, &y) != 3 )
	  break;
      }

      DEBUG(NAME_frame,
	    Cprintf("signx = %s, x = %d, signy = %s,"
		    "y = %d, w0 = %d, h0 = %d\n",
		    signx, x, signy, y, w0, h0));

      flags |= WIN_NOSIZE;
      if ( signx[1] == '-' )
	x = -x;
      if ( signy[1] == '-' )
	y = -y;
      if ( signx[0] == '-' )
	x = dw - x - w0 - offX;
      if ( signy[0] == '-' )
	y = dh - y - h0 - eh;
      ok = true;
      break;
  }

  if ( ok )
  { if ( y < 1 )			/* above the screen */
      y = 1;
    else if ( y > dh-MIN_VISIBLE )	/* below the screen */
      y = dh - MIN_VISIBLE;
    if ( x < 1 )			/* left of the screen */
      x = 1;
    else if ( x > dw-MIN_VISIBLE )	/* right of the screen */
      x = dw - MIN_VISIBLE;
  }

  X = Y = W = H = (Int)DEFAULT;
  if ( !(flags & WIN_NOMOVE) )
  { X = toInt(x);
    Y = toInt(y);
    assign(fr, placed, ON);
  }
  if ( !(flags & WIN_NOSIZE) )
  { W = toInt(w);
    H = toInt(h);
  }

  send(fr, NAME_set, X, Y, W, H, dsp, EAV);
}

/**
 * Set the geometry of the frame using explicit coordinates and dimensions.
 *
 * @param fr Pointer to the FrameObj.
 * @param x X-coordinate position.
 * @param y Y-coordinate position.
 * @param w Width of the frame.
 * @param h Height of the frame.
 * @param dsp Display object representing the target monitor.
 */
status
ws_geometry_frame(FrameObj fr, Int x, Int y, Int w, Int h, DisplayObj dsp)
{ WsFrame wsf = fr->ws_ref;

  if ( wsf )
  { if ( notDefault(w) || notDefault(h) )
    { int iw = isDefault(w) ? valInt(fr->area->w) : valInt(w);
      int ih = isDefault(h) ? valInt(fr->area->h) : valInt(h);

#if O_HDPX
      float scale = ws_pixel_density_display(fr);
      iw = iw/scale; ih = ih/scale;
#endif
      constrain_to_display(notDefault(dsp) ? dsp : fr->display, &iw, &ih);
      DEBUG(NAME_set,
	    Cprintf("SDL_SetWindowSize(%s, %d, %d)\n",
		    pp(fr), iw, ih));
      ASSERT_SDL_MAIN();
      if ( !SDL_SetWindowSize(wsf->ws_window, iw, ih) )
	Cprintf("Could not set size of %s: %s\n",
		pp(fr), SDL_GetError());
    }

    if ( notDefault(x) || notDefault(y) )
    { int ix = isDefault(x) ? valInt(fr->area->x) : valInt(x);
      int iy = isDefault(y) ? valInt(fr->area->y) : valInt(y);

      if ( notDefault(dsp) )
      { ix += valInt(dsp->area->x);
	iy += valInt(dsp->area->y);
      }
#ifdef __APPLE__
      SDL_Window *parent;
      if ( fr->kind == NAME_popup && (parent=sdl_parent_window(fr, NULL)) )
      { int iw = isDefault(w) ? valInt(fr->area->w) : valInt(w);
	int ih = isDefault(h) ? valInt(fr->area->h) : valInt(h);
	constrain_popup(parent, &ix, &iy, iw, ih);
      }
#endif

#if O_HDPX
      float scale = ws_pixel_density_display(fr);
      ix = ix/scale; iy = iy/scale;
#endif
      DEBUG(NAME_set,
	    Cprintf("SDL_SetWindowPosition(%s, %d, %d)\n",
		    pp(fr), ix, iy));
      ASSERT_SDL_MAIN();
      if ( !SDL_SetWindowPosition(wsf->ws_window, ix, iy) )
      { DEBUG(NAME_set,
	      Cprintf("Could not set position of %s: %s\n",
		      pp(fr), SDL_GetError()));
      }
    }
  }

  succeed;
}

/**
 * Set a busy cursor for the specified frame.
 *
 * @param fr Pointer to the FrameObj.
 * @param c Pointer to the CursorObj representing the busy cursor.
 */
void
ws_busy_cursor_frame(FrameObj fr, CursorObj c)
{ if ( isDefault(c) )
    c = getClassVariableValueObject(fr, NAME_busyCursor);

  ws_set_busy_cursor(c);
}

/**
 * Set the status of the specified frame.
 *
 * @param fr Pointer to the FrameObj.
 * @param Status of the frame.  One of `unmapped`, `hidden`,
 * `iconic`, `window` or `full_screen`
 */
void
ws_status_frame(FrameObj fr, Name status)
{ if ( status == NAME_unmapped ||
       status == NAME_hidden )
  { ws_uncreate_frame(fr);
  } else if ( status == NAME_window || status == NAME_fullScreen )
  { if ( ws_created_frame(fr) )
    { WsFrame wfr = fr->ws_ref;
      ASSERT_SDL_MAIN();
      SDL_SetWindowFullscreen(wfr->ws_window, status == NAME_fullScreen);
    } else
    { assign(fr, status, status);
      ws_create_frame(fr);
    }
  }
}

/**
 * Set the label for the specified frame.
 *
 * @param fr Pointer to the FrameObj.
 */
void
ws_set_label_frame(FrameObj fr)
{ WsFrame wfr = fr->ws_ref;
  if ( wfr && wfr->ws_window )
  { ASSERT_SDL_MAIN();
    SDL_SetWindowTitle(wfr->ws_window, nameToUTF8(fr->label));
  }
}

/**
 * Recursively composite a window's cairo backing onto a target cairo context.
 * Mirrors the layout logic of ws_draw_window(), handling WindowDecorator and
 * subwindows.
 *
 * @param cr    Target cairo context (frame-size surface).
 * @param sw    The window to composite.
 * @param ox    Accumulated x offset in logical coords (from parent).
 * @param oy    Accumulated y offset in logical coords (from parent).
 * @param scale Pixel density multiplier.
 */
static void
composite_window_to_cairo(cairo_t *cr, PceWindow sw,
			   float ox, float oy, float scale, double opacity)
{ WsWindow wsw = sw->ws_ref;
  if ( !wsw || !wsw->backing )
    return;
  if ( valInt(sw->area->w) <= 0 ||	/* nothing to show: see */
       valInt(sw->area->h) <= 0 )	/* ws_draw_window() */
    return;

  float wx = (ox + valInt(sw->area->x)) * scale;
  float wy = (oy + valInt(sw->area->y)) * scale;
  if ( instanceOfObject(sw, ClassSdlWindow) )
    sdl_cairo_layers(cr, (SdlWindow)sw, wx, wy, scale, opacity);
  cairo_surface_flush(wsw->backing);
  cairo_set_source_surface(cr, wsw->backing, wx, wy);
  cairo_paint_with_alpha(cr, opacity);

  if ( instanceOfObject(sw, ClassWindowDecorator) )
  { WindowDecorator dw = (WindowDecorator)sw;
    composite_window_to_cairo(cr, dw->window,
			      ox + valNum(sw->area->x),
			      oy + valNum(sw->area->y),
			      scale, opacity);
  }
  if ( notNil(sw->subwindows) && !emptyChain(sw->subwindows) )
  { Cell cell;
    for_cell(cell, sw->subwindows)
    { PceWindow sub = cell->value;
      float sx, sy;

      if ( !subwindow_offset(sw, sub, &sx, &sy) )
	continue;
      composite_window_to_cairo(cr, sub,
				ox + valNum(sw->area->x) + sx,
				oy + valNum(sw->area->y) + sy,
				scale, opacity*window_group_opacity(sub));
    }
  }
}


/**
 * A cairo surface of `pw' x `ph' device pixels to composite an image
 * of a frame or of a window onto, filled with `background'.  The two
 * <-image methods differ only in what they put on it and how big it
 * is; pixel_image_start() and pixel_image_finish() are the rest.
 *
 * @return The context to draw on, or NULL if the surface could not be
 *         created.  `surf' is set to the surface it draws on, which
 *         pixel_image_finish() hands to the Image.
 */
static cairo_t *
pixel_image_start(cairo_surface_t **surf, int pw, int ph, Any background)
{ cairo_surface_t *s = cairo_image_surface_create(CAIRO_FORMAT_ARGB32, pw, ph);

  if ( !s )
    return NULL;

  d_init_surface(s, background);
  cairo_t *cr = cairo_create(s);
  if ( !cr )
  { cairo_surface_destroy(s);
    return NULL;
  }

  *surf = s;
  return cr;
}

/**
 * Wrap the surface drawn by pixel_image_start() in an xpce Image,
 * which takes it over.  Destroys the context either way.
 *
 * @return The Image, or NULL if it could not be created.
 */
static Image
pixel_image_finish(cairo_surface_t *surf, cairo_t *cr, int pw, int ph)
{ cairo_destroy(cr);

  Image image = newObject(ClassImage, NIL, EAV);
  if ( !image )
  { cairo_surface_destroy(surf);
    return NULL;
  }
  assign(image, kind,    NAME_pixmap);
  assign(image->size, w, toInt(pw));
  assign(image->size, h, toInt(ph));
  image->ws_ref = surf;

  return image;
}

/**
 * Retrieve the image representation of the specified frame.
 * Composites all window backing cairo surfaces onto a new frame-size
 * cairo surface and wraps it in an xpce Image object.
 *
 * @param fr Pointer to the FrameObj.
 * @return Pointer to the Image object representing the frame, or NULL on failure.
 */
Image
ws_image_of_frame(FrameObj fr)
{ if ( !ws_created_frame(fr) )
    return NULL;

  WsFrame wfr   = fr->ws_ref;
  float   scale = SDL_GetWindowPixelDensity(wfr->ws_window);
  int     fw    = (int)(valInt(fr->area->w) * scale);
  int     fh    = (int)(valInt(fr->area->h) * scale);

  cairo_surface_t *surf;
  cairo_t *cr = pixel_image_start(&surf, fw, fh, borderColourFrame(fr));
  if ( !cr )
    return NULL;

  int ix, iy, iw, ih;			/* the gaps inside the border */
  if ( innerAreaFrame(fr, &ix, &iy, &iw, &ih) )
  { SDL_Color c = pceColour2SDL_Color(gapColourFrame(fr));

    cairo_set_source_rgba(cr, c.r/255.0, c.g/255.0, c.b/255.0, c.a/255.0);
    cairo_rectangle(cr, ix*scale, iy*scale, iw*scale, ih*scale);
    cairo_fill(cr);
  }

  Cell cell;
  for_cell(cell, fr->members)
  { PceWindow member = cell->value;

    composite_window_to_cairo(cr, member, 0.0f, 0.0f, scale,
			      window_group_opacity(member));
  }

  return pixel_image_finish(surf, cr, fw, fh);
}

/**
 * Retrieve the image representation of the specified window: the same
 * pixels <-image of its frame holds for it, on a surface of the
 * window's own size and with the window at its origin.  A window
 * decorator and any subwindows come along, as they do for the frame.
 *
 * @param sw Pointer to the PceWindow.
 * @return Pointer to the Image object representing the window, or NULL
 *         on failure.
 */
Image
ws_image_of_window(PceWindow sw)
{ FrameObj fr;

  if ( !ws_created_window(sw) ||
       !(fr=getFrameWindow(sw, OFF)) ||
       !ws_created_frame(fr) )
    return NULL;

  WsFrame wfr   = fr->ws_ref;
  float   scale = SDL_GetWindowPixelDensity(wfr->ws_window);
  int     ww    = (int)(valInt(sw->area->w) * scale);
  int     wh    = (int)(valInt(sw->area->h) * scale);

  cairo_surface_t *surf;
  cairo_t *cr = pixel_image_start(&surf, ww, wh, sw->background);
  if ( !cr )
    return NULL;

  /* composite_window_to_cairo() places the window at its position in
   * the frame; the offset below takes that back out, so the window
   * lands on the origin of a surface of its own size.
   */
  composite_window_to_cairo(cr, sw,			/* an image of a window */
			    -(float)valInt(sw->area->x),	/* is not faded */
			    -(float)valInt(sw->area->y),
			    scale, 1.0);

  return pixel_image_finish(surf, cr, ww, wh);
}
