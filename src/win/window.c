/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org/packages/xpce/
    Copyright (c)  1985-2026, University of Amsterdam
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

#include <h/kernel.h>
#include <h/dialog.h>
#include <h/text.h>
#include <h/unix.h>
#include <win/window.h>
#include <evt/event.h>
#include <evt/popupgesture.h>
#include <gra/device.h>
#include <gra/graphical.h>
#include <gra/scrollbar.h>
#include <gra/visual.h>
#include <men/dialogitem.h>
#include <men/textitem.h>
#include <txt/i18n.h>
#include <txt/terminal.h>
#include <unx/file.h>
#include <win/decorate.h>
#include <win/display.h>
#include <win/displaymgr.h>
#include <win/frame.h>
#include <win/tile.h>
#include <stdbool.h>
#include <math.h>

static void unlink_changes_data_window(PceWindow sw);
static status RedrawAreaWindow(PceWindow sw, IArea a, int clear);
static status	uncreateWindow(PceWindow sw);
static status   tileWindow(PceWindow sw, TileObj t);
static status   updateScrollbarValuesWindow(PceWindow sw);
static status   UpdateScrollbarValuesWindow(PceWindow sw);
static status	visible_window(PceWindow sw, IArea a);
extern void	unlink_changes_data_window(PceWindow sw);


status
initialiseWindow(PceWindow sw, Name label, Size size, DisplayObj display)
{ initialiseDevice((Device) sw);

  assign(sw, scale,                toNum(1.0));
  assign(sw, scroll_offset,	   newObject(ClassPoint, EAV));
  assign(sw, fixed_graphicals,	   newObject(ClassChain, EAV));
  assign(sw, input_focus,	   OFF);
  assign(sw, has_pointer,	   OFF);
  assign(sw, sensitive,		   ON);
  assign(sw, bounding_box,	   newObject(ClassArea, EAV));
  obtainClassVariablesObject(sw);

  if ( isDefault(size) )
    TRY( size = getClassVariableValueObject(sw, NAME_size) );
  setArea(sw->area, ZERO, ZERO, size->w, size->h);

  sw->changes_data = NULL;
  sw->ws_ref = NULL;

  if ( notDefault(label) || notDefault(display) )
  { FrameObj fr = newObject(ClassFrame, label, DEFAULT, display, EAV);

    if ( !fr )				/* no display; ClassFrame said so */
      fail;
    frameWindow(sw, fr);
  }

  succeed;
}


static PceWindow
getConvertWindow(Class class, Graphical gr)
{ answer(getWindowGraphical(gr));
}

		 /*******************************
		 *	     SAVE-LOAD		*
		 *******************************/

static status
storeWindow(PceWindow sw, FileObj file)
{ return storeSlotsObject(sw, file);
}


static status
loadWindow(PceWindow sw, IOSTREAM *fd, ClassDef def)
{ TRY(loadSlotsObject(sw, fd, def));

  sw->ws_ref = NULL;
  if ( isNil(sw->has_pointer) )
    assign(sw, has_pointer, OFF);

  succeed;
}

		/********************************
		*    WINDOW-SYSTEM INTERFACE	*
		********************************/

status
createdWindow(PceWindow sw)
{ return ws_created_window(sw);
}


static status
uncreateWindow(PceWindow sw)
{ DEBUG(NAME_window, Cprintf("uncreateWindow(%s)\n", pp(sw)));

  deleteChain(ChangedWindows, sw);

  if ( ws_created_window(sw) )
  { ws_uncreate_window(sw);
    PceWindow parent;
    if ( notNil((parent=sw->parent)) && notNil(parent->subwindows) )
    { DEBUG(NAME_window,
	    Cprintf("Delete subwindow %s of %s\n", pp(sw), pp(parent)));
      deleteChain(parent->subwindows, sw);
      assign(sw, parent, NIL);
    }
  }

  succeed;
}


status
grabPointerWindow(PceWindow sw, BoolObj val)
{ DEBUG(NAME_focus,
	Cprintf("FOCUS: grabPointerWindow(%s, %s)\n", pp(sw), pp(val)));

  ws_grab_pointer_window(sw, val);

  succeed;
}


		/********************************
		*          DESTRUCTION		*
		********************************/

static status
freeWindow(PceWindow sw)
{ if ( notNil(sw->frame) )
    return send(sw->frame, NAME_free, EAV);
  else if ( notNil(sw->decoration) )
    return send(sw->decoration, NAME_free, EAV);
  else
    return freeObject(sw);
}


static status
destroyWindow(PceWindow sw)
{ if ( notNil(sw->frame) )
    return destroyVisual((VisualObj) sw->frame);
  else if ( notNil(sw->decoration) )
    return destroyVisual((VisualObj) sw->decoration);
  else
    return destroyVisual((VisualObj) sw);
}


status
unlinkWindow(PceWindow sw)
{ assign(sw, displayed, OFF);		/* avoid updates */
  unlinkedWindowEvent(sw);
  uncreateWindow(sw);
  unlink_changes_data_window(sw);

					/* A graphical of mine may not be */
					/* left pointing at me after I am */
					/* gone.  unlinkDevice() below does */
					/* this for the scrolling layer. */
  if ( notNil(sw->fixed_graphicals) )
  { Graphical gr;

    for_chain(sw->fixed_graphicals, gr, DeviceGraphical(gr, NIL));
  }

  unlinkDevice((Device) sw);

  if ( notNil(sw->frame) )
  { deleteChain(sw->frame->members, sw);
    assign(sw, frame, NIL);
  }

  succeed;
}

		/********************************
		*           OPEN/CREATE		*
		********************************/

static status
openWindow(PceWindow sw, Point pos, DisplayObj dsp)
{ return ( send(sw, NAME_create, EAV) &&
	   send(getFrameWindow(sw, DEFAULT), NAME_open,
		pos, EAV) );
}


static status
openCenteredWindow(PceWindow sw, Point pos, DisplayObj dsp, BoolObj grab)
{ if ( send(sw, NAME_create, EAV) &&
       send(getFrameWindow(sw, DEFAULT), NAME_openCentered,
	    pos, dsp, grab, EAV) )
    succeed;

  fail;
}


static Any
getConfirmWindow(PceWindow sw, Any pos, BoolObj grab)
{ TRY( send(sw, NAME_create, EAV) );

  answer(getConfirmFrame(getFrameWindow(sw, DEFAULT), pos, grab));
}


static Any
getConfirmCenteredWindow(PceWindow sw, Any pos, DisplayObj dsp, BoolObj grab)
{ TRY( send(sw, NAME_create, EAV) );

  answer(getConfirmCenteredFrame(getFrameWindow(sw, DEFAULT),
				 pos, grab, dsp));
}


static status
createWindow(PceWindow sw, PceWindow parent)
{ if ( createdWindow(sw) )		/* already done */
    succeed;

  DEBUG(NAME_window, Cprintf("createWindow(%s, %s)\n", pp(sw), pp(parent)));

  if ( isDefault(parent) )		/* do my manager first */
  { if ( notNil(sw->decoration) )
    { if ( !createdWindow(sw->decoration) )
	return send(sw->decoration, NAME_create, EAV);
      succeed;
    } else
    { if ( isNil(sw->frame) )
	TRY(frameWindow(sw, DEFAULT));	/* fails if there is no display */
      if ( !createdFrame(sw->frame) )
	return send(sw->frame, NAME_create, EAV);
    }
  } else
  { if ( !createdWindow(parent) )
      send(parent, NAME_create, EAV);
  }

					/* fix the default colours */
  if ( notDefault(parent) )
  { if ( isDefault(sw->colour) )
      assign(sw, colour, parent->colour);
    if ( isDefault(sw->background) )
      assign(sw, background, parent->background);
    if ( !instanceOfObject(parent, ClassWindowDecorator) )
    { DEBUG(NAME_window,
	    Cprintf("Make %s a subwindow of %s\n", pp(sw), pp(parent)));
      if ( isNil(parent->subwindows) )
	assign(parent, subwindows, newObject(ClassChain, sw, EAV));
      else
	addChain(parent->subwindows, sw);
      assign(sw, parent, parent);
    }
  } else
  { DisplayObj d;

    if ( notNil(sw->frame) )
      d = sw->frame->display;
    else
      d = CurrentDisplay(sw);

    if ( !d )				/* the window system has none */
      return errorPce(sw, NAME_noDisplay);

    if ( isDefault(sw->colour) )
      assign(sw, colour, d->foreground);
    if ( isDefault(sw->background) )
      assign(sw, background, d->background);
  }

  ws_create_window(sw, parent);
  qadSendv(sw, NAME_resize, 0, NULL);

  changed_window(sw, 0, 0, valInt(sw->area->w), valInt(sw->area->h), true);
  addChain(ChangedWindows, sw);		/* force initial update */

  succeed;
}


static status
ComputeDesiredSizeWindow(PceWindow sw)
{ succeed;
}


		 /*******************************
		 *	   DECORATIONS		*
		 *******************************/

static status
decorateWindow(PceWindow sw, Name how, Int lb, Int tb, Int rb, Int bb,
	       PceWindow dw)
{ if ( isDefault(how)) how= NAME_grow;
  if ( isDefault(lb) ) lb = ZERO;
  if ( isDefault(rb) ) rb = ZERO;
  if ( isDefault(tb) ) tb = ZERO;
  if ( isDefault(bb) ) bb = ZERO;
  if ( isDefault(dw) ) dw = newObject(ClassWindow, EAV);

  if ( isDefault(dw->colour) )     assign(dw, colour, sw->colour);
  if ( isDefault(dw->background) ) assign(dw, background, sw->background);

  assign(dw, tile, sw->tile);
  if ( instanceOfObject(dw->tile, ClassTile) )
    assign(dw->tile, object, dw);
  assign(sw, tile, NIL);

  if ( notNil(sw->frame) )
  { replaceChain(sw->frame->members, sw, dw);
    assign(dw, frame, sw->frame);
    assign(sw, frame, NIL);
  } else if ( notNil(sw->device) )
  { replaceChain(sw->device->graphicals, sw, dw);
    assign(dw, device, sw->device);
    assign(sw, device, NIL);
  }
  assign(dw, displayed, sw->displayed);

  if ( how == NAME_grow )
  { send(dw, NAME_set,
	 sub(sw->area->x, lb),
	 sub(sw->area->y, tb),
	 add(sw->area->w, add(lb, rb)),
	 add(sw->area->h, add(tb, bb)), EAV);
    send(sw, NAME_set, lb, tb, EAV);
  } else
  { send(sw, NAME_set,
	 lb, tb,
	 sub(sw->area->w, add(lb, rb)),
	 sub(sw->area->h, add(tb, bb)), EAV);
  }

  DeviceGraphical(sw, (Device) dw);
  assign(sw, decoration, dw);

  succeed;
}


/* ->window_label: a client of this window -- a terminal running a
   program that sets the window title, say -- asked for a title.  Where
   a title belongs depends on where the window is shown, so this is the
   default rather than the rule: a decorator that already carries a
   label shows it, and a window without one is titled by its frame.  A
   window that is displayed somewhere with a place of its own for a
   title, such as a tab, overrules this.

   Not `->label': that is delegated to the <-decoration, which wraps the
   window in a window_decorator to put a label on it.
*/

static status
windowLabelWindow(PceWindow sw, CharArray label)
{ FrameObj fr;

  if ( notNil(sw->decoration) &&
       notNil(((WindowDecorator)sw->decoration)->label_text) )
    return send(sw->decoration, NAME_label, label, EAV);

  if ( (fr=getFrameWindow(sw, OFF)) )
    return send(fr, NAME_label, label, EAV);

  fail;
}


		/********************************
		*        GRAPHICAL ROLE		*
		********************************/

status
updatePositionWindow(PceWindow sw)
{ PceWindow parent = getWindowGraphical((Graphical) sw->device);

  if ( parent && createdWindow(parent) &&
       parent->displayed == ON &&
       getIsDisplayedGraphical((Graphical)sw, (Device)parent) == ON )
  { int ox, oy, x, y, w, h;
    int pen = valInt(sw->pen);

    offsetDeviceGraphical(sw, &x, &y);
    DEBUG(NAME_offset, Cprintf("x = %d, y = %d\n", x, y));
    offset_window(parent, &ox, &oy);
    DEBUG(NAME_offset, Cprintf("ox = %d, oy = %d\n", ox, oy));
    x += valInt(sw->area->x) + ox;
    y += valInt(sw->area->y) + oy;
    w  = valInt(sw->area->w);
    h  = valInt(sw->area->h);

    if ( !createdWindow(sw) )
      TRY(send(sw, NAME_create, parent, EAV));

    ws_geometry_window(sw, x, y, w, h, pen);
    UpdateScrollbarValuesWindow(sw);
  } else
  { uncreateWindow(sw);
    assign(sw, displayed, ON);
  }

  succeed;
}


static void
updatePositionSubWindowsDevice(Device dev)
{ Cell cell;

  for_cell(cell, dev->graphicals)
  { if ( instanceOfObject(cell->value, ClassWindow) )
      updatePositionWindow(cell->value);
    else if ( instanceOfObject(cell->value, ClassDevice) )
      updatePositionSubWindowsDevice(cell->value);
  }
}


/* The <-parent that createWindow() records for a window created inside
   `parent': a window_decorator paints the window it holds itself, so a
   window inside one is not a subwindow and carries no <-parent.
*/

static PceWindow
subwindow_parent(PceWindow parent)
{ if ( parent && !instanceOfObject(parent, ClassWindowDecorator) )
    return parent;

  return NULL;
}


static status
reparentWindow(PceWindow sw)
{ PceWindow parent = getWindowGraphical((Graphical) sw->device);

  if ( !parent )
  { uncreateWindow(sw);
  } else if ( createdWindow(sw) )
  { PceWindow was = isNil(sw->parent) ? NULL : sw->parent;

    /* Moved to a window other than the one it was created inside, which
       is what ->decorate does when it wraps a window that is already a
       subwindow of another one.  Uncreate it, so that it leaves the
       <-subwindows of the old parent and is created again under the new
       one.  Left alone, it stays in a chain that says it is painted at
       an offset in a window its <-device chain no longer leads to.
    */
    if ( subwindow_parent(parent) != was )
      uncreateWindow(sw);
  }

  succeed;
}


static status
deviceWindow(PceWindow sw, Device dev)
{ if ( notNil(dev) )
  { if ( notNil(sw->frame) )
      send(sw->frame, NAME_delete, sw, EAV);

    if ( notNil(sw->decoration) && dev != (Device) sw->decoration )
      return DeviceGraphical(sw->decoration, dev);
  }

  return deviceGraphical(sw, dev);
}


static status
displayedWindow(PceWindow sw, BoolObj val)
{ displayedGraphical(sw, val);

  if ( notNil(sw->decoration) )
    displayedWindow(sw->decoration, val);

  if ( val == ON )
  { changed_window(sw,
		   0, 0,
		   valInt(sw->area->w), valInt(sw->area->h), true);
    addChain(ChangedWindows, sw);
  }

  succeed;
}


static status
scaleWindow(PceWindow sw, Int scale)
{ if ( sw->scale != scale )
  { assign(sw, scale, scale);
    Cprintf("Rescaling to %s\n", pp(scale));
  }

  succeed;
}

status
resizeWindow(PceWindow sw)
{ if ( notNil(sw->resize_message) )
    forwardReceiverCode(sw->resize_message, sw, sw,
			getSizeArea(sw->area), EAV);

  succeed;
}


static status
resizeMessageWindow(PceWindow sw, Code msg)
{ assign(sw, resize_message, msg);

  if ( createdWindow(sw) )
    qadSendv(sw, NAME_resize, 0, NULL);

  succeed;
}


		/********************************
		*           COMPUTING		*
		********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
offset_window(sw,  x, y) computes the offset  of the coordinate system
of the  window  as a device,  relative   to the  native  window's coordinate
system.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
offset_window(PceWindow sw, int *x, int *y)
{ *x  = valInt(sw->scroll_offset->x);
  *y  = valInt(sw->scroll_offset->y);
}


void
compute_window(PceWindow sw, int *x, int *y, int *w, int *h)
{ *x  = 0;
  *y  = 0;
  *w  = valInt(sw->area->w);
  *h  = valInt(sw->area->h);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
frame_offset_window(window|frame, frame *, int *x, int *y)
    Determine the frame of the object and the relative position in this
    frame.  Used for computing event-offsets.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

status
frame_offset_window(Any obj, FrameObj *fr, int *X, int *Y)
{ if ( instanceOfObject(obj, ClassFrame) )
  { *fr = obj;
    *X = 0; *Y = 0;
    succeed;
  } else
  { int x = 0, y = 0;
    PceWindow w = obj;

    while(isNil(w->frame))
    { if ( notNil(w->device) )
      { PceWindow w2 = DEFAULT;
	Int ox, oy;

	get_absolute_xy_graphical((Graphical)w, (Device *)&w2, &ox, &oy);
	if ( instanceOfObject(w2, ClassWindow) )
	{ int ox2, oy2;

	  offset_window(w2, &ox2, &oy2);
	  x += valInt(ox) + ox2;
	  y += valInt(oy) + oy2;

	  w = w2;
	  continue;
	}
      }

      fail;
    }

    x += valInt(w->area->x);
    y += valInt(w->area->y);

    *fr = w->frame, *X = x, *Y = y;
    DEBUG(NAME_position,
	  Cprintf("frame_offset_window(%s) --> fr = %s, offset = %d,%d\n",
		  pp(obj), pp(*fr), x, y));

    succeed;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Determine the offset between a window and an arbitrary other window or
frame.  Used for event-position computations.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
offset_windows(PceWindow w1, Any w2, int *X, int *Y)
{ FrameObj fr1, fr2;
  int ox1, oy1, ox2, oy2;

  if ( w1 == w2 || nonObject(w1) || nonObject(w2) )
  { *X = *Y = 0;
  } else if ( frame_offset_window(w1, &fr1, &ox1, &oy1) &&
	      frame_offset_window(w2, &fr2, &ox2, &oy2) )
  { if ( fr1 == fr2 )
    { *X = ox1 - ox2;
      *Y = oy1 - oy2;
    } else
    { Area a1 = fr1->area;
      Area a2 = fr2->area;

      *X = (ox1 + valInt(a1->x)) - (ox2 + valInt(a2->x));
      *Y = (oy1 + valInt(a1->y)) - (oy2 + valInt(a2->y));
    }
  } else		/* not (or no longer) in a frame, e.g., during teardown */
  { DEBUG(NAME_window,
	  Cprintf("offset_windows(%s, %s): no frame\n", pp(w1), pp(w2)));
    *X = *Y = 0;
  }
}


		/********************************
		*        EVENT HANDLING		*
		********************************/

int
is_service_window(Any from)
{ Application app;

  if ( instanceOfObject(from, ClassGraphical) )
  { app = getApplicationGraphical(from);
  } else if ( instanceOfObject(from, ClassFrame) )
  { FrameObj fr = from;
    app = fr->application;
  } else
    app = NIL;

  DEBUG(NAME_service, Cprintf("Event on %s app=%s\n", pp(from), pp(app)));

  return (app && notNil(app) &&
	  app->kind == NAME_service ? PCE_EXEC_SERVICE
				    : PCE_EXEC_USER);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Support for `display->inspect_handler'.  The naming of this is a bit old
fashioned.  Checks whether there is a handler   in the chain that may be
capable of handling the event before doing anything.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static status
inspectWindow(PceWindow sw, EventObj ev)
{ DisplayObj d = getDisplayGraphical((Graphical)sw);

  if ( d )
  { Cell cell;

    for_cell(cell, d->inspect_handlers)
    { Handler h = cell->value;

      if ( isAEvent(ev, h->event) )
      { Graphical gr;

	if ( (gr = completerInspectTarget(sw, ev)) )
	  return isNil(gr) ? FAIL : inspectDisplay(d, gr, ev);

	return inspectDevice((Device) sw, ev);
      }
    }
  }

  DEBUG(NAME_inspect, Cprintf("inspectWindow(%s, %s) failed\n",
			      pp(sw), pp(ev->id)));

  fail;
}


static status eventFixedWindow(PceWindow sw, EventObj ev);

/* Is ev on a menu bar of sw?  Descends into the devices of the window
 * along the topmost graphical under the pointer.
 */

static bool
eventOnMenuBarWindow(PceWindow sw, EventObj ev)
{ Device dev = (Device)sw;

  for(;;)
  { Graphical hit = NULL;
    Int x, y;
    Cell cell;

    get_xy_event(ev, dev, OFF, &x, &y);
    for_cell(cell, dev->graphicals)	/* last is on top */
    { Graphical gr = cell->value;

      if ( gr->displayed == ON && inEventAreaGraphical(gr, x, y) )
	hit = gr;
    }

    if ( !hit )
      return false;
    if ( instanceOfObject(hit, ClassMenuBar) )
      return true;
    if ( !instanceOfObject(hit, ClassDevice) ||
	 instanceOfObject(hit, ClassWindow) )
      return false;
    dev = (Device)hit;
  }
}

status
postEventWindow(PceWindow sw, EventObj ev)
{ int rval = FAIL;
  EventObj old_event;

  if ( sw->current_event == ev )
    fail;				/* I don't want loops */

  old_event = sw->current_event;
  addCodeReference(old_event);
  assign(sw, current_event, ev);

  FrameObj fr = getFrameWindow(sw, DEFAULT);

  if ( isAEvent(ev, NAME_areaEnter) )
  { if ( fr && notNil(fr) &&
	 focusFollowsMouseFrame(fr) &&
	 !getHyperedObject(fr, NAME_keyboardFocus, DEFAULT) )
      send(fr, NAME_inputWindow, sw, EAV);
    send(sw, NAME_hasPointer, ON, EAV);
  } else if ( isAEvent(ev, NAME_areaExit) )
    send(sw, NAME_hasPointer, OFF, EAV);

  if ( inspectWindow(sw, ev) )
    goto out;

/* A click makes this window the keyboard focus of the frame.  If the
 * focus follows the mouse, the window under the pointer already has the
 * input focus and we must not turn that into an explicit focus, as that
 * stops the focus from following the pointer.  A window that does not
 * want the keyboard does not take it from a window that has it.  A
 * frame may still want to know about the click, e.g., to make the pane
 * that holds the window the one the user works in: if it defines
 * ->window_clicked, it is told.
 *
 * A click on a menu bar leaves the focus where it is: the menu works
 * on the window the user was working in.  While open, the menu bar
 * grabs the keyboard (see frame_keyboard_event()), and when it closes,
 * including after closing a dialog opened from it, the keys go back to
 * that window.
 */

  if ( isDownEvent(ev) && fr && notNil(fr) &&
       (sw->input_focus == OFF || !focusFollowsMouseFrame(fr)) &&
       !eventOnMenuBarWindow(sw, ev) )
  { if ( send(sw, NAME_WantsKeyboardFocus, EAV) ||
	 !getHyperedObject(fr, NAME_keyboardFocus, DEFAULT) )
      send(fr, NAME_keyboardFocus, sw, EAV);
    else if ( hasSendMethodObject(fr, NAME_windowClicked) )
      send(fr, NAME_windowClicked, sw, EAV);
  }

  /* The release of a key goes where its key-down went: to the keyboard
   * focus.  It is not a keyboard event, so nothing that handles keys
   * sees it unless it asks for key_up.
   */
  if ( ev->id == NAME_keyUp )
  { PceWindow iw;

    if ( fr && notNil(fr) &&
	 (iw = getKeyboardFocusFrame(fr)) &&
	 iw != sw )
    { rval = eventFrame(fr, ev);
      goto out;
    }
    if ( notNil(sw->keyboard_focus) )
    { rval = postEvent(ev, sw->keyboard_focus, DEFAULT);
      goto out;
    }
  }

  if ( isAEvent(ev, NAME_keyboard) )
  { PceWindow iw;
    FrameObj fr = getFrameWindow(sw, DEFAULT);

    if ( notNil(sw->focus) &&		/* a combo box takes the keyboard */
	 completerShownDialogItem(sw->focus) )
    { rval = postEvent(ev, sw->focus, DEFAULT);
      goto out;
    }

    /* A stay-up popup of a menu_bar or popup_gesture holds the focus
     * and grabs the pointer.  It is operated with the cursor keys,
     * Return and Escape, so the keyboard goes there, not to the
     * dialog item holding the keyboard focus, also if the grab is held
     * by another window of the frame, e.g. after F10 in an editor.
     */
    { PceWindow gw = ws_grabbing_window();

      if ( gw == sw && notNil(sw->focus) && sw->focus != (Graphical)sw )
      { rval = postEvent(ev, sw->focus,
			 isNil(sw->focus_recogniser) ? DEFAULT
						     : sw->focus_recogniser);
	goto out;
      }
      if ( gw && gw != sw && !isFreedObj(gw) &&
	   instanceOfObject(gw, ClassWindow) && notNil(gw->focus) &&
	   fr && notNil(fr) && getFrameWindow(gw, OFF) == fr )
      { rval = postNamedEvent(ev, (Graphical)gw, DEFAULT, NAME_postEvent);
	goto out;
      }
    }

    if ( notNil(fr) &&
	 (iw = getKeyboardFocusFrame(fr)) &&
	 iw != sw )
    { rval = eventFrame(fr, ev);
      goto out;
    }

    if ( fr && notNil(fr) && menuBarKeyFrame(fr, ev) )
    { rval = SUCCEED;
      goto out;
    }

    if ( notNil(sw->keyboard_focus) )
    { rval = postEvent(ev, sw->keyboard_focus, DEFAULT);
      goto out;
    }
  }

  if ( notNil(sw->focus) )
  { if ( sw->focus == (Graphical) sw && isNil(sw->focus_recogniser) )
      rval = send(sw, NAME_event, ev, EAV);
    else
    { DEBUG(NAME_focus,
	    Cprintf("FOCUS: Directing focussed %s event to %s\n",
		    pp(ev->id),
		    isNil(sw->focus_recogniser) ? pp(sw->focus)
						: pp(sw->focus_recogniser)));

      rval = postEvent(ev, sw->focus,
		       isNil(sw->focus_recogniser) ? DEFAULT
						   : sw->focus_recogniser);
    }

    if ( isFreedObj(sw) )
      return rval;

    if ( isUpEvent(ev) &&
	(isDefault(sw->focus_button) ||
	 getButtonEvent(ev) == sw->focus_button) )
      focusWindow(sw, NIL, NIL, NIL, NIL);

    goto out;
  }

  /* The fixed layer is painted over the content, so it is offered the
   * event first -- here rather than in a ->event method, as a window
   * subclass with one of its own would shadow that.  A window holding
   * the focus is left alone: a gesture in progress owns the pointer.
   */
  if ( isNil(sw->focus) && (rval = eventFixedWindow(sw, ev)) )
    goto out;

  /* This code looks a bit awkward, but prevents a -Warray-bounds
   * warning from gcc-11
   */
  if ( notNil(sw->focus) )
  { if ( sw->focus != (Graphical) sw || notNil(sw->focus_recogniser) )
      rval = send(sw, NAME_event, ev, EAV);
  } else
    rval = send(sw, NAME_event, ev, EAV);

  if ( !rval )
  { ScrollBar sb;
    Any obj;

    /* <-vertical_scrollbar is @nil if the window has no bar (now) */
    if ( hasGetMethodObject(sw, NAME_verticalScrollbar) &&
	 (sb = get(sw, NAME_verticalScrollbar, EAV)) &&
	 notNil(sb) )
      obj = sb->object;
    else
      obj = sw;

    rval = mapWheelMouseEvent(ev, obj);
  }

  if ( !rval && isDownEvent(ev) )
    rval = postEvent(ev, (Graphical) sw, popupGesture());

out:
  if ( isFreedObj(sw) )
    goto destroyed;
  if ( rval == FAIL && isAEvent(ev, NAME_keyboard) )
  { if ( (rval = send(sw, NAME_typed, ev, ON, EAV)) )
      goto out;
  }

  /* A gesture may have grabbed the pointer while handling this event --
   * `split_move ->start' does, and the window it grabs for need not be
   * the one the click landed on.  From here on every pointer event goes
   * to the grabbing window, so it is its cursor that must show; leaving
   * it to the next event would only change the cursor once the pointer
   * moves.
   */
  { PceWindow grabbed = ws_grabbing_window();

    if ( grabbed && grabbed != sw && !isFreedObj(grabbed) &&
	 instanceOfObject(grabbed, ClassWindow) )
      updateCursorWindow(grabbed);
    else
      updateCursorWindow(sw);
  }

  assign(sw, current_event, old_event);
destroyed:
  delCodeReference(old_event);

  return rval;
}


/* A window displayed inside another graphical, such as a dialog on
 * the tab of a tabbed_window, offers an accelerator key to its
 * graphicals, so it reaches the items of the tab from outside.
 */

static status
keyWindow(PceWindow sw, Name key)
{ Graphical gr;

  for_chain(sw->graphicals, gr,
	    if ( send(gr, NAME_key, key, EAV) )
	      succeed);

  fail;
}


status
typedWindow(PceWindow sw, EventId id, BoolObj delegate)
{ Name key = characterName(id);
  Graphical gr;

  for_chain(sw->graphicals, gr,
	    if ( send(gr, NAME_key, key, EAV) )
	      succeed);

  if ( delegate == ON )
   { if ( notNil(sw->frame) )
       return send(sw->frame, NAME_typed, id, EAV);
     else if ( notNil(sw->device) &&
	       (sw = getWindowGraphical((Graphical)(sw->device))) )
       return send(sw, NAME_typed, id, delegate, EAV);
   }

  fail;
}

		/********************************
		*             FOCUS		*
		********************************/

static status
inputFocusWindow(PceWindow sw, BoolObj val)
{ DEBUG(NAME_keyboard, Cprintf("inputFocusWindow(%s, %s)\n", pp(sw), pp(val)));

  if ( sw->input_focus != val )
  { assign(sw, input_focus, val);

    if ( notNil(sw->keyboard_focus) )
      generateEventGraphical(sw->keyboard_focus,
			     val == ON ? NAME_activateKeyboardFocus
				       : NAME_deactivateKeyboardFocus);
  }

  if ( instanceOfObject(sw, ClassWindowDecorator) )
  { WindowDecorator dw = (WindowDecorator)sw;

    sw = dw->window;
    inputFocusWindow(sw, val);
  }

  succeed;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Should we fetch the keyboard focus  of   our  frame? For keyboard driven
operation, this appears necessary. Otherwise, I don't know.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

status
keyboardFocusWindow(PceWindow sw, Graphical gr)
{ DEBUG(NAME_keyboard,
	Cprintf("keyboardFocusWindow(%s, %s)\n", pp(sw), pp(gr)));

  if ( !isNil(gr) && sw->input_focus == OFF )
  { FrameObj fr = getFrameWindow(sw, OFF);

    if ( fr )
      send(fr, NAME_keyboardFocus, sw, EAV);
  }

  Graphical focus = sw->keyboard_focus;
  if ( focus != gr )
  { Button defb;

    if ( notNil(focus) &&
	 !onFlag(focus, F_FREED|F_FREEING) )
    { assign(sw, keyboard_focus, NIL);
      generateEventGraphical(focus, NAME_releaseKeyboardFocus);
    }

    if ( instanceOfObject(gr, ClassButton) !=
	 instanceOfObject(sw->keyboard_focus, ClassButton) &&
	 (defb = getDefaultButtonDevice((Device)sw)) &&
	 defb->look == NAME_xpce )
      changedDialogItem(defb);

    assign(sw, keyboard_focus, gr);

    if ( notNil(gr) )
      generateEventGraphical(gr,
			     sw->input_focus == ON ? NAME_activateKeyboardFocus
						   : NAME_obtainKeyboardFocus);  }

  succeed;
}


status
focusWindow(PceWindow sw, Graphical gr, Recogniser recogniser,
	    CursorObj cursor, Name button)
{ DEBUG(NAME_focus,
	Cprintf("FOCUS: focusWindow(%s, %s, %s, %s, %s)\n",
		pp(sw), pp(gr), pp(recogniser), pp(cursor), pp(button)));

  if ( isNil(gr) )
  { if ( notNil(sw->focus) )
      generateEventGraphical(sw->focus, NAME_releaseFocus);

    assign(sw, focus, NIL);
    assign(sw, focus_recogniser, NIL);
    assign(sw, focus_cursor, NIL);
    assign(sw, focus_button, NIL);
    assign(sw, focus_event, NIL);
  } else
  { if ( sw->focus != gr )
    { if ( notNil(sw->focus) )
	generateEventGraphical(sw->focus, NAME_releaseFocus);
      assign(sw, focus, gr);
      generateEventGraphical(sw->focus, NAME_obtainFocus);
    }
    assign(sw, focus_recogniser, isDefault(recogniser) ? NIL : recogniser);
    if ( notDefault(cursor) )
      assign(sw, focus_cursor, cursor);
    if ( isDefault(button) &&
	 notNil(sw->current_event) && isDownEvent(sw->current_event) )
      assign(sw, focus_button, getButtonEvent(sw->current_event));
    else
      assign(sw, focus_button, button);
    assign(sw, focus_event, sw->current_event);
  }

  succeed;
}

		/********************************
		*           COMPUTE		*
		********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Hacky: the bounding box of  a  device   is  <-area,  while a window uses
<-bounding_box (the area is the  area  in   its  role  as  a graphical).
Switches the two temporary to  allow  for   using  the  same  methods of
computation!?  Note  that   just   passing    an   extra   argument   to
updateBoundingBoxDevice() doesn't help as the   interface  to the public
method `layout_manager->compute_bounding_box' would have to change too.

Better one dirty hack than a lot of only slightly better ones ...
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static status
computeBoundingBoxWindow(PceWindow sw)
{ if ( sw->badBoundingBox == ON )
  { Int od[4];				/* ax, ay, aw, ah */
    status changed;
    Area a = sw->area;

    sw->area = sw->bounding_box;
    changed = updateBoundingBoxDevice((Device)sw, od);
    sw->area = a;
    if ( changed )
      qadSendv(sw, NAME_changedUnion, 4, od);

    assign(sw, badBoundingBox, OFF);
  }

  succeed;
}


status
computeWindow(PceWindow sw)
{ if ( notNil(sw->request_compute) )
  { computeGraphicalsDevice((Device) sw);
    computeLayoutDevice((Device) sw);

    /* The fixed layer is placed against <-content_area, which is what is
     * visible less any scrollbar I draw myself -- and a scrollbar is one
     * of the graphicals just laid out, and comes and goes without my
     * geometry changing.  So they are placed last, and every time, which
     * ->compute makes cheap when the answer has not moved.
     */
    if ( notNil(sw->fixed_graphicals) )
    { Cell cell;

      for_cell(cell, sw->fixed_graphicals)
      { Graphical gr = cell->value;

	requestComputeGraphical(gr, DEFAULT);
	ComputeGraphical(gr);
      }
    }

    computeBoundingBoxWindow(sw);

    assign(sw, request_compute, NIL);
  }

  succeed;
}

		/********************************
		*            REDRAW		*
		********************************/


static void
union_iarea(IArea c, IArea a, IArea b)
{ int cx, cy, cw, ch;

  cx = min(a->x, b->x);
  cy = min(a->y, b->y);
  cw = max(a->x+a->w, b->x+b->w) - cx;
  ch = max(a->y+a->h, b->y+b->h) - cy;

  c->x = cx; c->y = cy; c->w = cw; c->h = ch;
}


static status
inside_iarea(IArea a, IArea b)
{ if ( b->x >= a->x && b->x + b->w <= a->x + a->w &&
       b->y >= a->y && b->y + b->h <= a->y + a->h )
    succeed;

  fail;
}


static status
intersect_iarea(IArea a, IArea b)	/* shrink a with b; fail of empty */
{ int x, y, w, h;

  x = (a->x > b->x ? a->x : b->x);
  y = (a->y > b->y ? a->y : b->y);
  w = (a->x + a->w < b->x + b->w ? a->x + a->w : b->x + b->w) - x;
  h = (a->y + a->h < b->y + b->h ? a->y + a->h : b->y + b->h) - y;

  if ( w < 0 || h < 0 )
    fail;

  a->x = x;
  a->y = y;
  a->w = w;
  a->h = h;

  succeed;
}


#ifdef O_CHDEBUG
#define CHDEBUG(s, g) DEBUG(s, g)
#else
#define CHDEBUG(s, g)
#endif

void
changed_window(PceWindow sw, int x, int y, int w, int h, int clear)
{ UpdateArea a;
  UpdateArea best = NULL;
  iarea new;
  int na;
  int ok = 10;				/* max badness */

  NormaliseArea(x, y, w, h);
  if ( w == 0 || h == 0 )
    return;
  CHDEBUG(NAME_changesData,
	Cprintf("changed_window(%s, %d, %d, %d, %d, %sclear)\n",
		pp(sw), x, y, w, h, clear ? "" : "no "));
  new.x = x; new.y = y; new.w = w; new.h = h;
  na = new.w * new.h;

  for(a=sw->changes_data; a; a = a->next)
  { CHDEBUG(NAME_changesData,
	  { iarea *A = &a->area;
	    Cprintf("\tChecking with %d %d %d %d %sclear\n",
		    A->x, A->y, A->w, A->h, a->clear ? "" : "no ");
	  });

    if ( inside_iarea(&a->area, &new) )
    { CHDEBUG(NAME_changesData,
	    Cprintf("\t\tInside changed area; discarded\n"));
      return;				/* perfect */
    } else if ( inside_iarea(&new, &a->area) )
    { a->area  = new;
      a->clear = clear;
      a->size  = na;

      CHDEBUG(NAME_changesData,
	    Cprintf("\t\tOutside changed area; replaced\n"));
      return;
    } else if ( clear == a->clear )
    { iarea u;
      int ua, aa;
      int nok;

      union_iarea(&u, &a->area, &new);
      ua  = u.w * u.h;
      aa  = a->size;
      nok = (10 * (ua - (aa + na))) / (aa+na);
      if ( nok < ok )
      { ok = nok;
	best = a;
      }
    }
  }

  if ( best )
  { CHDEBUG(NAME_changesData,
	  { iarea *a = &best->area;
	    Cprintf("\tCombined with %d %d %d %d --> ",
		    a->x, a->y, a->w, a->h);
	  });

    union_iarea(&best->area, &best->area, &new);
    CHDEBUG(NAME_changesData,
	  { iarea *a = &best->area;
	    Cprintf("%d %d %d %d\n", a->x, a->y, a->w, a->h);
	  });
    if ( clear )
      best->clear = clear;
  } else
  { a =	alloc(sizeof(struct update_area));

    a->area    = new;
    a->clear   = clear;
    a->deleted = false;
    a->size    = na;
    a->next    = sw->changes_data;
    sw->changes_data = a;
  }
}


static void
unlink_changes_data_window(PceWindow sw)
{ UpdateArea a, b;

  a = sw->changes_data;
  sw->changes_data = NULL;

  for(; a; a = b)
  { b = a->next;
    unalloc(sizeof(struct update_area), a);
  }

  deleteChain(ChangedWindows, sw);
}


static void
combine_changes_window(PceWindow sw)
{ UpdateArea a, b;

  for(a = sw->changes_data; a; a = a->next)
  { if ( !a->deleted )
    { for(b = sw->changes_data; b; b = b->next)
      { if ( !b->deleted && b != a &&
	     inside_iarea(&a->area, &b->area) ) /* B is in A */
	  b->deleted = true;
      }
    }
  }
}


status
redrawWindow(PceWindow sw, Area a)
{ changed_window(sw,
		 -valInt(sw->scroll_offset->x),
		 -valInt(sw->scroll_offset->y),
		 valInt(sw->area->w),
		 valInt(sw->area->h), true);

  addChain(ChangedWindows, sw);
  succeed;
}

/* (*) We must block Prolog threads from modifying the graphics of this
 *  window while redrawing.
 */

status
pceRedrawWindow(PceWindow sw)
{ FrameObj ofr = setUpdatingFrame(getFrameWindow(sw, OFF));

  DEBUG(NAME_window,
	Cprintf("Redrawing %s (displayed: %s %screated)\n",
		pp(sw), pp(sw->displayed),
		createdWindow(sw) ? "" : "not "));

  if ( sw->displayed == ON && createdWindow(sw) )
  { UpdateArea a, b;
    AnswerMark mark;
    iarea visible;
    bool changed = false;

    markAnswerStack(mark);

    setRedrawing(true);			/* see (*) */
    ComputeGraphical(sw);

    combine_changes_window(sw);
    visible_window(sw, &visible);

    a = sw->changes_data;
    sw->changes_data = NULL;		/* if we crash, data will be fine! */
					/* (only some bytes lost) */


    DEBUG(NAME_changesData, Cprintf("%s:\n", pp(sw)));
    for(; a; a = b)
    { b = a->next;
      if ( !a->deleted && intersect_iarea(&a->area, &visible) )
      { DEBUG(NAME_changesData,
	      Cprintf("\tUpdate %d %d %d %d (%s)\n",
		      a->area.x, a->area.y, a->area.w, a->area.h,
		      a->clear ? "clear" : "no clear"));
	RedrawAreaWindow(sw, &a->area, a->clear);
	changed = true;
      }
      unalloc(sizeof(struct update_area), a);
    }

    setRedrawing(false);
    rewindAnswerStack(mark, NIL);

    if ( changed )
    { FrameObj fr = getFrameWindow(sw, OFF);
      if ( fr )
	addChain(ChangedFrames, fr);
    }
  }

  deleteChain(ChangedWindows, sw);
  setUpdatingFrame(ofr);

  succeed;
}


static status
RedrawAreaWindow(PceWindow sw, IArea a, int clear)
{ static Area oa = NULL;		/* Object Area */

  if ( sw->displayed == OFF || !createdWindow(sw) )
    succeed;

  if ( a->w != 0 && a->h != 0 )
  { int ox, oy, dw, dh;
    AnswerMark mark;

    markAnswerStack(mark);

    if ( !oa )
    { oa = newObject(ClassArea, EAV);
      protectObject(oa);
    }

    compute_window(sw, &ox, &oy, &dw, &dh);
    ox += valInt(sw->scroll_offset->x);
    oy += valInt(sw->scroll_offset->y);

    d_offset(ox, oy);
    if ( d_window(sw, a->x, a->y, a->w, a->h, clear, true) )
    { assign(oa, x, toInt(a->x));
      assign(oa, y, toInt(a->y));
      assign(oa, w, toInt(a->w));
      assign(oa, h, toInt(a->h));

      qadSendv(sw, NAME_RedrawArea, 1, (Any *)&oa);

      d_done();
    }
    rewindAnswerStack(mark, NIL);
  }

  succeed;
}


/* <-fixed_graphicals are painted after the content and in the coordinates
 * of what is on screen rather than of what is being shown: the scroll
 * translation RedrawAreaWindow() put in is taken out again around them.
 * That is what makes a grip in the corner of a window stay in the corner
 * however far the window is scrolled.
 *
 * `a' arrives in content coordinates, and view = content + scroll_offset,
 * so the damaged rectangle is moved by the offset for their benefit and
 * moved back afterwards.
 */

/* ->display_fixed: graphical, [point]
 *
 * Display a graphical in the layer that does not scroll.  It is a
 * graphical of mine in every other way -- <-device, <-window, <-frame,
 * ->compute and events all work as usual -- but it is placed in the
 * coordinates of what is on screen and painted after the content, so it
 * stays where it is put however far the window is scrolled and is never
 * covered by what is in it.  <-visible and <-content_area say where
 * there is room.
 */

static status
displayFixedWindow(PceWindow sw, Graphical gr, Point pos)
{ if ( gr->device == (Device)sw && memberChain(sw->fixed_graphicals, gr) )
  { if ( notDefault(pos) )
      setGraphical(gr, pos->x, pos->y, DEFAULT, DEFAULT);
    succeed;
  }

  if ( notNil(gr->device) )
    send(gr->device, NAME_erase, gr, EAV);

  appendChain(sw->fixed_graphicals, gr);
  assign(gr, device, (Device)sw);
  requestComputeGraphical(gr, DEFAULT);	/* it is placed against my size,
					   which it has yet to see */
  if ( notDefault(pos) )
  { Variable var;

    if ( (var = getInstanceVariableClass(classOfObject(gr), NAME_autoAlign)) )
      sendVariable(var, gr, OFF);

    setGraphical(gr, pos->x, pos->y, DEFAULT, DEFAULT);
  }
  qadSendv(gr, NAME_reparent, 0, NULL);
  if ( gr->displayed == ON )		/* moved here from another window: */
    displayedGraphicalDevice((Device)sw, gr, ON); /* nothing else asks */
  else					/* for it to be painted here */
    DisplayedGraphical(gr, ON);

  succeed;
}


/* Events for the fixed layer.  It is painted over the content, so it is
 * offered the event first, and it is hit-tested in the coordinates of
 * what is on screen -- `area == ON' -- because that is where it was
 * drawn.  Everything else falls through to the ordinary device
 * behaviour.
 */

/* <-contains also answers the fixed layer: a fixed graphical is a
 * graphical of mine like any other, so ->destroy must take it with me
 * and a tool that walks the visual hierarchy must find it.  Both go
 * through <-contains.  See `visual ->destroy'.
 *
 * A subclass that answers something else of its own -- a browser answers
 * the dict it shows rather than the graphicals that draw it -- adds its
 * fixed layer to that with addFixedGraphicalsWindow().
 */

Chain
addFixedGraphicalsWindow(PceWindow sw, Chain ch)
{ if ( notNil(sw->fixed_graphicals) && !emptyChain(sw->fixed_graphicals) )
  { Chain all = answerObject(ClassChain, EAV);
    Cell cell;

    if ( ch )
    { for_cell(cell, ch)
	appendChain(all, cell->value);
    }
    for_cell(cell, sw->fixed_graphicals)
      appendChain(all, cell->value);

    return all;
  }

  return ch;
}


static Chain
getContainsWindow(PceWindow sw)
{ answer(addFixedGraphicalsWindow(sw, sw->graphicals));
}


/* <-member also finds a graphical of the fixed layer: it is a graphical
 * of mine, and whoever asks for one by name has no reason to care which
 * chain it is in.
 */

static Graphical
getMemberWindow(PceWindow sw, Name name)
{ Graphical gr;
  Cell cell;

  if ( (gr = getMemberDevice((Device)sw, name)) )
    answer(gr);

  if ( notNil(sw->fixed_graphicals) )
  { for_cell(cell, sw->fixed_graphicals)
    { if ( ((Graphical)cell->value)->name == name )
	answer(cell->value);
    }
  }

  fail;
}


static status
eventFixedWindow(PceWindow sw, EventObj ev)
{ if ( sw->active != OFF &&
       notNil(sw->fixed_graphicals) && !emptyChain(sw->fixed_graphicals) )
  { Cell cell;
    int ox, oy, x, y;

    offset_windows(sw, ev->window, &ox, &oy);   /* view coordinates: the
					   same as get_xy_event_window()
					   with area == ON */
    x = valFloor(ev->x) - ox;
    y = valFloor(ev->y) - oy;

    for_cell(cell, sw->fixed_graphicals)
    { Graphical gr = cell->value;

      if ( gr->displayed == ON &&
	   inEventAreaGraphical(gr, toInt(x), toInt(y)) &&
	   postEvent(ev, gr, DEFAULT) )
	succeed;
    }
  }

  fail;
}


static status
eraseWindow(PceWindow sw, Graphical gr)
{ if ( notNil(sw->fixed_graphicals) &&
       memberChain(sw->fixed_graphicals, gr) )
  { if ( subGraphical(gr, sw->keyboard_focus) )
      keyboardFocusWindow(sw, NIL);
    if ( subGraphical(gr, sw->focus) )
      focusWindow(sw, NIL, NIL, NIL, NIL);

    if ( gr->displayed == ON )
      changedAreaGraphical(gr, gr->area->x, gr->area->y,
			   gr->area->w, gr->area->h);

    deleteChain(sw->recompute, gr);
    deleteChain(sw->pointed, gr);
    assign(gr, device, NIL);
    GcProtect(sw, deleteChain(sw->fixed_graphicals, gr));
    if ( !isFreedObj(gr) )
      qadSendv(gr, NAME_reparent, 0, NULL);

    succeed;
  }

  return eraseDevice((Device)sw, gr);
}


static status
redrawAreaWindow(PceWindow sw, Area a)
{ Cell cell;

  if ( notNil(sw->layout_manager) )
      qadSendv(sw->layout_manager, NAME_redrawBackground, 1, (Any*)&a);

  for_cell(cell, sw->graphicals)
    RedrawArea(cell->value, a);

  if ( notNil(sw->fixed_graphicals) && !emptyChain(sw->fixed_graphicals) )
  { int sox = valInt(sw->scroll_offset->x);
    int soy = valInt(sw->scroll_offset->y);

    r_offset(-sox, -soy);
    assign(a, x, toInt(valInt(a->x) + sox));
    assign(a, y, toInt(valInt(a->y) + soy));

    for_cell(cell, sw->fixed_graphicals)
      RedrawArea(cell->value, a);

    assign(a, x, toInt(valInt(a->x) - sox));
    assign(a, y, toInt(valInt(a->y) - soy));
    r_offset(sox, soy);
  }

  if ( notNil(sw->layout_manager) )
      qadSendv(sw->layout_manager, NAME_redrawForeground, 1, (Any*)&a);

  succeed;
}


/* Graphical->pdf and ->svg save <-area (the visible part).  A window's content
   may extend beyond the visible area, so override to use the full
   <-bounding_box and offset the page so the bounding box maps onto it.
*/

static status
saveWindow(PceWindow sw, FileObj dest, Int scale,
	   status (*open)(const char *file, int w, int h, double scale))
{ if ( isDefault(scale) )
    scale = toNum(1.0);

  ComputeGraphical((Graphical) sw);
  Area bb = sw->bounding_box;

  Name fn = getOsNameFile(dest);
  if ( fn && (*open)(nameToFN(fn),
		     valInt(bb->w), valInt(bb->h),
		     valNum(scale)) )
  { d_offset(-valInt(bb->x), -valInt(bb->y));
    send(sw, NAME_RedrawArea, bb, EAV);
    d_done();

    succeed;
  }

  fail;
}


static status
pdfWindow(PceWindow sw, FileObj dest, Int scale)
{ return saveWindow(sw, dest, scale, d_pdf);
}


static status
svgWindow(PceWindow sw, FileObj dest, Int scale)
{ return saveWindow(sw, dest, scale, d_svg);
}


		/********************************
		*           SCROLLING		*
		********************************/

static status
scrollWindow(PceWindow sw, Int x, Int y, BoolObj ax, BoolObj ay)
{ int ox = valInt(sw->scroll_offset->x);
  int oy = valInt(sw->scroll_offset->y);
  int nx, ny;

  if ( notDefault(x) )
  { if ( ax == ON )
      nx = -valInt(x);
    else
      nx = ox - valInt(x);
  } else
    nx = ox;
  if ( notDefault(y) )
  { if ( ay == ON )
      ny = -valInt(y);
    else
      ny = oy - valInt(y);
  } else
    ny = oy;

  bool clamp_x = sw->restrict_scroll == ON && notDefault(x) && ax == OFF;
  bool clamp_y = sw->restrict_scroll == ON && notDefault(y) && ay == OFF;

  if ( clamp_x || clamp_y )
  { computeBoundingBoxWindow(sw);
    Area bb = sw->bounding_box;
    int p = valInt(sw->pen);		/* see visible_window() */
    int vp_w = valInt(sw->area->w) - 2*p;
    int vp_h = valInt(sw->area->h) - 2*p;
    int bx = valInt(bb->x),  by = valInt(bb->y);
    int bw = valInt(bb->w),  bh = valInt(bb->h);

    /* The world origin belongs to the scrollable region, so a margin
       left above or left of the content (e.g. a dialog's border) can be
       scrolled back into view.
    */
    if ( bx > 0 ) { bw += bx; bx = 0; }
    if ( by > 0 ) { bh += by; by = 0; }

    /* The viewport's top-left in world space is (-nx, -ny).  Keep it in
       [bx, bx+bw-vp_w] x [by, by+bh-vp_h]; when content is smaller than
       the viewport on an axis, both bounds collapse so that axis cannot
       scroll.  Only clamp for relative scrolls (ax/ay == OFF): absolute
       ->scroll_to / ->normalise / ->scroll_vertical(_, file, _) calls
       are honoured literally so e.g. doc_window->clear's scroll_to(0,0)
       preserves any intentional left/top margin.
    */
    if ( clamp_x )
    { int lo_x = bx, hi_x = bx + bw - vp_w;
      if ( hi_x < lo_x ) hi_x = lo_x;
      int top_x = -nx;
      if ( top_x < lo_x ) top_x = lo_x;
      if ( top_x > hi_x ) top_x = hi_x;
      nx = -top_x;
    }
    if ( clamp_y )
    { int lo_y = by, hi_y = by + bh - vp_h;
      if ( hi_y < lo_y ) hi_y = lo_y;
      int top_y = -ny;
      if ( top_y < lo_y ) top_y = lo_y;
      if ( top_y > hi_y ) top_y = hi_y;
      ny = -top_y;
    }
  }

  if ( ox != nx || ny != oy )
  { assign(sw->scroll_offset, x, toInt(nx));
    assign(sw->scroll_offset, y, toInt(ny));

    UpdateScrollbarValuesWindow(sw);
    updatePositionSubWindowsDevice((Device) sw);

  { int x, y, w, h;
    int p = valInt(sw->pen);

    compute_window(sw, &x, &y, &w, &h);
    x -= valInt(sw->scroll_offset->x) + p;
    y -= valInt(sw->scroll_offset->y) + p;

					/* should use block-move and only */
					/* consider a small part changed */
    changed_window(sw, x, y, w, h, true);
    addChain(ChangedWindows, sw);
  }
  }

  succeed;
}


static status
scrollToWindow(PceWindow sw, Point pos)
{ return scrollWindow(sw, pos->x, pos->y, ON, ON);
}

#define DO_X 0x1
#define DO_Y 0x2

static status
normalise_window(PceWindow sw, Area a, int xy)
{ int x, y, w, h;			/* see getVisibleWindow() */
  int p = valInt(sw->pen);
  int sx = -valInt(sw->scroll_offset->x);
  int sy = -valInt(sw->scroll_offset->y);
  int nsx = sx, nsy = sy;
  int ax = valInt(a->x), ay = valInt(a->y);
  int aw = valInt(a->w), ah = valInt(a->h);
  int shift;

  NormaliseArea(ax, ay, aw, ah);
  DEBUG(NAME_normalise, Cprintf("Normalise to: %d, %d %d x %d\n",
				ax, ay, aw, ah));

  compute_window(sw, &x, &y, &w, &h);
  x -= valInt(sw->scroll_offset->x) + p;
  y -= valInt(sw->scroll_offset->y) + p;
  DEBUG(NAME_normalise, Cprintf("Visible: %d, %d %d x %d\n", x, y, w, h));

  if ( (xy&DO_X) && ax + aw > x + w )
  { shift = (ax + aw) - (x + w);
    nsx += shift; x += shift;
    DEBUG(NAME_normalise, Cprintf("left by %d\n", shift));
  }
  if ( (xy&DO_Y) && ay + ah > y + h )
  { shift = (ay + ah) - (y + h);
    nsy += shift; y += shift;
    DEBUG(NAME_normalise, Cprintf("up by %d\n", shift));
  }
  if ( (xy&DO_X) && ax < x )
  { nsx -= x - ax;
    DEBUG(NAME_normalise, Cprintf("right by %d\n", x - ax));
  }
  if ( (xy&DO_Y) && ay < y )
  { nsy -= y - ay;
    DEBUG(NAME_normalise, Cprintf("down by %d\n", y - ay));
  }

  if ( nsx != sx || nsy != sy )
    scrollWindow(sw,
		 nsx != sx ? toInt(nsx) : (Int) DEFAULT,
		 nsy != sy ? toInt(nsy) : (Int) DEFAULT,
		 ON, ON);

  succeed;
}


static status
normaliseWindow(PceWindow sw, Any obj, Name mode)
{ int xy;

  if ( mode == NAME_x )
    xy = DO_X;
  else if ( mode == NAME_y )
    xy = DO_Y;
  else
    xy = DO_X|DO_Y;

  if ( instanceOfObject(obj, ClassArea) )
    return normalise_window(sw, obj, xy);

  ComputeGraphical(sw);
  if ( notNil(sw->decoration) )
    ComputeGraphical(sw->decoration);

  if ( instanceOfObject(obj, ClassGraphical) )
  { Graphical gr = obj;
    Area a = getAbsoluteAreaGraphical(gr, (Device) sw);

    normalise_window(sw, a, xy);
    doneObject(a);
    succeed;
  }

  assert(instanceOfObject(obj, ClassChain));
  { Chain ch = obj;
    Cell cell;
    Area a = tempObject(ClassArea, EAV);
    Graphical gr;

    for_cell(cell, ch)
      if ( (gr = checkType(cell->value, TypeGraphical, NIL)) )
      { Area a2 = getAbsoluteAreaGraphical(gr, (Device) sw);

	unionNormalisedArea(a, a2);
	doneObject(a2);
      }

    if ( a->w != ZERO && a->h != ZERO )
      normalise_window(sw, a, xy);
    considerPreserveObject(a);

    succeed;
  }
}


static status
scrollHorizontalWindow(PceWindow sw,
		       Name dir, Name unit, Int amount, BoolObj force)
{ if ( force != ON &&
       (!instanceOfObject(sw->decoration, ClassWindowDecorator) ||
	isNil(((WindowDecorator)sw->decoration)->horizontal_scrollbar)) )
    fail;

  if ( unit == NAME_file )
  { Area bb = sw->bounding_box;

    if ( dir == NAME_goto )
    { int h = ((valInt(bb->w)-valInt(sw->area->w)) * valInt(amount)) / 1000;

      scrollWindow(sw, toInt(h + valInt(bb->x)), DEFAULT, ON, ON);
    }
  } else if ( unit == NAME_page )
  { Area a = sw->area;
    int d = (valInt(a->w) * valInt(amount)) / 1000;

    scrollWindow(sw, toInt(dir == NAME_forwards ? d : -d), DEFAULT, OFF, ON);
  } else if ( unit == NAME_line )
  { int d = (int)lround(20 * valNum(amount));

    scrollWindow(sw, toInt(dir == NAME_forwards ? d : -d), DEFAULT, OFF, ON);
  }

  succeed;
}


static status
scrollVerticalWindow(PceWindow sw,
		     Name dir, Name unit, Int amount, BoolObj force)
{ if ( force != ON &&
       (!instanceOfObject(sw->decoration, ClassWindowDecorator) ||
	isNil(((WindowDecorator)sw->decoration)->vertical_scrollbar)) )
    fail;

  if ( unit == NAME_file )
  { Area bb = sw->bounding_box;

    if ( dir == NAME_goto )
    { int h = ((valInt(bb->h)-valInt(sw->area->h)) * valInt(amount)) / 1000;

      scrollWindow(sw, DEFAULT, toInt(h + valInt(bb->y)), ON, ON);
    }
  } else if ( unit == NAME_page )
  { Area a = sw->area;
    int d = (valInt(a->h) * valInt(amount)) / 1000;

    scrollWindow(sw, DEFAULT, toInt(dir == NAME_forwards ? d : -d), ON, OFF);
  } else if ( unit == NAME_line )	/* fractional amount: smooth_scroll */
  { int d = (int)lround(20 * valNum(amount));

    scrollWindow(sw, DEFAULT, toInt(dir == NAME_forwards ? d : -d), ON, OFF);
  }

  succeed;
}


static status
UpdateScrollbarValuesWindow(PceWindow sw)
{ return qadSendv(sw, NAME_updateScrollBarValues, 0, NULL);
}

static status
updateScrollbarValuesWindow(PceWindow sw)
{ if ( notNil(sw->decoration) )
    requestComputeScrollbarsWindowDecorator((WindowDecorator)sw->decoration);

  succeed;
}

static status
changedUnionWindow(PceWindow sw, Int ox, Int oy, Int ow, Int oh)
{ return UpdateScrollbarValuesWindow(sw);
}


static int
view_region(int x, int w, int rx, int rw)
{ if ( rx > x )
  { w -= rx - x;
    x  = rx;
  }

  if ( x+w > rx+rw )
    w = rx+rw - x;

  return w < 0 ? 2 : w;
}


static status				/* update bubble of scroll_bar */
bubbleScrollBarWindow(PceWindow sw, ScrollBar sb)
{ ComputeGraphical((Graphical)sw);	/* a stale union latches the bar on */
  Area bb = sw->bounding_box;
  int x, y, w, h;
  int hor    = (sb->orientation == NAME_horizontal);
  int start  = valInt(hor ? bb->x : bb->y);
  int length = valInt(hor ? bb->w : bb->h);
  int view;

  compute_window(sw, &x, &y, &w, &h);
  x -= valInt(sw->scroll_offset->x);
  y -= valInt(sw->scroll_offset->y);
					/* x, y, w, h: visible area */

  view = view_region(start, length,
		     hor ? -valInt(sw->scroll_offset->x)
			 : -valInt(sw->scroll_offset->y),
		     hor ? w : h);
  start  = (hor ? x : y) - start;
  if ( start < 0 ) start = 0;
  if ( start > length-view ) start = length-view;

  return bubbleScrollBar(sb, toInt(length), toInt(start), toInt(view));
}


		/********************************
		*        MOVE THE POINTER	*
		********************************/

status
pointerWindow(PceWindow sw, Point pos)
{ if ( createdWindow(sw) )
  { int ox, oy;

    offset_window(sw, &ox, &oy);
    ws_move_pointer(sw, valInt(pos->x) + ox, valInt(pos->y) + oy);
  }

  succeed;
}


		/********************************
		*             CURSOR		*
		********************************/

status
focusCursorWindow(PceWindow sw, CursorObj cursor)
{ assign(sw, focus_cursor, cursor);

  return updateCursorWindow(sw);
}


static CursorObj
getDisplayedCursorWindow(PceWindow sw)
{ CursorObj rval;

  if ( notNil(sw->focus) )
  { if ( notNil(sw->focus_cursor) )
      answer(sw->focus_cursor);
    if ( notNil(sw->focus->cursor) )
      answer(sw->focus->cursor);
  }

  if ( (rval = getDisplayedCursorDevice((Device) sw)) &&
       notNil(rval) )
    answer(rval);

  answer(sw->cursor);
}


status
updateCursorWindow(PceWindow sw)
{ DEBUG(NAME_cursor, Cprintf("Updating cursor for %s\n", pp(sw)));

  if ( ws_created_window(sw) )
  { CursorObj cursor = getDisplayedCursorWindow(sw);

    DEBUG(NAME_cursor, Cprintf("Cursor for %s is %s\n", pp(sw), pp(cursor)));
    if ( !cursor )
      cursor = NIL;

    if ( sw->displayed_cursor != cursor )
    { assign(sw, displayed_cursor, cursor);
    }
    ws_window_cursor(sw, cursor);
  }

  succeed;
}


		/********************************
		*        AREA MANAGEMENT	*
		********************************/

status
geometryWindow(PceWindow sw, Int X, Int Y, Int W, Int H)
{ /* A window may be empty.  We used to force 1x1 because some drivers
   * rejected a zero-sized window, but an XPCE window is our own
   * artifact -- only the frame is a window of the window system --
   * so nothing below us cares.  Keeping the size at 0 lets an empty
   * window (e.g. a dialog holding only a natively displayed
   * menu_bar) collapse instead of claiming a visible strip.
   */
  CHANGING_GRAPHICAL(sw,
		     { setArea(sw->area, X, Y, W, H);
		       if ( valInt(sw->area->w) < 0 )
			 assign(sw->area, w, ZERO);
		       if ( valInt(sw->area->h) < 0 )
			 assign(sw->area, h, ZERO);
		     });

  int x, y, w, h;
  int pen = valInt(sw->pen);

  x = valInt(sw->area->x);
  y = valInt(sw->area->y);
  w = valInt(sw->area->w);
  h = valInt(sw->area->h);

  /* The fixed layer is placed against my size -- see <-content_area --
   * so its members work it out again whenever that changes.  ->resize is
   * no good to them: the window system only sends it once the window has
   * a surface, and never for a window that is merely re-laid out.
   */
  if ( notNil(sw->fixed_graphicals) )
  { Cell cell;

    for_cell(cell, sw->fixed_graphicals)
      requestComputeGraphical(cell->value, DEFAULT);
  }

  ws_geometry_window(sw, x, y, w, h, pen);

  succeed;
}


status
requestGeometryWindow(PceWindow sw, Int X, Int Y, Int W, Int H)
{ if ( notNil(sw->tile) )
  { int p = valInt(sw->pen);
    Int ww, wh;

    ww = (isDefault(W) ? (Int) DEFAULT : toInt(valInt(W) + 2*p));
    wh = (isDefault(H) ? (Int) DEFAULT : toInt(valInt(H) + 2*p));

    setTile(sw->tile, DEFAULT, DEFAULT, ww, wh);

    if ( notNil(sw->frame) )
      send(sw->frame, NAME_fit, EAV);

    succeed;
  } else if ( notNil(sw->decoration) )
  { return send(sw->decoration, NAME_requestGeometry, X, Y, W, H, EAV);
  } else
    return geometryWindow(sw, X, Y, W, H);
}


status					/* position on display */
get_display_position_window(PceWindow sw, int *X, int *Y)
{ int x, y;
  FrameObj fr;

  TRY(frame_offset_window(sw, &fr, &x, &y));
  x += valInt(fr->area->x);
  y += valInt(fr->area->y);

  *X = x; *Y = y;

  succeed;
}


static status
visible_window(PceWindow sw, IArea a)
{ int p = valInt(sw->pen);

  compute_window(sw, &a->x, &a->y, &a->w, &a->h);
  a->x -= valInt(sw->scroll_offset->x);
  a->y -= valInt(sw->scroll_offset->y);
  a->w -= 2*p;
  a->h -= 2*p;

  succeed;
}


/* The scroll_bar of what fills a view (its editor) or a browser (its
 * list_browser), or NULL.
 */

static ScrollBar
inner_scroll_bar(PceWindow sw)
{ ScrollBar sb = NIL;

  if ( instanceOfObject(sw, ClassView) && notNil(((View)sw)->editor) )
    sb = ((View)sw)->editor->scroll_bar;
  else if ( instanceOfObject(sw, ClassBrowser) &&
	    notNil(((Browser)sw)->list_browser) )
    sb = ((Browser)sw)->list_browser->scroll_bar;

  if ( notNil(sb) && sb->displayed == ON )
    return sb;

  return NULL;
}


/* <-content_area: the part of <-visible that is not taken by chrome of
 * the window itself.  A window whose scrollbars live in its decorator
 * has none inside it and this is <-visible; one that displays its own
 * scroll_bar -- a terminal -- or whose editor or list_browser fills it
 * and draws one -- a view or browser -- has that much less room.  It is
 * where something placed in the corner belongs, so that it does not sit
 * on top of the bar.
 */

static Area
getContentAreaWindow(PceWindow sw)
{ iarea a;
  Cell cell;
  ScrollBar isb;

  visible_window(sw, &a);

  if ( (isb = inner_scroll_bar(sw)) )
  { if ( isb->orientation == NAME_vertical )
      a.w -= valInt(isb->area->w);
    else
      a.h -= valInt(isb->area->h);
  }

  for_cell(cell, sw->graphicals)
  { Graphical gr = cell->value;

    if ( instanceOfObject(gr, ClassScrollBar) && gr->displayed == ON )
    { ScrollBar sb = (ScrollBar)gr;

      if ( sb->orientation == NAME_vertical )
	a.w -= valInt(gr->area->w);
      else
	a.h -= valInt(gr->area->h);
    }
  }

  answer(answerObject(ClassArea,
		      toInt(a.x), toInt(a.y), toInt(a.w), toInt(a.h),
		      EAV));
}


static Area
getVisibleWindow(PceWindow sw)
{ iarea a;

  visible_window(sw, &a);

  answer(answerObject(ClassArea,
		      toInt(a.x), toInt(a.y), toInt(a.w), toInt(a.h),
		      EAV));
}


static Area
getBoundingBoxWindow(PceWindow w)
{ ComputeGraphical((Graphical) w);

  answer(w->bounding_box);
}


/* <-changes_area: -> area*
 *
 * Returns the union of pending damage rectangles in the window's
 * children-coord (the rects stored by changed_window).  Fails if no
 * changes are pending.  Primarily for testing transform-aware damage.
 */

static Area
getChangesAreaWindow(PceWindow w)
{ UpdateArea u = w->changes_data;
  if ( !u )
    fail;

  int x0 = u->area.x, y0 = u->area.y;
  int x1 = x0 + u->area.w, y1 = y0 + u->area.h;
  for( u = u->next; u; u = u->next )
  { if ( u->area.x        < x0 ) x0 = u->area.x;
    if ( u->area.y        < y0 ) y0 = u->area.y;
    if ( u->area.x+u->area.w > x1 ) x1 = u->area.x + u->area.w;
    if ( u->area.y+u->area.h > y1 ) y1 = u->area.y + u->area.h;
  }
  answer(answerObject(ClassArea,
		      toInt(x0), toInt(y0),
		      toInt(x1-x0), toInt(y1-y0), EAV));
}


		/********************************
		*         LINK TO FRAME		*
		********************************/

static status
tileWindow(PceWindow sw, TileObj tile)
{ if ( isDefault(tile) )
  { if ( isNil(sw->tile) )
      assign(sw, tile, newObject(ClassTile, sw, EAV));
  } else
    assign(sw, tile, tile);		/* TBD: check */

  succeed;
}


PceWindow
getUserWindow(PceWindow sw)
{ PceWindow w;

  if ( instanceOfObject(sw, ClassWindowDecorator) &&
       notNil(w = ((WindowDecorator)sw)->window) )
    answer(w);

  answer(sw);
}


static status
for_all_tile(TileObj tile, status (*f)(PceWindow, FrameObj), Any arg)
{ if ( isNil(tile->members) )
    return (*f)(tile->object, arg);
  else
  { TileObj st;

    for_chain(tile->members, st,
	      TRY(for_all_tile(st, f, arg)));

    succeed;
  }
}


static status
frame_window(PceWindow sw, FrameObj frame)
{ if ( notNil(sw->decoration) )
    sw = sw->decoration;

  if ( sw->frame != frame )
  { DEBUG(NAME_frame, Cprintf("Making %s part of %s\n", pp(sw), pp(frame)));

    addCodeReference(sw);
    if ( notNil(sw->frame) )
      DeleteFrame(sw->frame, sw);
    assign(sw, frame, frame);
    if ( notNil(sw->frame) )
      AppendFrame(sw->frame, sw);
    delCodeReference(sw);
  }

  succeed;
}


status
frameWindow(PceWindow sw, FrameObj frame)
{ while ( notNil(sw->decoration) )
    sw = sw->decoration;

  if ( isDefault(frame) )
  { if ( isNil(sw->frame) )
    { if ( !(frame = newObject(ClassFrame, EAV)) )
	fail;				/* no display; ClassFrame said so */
    } else
      succeed;
  }

  if ( isNil(frame->members) )
    return errorPce(frame, NAME_notInitialised);

  tileWindow(sw, DEFAULT);
  for_all_tile(getRootTile(sw->tile), frame_window, frame);
  if ( frame->status == NAME_open )
    DisplayedGraphical(sw, ON);

  succeed;
}


TileObj
getTileWindow(PceWindow sw)
{ while( notNil(sw->decoration) )
    sw = sw->decoration;

  tileWindow(sw, DEFAULT);

  answer(sw->tile);
}


FrameObj
getFrameWindow(PceWindow sw, BoolObj create)
{ PceWindow root = (PceWindow) getRootGraphical((Graphical) sw);

  if ( instanceOfObject(root, ClassWindow) )
  { if ( create != OFF )
      frameWindow(root, DEFAULT);
    if ( notNil(root->frame) )
      answer(root->frame);
  }

  fail;
}

static PceWindow
getUserWindowWindow(PceWindow w)
{ answer(w);
}

static status
mergeFramesWindow(PceWindow w1, PceWindow w2)
{ FrameObj fr1, fr2;

  if ( isNil(w1->frame) && isNil(w2->frame) )
  { /* frameWindow(w2, DEFAULT);
       frameWindow(w1, w2->frame);
    */
  } else if ( notNil(w1->frame) && notNil(w2->frame) )
  { if ( (fr1=w1->frame) != (fr2=w2->frame) )
    { Cell cell;

      addCodeReference(fr1);
      for_cell(cell, fr1->members)
	frame_window(cell->value, fr2);
      delCodeReference(fr1);
      freeableObj(fr1);
    }
  } else if ( notNil(w1->frame) )
    frameWindow(w2, w1->frame);
  else
    frameWindow(w1, w2->frame);

  succeed;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
<-tile_manager is the object that owns the tile hierarchy this window is
part of: its <-frame, or the device that displays it (see class tab_frame
in library(tab_frame)).  It is what relateWindow() asks so that `->below'
and friends work for both: the manager is left to do the attaching and
detaching through ->attach_window and ->detach_window.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Any
tileManagerWindow(PceWindow sw)
{ Any manager;

  while(notNil(sw->decoration))
    sw = sw->decoration;

  if ( notNil(sw->tile) && (manager=managerTile(sw->tile)) )
    return manager;
  if ( notNil(sw->frame) )
    return sw->frame;

  return NULL;
}


static Any
getTileManagerWindow(PceWindow sw)
{ Any manager = tileManagerWindow(sw);

  if ( manager )
    answer(manager);

  fail;
}


static status
relateWindow(PceWindow sw, Name how, Any to)
{ PceWindow w2 = instanceOfObject(to, ClassWindow) ? to : NIL;
  PceWindow wto = w2;
  Any manager, old;

  if ( notNil(sw->decoration) )
    return relateWindow(sw->decoration, how, to);
  if ( notNil(w2) && notNil(w2->decoration) )
    return relateWindow(sw, how, w2->decoration);

  if ( notNil(w2) )
  { tileWindow(w2, DEFAULT);
    if ( !(manager=tileManagerWindow(w2)) )
      DeviceGraphical((Graphical)w2, NIL); /* unmanaged: it may not be */
  } else				/* displayed on a device */
    manager = managerTile((TileObj)to);

  if ( (old=tileManagerWindow(sw)) )
  { send(old, NAME_detachWindow, sw, EAV);
  } else
  { DeviceGraphical((Graphical)sw, NIL);
    if ( createdWindow(sw) && notNil(sw->frame) )
      send(sw->frame, NAME_delete, sw, EAV);
  }

  tileWindow(sw, DEFAULT);

  if ( isNil(wto) )
    wto = ((TileObj)to)->object;

  if ( instanceOfObject(wto, ClassWindow) && createdWindow(wto) )
  { TileObj t = getRootTile(sw->tile);
    Any msg = newObject(ClassMessage, Arg(1), NAME_ComputeDesiredSize, EAV);

    send(t, NAME_forAll, msg, EAV);
    freeObject(msg);
  }

  if ( notNil(w2) )
  { TRY(send(sw->tile, how, w2->tile, EAV));
  } else
  { TileObj t2 = to;

    TRY(send(sw->tile, how, t2, OFF, EAV));
    while( isNil(t2->object) )
    { t2 = getHeadChain(t2->members);
      assert(t2);
    }

    w2 = t2->object;
  }

  if ( manager )
    return send(manager, NAME_attachWindow, sw, EAV);

  mergeFramesWindow(sw, w2);

  succeed;
}


static status
leftWindow(PceWindow w1, Any w2)
{ return relateWindow(w1, NAME_left, w2);
}


static status
rightWindow(PceWindow w1, Any w2)
{ return relateWindow(w1, NAME_right, w2);
}


static status
aboveWindow(PceWindow w1, Any w2)
{ return relateWindow(w1, NAME_above, w2);
}


static status
belowWindow(PceWindow w1, Any w2)
{ return relateWindow(w1, NAME_below, w2);
}


		/********************************
		*          ATTRIBUTES		*
		********************************/


static status
penWindow(PceWindow sw, Int pen)
{ if ( sw->pen != pen )
  { assign(sw, pen, pen);

    if ( ws_created_window(sw) )
    { int x, y, w, h;
      int pen = valInt(sw->pen);

      x = valInt(sw->area->x);
      y = valInt(sw->area->y);
      w = valInt(sw->area->w);
      h = valInt(sw->area->h);

      ws_geometry_window(sw, x, y, w, h, pen);
    }
  }

  succeed;
}


static status
colourWindow(PceWindow sw, Colour colour)
{ if ( isDefault(colour) && notNil(sw->frame) )
    colour = sw->frame->display->foreground;

  if ( sw->colour != colour )
  { assign(sw, colour, colour);
    redrawWindow(sw, DEFAULT);
  }

  succeed;
}


static status
backgroundWindow(PceWindow sw, Colour colour)
{ if ( isDefault(colour) && notNil(sw->frame) )
    colour = sw->frame->display->background;

  if ( sw->background != colour )
  { assign(sw, background, colour);
    redrawWindow(sw, DEFAULT);
  }

  succeed;
}


static status
selectionFeedbackWindow(PceWindow sw, Any feedback)
{ if ( isDefault(feedback) )
    TRY(feedback = getClassVariableValueObject(sw, NAME_selectionFeedback));

  if ( feedback != sw->selection_feedback )
  { assign(sw, selection_feedback, feedback);
    redrawWindow(sw, DEFAULT);
  }

  succeed;
}


static Colour
getForegroundWindow(PceWindow sw)
{ answer(sw->colour);
}


/* <-image: the pixels of this window, as frame<-image gives those of
 * the whole frame.  The window must be created: what it answers is a
 * copy of what is on the screen, and there is none before that.
 */

static Image
getImageWindow(PceWindow sw)
{ if ( ws_created_window(sw) )
  { Image image = ws_image_of_window(sw);

    if ( image )
      answer(image);

    fail;
  }

  errorPce(sw, NAME_mustBeCreatedBefore, NAME_image);
  fail;
}


		/********************************
		*            FLUSHING		*
		********************************/

static status
flushWindow(PceWindow sw)
{ DisplayObj d = getDisplayGraphical((Graphical) sw);

  if ( d )
    pceRedrawWindow(sw);

  succeed;
}


		/********************************
		*             ALERT		*
		********************************/

status
flashWindow(PceWindow sw, Area a, Int time)
{ if ( sw->displayed == ON && createdWindow(sw) )
  { int t;

    if ( isDefault(time) )
      time = getClassVariableValueObject(sw, NAME_visualBellDuration);
    t = (int)((isNum(time) ? valNum(time) : 0.2) * 1000.0);

    if ( isDefault(a) )
      ws_flash_window(sw, t);
    else
    { int x, y, w, h;

      x = valInt(a->x);
      y = valInt(a->y);
      w = valInt(a->w);
      h = valInt(a->h);
      NormaliseArea(x, y, w, h);

      ws_flash_area_window(sw, x, y, w, h, t);
    }
  }

  succeed;
}


		/********************************
		*           HIDE/EXPOSE		*
		********************************/

static status
exposeWindow(PceWindow sw)
{ if ( notNil(sw->decoration) )
    return exposeWindow(sw->decoration);

  if ( notNil(sw->frame) )
    return exposeFrame(sw->frame);

  succeed;
}


static status
hideWindow(PceWindow sw)
{ if ( notNil(sw->decoration) )
    return hideWindow(sw->decoration);

  succeed;
}


		/********************************
		*              VISUAL		*
		********************************/

static Any
getContainedInWindow(PceWindow sw)
{ if ( notNil(sw->frame) )
    answer(sw->frame);

  return getContainedInGraphical((Graphical)sw);
}


static status
resetWindow(PceWindow sw)
{ assign(sw, current_event, NIL);
  focusWindow(sw, NIL, NIL, NIL, NIL);
  updateCursorWindow(sw);

  return resetVisual((VisualObj) sw);
}


static status
catchAllWindowv(PceWindow sw, Name selector, int argc, Any *argv)
{ if ( getSendMethodClass(ClassWindowDecorator, selector) )
  { newObject(ClassWindowDecorator, sw, EAV);

    if ( notNil(sw->decoration) )
      return sendv(sw->decoration, selector, argc, argv);
  }

  if ( getSendMethodClass(ClassFrame, selector) )
  { FrameObj fr = getFrameWindow(sw, DEFAULT);

    if ( fr && notNil(fr) )
      return sendv(fr, selector, argc, argv);
    else
      fail;
  }

  if ( getSendMethodClass(ClassTile, selector) )
  { if ( notNil(sw->decoration) )
      return catchAllWindowv(sw->decoration, selector, argc, argv);

    tileWindow(sw, DEFAULT);
    return sendv(sw->tile, selector, argc, argv);
  }

  return errorPce(sw, NAME_noBehaviour, CtoName("->"), selector);
}


		 /*******************************
		 *	 CLASS DECLARATION	*
		 *******************************/

/* Type declarations */

static char *T_displayFixed[] =
        { "graphical", "position=[point]" };
static char *T_open[] =
        { "[point]", "display=[display]" };
static char *T_scrollHV[] =
        { "direction={forwards,backwards,goto}",
	  "unit={page,file,line}",
	  "amount=int",
	  "force=[bool]"
	};
static char *T_decorate[] =
        { "area=[{grow,shrink}]", "left_margin=[int]", "right_margin=[int]", "top_margin=[int]", "bottom_margin=[int]", "decorator=[window]" };
static char *T_confirmCentered[] =
        { "center=[point|frame]", "display=[display]", "grab=[bool]" };
static char *T_typed[] =
        { "event|event_id", "delegate=[bool]" };
static char *T_focus[] =
        { "graphical*", "[recogniser]*", "[cursor]*", "[name]*" };
static char *T_initialise[] =
        { "label=[name]", "size=[size]", "display=[display]" };
static char *T_catchAll[] =
        { "name", "unchecked ..." };
static char *T_changedUnion[] =
        { "ox=int", "oy=int", "ow=int", "oh=int" };
static char *T_confirm[] =
        { "position=[point]", "grab=[bool]" };
static char *T_geometry[] =
        { "x=[int]", "y=[int]", "width=[int]", "height=[int]" };
static char *T_flash[] =
	{ "area=[area]", "time=[num]" };
static char *T_pdf[] =
	{ "file=file", "scale=[num]" };
static char *T_normalise[] =
	{ "on=area|graphical|chain", "mode=[{xy,x,y}]" };

/* Instance Variables */

static vardecl var_window[] =
{ SV(NAME_scale, "int", IV_GET|IV_STORE, scaleWindow,
     NAME_area, "Scaling from logical units to pixels"),
  IV(NAME_frame, "frame*", IV_NONE,
     NAME_organisation, "Frame the window is member of"),
  IV(NAME_decoration, "window_decorator*", IV_GET,
     NAME_appearance, "Window displaying me and my decorations"),
  IV(NAME_subwindows, "chain*", IV_GET,
     NAME_organisation, "Windows displayed on me"),
  IV(NAME_parent, "window*", IV_GET,
     NAME_organisation, "Window on which I am displayed"),
  IV(NAME_boundingBox, "area", IV_NONE,
     NAME_area, "Union of graphicals"),
  IV(NAME_tile, "tile*", IV_NONE,
     NAME_layout, "Tile that manages my area"),
  SV(NAME_resizeMessage, "code*", IV_GET|IV_STORE, resizeMessageWindow,
     NAME_resize, "Executed after window has resized"),
  IV(NAME_displayedCursor, "cursor*", IV_NONE,
     NAME_internal, "Currently displayed cursor"),
  SV(NAME_inputFocus, "bool", IV_GET|IV_STORE, inputFocusWindow,
     NAME_focus, "Window has input focus"),
  SV(NAME_keyboardFocus, "graphical*", IV_GET|IV_STORE, keyboardFocusWindow,
     NAME_focus, "Graphical in focus of keyboard events"),
  IV(NAME_focus, "graphical*", IV_GET,
     NAME_focus, "Graphical in focus"),
  IV(NAME_focusRecogniser, "recogniser*", IV_GET,
     NAME_focus, "Recogniser in focus"),
  SV(NAME_focusCursor, "cursor*", IV_GET|IV_STORE, focusCursorWindow,
     NAME_cursor, "Cursor while there is a focus"),
  IV(NAME_focusButton, "[button_name]*", IV_GET,
     NAME_focus, "Button that should terminate focus"),
  IV(NAME_focusEvent, "event*", IV_GET,
     NAME_focus, "<-current_event when ->focus was set"),
  IV(NAME_scrollOffset, "point", IV_NONE,
     NAME_internal, "How much the window is scrolled"),
  IV(NAME_fixedGraphicals, "chain", IV_GET,
     NAME_organisation, "Graphicals that do not scroll"),
  IV(NAME_popup, "popup*", IV_BOTH,
     NAME_menu, "Popup-menu of the window"),
  IV(NAME_currentEvent, "event*", IV_GET,
     NAME_event, "Event being processed now"),
  IV(NAME_sensitive, "bool", IV_BOTH,
     NAME_event, "Window accepts events"),
  IV(NAME_restrictScroll, "bool", IV_BOTH,
     NAME_scroll, "If @on, clamp scrolling to <-bounding_box"),
  IV(NAME_subpixelEvents, "bool", IV_BOTH,
     NAME_event, "If @on, event positions in this window keep fractions"),
  IV(NAME_smoothScroll, "bool", IV_BOTH,
     NAME_event, "If @on, wheel events report fractions of a notch"),
  SV(NAME_background, "[colour]", IV_GET|IV_STORE, backgroundWindow,
     NAME_appearance, "Background colour or pattern"),
  IV(NAME_hasPointer, "bool", IV_BOTH,
     NAME_event, "If @on, pointer (mouse) is in window"),
  SV(NAME_selectionFeedback, "{invert,handles,colour}|elevation|colour*",
     IV_GET|IV_STORE, selectionFeedbackWindow,
     NAME_appearance, "How <-selected graphicals are visualised"),
  IV(NAME_changesData, "alien:UpdateArea", IV_NONE,
     NAME_repaint, "Summary info for redraw"),
  IV(NAME_wsRef, "alien:WsRef", IV_NONE,
     NAME_windowSystem, "Window-System reference")
};

/* Send Methods */


static senddecl send_window[] =
{ SM(NAME_destroy, 0, NULL, destroyWindow,
     DEFAULT, "->destroy associated frame"),
  SM(NAME_key, 1, "key=name", keyWindow,
     NAME_accelerator, "Offer accelerator key to my graphicals"),
  SM(NAME_device, 1, "device*", deviceWindow,
     DEFAULT, "Display window on device, take care of <-decoration"),
  SM(NAME_displayed, 1, "bool", displayedWindow,
     DEFAULT, "(Un)display window, take care of <-decoration"),
  SM(NAME_flush, 0, NULL, flushWindow,
     DEFAULT, "Update graphicals in this window immediately"),
  SM(NAME_free, 0, NULL, freeWindow,
     DEFAULT, "->free associated frame"),
  SM(NAME_geometry, 4, T_geometry, geometryWindow,
     DEFAULT, "Resize window inside its frame"),
  SM(NAME_initialise, 3, T_initialise, initialiseWindow,
     DEFAULT, "Create from label, size and display"),
  SM(NAME_move, 1, "point", positionGraphical,
     DEFAULT, "Move origin to argument"),
  SM(NAME_reparent, 0, NULL, reparentWindow,
     DEFAULT, "If no longer related to the window, ->uncreate"),
  SM(NAME_requestGeometry, 4, T_geometry, requestGeometryWindow,
     DEFAULT, "Resize window inside its frame"),
  SM(NAME_reset, 0, NULL, resetWindow,
     DEFAULT, "Reset window after an abort"),
  SM(NAME_unlink, 0, NULL, unlinkWindow,
     DEFAULT, "Destroy related window-system resources"),
  SM(NAME_x, 1, "int", xGraphical,
     DEFAULT, "Move graphical horizontally"),
  SM(NAME_y, 1, "int", yGraphical,
     DEFAULT, "Move graphical vertically"),
  SM(NAME_colour, 1, "[colour]", colourWindow,
     DEFAULT, "Default colour of graphicals"),
  SM(NAME_pen, 1, "0..", penWindow,
     DEFAULT, "Thickness of line around window"),
  SM(NAME_position, 1, "point", positionGraphical,
     DEFAULT, "Position in <-frame"),
  SM(NAME_typed, 2, T_typed, typedWindow,
     NAME_accelerator, "Handle accelerator (delegate to <-frame)"),
  SM(NAME_decorate, 6, T_decorate, decorateWindow,
     NAME_appearance, "Embed window for scrollbars, etc."),
  SM(NAME_windowLabel, 1, "char_array", windowLabelWindow,
     NAME_appearance, "Title a client of this window asked for"),
  SM(NAME_foreground, 1, "[colour]", colourWindow,
     NAME_appearance, "Set foreground colour"),
  SM(NAME_displayFixed, 2, T_displayFixed, displayFixedWindow,
     NAME_organisation, "Display a graphical that does not scroll"),
  SM(NAME_erase, 1, "graphical", eraseWindow,
     NAME_organisation, "Remove a graphical, scrolling or not"),
  SM(NAME_resize, 0, NULL, resizeWindow,
     NAME_area, "Execute <-resize_message"),
  SM(NAME_catchAll, 2, T_catchAll, catchAllWindowv,
     NAME_delegate, "Handle frame methods when no frame is present"),
  SM(NAME_postEvent, 1, "event", postEventWindow,
     NAME_event, "Handle event"),
  SM(NAME_grabPointer, 1, "bool", grabPointerWindow,
     NAME_event, "Grab pointer (mouse) events"),
  SM(NAME_focus, 4, T_focus, focusWindow,
     NAME_focus, "Forward events to graphical"),
  SM(NAME_ComputeDesiredSize, 0, NULL, ComputeDesiredSizeWindow,
     NAME_layout, "Compute the desired size (no-op)"),
  SM(NAME_above, 1, "window|tile", aboveWindow,
     NAME_layout, "Put me above argument"),
  SM(NAME_below, 1, "window|tile", belowWindow,
     NAME_layout, "Put me below argument"),
  SM(NAME_left, 1, "window|tile", leftWindow,
     NAME_layout, "Put me left of argument"),
  SM(NAME_right, 1, "window|tile", rightWindow,
     NAME_layout, "Put me right of argument"),
  SM(NAME_create, 1, "[window]", createWindow,
     NAME_open, "Create associated window-system structure"),
  SM(NAME_Create, 1, "[window]", createWindow,
     NAME_open, "Create associated window-system structure (internal)"),
  SM(NAME_open, 2, T_open, openWindow,
     NAME_open, "Open associated frame on the display"),
  SM(NAME_openCentered, 3, T_confirmCentered, openCenteredWindow,
     NAME_open, "Open frame centered around point"),
  SM(NAME_uncreate, 0, NULL, uncreateWindow,
     NAME_open, "Destroy associated window-system structure"),
  SM(NAME_pointer, 1, "point", pointerWindow,
     NAME_pointer, "Move the pointer relative to window"),
  SM(NAME_redraw, 1, "[area]", redrawWindow,
     NAME_repaint, "Redraw (area of) the window"),
  SM(NAME_pdf, 2, T_pdf, pdfWindow,
     NAME_print, "Save PDF of the full window contents to file"),
  SM(NAME_svg, 2, T_pdf, svgWindow,
     NAME_print, "Save SVG of the full window contents to file"),
  SM(NAME_flash, 2, T_flash, flashWindow,
     NAME_report, "Flash (part of) the window"),
  SM(NAME_bubbleScrollBar, 1, "scroll_bar", bubbleScrollBarWindow,
     NAME_scroll, "Update bubble of given scroll_bar object"),
  SM(NAME_changedUnion, 4, T_changedUnion, changedUnionWindow,
     NAME_scroll, "Bounding box of content changed"),
  SM(NAME_updateScrollBarValues, 0, NULL, updateScrollbarValuesWindow,
     NAME_update, "Request scroll_bar update"),
  SM(NAME_normalise, 2, T_normalise, normaliseWindow,
     NAME_scroll, "Ensure area|graphical|chain is visible"),
  SM(NAME_scrollHorizontal, 4, T_scrollHV, scrollHorizontalWindow,
     NAME_scroll, "Trap message from horizontal scrollbar"),
  SM(NAME_scrollTo, 1, "point", scrollToWindow,
     NAME_scroll, "Make point top-left of window"),
  SM(NAME_scrollVertical, 4, T_scrollHV, scrollVerticalWindow,
     NAME_scroll, "Trap message from vertical scrollbar"),
  SM(NAME_expose, 0, NULL, exposeWindow,
     NAME_stacking, "Expose (raise) related frame"),
  SM(NAME_hide, 0, NULL, hideWindow,
     NAME_stacking, "Hide (lower) related frame"),
  SM(NAME_compute, 0, NULL, computeWindow,
     NAME_update, "Recompute window")
};

/* Get Methods */

static getdecl get_window[] =
{ GM(NAME_containedIn, 0, "frame|device", NULL, getContainedInWindow,
     DEFAULT, "Frame/graphical device I'm contained in"),
  GM(NAME_convert, 1, "window", "graphical", getConvertWindow,
     DEFAULT, "Return graphical's <-window"),
  GM(NAME_frame, 1, "frame", "create=[bool]", getFrameWindow,
     DEFAULT, "Frame of window (create if not there)"),
  GM(NAME_tile, 0, "tile", NULL, getTileWindow,
     DEFAULT, "Tile of window (create if not there)"),
  GM(NAME_tileManager, 0, "object", NULL, getTileManagerWindow,
     NAME_layout, "Frame or device managing my tile"),
  GM(NAME_userWindow, 0, "window", NULL, getUserWindowWindow,
     NAME_client, "Self.  Refined in window_decorator"),
  GM(NAME_foreground, 0, "colour", NULL, getForegroundWindow,
     NAME_appearance, "Get foreground colour"),
  GM(NAME_image, 0, "image", NULL, getImageWindow,
     NAME_conversion, "Image with the pixels of the window"),
  GM(NAME_changesArea, 0, "area*", NULL, getChangesAreaWindow,
     NAME_repaint, "AABB of pending damage rectangles, or fail if none"),
  GM(NAME_boundingBox, 0, "area", NULL, getBoundingBoxWindow,
     NAME_area, "Union of graphicals"),
  GM(NAME_member, 1, "graphical", "name", getMemberWindow,
     NAME_organisation, "Find a graphical of mine by name, fixed or not"),
  GM(NAME_contains, 0, "chain", NULL, getContainsWindow,
     DEFAULT, "Graphicals of mine, fixed or not"),
  GM(NAME_contentArea, 0, "area", NULL, getContentAreaWindow,
     NAME_scroll, "<-visible less the scrollbars I display myself"),
  GM(NAME_visible, 0, "area", NULL, getVisibleWindow,
     NAME_area, "New area representing visible part"),
  GM(NAME_size, 0, "size", NULL, getSizeGraphical,
     NAME_area, "New size representing size (avoid class-variable)"),
  GM(NAME_displayedCursor, 0, "cursor*", NULL, getDisplayedCursorDevice,
     NAME_cursor, "Currently displayed cursor"),
  GM(NAME_confirm, 2, "any", T_confirm, getConfirmWindow,
     NAME_modal, "Run sub event-loop until ->return"),
  GM(NAME_confirmCentered, 3, "any", T_confirmCentered,
     getConfirmCenteredWindow,
     NAME_modal, "->confirm with frame centered around point")
};

/* Resources */

static classvardecl rc_window[] =
{ RC(NAME_background,        "colour",  "@_graph_bg", NULL),
  RC(NAME_cursor,            "cursor",        "arrow",                       NULL),
  RC(NAME_pen,               "0..",	      "@_win_pen",                   NULL),
  RC(NAME_selectionHandles,  RC_REFINE,	      "@nil",			 NULL),
  RC(NAME_size,		 "size",	      "size(200,100)",               NULL),
  RC(NAME_selectionFeedback, NULL,            "colour",                      NULL),
  RC(NAME_restrictScroll,    "bool",          "@off",                        NULL),
  RC(NAME_subpixelEvents,    "bool",          "@off",
     "If @on, event positions in this window keep fractions"),
  RC(NAME_smoothScroll,      "bool",          "@off",
     "If @on, wheel events report fractions of a notch")
};

/* Class Declaration */

static Name window_termnames[] = { NAME_name };

ClassDecl(window_decls,
          var_window, send_window, get_window, rc_window,
          1, window_termnames);


status
makeClassWindow(Class class)
{ declareClass(class, &window_decls);
  setLoadStoreFunctionClass(class, loadWindow, storeWindow);

  delegateClass(class, NAME_frame);
  delegateClass(class, NAME_tile);
  delegateClass(class, NAME_decoration); /* label, scrollbars */
  cloneStyleClass(class, NAME_none);
  saveStyleVariableClass(class, NAME_device, NAME_normal);
  saveStyleVariableClass(class, NAME_currentEvent, NAME_nil);
  saveStyleVariableClass(class, NAME_focusEvent, NAME_nil);
  setRedrawFunctionClass(class, redrawAreaWindow);

  WindowTable = createHashTable(toInt(32), NAME_none);
  grabbedWindows = globalObject(NAME_grabbedWindows, ClassChain, EAV);

  succeed;
}
