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

#include <h/kernel.h>
#include <h/graphics.h>
#include <win/display.h>
#include <evt/event.h>
#include <evt/inputdevice.h>
#include <gra/visual.h>
#include <win/displaymgr.h>
#include <win/frame.h>
					/* generated from Makefile */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Create a display.  The display is not yet opened.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static status
initialiseDisplay(DisplayObj d, Name name, Area a)
{ DisplayManager dm = TheDisplayManager();

  assign(d, name,		name);
  assign(d, number,		DEFAULT);
  assign(d, primary,		DEFAULT);
  assign(d, area,		a);
  assign(d, removed,		OFF);
  assign(d, frames,		newObject(ClassChain, EAV));
  assign(d, inspect_handlers,	dm->inspect_handlers);
  assign(d, display_manager,	dm);
  assign(d, busy_locks,		ZERO);
  assign(d, bell_sound,		NIL);
  obtainClassVariablesObject(d);

  appendDisplayManager(dm, d);

  succeed;
}


static DisplayObj
getConvertDisplay(Class class, Any obj)
{ DisplayObj d;

  if ( (d = getMemberDisplayManager(TheDisplayManager(), obj)) )
    answer(d);

  if ( isDefault(obj) )
    answer(CurrentDisplay(obj));

  if ( instanceOfObject(obj, ClassVisual) )
    answer(get(obj, NAME_display, EAV));

  fail;
}


static status
unlinkDisplay(DisplayObj d)
{ if ( notNil(d->display_manager) )	/* NIL if ->initialise failed */
    deleteDisplayManager(d->display_manager, d);
  ws_close_display(d);

  succeed;
}


/* A hotplug display was removed.  Its frames move to the display the
   window system reports for them or else the primary display.  If there
   is no other display, d stays as parking place for its frames, so
   there is always a display.  ->removed is sent again to removed
   displays after a display is added and when the last frame leaves a
   removed display.  Moving the last frame may re-enter this method and
   free d, hence the code reference.

   A frame that is not yet created is normally not in d->frames, but it
   does refer to d, so we cannot simply free d.  Instead, we
   disconnect it and leave freeing to the reference count.  Such a frame
   moves to a live display when it is created.
*/

static status
removedDisplay(DisplayObj d)
{ DisplayObj live;

  assign(d, removed, ON);
  live = getPrimaryDisplayManager(d->display_manager);
  if ( live && isOff(live->removed) )
  { addCodeReference(d);
    ws_rehome_frames_display(d, live);
    if ( !isFreedObj(d) && emptyChain(d->frames) )
    { deleteDisplayManager(d->display_manager, d);
      ws_close_display(d);
    }
    if ( !isFreedObj(d) )		/* before dropping our reference */
    { freeableObj(d);
    }
    delCodeReference(d);
  }

  succeed;
}


static status
pollDimensionsDisplay(DisplayObj d)
{ return ws_poll_dimensions_display(d);
}

static status
eventQueuedDisplay(DisplayObj d)
{ RedrawDisplayManager(d->display_manager);

  return ws_events_queued_display(d);
}


status
dispatchDisplay(DisplayObj d)
{ answer(dispatchDisplayManager(d->display_manager, DEFAULT, DEFAULT));
}


static status
screenSaverDisplay(DisplayObj d, BoolObj val)
{ if ( val == ON )
    ws_activate_screen_saver(d);
  else
    ws_deactivate_screen_saver(d);

  succeed;
}


static status
screenKeyboardDisplay(DisplayObj d, Name mode)
{ if ( isDefault(mode) )
    mode = NAME_auto;
  ws_set_screen_keyboard(d, mode);
  succeed;
}


static BoolObj
getHasScreenKeyboardSupportDisplay(DisplayObj d)
{ answer(ws_has_screen_keyboard_support(d) ? ON : OFF);
}


static BoolObj
getScreenKeyboardShownDisplay(DisplayObj d)
{ answer(ws_screen_keyboard_shown(d) ? ON : OFF);
}


/* The sound ->bell plays: the file of display.bell_sound or else a tone
 * of display.bell_pitch and display.bell_duration.  We keep the sound of
 * a file in <-bell_sound, so we only load it again if the file changes.
 * Making a tone is cheap.
 */

static Sound
getBellSoundDisplay(DisplayObj d)
{ Any file = getClassVariableValueObject(d, NAME_bellSound);
  Sound s = d->bell_sound;

  if ( instanceOfObject(file, ClassFile) )
  { if ( notNil(s) && s->file == file )
      answer(s);
    if ( (s = newObject(ClassSound, file, EAV)) )
    { assign(d, bell_sound, s);
      answer(s);
    }
  }

  Int pitch    = getClassVariableValueObject(d, NAME_bellPitch);
  Any duration = getClassVariableValueObject(d, NAME_bellDuration);
  int p	       = isInteger(pitch) ? valInt(pitch) : 440;
  double secs  = isNum(duration) ? valNum(duration) : 0.2;

  TRY(s = newObject(ClassSound, EAV));
  assign(d, bell_sound, s);
  TRY(send(s, NAME_tone, toInt(p), CtoReal(secs), EAV));

  answer(s);
}


status
bellDisplay(DisplayObj d, Int vol)
{ Sound s;

  if ( isDefault(vol) )
    vol = getClassVariableValueObject(d, NAME_volume);
  TRY(s = getBellSoundDisplay(d));

  return send(s, NAME_play, toNum(valNum(vol)/100.0), EAV);
}


static Size
getSizeDisplay(DisplayObj d)
{ answer(getSizeArea(d->area));
}


static Int
getWidthDisplay(DisplayObj d)
{ answer(d->area->w);
}


static Int
getHeightDisplay(DisplayObj d)
{ answer(d->area->h);
}


static Int
getDepthDisplay(DisplayObj d)
{ answer(toInt(ws_depth_display(d)));
}

static Name
getSystemThemeDisplay(DisplayObj d)
{ answer(ws_get_system_theme_display(d));
}

static Name
getThemeDisplay(DisplayObj d)
{ Name theme;

  if ( (theme=getClassVariableValueObject(d, NAME_theme)) &&
       notDefault(theme) )
    return theme;

  return getSystemThemeDisplay(d);
}


status
hasVisibleFramesDisplay(DisplayObj d, BoolObj keep_alive)
{ if ( notNil(d->frames) )
  { Cell cell;

    for_cell(cell, d->frames)
    { FrameObj fr = cell->value;
      if ( !onFlag(fr, F_FREED|F_FREEING) )
      { if ( fr->status != NAME_unmapped && fr->status != NAME_hidden &&
	     (keep_alive != ON || get(fr, NAME_keepAlive, EAV) == ON) )
	  succeed;
      }
    }
  }

  fail;
}


		 /*******************************
		 *	SELECTION INTERFACE	*
		 *******************************/

static Any
getSelectionDisplay(DisplayObj d, Name which, Name target, Type type)
{ Any sel;

  if ( isDefault(which) )  which  = NAME_primary;
  if ( isDefault(target) ) target = NAME_text;
  if ( isDefault(type) )
    type = nameToType(target == NAME_image ? NAME_image : NAME_string);

  if ( (sel = ws_get_selection(d, which, target)) )
    answer(checkType(sel, type, NIL));

  fail;
}

		 /*******************************
		 *  SIMPLE SELECTION INTERFACE	*
		 *******************************/

/* Text may be put in the primary selection and the clipboard.  An
 * image or graphical only in the clipboard.
 */

static status
selectionDisplay(DisplayObj d, Name which, Any data)
{ if ( isDefault(which) )
    which = NAME_primary;

  if ( instanceOfObject(data, ClassCharArray) )
    return ws_selection_display(d, which, data);

  return ws_selection_object_display(d, which, data);
}


static status
copyDisplay(DisplayObj d, Any data)
{ status rc1 = FAIL;

  if ( instanceOfObject(data, ClassCharArray) )
    rc1 = send(d, NAME_selection, NAME_primary, data, EAV);
  status rc2 = send(d, NAME_selection, NAME_clipboard, data, EAV);

  return rc1 || rc2;
}


static Name
getPowerStateDisplay(DisplayObj d)
{ answer(ws_power_display(d, NULL, NULL));
}


static Int
getBatteryPercentDisplay(DisplayObj d)
{ int pct;

  ws_power_display(d, NULL, &pct);
  if ( pct >= 0 )
    answer(toInt(pct));

  fail;
}


static Int
getBatterySecondsDisplay(DisplayObj d)
{ int secs;

  ws_power_display(d, &secs, NULL);
  if ( secs >= 0 )
    answer(toInt(secs));

  fail;
}


static Chain
getPreferredLocalesDisplay(DisplayObj d)
{ answer(ws_preferred_locales_display(d));
}


static Chain
getSelectionTargetsDisplay(DisplayObj d, Name which)
{ return ws_selection_targets_display(d, isDefault(which) ? NAME_clipboard
							   : which);
}


static StringObj
getPasteDisplay(DisplayObj d, Name which)
{ if ( isDefault(which) )
    which = NAME_clipboard;

  return getSelectionDisplay(d, which, DEFAULT, DEFAULT);
}


		/********************************
		*        CONFIRM/INFORM		*
		********************************/

static status
create_confirmer(DisplayObj d)
{ Any p, m, h;

  if ( getAttributeObject(d, NAME_confirmer) )
    succeed;

  TRY( p = newObject(ClassWindow, DEFAULT, DEFAULT, d, EAV) );
  TRY( m = newObject(ClassText, CtoName(""), NAME_center, EAV) );
  TRY( h = newObject(ClassText, CtoName(""), NAME_center, EAV) );

  send(m, NAME_font, getClassVariableValueObject(d, NAME_labelFont), EAV);
  send(h, NAME_font, getClassVariableValueObject(d, NAME_valueFont), EAV);
  send(p, NAME_display, m, EAV);
  send(p, NAME_display, h, EAV);
  send(p, NAME_kind, NAME_popup, EAV);
  send(p, NAME_cursor, newObject(ClassCursor, NAME_mouse, EAV), EAV);
  send(p, NAME_border, toInt(3), EAV);
  send(p, NAME_pen, toInt(3), EAV);
  send(p, NAME_create, EAV);
  send(get(p, NAME_frame, EAV), NAME_border, ONE, EAV);

  send(p, NAME_recogniser,
          newObject(ClassHandler, NAME_button,
		    newObject(ClassMessage,
			      d, NAME_ConfirmPressed, Arg(1), EAV),
		    EAV),
       EAV);

  attributeObject(d, NAME_SeenDown, OFF);
  attributeObject(d, NAME_confirmer, p);
  attributeObject(p, NAME_helpText, h);
  attributeObject(p, NAME_messageText, m);

  succeed;
}


static status
ConfirmPressedDisplay(DisplayObj d, EventObj ev)
{ if ( isDownEvent(ev) )
    send(d, NAME_SeenDown, ON, EAV);
  else if ( isUpEvent(ev) )
  { if ( get(d, NAME_SeenDown, EAV) == ON )
    { Name code = getButtonEvent(ev);

      send(get(d, NAME_confirmer, EAV), NAME_return, code, EAV);
    } else
    { send(get(d, NAME_confirmer, EAV), NAME_grabPointer, OFF, EAV); /* HACK */
      send(get(d, NAME_confirmer, EAV), NAME_grabPointer, ON, EAV);
    }
  }

  succeed;
}


static Name
display_help(DisplayObj d, StringObj hlp, Name msg)
{ Any p;
  TextObj hlp_text, msg_text;
  int fx, fy, fw, fh, tx, ty;
  Name rval;

  create_confirmer(d);
  TRY( p        = getAttributeObject(d, NAME_confirmer) );
  TRY( hlp_text = getAttributeObject(p, NAME_helpText));
  TRY( msg_text = getAttributeObject(p, NAME_messageText));

  send(hlp_text, NAME_string, hlp, EAV);
  send(msg_text, NAME_string, msg, EAV);
  send(p, NAME_compute, EAV);

  fw = max(valInt(hlp_text->area->w), valInt(msg_text->area->w)) + 40;
  fh = valInt(hlp_text->area->h) + valInt(msg_text->area->h) + 50;
  getSizeDisplay(d);			/* initialise size argument */
  fx = (valInt(d->area->w) - fw) / 2;
  fy = (valInt(d->area->h) - fh) / 2;

  tx = (fw - 12 - valInt(hlp_text->area->w)) / 2;
  send(hlp_text, NAME_set, toInt(tx), toInt(20), DEFAULT, DEFAULT, EAV);
  tx = (fw - 12 - valInt(msg_text->area->w)) / 2;
  ty = valInt(hlp_text->area->h) + 30;
  send(msg_text, NAME_set, toInt(tx), toInt(ty), DEFAULT, DEFAULT, EAV);

  send(get(p, NAME_frame, EAV), NAME_set, toInt(fx), toInt(fy),
					toInt(fw), toInt(fh), EAV);

  send(d, NAME_SeenDown, OFF, EAV);
  send(p, NAME_show, ON, EAV);
  send(p, NAME_grabPointer, ON, EAV);
  rval = get(p, NAME_confirm, DEFAULT, ON, EAV);
  send(p, NAME_grabPointer, OFF, EAV);
  send(p, NAME_show, OFF, EAV);

  return rval;
}


status
confirmDisplay(DisplayObj d, Any client, CharArray title,
	       CharArray fmt, int argc, Any *argv)
{ StringObj message;
  ArgVector(av, argc+1);
  int i;
  Name button;

  av[0] = (Any) fmt;
  for(i=0; i<argc; i++)
    av[i+1] = argv[i];

  TRY(message = answerObjectv(ClassString, argc+1, av));

  switch( ws_message_box(client, title, (CharArray)message, MBX_CONFIRM) )
  { case MBX_OK:
      succeed;
    case MBX_CANCEL:
      fail;
    default:
    { Name msg;

      msg = CtoName("Press LEFT button to confirm, RIGHT button to cancel");
      TRY(button = display_help(d, message, msg));
      doneObject(message);

      if ( button == NAME_left )
	succeed;
    }
  }

  fail;
}


status
informDisplay(DisplayObj d, Any client, CharArray title,
	      CharArray fmt, int argc, Any *argv)
{ StringObj message;
  ArgVector(av, argc+1);
  int i;
  Name button;
  status rc = SUCCEED;

  av[0] = (Any) fmt;
  for(i=0; i<argc; i++)
    av[i+1] = argv[i];

  TRY(message = answerObjectv(ClassString, argc+1, av));

  switch( ws_message_box(client, title, (CharArray)message, MBX_INFORM) )
  { case MBX_NOTHANDLED:
    { Name msg;

      msg = CtoName("Press any button to remove message");
      if ( !(button = display_help(d, message, msg)) )
	rc = FAIL;
    }
  }
  doneObject(message);

  return rc;
}


static status
reportDisplay(DisplayObj d, Name kind, CharArray fmt, int argc, Any *argv)
{ status rc = SUCCEED;

  if ( kind == NAME_error || kind == NAME_inform )
  { ArgVector(av, argc+1);
    StringObj str;

    av[0] = isDefault(fmt) ? (CharArray) CtoName("") : fmt;
    copyArgs(argc, argv, &av[1]);
    TRY(str = answerObjectv(ClassString, argc+1, av));
    if ( kind == NAME_error )
      alertReporteeVisual(d);

    switch( ws_message_box(DEFAULT, DEFAULT, (CharArray)str, MBX_ERROR) )
    { case MBX_NOTHANDLED:
      { Name msg, button;

	msg = CtoName("Press any button to remove message");
	if ( !(button = display_help(d, str, msg)) )
	  rc = FAIL;
      }
    }
    doneObject(str);
  } else if ( kind == NAME_warning )
    alertReporteeVisual(d);

  return rc;
}


		 /*******************************
		 *		BUSY		*
		 *******************************/

status
busyCursorDisplay(DisplayObj d, CursorObj c, BoolObj block_events)
{ if ( !instanceOfObject(d, ClassDisplay) )
    succeed;

  if ( notNil(c) )
  { assign(d, busy_locks, add(d->busy_locks, ONE));

    if ( d->busy_locks == ONE )
    { Cell cell;

      for_cell(cell, d->frames)
	busyCursorFrame(cell->value, c, block_events);
    }
  } else
  { assign(d, busy_locks, sub(d->busy_locks, ONE));

    if ( valInt(d->busy_locks) < 0 )
      assign(d, busy_locks, ZERO);

    if ( d->busy_locks == ZERO )
    { Cell cell;

      for_cell(cell, d->frames)
	busyCursorFrame(cell->value, c, block_events);
    }
  }

  succeed;
}


		/********************************
		*          DEBUGGING		*
		********************************/

static status
inspectHandlerDisplay(DisplayObj d, Handler h)
{ return addChain(d->inspect_handlers, h);
}


status
inspectDisplay(DisplayObj d, Graphical gr, EventObj ev)
{ Handler h;

  for_chain(d->inspect_handlers, h,
	    { if ( isAEvent(ev, h->event) &&
		   forwardReceiverCode(h->message, gr, gr, ev, EAV) )
	      { DEBUG(NAME_inspect, Cprintf("Inspect %s succeeded on %s\n",
					    pp(ev->id), pp(h)));
		succeed;
	      }
	    })

  fail;
}


		/********************************
		*             VISUAL		*
		********************************/

static Chain
getContainsDisplay(DisplayObj d)
{ answer(d->frames);
}


static Any
getContainedInDisplay(DisplayObj d)
{ answer(d->display_manager);
}

		 /*******************************
		 *	 CLASS DECLARATION	*
		 *******************************/

/* Type declarations */

static char *T_initialise[] =
	{ "name=name", "area=area" };
static char *T_busyCursor[] =
        { "cursor=[cursor]*", "block_input=[bool]" };
static char *T_inform[] =
        { "for=[visual]", "title=[char_array]", "message=char_array", "any ..." };
static char *T_getSelection[] =
        { "which=[name]", "target=[name]", "type=[type]" };
static char *T_selection[] =
        { "which=[name]", "value=char_array|image|graphical" };

/* Instance Variables */

static vardecl var_display[] =
{ IV(NAME_name, "name", IV_BOTH,
     NAME_name, "Human name of the display"),
  IV(NAME_number, "int", IV_GET,
     NAME_name, "Numeric identity for <-geometry"),
  IV(NAME_primary, "bool", IV_BOTH,
     NAME_organisation, "@on if this is the primary display"),
  IV(NAME_area, "area", IV_GET,
     NAME_dimension, "Area occupied by this display"),
  IV(NAME_workArea, "area", IV_GET,
     NAME_dimension, "Area available for applications"),
  IV(NAME_removed, "bool", IV_NONE,
     NAME_organisation, "Display is removed, but not yet empty"),
  IV(NAME_frames, "chain", IV_GET,
     NAME_organisation, "Frames displayed on this display"),
  IV(NAME_inspectHandlers, "chain", IV_GET,
     NAME_event, "Handlers for inspector tools (shared by all displays)"),
  IV(NAME_foreground, "colour", IV_BOTH,
     NAME_appearance, "Windows default foreground colour"),
  IV(NAME_background, "colour", IV_BOTH,
     NAME_appearance, "Windows default background colour"),
  IV(NAME_displayManager, "display_manager", IV_GET,
     NAME_organisation, "The global display manager (@display_manager)"),
  IV(NAME_busyLocks, "0..", IV_NONE,
     NAME_event, "Lock count for ->busy_cursor"),
  IV(NAME_bellSound, "sound*", IV_NONE,
     NAME_report, "Sound of the last ->bell"),
  IV(NAME_wsRef, "alien:WsRef", IV_NONE,
     NAME_windowSystem, "Window-System reference")
};

/* Send Methods */

static Chain
getCamerasDisplay(DisplayObj d)
{ answer(ws_cameras());
}

static Chain
getSoundFileExtensionsDisplay(DisplayObj d)
{ answer(ws_sound_file_extensions());
}

static Chain
getImageSaveFormatsDisplay(DisplayObj d)
{ answer(ws_image_save_formats());
}

static Chain
getAnimationSaveFormatsDisplay(DisplayObj d)
{ answer(ws_animation_save_formats());
}

static Chain
getVideoDecodersDisplay(DisplayObj d)
{ answer(ws_video_codecs(false));
}

static Chain
getVideoEncodersDisplay(DisplayObj d)
{ answer(ws_video_codecs(true));
}

static Name
getVideoBackendDisplay(DisplayObj d)
{ answer(ws_video_backend());
}

static char *T_sdlTestGamepad[] =
        { "action={attach,detach,button,axis}", "control=[name]",
	  "value=[num]" };

static senddecl send_display[] =
{ SM(NAME_initialise, 2, T_initialise, initialiseDisplay,
     DEFAULT, "Create from name and area"),
  SM(NAME_unlink, 0, NULL, unlinkDisplay,
     DEFAULT, "Remove from display_manager"),
  SM(NAME_removed, 0, NULL, removedDisplay,
     NAME_oms, "Hotplug display was removed"),
  SM(NAME_pollDimensions, 0, NULL, pollDimensionsDisplay,
     NAME_dimension, "Query the OS for possible changes"),
  SM(NAME_busyCursor, 2, T_busyCursor, busyCursorDisplay,
     NAME_event, "Define (temporary) cursor for all frames on the display"),
  SM(NAME_dispatch, 0, NULL, dispatchDisplay,
     NAME_event, "Dispatch events for 1/4th second"),
  SM(NAME_eventQueued, 0, NULL, eventQueuedDisplay,
     NAME_event, "Test if there are X-events waiting"),
  SM(NAME_inspectHandler, 1, "handler", inspectHandlerDisplay,
     NAME_event, "Register handler for inspect tool"),
  SM(NAME_ConfirmPressed, 1, "event", ConfirmPressedDisplay,
     NAME_internal, "Handle confirmer events"),
  SM(NAME_bell, 1, "volume=[0..100]", bellDisplay,
     NAME_report, "Play <-bell_sound at volume"),
  SM(NAME_confirm, 4, T_inform, confirmDisplay,
     NAME_report, "Test if the user confirms string"),
  SM(NAME_inform, 4, T_inform, informDisplay,
     NAME_report, "Inform the user of something"),
  SM(NAME_report, 3, T_report, reportDisplay,
     NAME_report, "Report message using ->inform"),
  SM(NAME_selection, 2, T_selection, selectionDisplay,
     NAME_selection, "Set the selection to text, an image or a graphical"),
  SM(NAME_copy, 1, "char_array|image|graphical", copyDisplay,
     NAME_selection, "Copy to selection and cut_buffer"),
  SM(NAME_screenSaver, 1, "bool", screenSaverDisplay,
     NAME_power, "Activate (@on) or deactivate (@off) screensaver"),
  SM(NAME_screenKeyboard, 1, "[{auto,on,off}]", screenKeyboardDisplay,
     NAME_event, "Policy for the on-screen keyboard on text-input focus"),
  SM(NAME_sdlTestGamepad, 3, T_sdlTestGamepad, ws_test_gamepad,
     NAME_test, "Drive a virtual gamepad (testing)"),
  SM(NAME_hasVisibleFrames, 1, "keep_alive=[bool]", hasVisibleFramesDisplay,
     NAME_organisation, "True if there is a visible (keep_alive) frame")
};

/* Get Methods */

static getdecl get_display[] =
{ GM(NAME_containedIn, 0, "display_manager", NULL, getContainedInDisplay,
     DEFAULT, "Display manager"),
  GM(NAME_contains, 0, "chain", NULL, getContainsDisplay,
     DEFAULT, "Chain with frames contained"),
  GM(NAME_convert, 1, "display", "any", getConvertDisplay,
     DEFAULT, "Convert graphical or `host:display[.screen]'"),
  GM(NAME_depth, 0, "bits_per_pixel=int", NULL, getDepthDisplay,
     NAME_colour, "Number of bits/pixel"),
  GM(NAME_systemTheme, 0, "{light,dark}",
     NULL, getSystemThemeDisplay,
     NAME_colour, "The OS system theme"),
  GM(NAME_theme, 0, "name", NULL, getThemeDisplay,
     NAME_colour, "Use specified or OS theme"),
  GM(NAME_height, 0, "int", NULL, getHeightDisplay,
     NAME_dimension, "Height of the display in pixels"),
  GM(NAME_size, 0, "size", NULL, getSizeDisplay,
     NAME_dimension, "Size of the display"),
  GM(NAME_width, 0, "int", NULL, getWidthDisplay,
     NAME_dimension, "Width of the display in pixels"),
  GM(NAME_selection, 3, "any", T_getSelection, getSelectionDisplay,
     NAME_selection, "Query value of the primary selection or clipboard"),
  GM(NAME_selectionTargets, 1, "chain", "which=[{primary,clipboard}]",
     getSelectionTargetsDisplay,
     NAME_selection, "MIME types of the data in the selection"),
  GM(NAME_paste, 1, "string", "which=[{primary,clipboard}]", getPasteDisplay,
     NAME_selection, "Simple interface to get clipboard value"),
  GM(NAME_hasScreenKeyboardSupport, 0, "bool", NULL,
     getHasScreenKeyboardSupportDisplay,
     NAME_event, "@on if SDL reports on-screen keyboard support"),
  GM(NAME_screenKeyboardShown, 0, "bool", NULL,
     getScreenKeyboardShownDisplay,
     NAME_event, "@on if the on-screen keyboard is currently shown"),
  GM(NAME_inputDevices, 0, "chain", NULL, getInputDevicesDisplay,
     NAME_event, "Chain of known input devices"),
  GM(NAME_sdlTestGamepad, 1, "num", "{rumble_low,rumble_high,red,green,blue}",
     ws_test_gamepad_output,
     NAME_test, "Output sent to the virtual gamepad (testing)"),
  GM(NAME_powerState, 0, "{unknown,on_battery,no_battery,charging,charged}",
     NULL, getPowerStateDisplay,
     NAME_power, "Whether the system runs on a battery"),
  GM(NAME_batteryPercent, 0, "0..100", NULL, getBatteryPercentDisplay,
     NAME_power, "Charge of the battery; fails if unknown"),
  GM(NAME_batterySeconds, 0, "int", NULL, getBatterySecondsDisplay,
     NAME_power, "Seconds the battery lasts; fails if unknown"),
  GM(NAME_preferredLocales, 0, "chain", NULL, getPreferredLocalesDisplay,
     NAME_language, "The user's preferred locales, e.g., en_US"),
  GM(NAME_bellSound, 0, "sound", NULL, getBellSoundDisplay,
     NAME_report, "Sound played by ->bell"),
  GM(NAME_soundFileExtensions, 0, "chain", NULL, getSoundFileExtensionsDisplay,
     NAME_sound, "Extensions of the sound files that can be loaded"),
  GM(NAME_imageSaveFormats, 0, "chain", NULL, getImageSaveFormatsDisplay,
     NAME_image, "Formats image->save can write"),
  GM(NAME_animationSaveFormats, 0, "chain", NULL,
     getAnimationSaveFormatsDisplay,
     NAME_image, "Formats animation->save can write"),
  GM(NAME_videoDecoders, 0, "chain", NULL, getVideoDecodersDisplay,
     NAME_video, "Common codecs class video can play"),
  GM(NAME_videoEncoders, 0, "chain", NULL, getVideoEncodersDisplay,
     NAME_video, "Common codecs class video_writer can write"),
  GM(NAME_videoBackend, 0, "name*", NULL, getVideoBackendDisplay,
     NAME_video, "Library used for video: ffmpeg, media_foundation, ..."),
  GM(NAME_cameras, 0, "chain", NULL, getCamerasDisplay,
     NAME_video, "Names of the available cameras"),
  GM(NAME_gamepads, 0, "chain", NULL, getGamepadsDisplay,
     NAME_event, "Connected gamepads; enables gamepad events"),
};

/* Resources */

static classvardecl rc_display[] =
{ RC(NAME_theme, "[name]", "@default",
     "SWI-Prolog theme library to load"),
  RC(NAME_background, "colour", "ui_window_background",
     "Default background for windows"),
  RC(NAME_foreground, "colour", "ui_window_foreground",
     "Default foreground for windows"),
  RC(NAME_labelFont, "font", "label",
     "Label font for confirm/inform"),
  RC(NAME_valueFont, "font", "normal",
     "Text font for confirm/inform"),
  RC(NAME_nativeFileDialog, "bool", "@on",
     "@on: library(find_file) uses the file dialog of the desktop"),
  RC(NAME_volume, "0..100", "20",
     "Default volume of ->bell"),
  RC(NAME_bellPitch, "20..20000", "440",
     "Frequency of ->bell in Hz"),
  RC(NAME_bellDuration, "num", "0.2",
     "Length of ->bell in seconds"),
  RC(NAME_bellSound, "file*", "@nil",
     "Sound file ->bell plays instead of a tone")
};

/* Class Declaration */

static Name display_termnames[] = { NAME_name };

ClassDecl(display_decls,
          var_display, send_display, get_display, rc_display,
          1, display_termnames);

status
makeClassDisplay(Class class)
{ declareClass(class, &display_decls);
  saveStyleClass(class, NAME_external);
  cloneStyleClass(class, NAME_none);

  /* @colour_display is always true now */
  globalObject(NAME_colourDisplay, ClassAnd, EAV);

  succeed;
}
