/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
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


:- module(overlay_toolbar, []).
:- use_module(library(pce)).
:- use_module(library(pce_icon_button), []).
:- use_module(library(help_message), []).
:- autoload(library(lists), [member/2]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(apply), [foldl/4]).
:- autoload(library(pce_util), [chain_list/2]).

/** <module> Row of small icons floating in a corner of a window

An overlay_toolbar is a row of icons on a rounded, translucent plate that
floats in the upper-right corner of a window, above what the window
shows.  It is displayed with `window ->display_fixed`, so it stays where
it is however the window is scrolled or what it shows is zoomed.  The
window places it again from its ->resize:

    send(W, display_fixed, new(TB, overlay_toolbar)),
    send(TB, append, overlay_tool(fit, 'tool/graph-fit.svg',
                                  message(W, fit), 'Fit in window')),
    send(TB, place).

A tool can be _inactive_, when its `active_when` condition fails, and
_selected_, when its `selected_when` condition succeeds.  Both are evaluated
with the tool as @arg1 on ->update, which the window sends whenever
what it shows has changed.  An inactive tool is drawn faint and ignores
clicks; a selected one is drawn on a pressed background, for a tool
that switches something on or that says which of several views is
shown.  The message of a tool gets the tool as @arg1.  A tool can open
a popup instead: give it the popup rather than a message.
*/

:- pce_begin_class(overlay_toolbar, device,
                   "Row of small icons in a corner of a window").

class_variable(plate_alpha, '0..255', 215,
               "Opacity of the plate behind the icons").

initialise(TB) :->
    "Create an empty toolbar"::
    send_super(TB, initialise),
    send(TB, display, new(B, box)),
    send(B, name, plate),
    send(B, radius, 7),
    send(TB, colours_changed).

colours_changed(TB) :->
    "Draw the plate in the colours of the theme"::
    get(TB, member, plate, B),
    get(TB, class_variable_value, plate_alpha, Alpha),
    get(@pce, convert, ui_window_background, colour, BG),
    get(@pce, convert, ui_separator, colour, Line),
    send(B, fill, colour(@default, BG?red, BG?green, BG?blue, Alpha)),
    send(B, colour, Line),
    send(TB?graphicals, for_all,
         if(message(@arg1, instance_of, overlay_tool),
            message(@arg1, colours_changed))).

append(TB, Tool:'overlay_tool|{separator}') :->
    "Add a tool or a separator at the right"::
    (   Tool == separator
    ->  get(@pce, convert, ui_separator, colour, Line),
        new(Gr, line(0, 0, 0, 0)),
        send(Gr, colour, Line),
        send(Gr, name, separator)
    ;   Gr = Tool
    ),
    send(TB, display, Gr),
    send(TB, arrange).

arrange(TB) :->
    "Put the members in a row on the plate"::
    get(TB, graphicals, Chain),
    chain_list(Chain, Grs),
    aggregate_all(max(H0), ( member(Gr, Grs),
                             send(Gr, instance_of, overlay_tool),
                             get(Gr, height, H0)
                           ), IH0),
    (   number(IH0) -> IH = IH0 ; IH = 22 ),
    Pad = 2, Gap = 1, SepGap = 4,
    foldl(place_member(Pad, IH, Gap, SepGap), Grs, Pad, X),
    get(TB, member, plate, B),
    W is X - Gap + Pad,
    H is IH + 2*Pad,
    send(B, set, 0, 0, W, H).

place_member(_, _, _, _, Gr, X, X) :-
    get(Gr, name, plate),
    !.
place_member(Pad, IH, Gap, SepGap, Gr, X0, X) :-
    get(Gr, name, separator),
    !,
    SX is X0 - Gap + SepGap,
    Y0 is Pad + 2, Y1 is Pad + IH - 2,
    send(Gr, points, SX, Y0, SX, Y1),
    X is SX + SepGap + 1.
place_member(Pad, _, Gap, _, Gr, X0, X) :-
    send(Gr, set, X0, Pad),
    get(Gr, width, W),
    X is X0 + W + Gap.

tools(TB, Tools:chain) :<-
    "My tools, from left to right"::
    get(TB?graphicals, find_all,
        message(@arg1, instance_of, overlay_tool), Tools).

tool(TB, Name:name, Tool:overlay_tool) :<-
    "Find a tool by its name"::
    get(TB, member, Name, Tool),
    send(Tool, instance_of, overlay_tool).

update(TB) :->
    "Re-evaluate whether the tools are active and selected"::
    send(TB?graphicals, for_all,
         if(message(@arg1, instance_of, overlay_tool),
            message(@arg1, update))).

%   ->place puts me in the upper-right corner of my window, to the left
%   of the grip that a pane of a pane_frame shows there.

place(TB) :->
    "Put me in the upper-right corner of my window"::
    (   get(TB, window, W),
        W \== @nil
    ->  get(W, visible, area(_, _, VW, _)),
        (   get(W?fixed_graphicals, find,
                and(@arg1 \== TB,
                    message(@arg1, instance_of, split_handle)),
                Grip)
        ->  get(Grip, width, GW),
            Inset is GW + 4
        ;   Inset = 0
        ),
        get(TB, width, TW),
        X is max(4, VW - Inset - TW - 4),
        send(TB, set, X, 4)
    ;   true
    ).

:- pce_end_class(overlay_toolbar).


:- pce_begin_class(overlay_tool, icon_button,
                   "Icon on an overlay_toolbar").

variable(message,   code*, both, "Sent with me as @arg1 when clicked").
variable(popup,     popup*, get, "Menu that a click opens instead").
variable(active_when,   code*, both, "Condition: I can be clicked").
variable(selected_when, code*, both, "Condition: I am drawn as pressed").
variable(is_active, bool,  get,  "Result of the last ->update").
variable(help,      name*, get,  "What I do, as shown on hover").

class_variable(inactive_opacity, '0.0..1.0', 0.3,
               "Opacity while I cannot be clicked").
class_variable(dim_opacity, '0.0..1.0', 0.75,
               "Opacity while the pointer is elsewhere").
class_variable(icon_size, size, size(18,18), "Size of the icon").

initialise(T, Name:name, Image:name, Message:'code|popup*',
           Help:[name], Active:[code]*, Selected:[code]*) :->
    "Create from name, icon file, message, help and conditions"::
    get(T, class_variable_value, icon_size, Size),
    send_super(T, initialise, Image, Size),
    get(T, member, bitmap, BM),
    send(BM, set, 2, 2),
    get(Size, width, IW), get(Size, height, IH),
    send(T, display, new(Sel, box(IW+4, IH+4))),
    send(Sel, name, selection),
    send(Sel, radius, 4),
    send(Sel, pen, 0),
    send(Sel, displayed, @off),
    send(Sel, hide),                    % behind the icon
    send(T, name, Name),
    (   send(Message, instance_of, popup)
    ->  send(T, slot, popup, Message),
        send(T, message, @nil)
    ;   send(T, slot, popup, @nil),
        send(T, message, Message)
    ),
    default(Active, @nil, A), send(T, active_when, A),
    default(Selected, @nil, S), send(T, selected_when, S),
    send(T, slot, is_active, @on),
    (   Help == @default
    ->  send(T, slot, help, @nil)
    ;   send(T, slot, help, Help),
        send(T, help_message, tag, Help)
    ),
    (   get(T, popup, Popup),
        Popup \== @nil
    ->  send(T, recogniser, popup_gesture(Popup, left))
    ;   send(T, recogniser,
             click_gesture(left, '', single, message(@receiver, execute)))
    ),
    send(T, colours_changed).

colours_changed(T) :->
    "Draw the selection in the colours of the theme"::
    send_super(T, colours_changed),
    get(T, member, selection, Sel),
    get(@pce, convert, ui_selection_background, colour, C),
    send(Sel, fill, colour(@default, C?red, C?green, C?blue, 110)).

execute(T) :->
    "Send my message if I am active"::
    (   get(T, is_active, @on),
        get(T, message, M),
        M \== @nil
    ->  send(M, forward, T),
        (   object(T),
            get(T, device, TB),
            send(TB, instance_of, overlay_toolbar)
        ->  send(TB, update)
        ;   true
        )
    ;   true
    ).

update(T) :->
    "Re-evaluate my conditions"::
    (   get(T, active_when, A),
        A \== @nil,
        \+ send(A, forward, T)
    ->  send(T, slot, is_active, @off)
    ;   send(T, slot, is_active, @on)
    ),
    (   get(T, selected_when, S),
        S \== @nil,
        send(S, forward, T)
    ->  Selected = @on
    ;   Selected = @off
    ),
    get(T, member, selection, Sel),
    send(Sel, displayed, Selected),
    send(T, hovered, @off).

hovered(T, Hovered:bool) :->
    "Come out fully while the pointer is on me, unless inactive"::
    (   get(T, is_active, @off)
    ->  get(T, class_variable_value, inactive_opacity, Opacity),
        send(T, opacity, Opacity)
    ;   send_super(T, hovered, Hovered)
    ).

:- pce_end_class(overlay_tool).
