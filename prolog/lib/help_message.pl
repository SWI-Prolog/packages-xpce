/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org/packages/xpce/
    Copyright (c)  1997-2011, University of Amsterdam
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

:- module(pce_help_messages, []).
:- use_module(library(pce)).

:- pce_global(@help_message_window, make_help_message_window).

make_help_message_window(W) :-
    new(W, help_message_window),
    send(W, lock_object, @on).

:- pce_begin_class(help_message_window, dialog,
                   "Window to display <-help_message").

class_variable(background, colour, ui_tooltip_background,
               "Balloon background").
class_variable(colour, colour, ui_tooltip_foreground,
               "Balloon text colour").
class_variable(border_colour, colour, ui_separator,
               "Colour of the outline of the balloon").
class_variable(radius, '0..', 4,
               "Radius of the corners").
:- if(current_prolog_flag(apple, true)). % the system adds a shadow
class_variable(shadow, 'shadow*', @nil,
               "Drop shadow (needs a compositor)").
:- else.
class_variable(shadow, 'shadow*', shadow(0, 2, 6, colour(@default, 0, 0, 0, 90)),
               "Drop shadow (needs a compositor)").
:- endif.

variable(handler,       handler,        get, "Handler for intercept").
variable(key_handler,   handler,        get, "Hide on a key").
variable(message,       'string|graphical*', get,
         "Currently displayed message").
variable(content,       graphical*,     get,
         "Graphical shown instead of the label").
variable(balloon,       box,            get,
         "Background and outline").

%   The balloon is a box, drawn below the text, that has an outline and, if
%   the window can be transparent, rounded corners and a shadow.  In this
%   case the window is larger than the balloon to make room for the shadow.

%   As tooltips elsewhere, a key hides the balloon.  The key is not
%   consumed: ->key_hide fails.

initialise(W) :->
    send(W, slot, handler,
         handler(mouse, message(W, try_hide, @event))),
    send(W, slot, key_handler,
         handler(keyboard, message(W, key_hide))),
    send_super(W, initialise),
    get(W, frame, Frame),
    send(Frame, protect),               % reused: not destroyed with the
    send(Frame, kind, popup),           % frame it is transient for
    send(Frame, sensitive, @off),
    send(Frame?tile, border, 0),
    send(W, pen, 0),
    send(W, slot, balloon, new(Balloon, box)),
    get(W, class_variable_value, border_colour, Border),
    send(Balloon, colour, Border),
    send(W, display, Balloon),
    send(W, display, new(L, label(feedback, '', normal))),
    send(L, auto_align, @off),
    send(L, length, 0),
    send(W, content_colours, @nil),
    send(Frame, create).

%   Do not leave the handler behind if the window is freed anyway.

unlink(W) :->
    (   get(W, display, D),
        D \== @nil
    ->  delete_handlers(W, D)
    ;   true
    ),
    send_super(W, unlink).

delete_handlers(W, D) :-
    get(W, handler, H),
    get(W, key_handler, KH),
    send(D?inspect_handlers, delete, H),
    send(D?inspect_handlers, delete, KH).


owner(W, Owner:[any]*) :->
    "Maintain hyperlink to the owner"::
    (   Owner == @nil
    ->  send(W, delete_hypers, owner)
    ;   Owner == @default
    ->  true                        % no change
    ;   new(_, help_hyper(Owner, W, help_baloon, owner))
    ).
owner(W, Owner:any) :<-
    get(W, hypered, owner, Owner).


%   The owner may be gone, e.g., closed from the keyboard while the
%   balloon was shown.  Then the balloon is hidden.
%
%   A move inside the owner updates the balloon and is then processed
%   as usual, so the owner can track the pointer, e.g., to highlight
%   what is below it.  A loc_still is not passed on, as that would open
%   the balloon again.

try_hide(W, Ev:event) :->
    (   get(W, owner, Owner),
        send(Ev, inside, Owner),
        (   send(Ev, is_a, loc_move)
        ;   send(Ev, is_a, loc_still)
        )
    ->  %send(@pce, format, '%O: Move/still event\n', Owner),
        get(W, message, OldMsg),
        (   get(Owner, help_message, tag, Ev, Msg)
        ->  %send(@pce, format, '%O: yielding %s\n', Owner, Msg),
            (   same_message(Msg, OldMsg)
            ->  (   send(Ev, is_a, loc_still)
                ->  send(W, adjust_position, Ev)
                ;   true
                )
            ;   send(W, feedback, Msg, Ev)
            )
        ;   (   get(W, message, @nil)
            ->  true
            ;   send(W, feedback, @nil, Ev)
            )
        ),
        \+ send(Ev, is_a, loc_move)        % normal processing of a move
    ;   send(W, owner, @nil),
        send(W, hide),
        fail                        % normal event-processing
    ).


same_message(Msg, Msg) :- !.
same_message(Msg, OldMsg) :-
    OldMsg \== @nil,
    send(Msg, instance_of, char_array),
    send(OldMsg, instance_of, char_array),
    send(Msg, equal, OldMsg).

hide(W) :->
    "Remove from the display"::
    send(W, transient_for, @nil),
    send(W, show, @off),
    send(W, remove_content),
    get(W, display, D),
    delete_handlers(W, D).

key_hide(W) :->
    "Hide on a key; fail, so the key is processed"::
    send(W, owner, @nil),
    send(W, hide),
    fail.


%   A message is a string, which is shown in the label, or a graphical,
%   which is shown instead of the label.  The graphical is not freed
%   when it is replaced: the owner that made it should keep it, so that
%   <-help_message returns the same graphical while the pointer moves
%   over the owner.

feedback(W, S:'string|graphical*', Ev:event, For:[any]*) :->
    "Display window holding string or graphical and grab pointer"::
    send(W, owner, For),
    send(W, slot, message, S),
    (   S == @nil
    ->  send(W, show, @off)
    ;   get(W, member, feedback, L),
        get(W, frame, Frame),
        (   get(Frame, status, window)  % a new message, e.g., of another
        ->  send(Frame, show, @off)     % browser item.  Reopen, as Wayland
        ;   true                        % does not show a popup that moves
        ),
        send(W, show_message, L, S),
        send(W, style_balloon, Ev),
        send(W?frame, fit),
        send(W, adjust_position, Ev),
        get(W, display, D),
        send(D, inspect_handler, W?handler),
        send(D, inspect_handler, W?key_handler)
    ).


show_message(W, L:label, S:'string|graphical') :->
    "Show S in the label L or, if it is a graphical, instead of L"::
    (   get(W, content, S)
    ->  true
    ;   send(W, remove_content)
    ),
    (   send(S, instance_of, graphical)
    ->  send(L, selection, ''),
        send(L, displayed, @off),
        send(W, display, S),
        send(W, slot, content, S),
        send(W, content_colours, S)
    ;   send(L, displayed, @on),
        send(L, selection, S),
        send(W, content_colours, @nil)
    ).

%   style_balloon(+Event) gives the balloon a shadow if the window can be
%   transparent and places it around the message.

style_balloon(W, Ev:event) :->
    "Place the balloon around the message"::
    get(W, balloon, Balloon),
    (   get(Ev, frame, Frame),
        get(Frame, transparent_popups, @on)
    ->  get(W, class_variable_value, radius, Radius),
        get(W, class_variable_value, shadow, Shadow),
        send(W, background, colour(@default, 0, 0, 0, 0))
    ;   Radius = 0,
        Shadow = @nil,
        send(W, background, Balloon?fill)
    ),
    send(Balloon, radius, Radius),
    send(Balloon, shadow, Shadow),
    shadow_margin(Shadow, Margin),
    send(W, border, size(Margin, Margin)),
    (   get(W, content, Content),
        Content \== @nil
    ->  true
    ;   get(W, member, feedback, Content)
    ),
    get(Content, area, area(_, _, CW, CH)),
    balloon_padding(PX, PY),
    send(Content, set, Margin+PX, Margin+PY), % place area, not the origin
    send(Balloon, set, Margin, Margin, CW+2*PX, CH+2*PY).

balloon_padding(7, 4).

%   Room needed for the shadow.

shadow_margin(@nil, 0) :-
    !.
shadow_margin(Shadow, Margin) :-
    get(Shadow, x_offset, DX),
    get(Shadow, y_offset, DY),
    get(Shadow, blur, Blur),
    get(Shadow, spread, Spread),
    Margin is max(abs(DX), abs(DY))+Blur+max(0, Spread)+1.

%   A figure that has a background needs it for its colours.  Use its
%   colours for the entire balloon.  Otherwise the margin shows as a thick
%   frame, e.g., if tooltips are dark while the figure is light.

content_colours(W, Content:graphical*) :->
    "Use the colours of Content if it has a background"::
    (   Content \== @nil,
        send(Content, instance_of, figure),
        get(Content, background, Background),
        send(Background, instance_of, colour)
    ->  get(Content, display_colour, Colour)
    ;   get(W, class_variable_value, background, Background),
        get(W, class_variable_value, colour, Colour)
    ),
    send(W, colour, Colour),
    send(W?balloon, fill, Background).

remove_content(W) :->
    "Remove the graphical shown instead of the label; do not free it"::
    get(W, content, Old),
    (   Old == @nil
    ->  true
    ;   send(W, slot, content, @nil),
        (   object(Old)
        ->  send(Old, device, @nil)
        ;   true
        )
    ).

adjust_position(W, Ev:event) :->
    "Fix the position of the feedback window"::
    get(Ev, frame, Frame),
    get(Ev, position, Frame, P),
    get(P, plus, point(5,5), Pt),       % the window must not be below the
                                        % pointer, including its shadow
    send(W, transient_for, Frame),
    send(W?frame, open, Pt).

:- pce_end_class.


attribute_name(tag,     help_tag).
attribute_name(summary, help_summary).

:- pce_extend_class(visual).

help_message(Gr, What:{tag,summary}, Msg:'string|graphical*') :->
    "Associate a help message, a string or a graphical"::
    attribute_name(What, AttName),
    (   Msg == @nil
    ->  send(Gr, delete_attribute, AttName)
    ;   send(Gr, attribute, AttName, Msg)
    ).
help_message(V, What:{tag,summary}, _Ev:[event],
             Msg:'string|graphical') :<-
    "Associated help message"::
    attribute_name(What, AttName),
    get(V, attribute, AttName, Msg).

tooltip(V, Msg:'string|graphical*') :->
    "Set the balloon text or graphical; same as ->help_message: tag"::
    send(V, help_message, tag, Msg).
tooltip(V, Msg:'string|graphical') :<-
    "The balloon text or graphical; same as <-help_message: tag"::
    get(V, help_message, tag, Msg).

:- pce_end_class.


:- pce_extend_class(graphical).

show_help_message(Gr, What:name, Ev:event) :->
    find_help_message(Gr, What, Ev, Owner, Msg),
    send(@help_message_window, feedback, Msg, Ev, Owner).


find_help_message(Gr, What, Ev, Gr, Msg) :-
    get(Gr, help_message, What, Ev, Msg),
    !.
find_help_message(Gr, What, Ev, Owner, Msg) :-
    get(Gr, contained_in, Container),
    find_help_message(Container, What, Ev, Owner, Msg).

:- pce_end_class.


:- pce_extend_class(menu).

help_message(Gr, What:{tag,summary}, Ev:[event], Msg:string) :<-
    "Fetch associated help message"::
    (   help_item(Gr, Ev, Item),
        get(Item, help_message, What, Msg)
    ->  true
    ;   get(Gr, get_super, help_message, What, Ev, Msg)
    ->  true
    ;   What == tag,                    % a cycle menu that is too narrow
        get(Gr, ellipsized_label, Label),
        new(Msg, string('%s', Label))
    ).

:- pce_end_class.

%   A cycle menu only shows the selected item

help_item(Menu, _, Item) :-
    get(Menu, kind, cycle),
    !,
    get(Menu, selection, Value),
    get(Menu, member, Value, Item).
help_item(Menu, Ev, Item) :-
    get(Menu, item_from_event, Ev, Item).


:- pce_extend_class(tab_stack).

%   A label that does not fit is shown shortened (see `tab_stack
%   ->label_room'); its tooltip is the full label.  The labels are drawn
%   by the tabs, so we find the one below the pointer.

help_message(TS, What:{tag,summary}, Ev:[event], Msg:string) :<-
    "The full label of a shortened tab label below the pointer"::
    (   What == tag,
        Ev \== @default,
        get(Ev, position, TS, point(X, Y)),
        get(TS?graphicals, find,
            and(message(@arg1, instance_of, tab),
                message(@prolog, label_at, @arg1, X, Y)),
            Tab),
        get(Tab, ellipsized_label, Label)
    ->  new(Msg, string('%s', Label))
    ;   get(TS, get_super, help_message, What, Ev, Msg)
    ).

:- pce_end_class.

:- public label_at/3.

label_at(Tab, X, Y) :-
    get(Tab, label_area, area(AX, AY, AW, AH)),
    get(Tab, area, area(TX, TY, _, _)),
    X >= TX+AX, X < TX+AX+AW,
    Y >= TY+AY, Y < TY+AY+AH.


:- pce_extend_class(list_browser).

help_message(LB, What:{tag,summary}, Ev:[event], Msg:'string|graphical') :<-
    "Fetch the help message of the item below the pointer"::
    (   Ev \== @default,
        get(LB, dict_item, Ev, Item),
        get(Item, help_message, What, Msg)
    ->  true
    ;   get(LB, get_super, help_message, What, Ev, Msg)
    ).

:- pce_end_class.


%   A dict_item is not a visual, so it does not inherit the help
%   messages above.

:- pce_extend_class(dict_item).

help_message(DI, What:{tag,summary}, Msg:string*) :->
    "Associate a help message"::
    attribute_name(What, AttName),
    (   Msg == @nil
    ->  send(DI, delete_attribute, AttName)
    ;   send(DI, attribute, AttName, Msg)
    ).
help_message(DI, What:{tag,summary}, Msg:string) :<-
    "Associated help message"::
    attribute_name(What, AttName),
    get(DI, attribute, AttName, Msg).

tooltip(DI, Msg:string*) :->
    "Set the balloon text; same as ->help_message: tag"::
    send(DI, help_message, tag, Msg).
tooltip(DI, Msg:string) :<-
    "The balloon text; same as <-help_message: tag"::
    get(DI, help_message, tag, Msg).

:- pce_end_class.


:- pce_begin_class(help_hyper, hyper,
                   "Hyper between help-balloon and owner").

unlink_from(H) :->
    "->hide the <-to part"::
    get(H, to, Part),
    (   object(Part)
    ->  send(Part, hide)
    ;   free(Part)
    ),
    free(H).

:- pce_end_class.

                 /*******************************
                 *           REGISTER           *
                 *******************************/

register_help_message_window :-
    send(@display, inspect_handler,
         handler(loc_still,
                 message(@receiver, show_help_message, tag, @event))),
    send(@display, inspect_handler,
         handler(help,
                 message(@receiver, show_help_message, summary, @event))).

:- initialization
   register_help_message_window.
