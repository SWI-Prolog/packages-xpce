/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org/packages/xpce/
    Copyright (c)  2001-2024, University of Amsterdam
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

:- module(prolog_term_view,
          [ view_term/1,                % +Term
            view_term/2                 % +Term, +Attributes
          ]).
:- use_module(library(pce)).
:- use_module(library(help_message)).
:- use_module(library(pane_frame)).
:- use_module(library(pce_pin_button), []).
:- autoload(library(apply), [maplist/3, foldl/4]).
:- autoload(library(listing), [portray_clause/1, portray_clause/3]).
:- autoload(library(lists), [member/2, append/3]).
:- autoload(library(option), [option/2, option/3, merge_options/3]).
:- autoload(library(pairs), [pairs_values/2]).
:- autoload(library(pce_util), [send_list/3]).
:- autoload(library(pprint), [print_term/2]).
:- autoload(soft_ellipsis, [soft_ellipsis_text/5]).
:- autoload(term_markup, [data_ranges/2]).

/** <module> Graphical viewer for Prolog terms

This module implements an XPCE  widget   that  exploits  print_term/2 to
display a Prolog term. The widget provides   buttons to control the most
important options to control the output.

Large terms are abbreviated using ellipses.  Clicking an ellipsis shows what
it hides.  This prints the term again as it changes the layout, see
soft_ellipsis_text/5.  The layout also follows the width of the window.
*/


%!  view_term(@Term) is det.
%!  view_term(@Term, +Options) is det.
%
%   Display a Prolog term in  an   XPCE  window. Options defines the
%   following options:
%
%       * view(?Object)
%       XPCE object reference to create or re-use.
%       * open(+Boolean)
%       Send an ->open message to the XPCE object (default: =true=)
%       * expose(+Boolean)
%       Send an ->expose message to the XPCE object (default: =false)
%       * label(+Atom)
%       Name the tab the viewer sits in (default: =Term=)
%       * comment(+Text)
%       Say what is being shown on the status bar of the window
%       * write_options(+Options)
%       Initial values for the controls of the viewer.  Processed options are
%           - quoted(Bool)
%           - portray(Bool)
%             Both are `true` by default.
%           - max_depth(Count)
%           - max_length(Count)
%             Terms that are nested deeper and the elements of longer lists
%             are hidden by an ellipsis.  A max_depth of 0 (zero) shows the
%             entire term.  The defaults are the class variables `max_depth`
%             and `max_length` of class `term_viewer`.

view_term(Term) :-
    view_term(Term, []).

view_term(Term, _) :-                   % TBD: Turn into user hook!
    object(Term),
    !,
    auto_call(manpce),
    send(@manual, inspect, Term).
view_term(Term, Attributes0) :-
    defaults(Defs),
    merge_options(Attributes0, Defs, Attributes),
    tv(Term, Attributes).

defaults([ open(true),
           expose(false),
           write_options([])
         ]).

%   Open the window first as the layout depends on its width.

tv(Term, Opts) :-
    find_term_viewer(V, Opts),
    (option(open(true),Opts)          -> send(V, open)                ; true),
    (option(expose(true),Opts)        -> send(V, expose)              ; true),
    (option(label(Label),Opts)        -> send(V, label, Label)        ; true),
    option(write_options(WrtOpts), Opts),
    send(V, show_term, Term, WrtOpts),
    (option(comment(Comment),Opts)    -> send(V, comment, Comment)    ; true).

:- dynamic term_viewer/1 as volatile.

%!  find_term_viewer(-V, +Options) is det.
%
%   True when V is the specified or an un-pinned viewer.

find_term_viewer(V, Opts) :-
    option(view(V), Opts),
    !.
find_term_viewer(V, _Opts) :-
    term_viewer(V),
    get(V, pinned, @off),
    !.
find_term_viewer(V, _Opts) :-
    new(V, term_viewer).

%!  term_text(+Term, +Margin, +Expanded, -Text, -Ellipses, +Options) is det.
%
%   Text is the text to show for Term.  See soft_ellipsis_text/5 for Ellipses
%   and Expanded.  If Options has no max_depth(Depth), show the entire term.

term_text(Term, _Margin, _Expanded, Text, Ellipses, _Options) :-
    special_term(Term),
    !,
    Ellipses = [],
    with_output_to(string(Text), print_special(Term)).
term_text(Term, Margin, Expanded, Text, Ellipses, Options) :-
    (   option(max_depth(_), Options)
    ->  Abbreviate = true
    ;   Abbreviate = false
    ),
    soft_ellipsis_text(print_text(Abbreviate, Term, Margin), Expanded,
                       Text, Ellipses, Options).

print_text(Abbreviate, Term, Margin, Goal, WriteOptions0) :-
    WriteOptions = [ numbervars(true), attributes(portray),
                     spacing(next_argument)
                   | WriteOptions0
                   ],
    (   Abbreviate == true
    ->  AbbreviateOptions = [abbreviate(Goal)]
    ;   AbbreviateOptions = []
    ),
    (   clause_term(Term),
        acyclic_term(Term)
    ->  \+ \+ ( abbreviate_clause(Abbreviate, Goal, Term, Clause),
                portray_clause(current_output, Clause, WriteOptions)
              )
    ;   print_term(Term,
                   [ output(current_output),
                     right_margin(Margin),
                     tab_width(0),
                     write_options(WriteOptions)
                   | AbbreviateOptions
                   ])
    ).

%   Name the variables before hiding terms.  Otherwise names change if the
%   user expands an ellipsis.

abbreviate_clause(false, _, Term, Clause) :-
    !,
    Clause = Term.
abbreviate_clause(_, Goal, Term, Clause) :-
    (   term_attvars(Term, [])
    ->  numbervars(Term, 0, _, [singletons(true)])
    ;   true
    ),
    call(Goal, 0, Term, Clause).

special_term(Term) :-
    is_stream(Term),
    !.
special_term(Term) :-
    current_blob(Term, record),
    !.
special_term(Term) :-
    current_blob(Term, clause).

print_special(Term) :-
    is_stream(Term),
    !,
    print_stream_properties(Term).
print_special(Term) :-
    current_blob(Term, record),
    !,
    print_record_properties(Term).
print_special(Term) :-
    print_clause_properties(Term).

clause_term(Var) :-
    var(Var), !, fail.
clause_term(_:-_).
clause_term(:-_).
clause_term((_,_)).
clause_term(_;_).
clause_term(_->_).
clause_term(_*->_).


print_stream_properties(Stream) :-
    format('Stream ~w~n', [Stream]),
    (   stream_property(Stream, P),
        (   atom(P)
        ->  format('\t~q~n', [P])
        ;   P =.. [Name,Value],
            format('\t~w = ~p~n', [Name, Value])
        ),
        fail
    ;   true
    ).

print_record_properties(Record) :-
    format('Record reference ~w~n', [Record]),
    (   recorded(Key, Value, Record)
    ->  format('\tKey:   ~p~n', [Key]),
        format('\tValue: ~p~n', [Value])
    ;   format('\t<erased>~n', [])
    ).

print_clause_properties(Ref) :-
    format('Clause reference ~w~n', [Ref]),
    (   clause(Head, Body, Ref)
    ->  nl,
        portray_clause((Head:-Body))
    ;   format('\t<erased>~n', [])
    ).

%!  readable_text(+Text0, +Ellipses, -Text) is det.
%
%   Text has the same length as Text0 and can be read as a term, such that we
%   can find the colours.  This replaces the ellipses by a variable and the
%   full stop of a clause by white space.

readable_text(Text0, Ellipses, Text) :-
    string_codes(Text0, Codes0),
    hide_offsets(Codes0, 0, Ellipses, Codes1),
    (   append(Codes2, `.\n`, Codes1)
    ->  append(Codes2, `  `, Codes)
    ;   Codes = Codes1
    ),
    string_codes(Text, Codes).

hide_offsets(Codes, _, [], Codes) :-
    !.
hide_offsets([_|T0], Offset, [Offset-_|Ellipses], [0'_|T]) :-
    !,
    Offset1 is Offset+1,
    hide_offsets(T0, Offset1, Ellipses, T).
hide_offsets([H|T0], Offset, Ellipses, [H|T]) :-
    Offset1 is Offset+1,
    hide_offsets(T0, Offset1, Ellipses, T).

%!  moved_offset(+Text0, +Offset0, +Text, -Offset) is det.
%
%   Offset is the place in Text that is Offset0 in Text0.  Expanding something
%   after Offset0 or changing the width only changes the white space before it.

moved_offset(Text0, Offset0, Text, Offset) :-
    sub_string(Text0, 0, Offset0, _, Before),
    string_codes(Before, BeforeCodes),
    foldl(count_black, BeforeCodes, 0, Count),
    string_codes(Text, Codes),
    skip_black(Codes, Count, 0, Offset).

count_black(Code, Count0, Count) :-
    (   code_type(Code, space)
    ->  Count = Count0
    ;   Count is Count0+1
    ).

skip_black([H|T], Count, Offset0, Offset) :-
    (   code_type(H, space)
    ->  Count1 = Count
    ;   Count > 0
    ->  Count1 is Count-1
    ),
    !,
    Offset1 is Offset0+1,
    skip_black(T, Count1, Offset1, Offset).
skip_black(_, _, Offset, Offset).


                 /*******************************
                 *      CLASS TERM-VIEWER       *
                 *******************************/

/* The term viewer as a pane.

It used to be a frame of its own, holding a dialog of controls above a
view.  It is a `tool_pane' now -- see library(pane_frame) -- so it drops
into a tab of the window the debugger is in, beside the bindings it is
showing a value of.  Its tab says which value that is; the pin still
decides whether the next one takes this pane over or opens one of its
own.
*/

:- pce_begin_class(term_viewer, tool_pane,
                   "Pretty-print a Prolog term").

class_variable(pane_icon, name*, 'ide/tools/term_viewer.svg',
               "Image shown on my tab").

class_variable(max_depth,  int, 10, "Hide terms that are nested deeper").
class_variable(max_length, int, 50, "Hide elements of longer lists").

variable(tool_label, name*,  get, "What my tab is called").
variable(term,       prolog, get, "The term I show").
variable(expanded,   prolog, get, "Ellipses that are expanded").
variable(ellipses,   prolog, get, "Ellipses I show").
variable(margin,     int*,   get, "Width for which I made the layout").

initialise(TV) :->
    send_super(TV, initialise, term),
    send(TV, slot, expanded, []),
    send(TV, slot, ellipses, []),
    send(TV, append_window, new(TD, dialog)),
    send(TV, append_window, new(V, term_view), TD, below),
    send(V, name, view),
    send(TD, border, size(5,2)),
    send(TD, append,
         new(Pin, pin_button('Pin to open next variable in new window'))),
    get(@pce, convert, normal, font, Font),
    get(Font, ascent, RefH),
    send(Pin, reference, point(0, RefH)),
    send(TD, append, new(M, menu(options, toggle,
                                 message(TV, update))), right),
    send(M, layout, horizontal),
    send_list(M, append,
              [ portray,
                quoted,
                abbreviate
              ]),
    get(TV, class_variable_value, max_depth, MaxDepth),
    get(TV, class_variable_value, max_length, MaxLength),
    send(TD, append, new(DepthItem, int_item(max_depth, MaxDepth,
                                          message(TV, update), 1)),
         right),
    send(DepthItem, length, 6),
    send(TD, append, new(LengthItem, int_item(max_length, MaxLength,
                                          message(TV, update), 1)),
         right),
    send(LengthItem, length, 6),
    assert(term_viewer(TV)).

unlink(TV) :->
    retractall(term_viewer(TV)),
    send_super(TV, unlink).

%       My windows used to be members of a frame, found by name.  They
%       are windows of a tool now, and each is the only one of its class.

dialog(TV, D:dialog) :<-
    "The row of controls above the term"::
    get(TV, window, dialog, D).

view(TV, V:view) :<-
    "The window the term is written in"::
    get(TV, window, view, V).

clear(TV) :->
    get(TV, view, View),
    send(View, clear).

text_buffer(TV, TB:text_buffer) :<-
    get(TV, view, View),
    get(View, text_buffer, TB).

pinned(TV, Pinned:bool) :->
    "Pin or unpin me"::
    get(TV, dialog, D),
    get(D, member, pin, Pin),
    send(Pin, pinned, Pinned).

pinned(TV, Pinned:bool) :<-
    "@on if I am not to be reused for the next term"::
    get(TV, dialog, D),
    get(D, member, pin, Pin),
    get(Pin, pinned, Pinned).

                 /*******************************
                 *             PANE             *
                 *******************************/

%       A tab is too narrow for what this window used to put on its
%       title -- "Variable X of frame at level 3 running foo/2" -- so the
%       caller gives a short name for the tab and the sentence goes on
%       the status bar of the window; see `prolog_bindings_view
%       ->details'.

label(TV, Label:name) :->
    "Name my tab"::
    send(TV, slot, tool_label, Label),
    (   get(TV, container, pane_frame, Frame)
    ->  send(Frame, update_tab_label)
    ;   true
    ).

pane_label(TV, Label:name) :<-
    "What my tab is called"::
    (   get(TV, tool_label, Label),
        Label \== @nil
    ->  true
    ;   Label = 'Term'
    ).

comment(TV, Comment:char_array) :->
    "Say what I am showing on the bar of the window I am in"::
    send(TV, report, status, Comment).

%       The controls.

update(TV) :->
    "The user changed the options"::
    send(TV, update_controls),
    send(TV, slot, expanded, []),
    send(TV, render).

update_controls(TV) :->
    "The limits are only used if the option abbreviate is selected"::
    get(TV, dialog, D),
    get(D, member, options, Menu),
    (   get(Menu, selected, abbreviate, @on)
    ->  Active = @on
    ;   Active = @off
    ),
    forall(member(Name, [max_depth, max_length]),
           ( get(D, member, Name, Item),
             send(Item, active, Active)
           )).

options(TV, Options:prolog) :<-
    "Options for soft_ellipsis_text/5"::
    get(TV, dialog, D),
    get(D, member, options, Menu),
    get(Menu, selection, Selected),
    maplist(bool_option(Selected), [portray, quoted], Options0),
    (   send(Selected, member, abbreviate)
    ->  get(D, member, max_depth, DepthItem),
        get(D, member, max_length, LengthItem),
        get(DepthItem, selection, MaxDepth),
        get(LengthItem, selection, MaxLength),
        Options = [max_depth(MaxDepth),max_length(MaxLength)|Options0]
    ;   Options = Options0
    ).

options(TV, Options:prolog) :->
    "Set the controls"::
    get(TV, dialog, D),
    get(D, member, options, Menu),
    forall(member(Name, [portray, quoted]),
           ( Option =.. [Name,Bool],
             option(Option, Options, true),
             send(Menu, selected, Name, Bool)
           )),
    get(TV, class_variable_value, max_depth, DefDepth),
    get(TV, class_variable_value, max_length, DefLength),
    option(max_depth(Depth), Options, DefDepth),
    option(max_length(Length), Options, DefLength),
    (   Depth == 0
    ->  send(Menu, selected, abbreviate, @off)
    ;   send(Menu, selected, abbreviate, @on),
        get(D, member, max_depth, DepthItem),
        send(DepthItem, selection, Depth)
    ),
    get(D, member, max_length, LengthItem),
    send(LengthItem, selection, Length).

                 /*******************************
                 *          SHOW TERM           *
                 *******************************/

show_term(TV, Term:prolog, Options:prolog) :->
    "Show a new term"::
    send(TV, slot, term, Term),
    send(TV, slot, expanded, []),
    send(TV, options, Options),
    send(TV, update_controls),
    send(TV, render),
    get(TV, view, View),
    send(View, caret, 0),
    send(View, scroll_to, 0, 1).

%       Showing something else than the start keeps its line at the same
%       place of the window.

render(TV, Anchor:[int]) :->
    "Show the term, keeping the text at Anchor in place"::
    get(TV, view, View),
    get(TV, term, Term),
    get(TV, expanded, Expanded),
    get(TV, options, Options),
    get(View, columns, Margin),
    send(TV, slot, margin, Margin),
    get(View?contents, value, Text0),
    term_text(Term, Margin, Expanded, Text, Ellipses, Options),
    send(TV, slot, ellipses, Ellipses),
    get(View, caret, Caret0),
    get(View?editor, lines_visible, point(First, _)),
    get(View?text_buffer, scan, 0, line, First-1, start, Top),
    (   Anchor == @default
    ->  Keep0 = Top,
        Point0 = Caret0,
        ScreenLine = 1
    ;   Keep0 = Anchor,
        Point0 = Anchor,
        get(View?editor, line_number, Keep0, Line),
        ScreenLine is max(1, Line-First+1)
    ),
    send(View, show_text, Text, Ellipses),
    moved_offset(Text0, Point0, Text, Caret),
    moved_offset(Text0, Keep0, Text, Keep),
    send(View, caret, Caret),
    send(View?editor, compute),
    send(View, scroll_to, Keep, ScreenLine).

width_changed(TV) :->
    "Adjust the layout if the number of columns changed"::
    (   get(TV, margin, Margin),
        Margin \== @nil,
        \+ get(TV?view, columns, Margin)
    ->  send(TV, render)
    ;   true
    ).

expand(TV, Ellipsis:term_ellipsis) :->
    "Show what is hidden by Ellipsis"::
    get(Ellipsis, start, Start),
    get(TV, ellipses, Ellipses),
    memberchk(Start-Path, Ellipses),
    get(TV, expanded, Expanded),
    send(TV, slot, expanded, [Path|Expanded]),
    send(TV, render, Start).

expand_all(TV) :->
    "Expand all ellipses that are in the text"::
    get(TV, ellipses, Ellipses),
    pairs_values(Ellipses, Paths),
    get(TV, expanded, Expanded0),
    append(Paths, Expanded0, Expanded),
    send(TV, slot, expanded, Expanded),
    send(TV, render).

collapse(TV) :->
    "Undo all ->expand"::
    send(TV, slot, expanded, []),
    send(TV, render).

:- pce_end_class(term_viewer).

bool_option(Selected, Name, Option) :-
    (   send(Selected, member, Name)
    ->  Bool = true
    ;   Bool = false
    ),
    Option =.. [Name,Bool].


                 /*******************************
                 *           THE TEXT           *
                 *******************************/

:- pce_begin_class(term_view, view,
                   "Text of a term").

:- pce_global(@term_view_recogniser, make_term_view_recogniser).
:- pce_global(@term_view_popup, make_term_view_popup).

make_term_view_recogniser(G) :-
    new(G, click_gesture(left, '', @default,
                         if(@event?multiclick == single,
                            message(@event?window, expand, @event)))).

make_term_view_popup(P) :-
    new(P, popup),
    View = @arg1,
    Viewer = ?(View, container, term_viewer),
    send_list(P, append,
              [ menu_item(expand_all, message(Viewer, expand_all),
                          condition :=
                              message(View, has_ellipses)),
                menu_item(collapse, message(Viewer, collapse),
                          condition :=
                              message(View, is_expanded))
              ]).

variable(on_ellipsis, bool := @off, get, "Last click was on an ellipsis").

initialise(V) :->
    send_super(V, initialise),
    send(V, style, ellipsis, style(colour := ui_link, bold := @on)),
    send(V, editable, @off),
    send(V, popup, @term_view_popup).

resize(V) :->
    "Adjust the layout to the width"::
    send_super(V, resize),
    (   get(V, container, term_viewer, Viewer)
    ->  send(Viewer, width_changed)
    ;   true
    ).

%       If we fail on the event for a popup, the window shows its <-popup.
%       The editor would use it for the selection.

event(V, Ev:event) :->
    "Click an ellipsis to expand it"::
    (   send(Ev, is_popup)
    ->  fail
    ;   send(Ev, is_a, ms_left_down),
        send(V, click_ellipsis, Ev),
        send(@term_view_recogniser, event, Ev)
    ->  true
    ;   send_super(V, event, Ev)
    ).

%       Expanding changes the text.  The second click of a double click must
%       not select what happens to be there.

click_ellipsis(V, Ev:event) :->
    "True if this clicks an ellipsis"::
    (   get(Ev, multiclick, single)
    ->  (   get(V, ellipsis, Ev, _)
        ->  send(V, slot, on_ellipsis, @on)
        ;   send(V, slot, on_ellipsis, @off)
        )
    ;   true
    ),
    get(V, on_ellipsis, @on).

ellipsis(V, At:'event|int', Ellipsis:term_ellipsis) :<-
    "Ellipsis at an event or index"::
    (   send(At, instance_of, event)
    ->  get(V?text_image, index, At, Index)
    ;   Index = At
    ),
    get(V?text_buffer, find_fragment,
        and(message(@arg1, instance_of, term_ellipsis),
            message(@arg1, overlap, Index)),
        Ellipsis).

expand(V, At:'event|int') :->
    "Expand the ellipsis at an event or index"::
    get(V, ellipsis, At, Ellipsis),
    get(V, container, term_viewer, Viewer),
    send(Viewer, expand, Ellipsis).

has_ellipses(V) :->
    "True if something is hidden"::
    get(V, container, term_viewer, Viewer),
    \+ get(Viewer, ellipses, []).

is_expanded(V) :->
    "True if the user expanded something"::
    get(V, container, term_viewer, Viewer),
    \+ get(Viewer, expanded, []).

help_message(V, What:{tag,summary}, Ev:[event],
             Msg:'string|graphical') :<-
    "Tell one can click the ellipsis"::
    (   Ev \== @default,
        get(V, ellipsis, Ev, _)
    ->  new(Msg, string('Click to show more'))
    ;   get_super(V, help_message, What, Ev, Msg)
    ).

columns(V, Columns:int) :<-
    "Number of characters that fit on a line"::
    get(V?text_image, width, Width),
    get(V?font, ex, Ex),
    Columns is max(20, truncate(Width/Ex)-2). % Ex may be a float

show_text(V, Text:prolog, Ellipses:prolog) :->
    "Show Text, adding colours"::
    get(V, text_buffer, TB),
    send(TB, contents, Text),
    forall(member(Offset-_, Ellipses),
           new(_, term_ellipsis(TB, Offset))),
    readable_text(Text, Ellipses, Readable),
    data_ranges(Readable, Ranges),
    forall(( member(range(Start,End,Attributes), Ranges),
             \+ memberchk(Start-_, Ellipses)
           ),
           ( attributes_style(Attributes, V, Style),
             Length is End-Start,
             new(_, fragment(TB, Start, Length, Style))
           )).

:- pce_end_class(term_view).

%   attributes_style(+Attributes, +View, -StyleName)
%
%   Attributes is a list as used for markup, see goal_ranges/3.

attributes_style(Attributes, View, Name) :-
    term_to_atom(Attributes, Name),
    (   get(View?styles, value, Name, _)
    ->  true
    ;   new(Style, style),
        forall(member(Attribute, Attributes),
               style_attribute(Attribute, Style)),
        send(View, style, Name, Style)
    ).

style_attribute(bold, Style) =>
    send(Style, bold, @on).
style_attribute(foreground(Colour), Style) =>
    send(Style, colour, Colour).
style_attribute(background(Colour), Style) =>
    send(Style, background, Colour).

:- pce_begin_class(term_ellipsis, fragment,
                   "Ellipsis that hides a part of the term").

initialise(E, TB:text_buffer, Start:int) :->
    send_super(E, initialise, TB, Start, 1, ellipsis).

:- pce_end_class(term_ellipsis).
