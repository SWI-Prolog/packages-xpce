/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        J.Wielemaker@vu.nl
    WWW:           https://www.swi-prolog.org/packages/xpce/
    Copyright (c)  2001-2026, University of Amsterdam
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

:- module(prolog_source_view,
          [ current_source_buffer/2     % +File, -Buffer
          ]).
:- use_module(library(pce)).
:- use_module(library(pce_theme), [theme_colours/1]).

:- theme_colours([ debug_port_call      = green,
                   debug_port_break     = cyan,
                   debug_port_exit      = green,
                   debug_port_redo      = yellow,
                   debug_port_fail      = '#ff8080',
                   debug_port_exception = magenta,
                   debug_port_undefined = '#ffcc80',
                   debug_port_unify     = sky_blue,
                   debug_port_choice    = yellow,
                   debug_port_frame     = '#d6dc5e'
                 ]).
:- use_module(library(debug)).
:- use_module(library(pce_emacs)).
:- use_module(util).
:- use_module(library(prolog_breakpoints)).
:- use_module(library(emacs_extend)).
:- use_module(library(pce_template)).
:- use_module(emacs_debug_modes).
:- use_module(library(apply)).
:- autoload(library(lists), [member/2]).
:- autoload(library(pce_util), [chain_list/2]).
:- use_module(library(broadcast)).
:- use_module(library(listing)).
:- use_module(library(option)).

:- multifile
    port_style/2.


                 /*******************************
                 *             STYLES           *
                 *******************************/

resource(port_call,   image, image('port_call.svg')).
resource(port_exit,   image, image('port_exit.svg')).
resource(port_redo,   image, image('port_redo.svg')).
resource(port_fail,   image, image('port_fail.svg')).
resource(port_except, image, image('port_except.svg')).
resource(port_undefined, image, image('port_undefined.svg')).
resource(port_ndet,   image, image('ndet.svg')).
resource(port_stack,  image, image('stack.svg')).
resource(port_stop,   image, image('stop.svg')).

%!  style(?Port, -Style) is nondet.
%
%   Style is the style for highlighting Port in the source view.  The
%   appearance of a port is the class variable `<Port>_style` of class
%   prolog_source_view.  The margin icon is added here, as its size
%   depends on the font.  The hook port_style/2 can still override
%   attributes, as a list of Attribute(Value).

style(Port, Style) :-
    port(Port, Icon),
    (   style_class_variable(Port, CVName),
        get(class(prolog_source_view), class_variable, CVName, CV),
        get(CV, value, Base),
        Base \== @nil
    ->  get(Base, clone, Style)
    ;   new(Style, style)
    ),
    (   Icon \== (-),
        get(Style, icon, @nil)
    ->  make_value(icon, resource(Icon), Image),
        send(Style, icon, Image)
    ;   true
    ),
    (   port_style(Port, PrefAttrs)
    ->  forall(member(Attr, PrefAttrs),
               ( Attr =.. [Name, Value0],
                 make_value(Name, Value0, Value),
                 send(Style, Name, Value)
               ))
    ;   true
    ).

%   port(?Port, ?Icon)
%
%   Port is highlighted in the source view, with the margin icon Icon
%   (a resource) or `-` for no icon.

port(call,       port_call).
port(break,      -).
port(exit,       port_exit).
port(redo,       port_redo).
port(fail,       port_fail).
port(exception,  port_except).
port(undefined,  port_undefined).
port(unify,      -).
port(choice,     port_ndet).
port(frame,      port_stack).
port(breakpoint, port_stop).
port(no_match,   -).

style_class_variable(Port, CVName) :-
    Port \== breakpoint,
    atom_concat(Port, '_style', CVName).

%!  make_value(+Attribute, +Prolog, -Value) is det.
%
%   Adjust icons for the margin to be the   height  of the font minus 6.
%   The  margin  using  3   pixels    horizontal   padding.   Note  that
%   set_margin_width/1 sets the width of the margin to the height of the
%   font.

make_value(icon, Resource, Icon) =>
    get(class(emacs_editor), class_variable, font, ClassVar),
    get(ClassVar, value, Font),
    get(Font, height, H),
    H6 is H-6,
    new(Icon, image(Resource, H6, H6)).
make_value(_, Value0, Value) =>
    Value = Value0.

%   The source views, so a changed style can be applied to them.

:- pce_global(@prolog_source_views, new(chain)).

:- multifile
    pce_preferences:class_variable_changed/3.

pce_preferences:class_variable_changed(prolog_source_view, CVName, _) :-
    style_class_variable(Port, CVName),
    port(Port, _),
    !,
    send(@prolog_source_views, for_all,
         message(@prolog, restyle, @arg1, Port)).

restyle(View, Port) :-
    style(Port, Style),
    send(View, style, Port, Style),
    send(View, redraw).


% If you define an alternative mode as a subclass of the Prolog mode
% and you use this mode in the debugger, you must create a mode
% <X>_debug.  The minimal example for this mode is below.  The
% predicate buffer/2 below associates the debug mode with the
% source view.

:- emacs_begin_mode(prolog_debug, prolog,
                    "Submode for the debugger",
                    [], []).
:- use_class_template(prolog_debug_methods).
:- emacs_end_mode.

:- initialization
   declare_emacs_mode(prolog_debug, []).


                 /*******************************
                 *          SOURCE VIEW         *
                 *******************************/

:- pce_begin_class(prolog_source_view, emacs_view,
                   "Prolog GUI source viewer").

class_variable(size,    size,   size(80,20), "Default size in characters").

class_variable(call_style,      style*, style(background := debug_port_call),
               "Style for the call port").
class_variable(break_style,     style*, style(background := debug_port_break),
               "Style for a break").
class_variable(exit_style,      style*, style(background := debug_port_exit),
               "Style for the exit port").
class_variable(redo_style,      style*, style(background := debug_port_redo),
               "Style for the redo port").
class_variable(fail_style,      style*, style(background := debug_port_fail),
               "Style for the fail port").
class_variable(exception_style, style*,
               style(background := debug_port_exception),
               "Style for the exception port").
class_variable(undefined_style, style*,
               style(background := debug_port_undefined),
               "Style for a goal that is undefined (WFS)").
class_variable(no_match_style,  style*, style(colour := ui_inactive),
               "Style for clauses that do not match the goal").
class_variable(unify_style,     style*, style(background := debug_port_unify),
               "Style for the unify port").
class_variable(choice_style,    style*,
               style(background := debug_port_choice),
               "Style for a choice point").
class_variable(frame_style,     style*, style(background := debug_port_frame),
               "Style for a frame selected in the stack").

variable(source,        'name|emacs_buffer*', get, "Currently shown source").
variable(quiet,         bool := @off, get,
         "Do not report what the caret is on").

initialise(V) :->
    send(V, send_super, initialise),
    send(V, mode, prolog_debug),
    set_margin_width(V),
    forall(style(Name, Style), send(V, style, Name, Style)),
    send(V, editable, @off),
    send(V, update_label),
    send(@prolog_source_views, append, V).

unlink(V) :->
    send(@prolog_source_views, delete_all, V),
    send_super(V, unlink).

%!  set_margin_width(+Object) is det.
%
%   Set the margin width for annotations. Object is either a
%   `prolog_source_view` or a `emacs_buffer`.
%
%   @see make_value/3 for sizing the margin icons.

set_margin_width(V) :-
    get(class(emacs_editor), class_variable, font, ClassVar),
    get(ClassVar, value, Font),
    get(Font, height, H),
    MarginWidth is H,
    send(V, margin_width, MarginWidth).

:- pce_group(report).

%       The editor tells what the caret is on.  That is what we want if the
%       user moves the caret, but not if the debugger does so to show some
%       source: the status is about the goal.

report(V, Kind:name, Fmt:[char_array], Args:any ...) :->
    "Report, unless it is the debugger that moves the caret"::
    (   Kind == status,
        get(V, quiet, @on)
    ->  true
    ;   Msg =.. [report, Kind, Fmt|Args],
        send_super(V, Msg)
    ).

:- pce_group(source).

lost_text_buffer(V) :->
    "The textbuffer has been destroyed, replace by a new one"::
    new(Scratch, emacs_buffer(@nil, '*scratch*')),
    send(V, text_buffer, Scratch).

update_label(V) :->
    "Create label from <-editable and <-source"::
    get(V, source, Source),
    (   atom(Source)
    ->  Label0 = Source
    ;   Source == @nil
    ->  Label0 = '<no source>'
    ;   get(Source, attribute, comment, Label0)
    ->  true
    ;   get(Source, name, Label0)
    ),
    (   get(V, editable, @on)
    ->  send(V, label, string('[edit] %s', Label0))
    ;   send(V, label, Label0)
    ).

:- pce_group(event).

post_event(V, Ev:event) :->
    (   send(Ev, is_a, keyboard),
        get(V, editable, @off),
        get(V, focus_function, @nil),
        get(V, container, prolog_execution_view, Tracer), % not <-frame:
        send(Tracer, has_send_method, source_typed), % that is a window
                                                     % of the IDE now
        send(Tracer, source_typed, Ev)
    ->  true
    ;   send_super(V, post_event, Ev)
    ).

:- pce_group(edit).

edit(V, Val:[bool]) :->
    "Toggle read-only mode"::
    (   Val == @default
    ->  get(V?editable, negate, NewVal)
    ;   NewVal = Val
    ),
    send(V, editable, NewVal),
    send(V, update_label).

:- pce_group(stop).

stop_at(V) :->
    "Set stop-point at location"::
    (   get(V, source_file, File)
    ->  get(V, caret, Caret),
        get(V, line_number, Line),
        set_breakpoint(File, Line, Caret, _)
    ;   send(V, report, error, 'No source'),
        fail
    ).

delete_selected_stop(V) :->
    "Deleted selected stop or stop overlapping <-caret"::
    (   get(V, selected_fragment, F),
        send(F, instance_of, break_fragment)
    ->  send(F, remove)
    ;   get(V, caret, Caret),
        get(V?text_buffer, find_fragment,
            and(message(@arg1, instance_of, break_fragment),
                message(@arg1, overlap_caret, Caret)), F)
    ->  send(F, remove)
    ).

:- pce_group(source).

:- pce_global(@gui_last_change_check, new(date)).

not_recently_checked :-
    new(D, date),
    get(D, difference, @gui_last_change_check, Secs),
    (   Secs < 5
    ->  free(D),
        fail
    ;   send(@gui_last_change_check, copy, D)
    ).

source(V, Source:'name|emacs_buffer*') :->
    "Attach to indicated file"::
    debug(gtrace(source), 'Attaching source ~p ...', [Source]),
    (   get(V, source, Source)
    ->  send(V, check_modified)
    ;   (   Source == @nil
        ->  send(V, text_buffer, emacs_buffer(@nil, '<no source>'))
        ;   send(Source, instance_of, emacs_buffer)
        ->  set_margin_width(Source),
            send(V, text_buffer, Source)
        ;   absolute_file_name(Source, Canonical),
            buffer(Canonical, B),
            send(V, text_buffer, B),
            send(V, check_modified)
        ),
        send(V, slot, source, Source),
        send(V, update_label),
        send(V?editor, auto_colourise_buffer)
    ),
    debug(gtrace(source), 'ok', []).

source_file(V, File:name) :<-
    "Currently shown sourcefile"::
    get(V, source, Source),
    atom(Source),
    canonical_source_file(Source, File).

check_modified(V) :->
    "Check for possibly modified file"::
    (   not_recently_checked
    ->  get(V, text_buffer, TB),
        send(TB, check_modified_file, V?frame, @off)
    ;   true
    ).

:- pce_group(show).

show_range(V, File:'name|emacs_buffer', From:int, To:int, Style:name) :->
    "Show indicated region using Style"::
    quietly(V, send(V, source, File)),
    quietly(V, send(V, caret, To)),
    send(V, selection, To, To, inactive), % may be where the user clicked
    get(V, container, prolog_execution_view, Tracer),
    ignore(send(Tracer, send_hyper, fragment, free)),
    send(V, mark_range, From, To, Style),
    send(V, normalise, From, To).

mark_range(V, From:int, To:int, Style:name) :->
    "Mark another region of the current source using Style"::
    new(F, fragment(V, From, To-From, Style)),
    get(V, container, prolog_execution_view, Tracer),
    new(_, trace_hyper(Tracer, F, fragment, tracer)).

note(V, Note:fragment) :->
    "Show Note, a fragment, until we show something else"::
    get(V, container, prolog_execution_view, Tracer),
    new(_, trace_hyper(Tracer, Note, fragment, tracer)).

%   The fragment is not a visual.  It may use the pointer to show details in a
%   tooltip by defining <-help_message.  The colour fragments do not have this.

help_message(V, What:{tag,summary}, Ev:[event],
             Msg:'string|graphical') :<-
    "Tooltip for the annotation or the text below the pointer"::
    (   Ev \== @default,
        fragment_at(V, Ev, F),
        send(F, has_get_method, help_message),
        get(F, help_message, What, Msg0)
    ->  Msg = Msg0
    ;   get_super(V, help_message, What, Ev, Msg)
    ).

fragment_at(V, Ev, F) :-
    get(V?text_image, annotation, Ev, F).
fragment_at(V, Ev, F) :-
    get(V?text_image, index, Ev, Index),
    get(V?text_buffer, find_all_fragments,
        message(@arg1, overlap, Index), Chain),
    chain_list(Chain, List),
    member(F, List).

show_line(V, File:'name|emacs_buffer', Line:int, Style:name) :->
    "Show numbered line"::
    debug(gtrace(source), 'Show ~w:~w, style = ~w', [File, Line, Style]),
    quietly(V, send(V, source, File)),
    get(V, text_buffer, TB),
    get(TB, scan, 0, line, Line - 1, start, SOL),
    get(TB, scan, SOL, line, 0, end, EOL),
    debug(gtrace(source), 'Char range ~w ... ~w', [SOL, EOL]),
    send(V, show_range, File, SOL, EOL, Style).

listing(V, Module:name, Predicate:name, Arity:int) :->
    "List the specified predicate"::
    functor(Head, Predicate, Arity),
    send(V, source, @nil),
    get(V, text_buffer, TB),
    setup_call_cleanup(open(TB, write, Fd),
                       with_output_to(Fd, listing(Module:Head)),
                       close(Fd)).

:- pce_end_class.

%!  quietly(+View, :Goal) is semidet.
%
%   Run once(Goal) without reporting what the caret is on.

:- meta_predicate quietly(+, 0).

quietly(V, Goal) :-
    setup_call_cleanup(
        send(V, slot, quiet, @on),
        once(Goal),
        send(V, slot, quiet, @off)).

                 /*******************************
                 *      BUFFER MANAGEMENT       *
                 *******************************/

current_source_buffer(Buffer, Buffer) :-
    object(Buffer),
    send(Buffer, instance_of, emacs_buffer),
    !.
current_source_buffer(File, Buffer) :-
    get(@emacs, file_buffer, File, Buffer).

buffer(File, Buffer) :-
    new(Buffer, emacs_buffer(File)),
    get(Buffer, mode, Mode),
    (   sub_atom(Mode, _, _, 0, '_debug')
    ->  true
    ;   atom_concat(Mode, '_debug', DebugMode),
        get(@pce, convert, Mode, emacs_mode, _), % force loading the code
        get(@pce, convert, DebugMode, emacs_mode, _)
    ->  send(Buffer, mode, DebugMode)
    ;   send(Buffer, mode, prolog_debug)
    ),
    mark_special(File, Buffer).

mark_special(_, Buffer) :-
    get(Buffer, attribute, debugger_marks_done, @on),
    !.
mark_special(File, Buffer) :-
    canonical_source_file(File, Source),
    send(Buffer, attribute, debugger_marks_done, @on),
    set_margin_width(Buffer),
    mark_stop_points(Buffer, Source).

mark_stop_points(_, Source) :-
    forall(breakpoint_property(Id, file(Source)),
           mark_breakpoint(Id, set)).

:- pce_global(@prolog_debugger, new(object)).

%!  mark_breakpoint(+Id, +SetDel) is det.
%
%   Mark stop-points using a breakpoint fragment.  SetDel is one of
%   =set= or =delete=

mark_breakpoint(Id, set) :-
    break_fragment(Id, _),
    !.
mark_breakpoint(Id, set) :-
    breakpoint_property(Id, file(File)),
    current_source_buffer(File, Buffer),
    new(F, break_fragment(Buffer, Id)),
    assertz(break_fragment(Id, F)),
    new(_, hyper(@prolog_debugger, F, break, debugger)).

mark_breakpoint(Id, delete) :-
    forall(break_fragment(Id, Fragment),
           free(Fragment)).

:- initialization
    listen(prolog(breakpoint(SetDel, Id)),
           catch(mark_breakpoint(Id, SetDel), error(_,_), fail)).


                 /*******************************
                 *            TRACE HYPER       *
                 *******************************/

:- pce_begin_class(trace_hyper, hyper).

unlink_from(H) :->
    get(H, to, Fragment),
    free(Fragment),
    free(H).

:- pce_end_class.

:- pce_begin_class(break_fragment, fragment,
                   "Visualise a break-point").

variable(breakpoint_id, int, both, "Identifier for the break-point").

:- dynamic
    break_fragment/2.               % ?Id, ?Fragment

initialise(F, TB:text_buffer, Id:int) :->
    "Indicate the location of a break-point"::
    (   breakpoint_property(Id, character_range(Start, Len))
    ->  send_super(F, initialise, TB, Start, Len, breakpoint)
    ;   breakpoint_property(Id, line_count(Line))
    ->  Skip is Line - 1,
        get(TB, scan, 0, line, Skip, start, Start),
        get(TB, scan, Start, line, 0, end, End),
        Len is End-Start,
        send_super(F, initialise, TB, Start, Len, breakpoint)
    ;   send_super(F, initialise, TB, 0, 0) % No source, what to do?
    ),
    send(F, slot, breakpoint_id, Id).

unlink(F) :->
    retractall(break_fragment(_,F)),
    send_super(F, unlink).

remove(F) :->
    "Remove the associated break-point"::
    break_fragment(Id, F),
    delete_breakpoint(Id).

overlap_caret(F, Caret:int) :->
    "True if F overlaps with position"::
    (   send(F, overlap, Caret)
    ->  true
    ;   get(F, end, E),
        get(F, start, S),
        Caret >= S, Caret =< E+1
    ).

:- pce_end_class.
