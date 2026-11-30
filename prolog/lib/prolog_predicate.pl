/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org/packages/xpce/
    Copyright (c)  2001-2026, University of Amsterdam
                              CWI, Amsterdam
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

:- module(prolog_predicate, []).
:- use_module(library(pce)).
:- use_module(pce_arm).
:- use_module(library(pane_frame)).
:- use_module(library(tabular)).
:- use_module(library(pce_theme), [theme_colours/1]).
:- use_module(library(edit)).       % get prolog_edit:predicate_location/2

:- autoload(library(edit), [edit/1]).
:- autoload(library(epilog), [run_in_help_epilog/1]).
:- autoload(library(apply), [partition/4]).
:- autoload(library(help), [help/1]).
:- autoload(library(lists), [select/3, delete/3, member/2]).
:- autoload(library(prolog_code), [pi_head/2]).
:- autoload(library(swi_compatibility), [auto_call/1]).
:- autoload(library(gui_tracer), [gspy/1]).
:- autoload(library(pce_emacs), [start_emacs/0]).
:- autoload(library(prolog_jiti), [jiti_index_columns/2]).

:- if(exists_source(library(pldoc/man_index))).
:- autoload(library(pldoc/man_index), [man_object_property/2]).

:- endif.

:- theme_colours([ predicate_info_header_foreground = black,
                   predicate_info_header_background = khaki1
                 ]).

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Class prolog_predicate represents the identity of a Prolog predicate. It
is used with predicate_item  for   locating  predicates and encapsulates
access to various parts of the development environment.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

:- pce_begin_class(prolog_predicate, object,
                   "Represent a Prolog predicate").

variable(module,        name*,   get, "Module of the predicate").
variable(name,          name,    get, "Name of predicate").
variable(arity,         ['0..'], get, "Arity of the predicate").

initialise(P, Term:prolog) :->
    "Create from [Module]:Name/Arity"::
    (   Term = Module:Name/Arity
    ->  true
    ;   Term = Name/Arity
    ->  Module = @nil
    ;   Term = Module:Head,
        callable(Head)
    ->  functor(Head, Name, Arity)
    ;   callable(Term)
    ->  functor(Term, Name, Arity),
        Module = @nil
    ),
    (   var(Arity)
    ->  Arity = @default
    ;   true
    ),
    (   var(Module)
    ->  Module = @nil
    ;   true
    ),
    send(P, slot, module, Module),
    send(P, slot, name, Name),
    send(P, slot, arity, Arity).

convert(_, From:name, P:prolog_predicate) :<-
    "Convert textual and Prolog term"::
    catch(term_to_atom(From, Term), _, fail),
    (   (   Term = _:_/_
        ;   Term = _/_
        )
    ->  new(P, prolog_predicate(Term))
    ;   Term = Module:Head,
        callable(Head)
    ->  functor(Head, Name, Arity),
        new(P, prolog_predicate(Module:Name/Arity))
    ;   callable(Term)
    ->  functor(Term, Name, Arity),
        new(P, prolog_predicate(Name/Arity))
    ).

print_name(P, PN:name) :<-
    "Return as [Module:]Name/Arity"::
    get(P, name, Name),
    get(P, arity, Arity),
    get(P, module, Module),
    (   Module \== @nil,
        Arity \== @default
    ->  functor(Head, Name, Arity), % fully qualified
        (   user:prolog_predicate_name(Module:Head, PN)
        ->  true
        ;   \+ hidden_module(Module, Head)
        ->  atomic_list_concat([Module, :, Name, /, Arity], PN)
        ;   atomic_list_concat([Name, /, Arity], PN)
        )
    ;   (   Arity == @default
        ->  End = ['/_']
        ;   End = [/, Arity]
        )
    ->  (   Module == @nil
        ->  atomic_list_concat([Name|End], PN)
        ;   atomic_list_concat([Module, :, Name|End], PN)
        )
    ).

hidden_module(system, _).
hidden_module(user, _).
hidden_module(M, H) :-
    predicate_property(system:H, imported_from(M)).

head(P, Qualify:[bool], Head:prolog) :<-
    "Get a head-term"::
    get(P, module, Module),
    get(P, name, Name),
    get(P, arity, Arity),
    Arity \== @default,
    functor(Head0, Name, Arity),
    qualify(Qualify, Module, Head0, Head).

qualify(Qualify, Module, Head0, Head) :-
    (   (   Qualify == @off
        ;   Qualify == @default,
            Module == @nil
        )
    ->  Head = Head0
    ;   Module \== @nil
    ->  Head = Module:Head0
    ;   Head = user:Head0
    ).

pi(P, Qualify:[bool], PI:prolog) :<-
    "Get a predicate indicator"::
    get(P, module, Module),
    get(P, name, Name),
    get(P, arity, Arity),
    (   Arity == @default
    ->  PI0 = Name/_
    ;   PI0 = Name/Arity
    ),
    qualify(Qualify, Module, PI0, PI).


%       <-source:
%
%       Get the source-location for this predicate. If not available and
%       the autoload argument is not @off, try to autoload the predicate
%       and try again.
%
%       TBD: Deal with multiple solutions

source(P, Autoload:[bool], Loc:source_location) :<-
    "Return source-location from Prolog DB"::
    get(P, head, Head0),
    (   Head0 = _:_
    ->  Head = Head0
    ;   Head = _:Head0
    ),
    (   true
    ;   Autoload \== @off,
        send(P, autoload)
    ),
    prolog_edit:predicate_location(Head, Location),
    !,
    #{file:File, line:Line} :< Location,
    new(Loc, source_location(File, Line)).

edit(P) :->
    "Edit the predicate; report why if its source is unknown"::
    get(P, head, @on, Head),
    (   foreign_without_source(Head, Description)
    ->  get(P, print_name, Name),
        send(P, report, warning,
             '%s is defined in C%s; its source is unknown \c
              (no debug information?)', Name, Description)
    ;   auto_call(edit(Head))
    ).

%   foreign_without_source(:Head, -Description) is semidet.
%
%   True if Head is a predicate defined in C for which edit/1 finds no
%   location, typically because its shared object was compiled without
%   debug information.  Description names the C function if known.

foreign_without_source(Head, Description) :-
    predicate_property(Head, foreign),
    prolog_edit:locations(Head, []),
    (   '$foreign_predicate_source'(Head, Source),
        sub_string(Source, Before, _, _, "()")
    ->  sub_string(Source, 0, Before, _, Function),
        format(string(Description), ' by ~w()', [Function])
    ;   Description = ""
    ).


autoload(P, Module:[name]) :->
    "Autoload the definition"::
    get(P, head, @off, Term),
    (   Module == @default
    ->  '$define_predicate'(Term)
    ;   '$define_predicate'(Module:Term)
    ).

has_property(P, Prop:prolog) :->
    "Test predicate property"::
    get(P, head, Head),
    predicate_property(Head, Prop).

help(P) :->
    "Activate the help-system"::
    get(P, head, @off, Head),
    functor(Head, Name, Arity),
    (   prolog_manual(Name/Arity)
    ->  true
    ;   send(P, report, warning, 'Cannot find help for %s/%d', Name, Arity)
    ).

%!  prolog_manual(+Topic)
%
%   Show help. This has three   options. If prolog_help:show_html_hook/1
%   is defined, we assume this takes care of a good location. When using
%   Epilog, we run in an Epilog window and   else  we run in the current
%   console.

prolog_manual(Topic) :-
    clause(prolog_help:show_html_hook(_), _),
    !,
    \+ \+ ( b_setval(prolog_help_gui, true),
            help(Topic)
          ).
prolog_manual(Topic) :-
    current_prolog_flag(epilog, true),
    !,
    autoload_call(run_in_help_epilog(help(Topic))).
prolog_manual(Topic) :-
    stream_property(user_output, tty(true)),
    help(Topic).

has_help(P) :->
    "See if there is help around"::
    get(P, summary, _).

summary(P, Summary:string) :<-
    get(P, name, Name),
    get(P, arity, Arity),
    (   man_predicate_summary(Name/Arity, Summary0),
        new(Summary, string('%s', Summary0))
    ->  true
    ;   (   get(P, module, M),
            M \== @nil
        ->  true
        ;   M = _
        ),
        summary(M:Name/Arity, Summary)
    ).

:- if(current_predicate(man_object_property/2)).
man_predicate_summary(PI, Summary) :-
    man_object_property(PI, summary(Summary)).
:- elif(current_predicate(predicate/5)).
man_predicate_summary(Name/Arity, Summary) :-
    predicate(Name, Arity, Summary, _, _).
:- else.
man_predicate_summary(_, _) :-
    fail.
:- endif.

:- multifile
    prolog:predicate_summary/2.

summary(PI, Summary) :-
    prolog:predicate_summary(PI, Summary).

info(P) :->
    "Open information sheet on predicate"::
    (   get(P, head, Head),
        predicate_property(Head, imported_from(M2))
    ->  get(P, pi, @off, PI),
        Show = prolog_predicate(M2:PI)
    ;   Show = P
    ),
    reusable_info_tool(Tool),
    send(Tool, predicate, Show),
    send(Tool, expose).

spy(P) :->
    "Set a spy point on predicate"::
     get(P, head, Head0),
     resolve_predicate(Head0, Head),
     pi_head(PI, Head),
     gspy(PI).

resolve_predicate(Head0, Head) :-
    predicate_property(Head0, imported_from(M)),
    !,
    strip_module(Head0, _, Head1),
    Head = M:Head1.
resolve_predicate(Head, Head).

:- pce_end_class(prolog_predicate).


                 /*******************************
                 *          INFO TOOL           *
                 *******************************/

/* The information sheet of a predicate is a pane of the IDE -- see
library(pane_frame) -- so it can be docked beside the profiler, an
editor or a terminal.  There is one: asking for information on another
predicate shows it in the sheet that is already open.

The tool is a pane_stack that holds a tab per aspect of the predicate.
For now there is one, the properties.  A lone tab shows no label.
*/

:- dynamic info_tool/1 as volatile.

reusable_info_tool(Tool) :-
    info_tool(Tool),
    !.
reusable_info_tool(Tool) :-
    new(Tool, prolog_predicate_tool).

:- pce_begin_class(prolog_predicate_tool, tool_pane,
                   "Provide information about a predicate").

class_variable(pane_side, {above,below,left,right}, right,
               "An information sheet goes beside what it is about").

variable(predicate, prolog_predicate*, get, "Current predicate").

initialise(T) :->
    "Create an empty information sheet"::
    send_super(T, initialise, predicate_info),
    assertz(info_tool(T)),
    send(T, append_window, new(_, prolog_predicate_info_window)).

unlink(T) :->
    retractall(info_tool(T)),
    send_super(T, unlink).

predicate(T, P:prolog_predicate) :->
    "Show information on P"::
    send(T, slot, predicate, P),
    get(T, window, prolog_predicate_info_window, W),
    send(W, predicate, P),
    (   get(T, pane_frame, Frame)
    ->  ignore(send(Frame, update_tab_label))
    ;   true
    ).

pane_label(T, Label:name) :<-
    "What my tab is called"::
    (   get(T, predicate, P),
        P \== @nil
    ->  get(P, print_name, Name),
        format(atom(Label), 'Info: ~w', [Name])
    ;   Label = 'Predicate info'
    ).

:- pce_end_class(prolog_predicate_tool).


:- pce_begin_class(prolog_predicate_info_window, window,
                   "Show table with general properties of predicate").
:- use_class_template(arm).

variable(tabular,   tabular,          get, "Displayed table").
variable(predicate, prolog_predicate*, get, "Displayed predicate").

class_variable(header_colour,     colour, predicate_info_header_foreground,
               "Predicate header colour").
class_variable(header_background, colour, predicate_info_header_background,
               "Predicate header background").

initialise(W, P:[prolog_predicate]) :->
    "Create info sheet for P"::
    send_super(W, initialise),
    send(W, name, properties),
    send(W, pen, 0),
    send(W, scrollbars, vertical),
    send(W, restrict_scroll, @on),      % no scrolling past the table
    send(W, display, new(T, tabular)),
    send(T, rules, all),
    send(T, cell_spacing, -1),
    send(W, slot, tabular, T),
    (   P == @default
    ->  true
    ;   send(W, predicate, P)
    ).

resize(W) :->
    send_super(W, resize),
    get(W?visible, width, Width),
    send(W?tabular, table_width, Width-3).

clear(W) :->
    send(W?tabular, clear).

predicate(W, P:prolog_predicate) :->
    send(W, slot, predicate, P),
    send(W, update).

update(W) :->
    get(W, predicate, P),
    send(W, clear),
    get(P, pi, PI),
    (   PI = _:_
    ->  QPI = PI
    ;   QPI = _:PI
    ),
    forall(setof(Prop, pi_property(QPI, Prop), Props),
           send(W, properties, QPI, Props)).

pi_property(M:Name/Arity, Prop) :-
    integer(Arity),
    functor(Head, Name, Arity),
    current_predicate(M:Name/Arity),
    \+ predicate_property(M:Head, imported_from(_)),
    predicate_property(M:Head, Prop).
pi_property(M:Name/_, Prop) :-
    current_predicate(M:Name, Head),
    \+ predicate_property(M:Head, imported_from(_)),
    predicate_property(M:Head, Prop).

properties(W, QPI:prolog, Props:prolog) :->
    "Append property sheet or a specific definition"::
    get(W, tabular, T),
    format(atom(AQPI), '~q', [QPI]),
    get(W, class_variable_value, header_colour, HC),
    get(W, class_variable_value, header_background, HBG),
    send(T, append, AQPI, bold, halign := center, colspan := 2,
         background := HBG, colour := HC),
    send(T, next_row),
    partition(atom, Props, Atomic, Valued),
    (   select(file(File), Valued, Valued1),
        select(line_count(Line), Valued1, Valued2)
    ->  send(T, append, 'Source:', bold, right),
        send(T, append, source_location_text(source_location(File,Line))),
        send(T, next_row)
    ;   Valued2 = Valued
    ),
    delete(Atomic, visible, Atomic1),
    (   memberchk(meta_predicate(_), Valued2)
    ->  delete(Atomic1, transparent, Atomic2)
    ;   Atomic2 = Atomic1
    ),
    forall(member(P, Valued2), send(W, property, P)),
    atomic_list_concat(Atomic2, ', ', AtomicText),
    send(T, append, 'Flags:', bold, right),
    send(T, append, AtomicText),
    send(T, next_row).

property(W, Prop:prolog) :->
    "Append a property"::
    get(W, tabular, T),
    (   Prop = indexed(Indexes)
    ->  send(T, append, 'Indexed:', bold, right, valign := top),
        send(T, append, new(IT, tabular)),
        index_table(IT, Indexes)
    ;   Prop =.. [Name,Value]
    ->  send(T, append, string('%s:', Name?label_name), bold, right),
        format(atom(AValue), '~q', [Value]),
        send(T, append, AValue)
    ;   send(T, append, Prop?label_name, colspan := 2)
    ),
    send(T, next_row).

:- pce_end_class(prolog_predicate_info_window).

%!  index_table(+Tabular, +Indexes) is det.
%
%   Fill Tabular with the indexes of a predicate, as jiti_list/1 shows
%   them.  Virtual indexes, those that are not yet materialized, are
%   shown dimmed.

index_table(T, Indexes) :-
    send(T, rules, all),
    send(T, cell_spacing, -1),
    forall(member(H, ['Index', 'Buckets', 'Speedup', 'Coll', 'Flags']),
           send(T, append, H, bold, center)),
    send(T, next_row),
    forall(member(Index, Indexes),
           index_row(T, Index)).

index_row(T, Index) :-
    jiti_index_columns(Index, Columns),
    _{index:Arg, buckets:Buckets, speedup:Speedup0, collisions:Coll,
      flags:Flags, realised:Realised} :< Columns,
    (   Realised == true
    ->  FG = @default
    ;   FG = ui_inactive
    ),
    format(atom(Speedup), '~1f', [Speedup0]),
    forall(member(Value-Align, [ Arg-left, Buckets-right, Speedup-right,
                                 Coll-right, Flags-left ]),
           ( format(atom(Text), '~w', [Value]),
             send(T, append, Text, halign := Align, colour := FG)
           )),
    send(T, next_row).


:- pce_begin_class(source_location_text, text,
                   "Indicate a source location").

variable(location, source_location, get, "Represented location").

initialise(T, Loc:source_location) :->
    "Create from source location"::
    send_super(T, initialise, Loc?print_name),
    send(T, slot, location, Loc).

:- pce_global(@source_location_text_recogniser,
              new(handler_group(@arm_recogniser,
                                click_gesture(left, '', single,
                                              message(@receiver, edit))))).

event(T, Ev:event) :->
    (   send_super(T, event, Ev)
    ->  true
    ;   send(@source_location_text_recogniser, event, Ev)
    ).


arm(TF, Val:bool) :->
    "Preview activiity"::
    (   Val == @on
    ->  send(TF, underline, @on)
    ;   send(TF, underline, @off)
    ).

edit(T) :->
    "Show the location in PceEmacs, starting it if needed"::
    get(T, location, Loc),
    start_emacs,
    send(@emacs, goto_source_location, Loc).

:- pce_end_class(source_location_text).
