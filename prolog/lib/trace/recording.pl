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

:- module(prolog_recording,
          [ navigate_recording/3,       % +Node, +Options, -Action
            confirm_recording/1,        % +Message
            close_recording/0
          ]).
:- use_module(library(pce)).
:- use_module(library(debug)).
:- use_module(library(pce_toc)).
:- use_module(library(pce_filter_item)).
:- use_module(viewterm).
:- use_module(trace).
:- use_module(gui).
:- use_module(util).
:- use_module(goal_text, []).
:- autoload(source_notes,
            [ clause_notes/3, goal_notes/3, note_markup/2, binding_markup/3,
              long_value_text/2
            ]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(lists), [append/3, last/2, member/2, memberchk/2, nth1/3]).
:- autoload(library(pairs), [pairs_values/2]).
:- autoload(library(prolog_ddebug_session),
            [ dd_session/3, dd_current/2, dd_current_children/2, dd_move/3, dd_describe/3,
              dd_filter/4, dd_path/2, dd_outline/4,
              dd_query/3, dd_query_prefix/3
            ]).
:- autoload(library(prolog_key_predicates), [key_predicates/2]).
:- autoload(library(prolog_diagnose),
            [ dd_kind/2, dd_goal/2, dd_clause/2, dd_clauses/4, dd_location/2,
              dd_call_site/3, dd_call_location/2, dd_bindings/2, dd_clause_bindings/4,
              dd_residual_program/2, dd_property/2
            ]).
:- autoload(library(listing), [portray_clause/2]).
:- autoload(library(pce_emacs), [start_emacs/0]).
:- autoload(library(swi/pce_idg_viewer), [idg_scope/3]).
:- autoload(library(swi/table_graph), [table_graph_create/5]).
:- autoload(library(prolog_table_dependencies), [table_dependencies/3]).
:- autoload(library(prolog_proof), [refused_hazards/3]).

/** <module> Browse recorded goals in the GUI tracer

This is the window of gddebug/1.  It shows goals that are recorded by
library(prolog_proof) and library(prolog_proof_search).  As the tracer, it
shows the goals and the source, but one can go in any direction.  The values
of the variables are behind the lines of the source.

The recorded data and the session (see library(prolog_ddebug_session)) are
on the stacks of the thread that recorded the goal.  It is large, and going
to a node may run a goal, which must be done in this thread.  Therefore the
thread waits for a _request_, handles it and sends a description of the
new current node to the window.  This description is limited in size.  Nodes
are identified by their path, see dd_path/2.  Requests are

  - move(Move)
    See dd_move/3
  - more(Path)
    Go to Path and show more children
  - filter(Text, Scope, Which)
    Find the goals below the node Scope that match Text, which is plain text
    or a pattern as described with dd_query/3.  If Text is "",
    find what is needed to show the current node in the entire tree.  Does
    not change the current node.  Which is one of `all`, `tabled` to only
    show tabled goals or `undefined` to only show tabled goals that are
    undefined.  This remains so until the next filter request.
  - tables(Path)
    Find the dependencies between the tables for the goal Path and show them.
    Does not change the current node.
  - next
    Quit and ask for the next answer
  - quit
*/

:- dynamic
    recording_view/3.                   % Thread, BreakLevel, View
:- thread_local
    busy/0.

%!  navigate_recording(+Node, +Options, -Action) is det.
%
%   Browse from Node.  This is a navigator for ddebug/2.  Action is `quit`
%   or `next`.

navigate_recording(Node, Options, Action) :-
    dd_session(Node, Options, Session),
    (   dd_kind(Node, proof)
    ->  Next = true
    ;   Next = false
    ),
    default_limit(Limit),
    query_label(Node, Label),
    open_view(Label, View),
    send_tracer(View, clear),
    serve(#{session:Session, limit:Limit, next:Next, message:"",
            which:all, find:none},
          View, Action).

default_limit(100).

%   Serve requests until the user is done.  The state is a dict with keys
%
%     - session
%     - limit
%       Maximum number of children to show.
%     - next
%       `true` if we can ask for the next answer.
%     - message
%       Tells why the last request failed.
%     - which
%       Goals shown in the tree.  One of `all`, `tabled`, `undefined` or
%       `key`.
%     - find
%       What the user wants to find, as needed for dd_find/3, or `none`.
%     - key_predicates
%       Result of key_predicates/2 after the user asked for `key`.
%     - tables
%       If `which` is not `all`, the result of dd_outline/4 for the last
%       move.
%
%   While waiting, the global variable `prolog_recording` provides the state
%   for goals that are called from the GUI.  See argument_value/2.

serve(State, View, Action) :-
    b_setval(prolog_recording, State),
    description(State, View, Description),
    update_view(View, show_goal(Description)),
    serve_request(State, View, Action).

serve_request(State, View, Action) :-
    next_request(View, Request),
    debug(recording, 'Request: ~p', [Request]),
    (   last_request(Request)
    ->  Action = Request,
        done(Action, View)
    ;   Request = filter(Text, Scope, Which)
    ->  handle_filter(Text, Scope, Which, State, State1, View),
        serve_request(State1, View, Action)
    ;   Request = tables(Path)
    ->  handle_tables(Path, State, View),
        serve_request(State, View, Action)
    ;   handle(Request, State, State1),
        serve(State1, View, Action)
    ).

handle_filter(Text, Scope, Which, State0, State, View) :-
    (   catch(interruptible(( find_term(Text, State0, State1),
                              filter(Which, Text, Scope, State1, State2,
                                     Result)
                            )),
              Ex, true)
    ->  (   var(Ex)
        ->  State = State2.put(which, Which),
            b_setval(prolog_recording, State),
            update_view(View, show_filter(Result.put(which, Which)))
        ;   Ex = unwind(_)
        ->  throw(Ex)
        ;   State = State0,
            failed_message(Ex, Message),
            update_view(View, report(warning, '%s', Message))
        )
    ;   State = State0,
        update_view(View, report(warning, 'There is no such goal'))
    ).

%   handle_tables(+Path, +State, +View)
%
%   Find which tables are used for the goal Path.  This runs the clauses for
%   these tables again.  We only know about side effects if the tables were
%   created while recording.

handle_tables(Path, State, View) :-
    (   catch(interruptible(goal_tables(Path, State, Result)), Ex, true)
    ->  true
    ;   Result = report(warning, 'There is no such goal')
    ),
    (   var(Ex)
    ->  update_view(View, Result)
    ;   Ex = unwind(_)
    ->  throw(Ex)
    ;   failed_message(Ex, Message),
        update_view(View, report(warning, '%s', Message))
    ).

goal_tables(Path, State, Result) :-
    dd_move(path(Path), State.session, Session),
    dd_current(Session, Node),
    dd_goal(Node, Goal),
    findall(Hazard, dd_property(Node, hazard(Hazard)), Hazards),
    refused_hazards(Hazards, Refused, []),
    (   Refused \== [],
        \+ confirm_recording(ddebug(side_effects(Goal, Refused)))
    ->  Result = report(status, 'Cancelled')
    ;   table_dependencies([Goal], Graph, [more(More)]),
        Graph = graph([node(_, M:Head, Kind)|_], _),
        (   Kind = table(_, _)
        ->  thread_self_id(Thread),
            table_graph_create(Thread, M:Head, Graph, More, Id),
            functor(Head, Name, Arity),
            Result = show_tables(Id, M:Name/Arity)
        ;   Result = report(warning, 'There is no complete table for this goal')
        )
    ).

find_term("", State0, State) =>
    State = State0.put(find, none).
find_term(Text, State0, State) =>
    dd_query(Text, Term, []),
    State = State0.put(find, Term).

%   match_options(+State, -Options)
%
%   Options to add the key `match` to goals the user wants to find.

match_options(State, Options), State.find == none =>
    Options = [].
match_options(State, Options) =>
    Options = [match(State.find)].

%   filter(+Which, +Text, +Scope, +State0, -State, -Result)
%
%   As filter/4.  If we do not show all goals, Result has the key `tables`
%   with the result of dd_outline/4.  If Text is not "", this has all goals
%   below Scope and the view selects the ones that have the key `match`.

filter(all, Text, Scope, State0, State, Result) =>
    State = State0,
    filter(Text, Scope, State0, Result).
filter(Which, Text, Scope, State0, State, Result) =>
    callers(State0.session, State0.limit, [], Callers),
    find_key_predicates(Which, State0, State1),
    Session0 = State1.session,
    (   Text == ""
    ->  tables(Which, State1, Session, Tables, [reset(true)])
    ;   dd_move(path(Scope), Session0, Session1),
        tables(Which, State1.put(session, Session1), Session2, Tables,
               [reset(true), open(all), max_goals(500)]),
        Session = Session0.put(#{ opened:Session2.opened,
                                  tables:Session2.tables })
    ),
    State = State1.put(#{session:Session, tables:Tables}),
    Result = #{ text:Text, scope:Scope, callers:Callers,
                tables:Tables.put(reset, true) }.

find_key_predicates(key, State0, State),
    \+ get_dict(key_predicates, State0, _) =>
    dd_move(top, State0.session, Session),
    dd_current(Session, Node),
    dd_goal(Node, Goal),
    key_predicates(Goal, PIs),
    State = State0.put(key_predicates, PIs).
find_key_predicates(_, State0, State) =>
    State = State0.

%   tables(+Which, +State, -Session, -Tables, +Options)

tables(Which, State, S, Tables, Options) =>
    match_options(State, Match),
    append(Match, Options, Options1),
    outline(Which, State, S, Tables, Options1).

outline(tabled, State, S, Tables, Options) =>
    append(Options, [open(decisive),max_goals(100),max_depth(6),
                     predicate(true)], Options1),
    dd_outline(State.session, S, Tables, Options1).
outline(key, State, S, Tables, Options) =>
    append(Options,
           [ select(predicates(State.key_predicates)),
             open(decisive),max_goals(100),max_depth(6),
             predicate(true)
           ], Options1),
    dd_outline(State.session, S, Tables, Options1).
outline(undefined, State, S, Tables, Options) =>
    append(Options, [undefined(true),open(undefined),max_depth(6),
                     predicate(true)], Options1),
    dd_outline(State.session, S, Tables, Options1).

%   filter(+Text, +Scope, +State, -Result)
%
%   Result is the result of dd_filter/4, extended  with the keys `text` and
%   `scope` or, if Text is "", a dict with only  the keys `text`, `scope` and
%   `callers`.  The latter is a list of dicts with keys `path` and
%   `children` for the current goal and its callers, the top first.

filter("", Scope, State, Result) =>
    callers(State.session, State.limit, [], Callers),
    Result = #{text:"", scope:Scope, callers:Callers}.
filter(Text, Scope, State, Result) =>
    dd_move(path(Scope), State.session, Session),
    dd_filter(State.find, Session, Result0,
              [max_depth(6), predicate(true)]),
    Result = Result0.put(#{text:Text, scope:Scope}).

callers(Session, Limit, Callers0, Callers) :-
    dd_path(Session, Path),
    children_limit(Callers0, Limit, Max),
    dd_describe(Session, Description, [ max_children(Max), max_depth(6),
                                        predicate(true) ]),
    Callers1 = [Description.put(#{path:Path, message:""})|Callers0],
    (   Path \== top,
        dd_move(up, Session, Up)
    ->  callers(Up, Limit, Callers1, Callers)
    ;   Callers = Callers1
    ).

%   Make sure to include the child that leads to the current goal.

children_limit([Below|_], Limit, Max) :-
    path_step(Below.path, Step),
    integer(Step),
    !,
    Max is max(Limit, Step).
children_limit(_, Limit, Limit).

last_request(quit).
last_request(next).

done(quit, _) :-
    close_recording.
done(next, View) :-
    send_tracer(View, report(status, 'Looking for the next answer ...')).

handle(Request, S0, S) :-
    (   catch(interruptible(request(Request, S0, S1)), Ex, true)
    ->  (   var(Ex)
        ->  S = S1.put(message, "")
        ;   Ex = unwind(_)
        ->  throw(Ex)
        ;   failed_message(Ex, Message),
            S = S0.put(message, Message)
        )
    ;   S = S0.put(message, "There is no such goal")
    ).

failed_message(recording(interrupted), Message) =>
    Message = "Interrupted".
failed_message(error(permission_error(replay(Why), goal, _), _), Message) =>
    format(string(Message), 'Cannot run this goal again: ~w', [Why]).
failed_message(Ex, Message) =>
    message_to_string(Ex, Message).

request(move(Move), S0, S) =>
    dd_move(Move, S0.session, Session1),
    default_limit(Limit),
    S1 = S0.put(limit, Limit),
    (   S0.which == all
    ->  S = S1.put(session, Session1)
    ;   tables(S0.which, S1.put(session, Session1), Session, Tables, []),
        S = S1.put(#{session:Session, tables:Tables})
    ).
request(more(Path), S0, S) =>
    dd_move(path(Path), S0.session, Session),
    Limit is S0.limit*5,
    S = S0.put(#{session:Session, limit:Limit}).

%!  interruptible(:Goal) is semidet.
%
%   Run once(Goal) such that interrupt/0, called as a signal, stops it.

:- meta_predicate interruptible(0).

interruptible(Goal) :-
    setup_call_cleanup(asserta(busy), once(Goal), retractall(busy)).

interrupt :-
    (   busy
    ->  throw(recording(interrupted))
    ;   true
    ).


                /*******************************
                *           THE VIEW           *
                *******************************/

%   Find or create the view for this thread.  Label is the label of its tab.

open_view(Label, View) :-
    current_view(View),
    !,
    send_tracer(View, query_label(Label)).
open_view(Label, View) :-
    thread_self_id(Thread),
    current_break_level(Level),
    (   send_pce(( new(View, prolog_recording_view(Level, Thread)),
                   send(View, query_label, Label),
                   send(View, open)
                 ))
    ->  true
    ;   throw(error(system_error(cannot_open(prolog_recording_view)), _))
    ).

%!  query_label(+Node, -Label:atom) is det.
%
%   Label is the goal of Node as shown in the tree, i.e., without its module.

query_label(Node, Label) :-
    dd_goal(Node, Goal0),
    strip_module(Goal0, _, Goal1),
    copy_term(Goal1, Goal, _),
    numbervars(Goal, 0, _, [singletons(true)]),
    format(atom(Label), '~W',
           [ Goal,
             [ quoted(true), portray(true), numbervars(true),
               max_depth(6), spacing(next_argument)
             ]
           ]).

current_view(View) :-
    thread_self_id(Thread),
    current_break_level(Level),
    recording_view(Thread, Level, View),
    object(View),
    !.

current_break_level(Level) :-
    current_prolog_flag(break_level, Level),
    !.
current_break_level(-1).

%!  confirm_recording(+Message) is semidet.
%
%   Ask whether we can run a goal that has side effects again.

confirm_recording(Message) :-
    message_to_string(Message, Text),
    (   current_view(View)
    ->  true
    ;   View = @default
    ),
    send_pce(send(@display, confirm, View, 'Run it again?', '%s', Text)).

%!  close_recording is det.
%
%   Close the view for this thread, if any.  Does not wait for this, so we
%   can also do this if the thread is aborted.

close_recording :-
    (   current_view(View)
    ->  retractall(recording_view(_, _, View)),
        send_pce_async(destroy_view(View))
    ;   true
    ).

destroy_view(View) :-
    (   object(View)
    ->  ignore(send(View, destroy))
    ;   true
    ).

%   The user may have closed the window while we were working.

update_view(View, Message) :-
    (   object(View)
    ->  ignore(send_tracer(View, Message))
    ;   true
    ).

next_request(View, Request) :-
    \+ object(View),
    !,
    Request = quit.
next_request(View, Request) :-
    thread_self_id(Me),
    pce_thread(Me),
    !,
    get(View, next_request, Request).
next_request(View, Request) :-
    send_tracer(View, prepare_action),
    wait_debug_action(Request).


                /*******************************
                *          DESCRIPTION         *
                *******************************/

%   Description is the result of dd_describe/3, extended with
%
%     - definition
%       How to show the definition in the source window.  This is a dict
%       with keys `source`, `label` and `notes`.  The latter is a list
%       note(Start, Length, What) to show behind the lines.  See
%       clause_notes/3.  The source is one of
%       range(File, CharA, CharZ, Style), line(File, Line, Style) or
%       clauses(File, Marks), where Marks is a list
%       mark(CharA, CharZ, Style, Head) and Head is the start of the clause.  The label is a string.  This dict is empty if
%       we have no source.
%     - call
%       As `definition` for the goal in the clause that called it.
%     - next, message
%     - tables
%       Result of dd_outline/4 if we do not show all goals.

description(State, View, Description) :-
    Session = State.session,
    dd_current(Session, Node),
    match_options(State, Match),
    dd_describe(Session, Description0,
                [ max_children(State.limit),
                  max_answers(1),
                  max_depth(6),
                  predicate(true)
                | Match
                ]),
    node_style(Description0, Style),
    dd_current_children(Session, Children),
    node_definition(Node, Children, Style, View, Definition),
    node_call(Node, Style, View, Call),
    Description1 = Description0.put(#{ definition:Definition,
                                       call:Call,
                                       next:State.next,
                                       message:State.message
                                     }),
    (   State.which == all
    ->  Description = Description1
    ;   Description = Description1.put(tables, State.tables)
    ).

%   For a proof or answer, the definition is the clause that was used.  For a
%   call this is the predicate, where we mark what happened to the clauses.

node_definition(Node, Children, Style, View, Definition) :-
    (   dd_clause(Node, Clause),
        clause_range(View, Clause, unify, File, CharA, CharZ)
    ->  nth_clause(_, Nth, Clause),
        clause_label(Clause, Name),
        format(string(Label), 'Clause ~D of ~w', [Nth, Name]),
        node_notes(Node, Clause, Notes),
        Definition = #{ source:range(File, CharA, CharZ, Style),
                        label:Label, notes:Notes }
    ;   dd_clauses(Node, Children, Clauses, [max_clauses(50)]),
        clause_marks(Clauses, View, File, Marks)
    ->  Clauses = [clause(Clause,_)|_],
        clause_label(Clause, Name),
        clauses_note(Clauses, Note),
        format(string(Label), '~w: ~w', [Name, Note]),
        clauses_notes(Clauses, Node, Children, File, Notes),
        Definition = #{ source:clauses(File, Marks), label:Label,
                        notes:Notes }
    ;   dd_location(Node, File:Line)
    ->  dd_goal(Node, Goal),
        goal_label(Goal, Name),
        format(string(Label), 'Definition of ~w', [Name]),
        Definition = #{ source:line(File, Line, Style), label:Label,
                        notes:[] }
    ;   Definition = #{}
    ).

node_notes(Node, Clause, Notes) :-
    (   dd_bindings(Node, Bindings)
    ->  clause_notes(Clause, Bindings, Notes)
    ;   Notes = []
    ).

%   Notes for the clauses that match and are in File.

clauses_notes(Clauses, Node, Children, File, Notes) :-
    findall(Note,
            ( member(clause(Clause,Status), Clauses),
              Status \== no_match,
              clause_property(Clause, file(File)),
              clause_note(Clause, Node, Children, Note)
            ), Notes).

clause_note(Clause, Node, Children, Note) :-
    dd_clause_bindings(Node, Children, Clause, Bindings),
    clause_notes(Clause, Bindings, Notes),
    member(Note, Notes).
clause_note(Clause, _, Children, Note) :-
    goal_notes(Clause, Children, Notes),
    member(Note, Notes).

node_call(Node, Style, View, Call) :-
    (   dd_call_site(Node, Clause, PC),
        clause_range(View, Clause, PC, File, CharA, CharZ)
    ->  clause_label(Clause, Name),
        file_base_name(File, Base),
        (   dd_call_location(Node, _:Line)
        ->  format(string(Label), 'Called from ~w, ~w:~d', [Name, Base, Line])
        ;   format(string(Label), 'Called from ~w, ~w', [Name, Base])
        ),
        Call = #{ source:range(File, CharA, CharZ, Style), label:Label,
                  notes:[] }
    ;   Call = #{}
    ).

clause_label(Clause, Label) :-
    clause_property(Clause, predicate(_:PI)),
    format(string(Label), '~q', [PI]).

goal_label(_:Goal, Label) :-
    functor(Goal, Name, Arity),
    format(string(Label), '~q', [Name/Arity]).

%   Marks for the clauses in the file of the first clause that is relevant.
%   These are sorted by relevance: the first is made visible.

clause_marks(Clauses, View, File, Marks) :-
    findall(Rank-mark(File0, CharA, CharZ, Style, Head),
            ( member(clause(Clause,Status), Clauses),
              status_mark(Status, Rank, Style, PC),
              clause_range(View, Clause, PC, File0, CharA, CharZ),
              clause_range(View, Clause, unify, File0, Head, _)
            ), Pairs0),
    keysort(Pairs0, Pairs),
    pairs_values(Pairs, Marks0),
    Marks0 = [mark(File,_,_,_,_)|_],
    findall(mark(CharA, CharZ, Style, Head),
            member(mark(File, CharA, CharZ, Style, Head), Marks0),
            Marks).

status_mark(raised(PC),  1, exception, PC).
status_mark(failed(PC),  2, fail,      PC).
status_mark(stopped(PC), 3, redo,      PC).
status_mark(undefined(_),4, undefined, unify).
status_mark(answers(_),  5, exit,      unify).
status_mark(match,       6, unify,     unify).
status_mark(no_match,    7, no_match,  unify).

clauses_note(Clauses, Note) :-
    length(Clauses, Count),
    aggregate_all(count, member(clause(_,no_match), Clauses), NoMatch),
    Match is Count-NoMatch,
    (   Match == 0
    ->  Note = "no matching clause"
    ;   Count == 1
    ->  Note = "1 clause"
    ;   format(string(Note), '~D of ~D clauses match', [Match, Count])
    ).

clause_range(View, Clause, PC, File, CharA, CharZ) :-
    catch(subgoal_position(View, Clause, PC, File, CharA, CharZ),
          error(_,_), fail),
    integer(CharA),
    integer(CharZ).

node_style(Description, Style) :-
    goal_result(Description, Result),
    result_style(Result, Style).

result_style(true,      exit).
result_style(failed,    fail).
result_style(raised,    exception).
result_style(undefined, undefined).

%!  variable_value(+Clause, +Name, -Value) is semidet.
%
%   Value is the value of the variable Name of Clause for the current node.
%   Runs in the thread that is being debugged while this waits for a request.

variable_value(Clause, Name, Value) :-
    b_getval(prolog_recording, State),
    dd_current(State.session, Node),
    (   dd_clause(Node, Clause)
    ->  dd_bindings(Node, Bindings)
    ;   dd_current_children(State.session, Children),
        dd_clause_bindings(Node, Children, Clause, Bindings)
    ),
    memberchk(Name=Value, Bindings).

variable_text(Clause, Name, Text) :-
    variable_value(Clause, Name, Value),
    long_value_text(Value, Text).

%!  goal_term(+Path, -Goal) is semidet.
%
%   Goal of the node Path.  Runs in the thread that is being debugged.

goal_term(Path, Goal) :-
    b_getval(prolog_recording, State),
    dd_move(path(Path), State.session, Session),
    dd_current(Session, Node),
    dd_goal(Node, Goal).

%   predicate_source(+PI, -File)
%
%   File is the loaded file that defines PI.  If the definition is in an
%   included file this is the file that includes it.  Fails for predicates
%   from the boot files as we have no call graph for these.

predicate_source(M:Name/Arity, File) :-
    functor(Head, Name, Arity),
    (   source_file(M:Head, File)
    ->  true
    ;   predicate_property(M:Head, file(File))
    ),
    source_file(File).

predicate_has_property(M:Name/Arity, Property) :-
    functor(Head, Name, Arity),
    predicate_property(M:Head, Property).

%!  residual_program(+Path, -Clauses) is semidet.
%
%   Clauses is the residual program for the node Path.  Runs in the thread
%   that is being debugged, as argument_value/2.

residual_program(Path, Clauses) :-
    b_getval(prolog_recording, State),
    dd_move(path(Path), State.session, Session),
    dd_current(Session, Node),
    dd_residual_program(Node, Clauses).


                /*******************************
                *             VIEW             *
                *******************************/

:- discontiguous
    resource/3.

:- pce_begin_class(prolog_recording_view, prolog_execution_view,
                   "Browse recorded goals").

class_variable(pane_icon, name*, 'ide/tools/debugger.svg',
               "Image shown on my tab").

variable(request,      prolog, get, "Last request of the user").
variable(can_ask_next, bool := @off, get, "We can ask for the next answer").
variable(undefined,    bool := @off, get, "Current goal is undefined").
variable(query_label,  name*, get, "The goal that was recorded").
variable(can_search,   bool := @off, get, "Can show all calls of current goal").
variable(sources,      prolog, get, "Dict with the definition and the call").
variable(show_source,  {definition,call} := definition, get,
         "What the user wants to see in the source window").

initialise(F, Level:int, Thread:'int|name') :->
    send_super(F, initialise, recording, Level, Thread),
    get(F, member, stack, Tree),
    send(F, append_window, new(prolog_recording_filter), Tree, above),
    get(F, source, Source),
    send(F, append_window, new(prolog_recording_location), Source, above),
    asserta(recording_view(Thread, Level, F)).

unlink(F) :->
    (   retract(recording_view(_, _, F)) % else closed by the thread
    ->  ignore(send(F, request, quit))
    ;   true
    ),
    send_super(F, unlink).

create_buttons(_F, D:prolog_recording_buttons) :<-
    "Buttons to browse"::
    new(D, prolog_recording_buttons).

create_navigator(_F, T:prolog_recording_tree) :<-
    "The recorded goals"::
    new(T, prolog_recording_tree),
    send(T, size, size(600,250)),
    send(T, label, 'Goals').

create_bindings(_F, _:prolog_bindings_view) :<-
    "No window: values are shown in the source"::
    fail.

pane_label(F, Label:name) :<-
    "What my tab is called: the goal.  My icon tells what I am"::
    (   get(F, query_label, Label),
        Label \== @nil
    ->  true
    ;   Label = 'Recording'
    ).

query_label(F, Label:name) :->
    "Name my tab after the goal"::
    send(F, slot, query_label, Label),
    (   get(F, container, pane_frame, Frame)
    ->  ignore(send(Frame, update_tab_label)),
        ignore(send(Frame, update_label))
    ;   true
    ).

menu_bar_key(_F, Key:name) :<-
    "All recordings ask for the same menu bar"::
    Key = recording.

:- pce_group(request).

prepare_action(F) :->
    "Prepare for reading an action"::
    (   get(F, request, Request),
        browse_request(Request)
    ->  send(F?display, busy_cursor, @nil),
        send(F, mode, wait_user)
    ;   send_super(F, prepare_action)
    ),
    in_pce_thread(late_filter(F)).     % if the user typed while we were busy

filtering(F) :->
    "True if the user is typing in the filter"::
    get(F, window, prolog_recording_filter, D),
    get(F, current, D).

%   Keys are first posted to the window below the mouse.  This window may
%   not use them for the buttons if the user is typing in the filter.

source_typed(F, Typed:'event|event_id') :->
    "Use the keys of the buttons, unless the user types a filter"::
    \+ send(F, filtering),
    (   get(F, window, prolog_recording_filter, D),
        send(D, button_typed, Typed)
    ->  true
    ;   get(F, window, prolog_recording_location, L),
        send(L, button_typed, Typed)
    ->  true
    ;   send_super(F, source_typed, Typed)
    ).

input_focus(F, Focus:bool) :->
    "Give the keyboard to the source, unless the user types a filter"::
    (   Focus == @on,
        send(F, filtering)
    ->  send_class(F, tool_pane, input_focus(Focus))
    ;   send_super(F, input_focus, Focus)
    ).

%   True if the user is looking at the window while asking for Request.  In
%   this case we do not ->open the window again because this moves the
%   focus, closing the popup of the goals.

browse_request(move(_)).
browse_request(more(_)).
browse_request(filter(_,_,_)).
browse_request(tables(_)).

%   The user may close the window before we get here.

late_filter(F) :-
    (   object(F)
    ->  ignore(send(F, apply_filter))
    ;   true
    ).

request(F, Request:prolog) :->
    "Ask the thread that recorded the goal to do something"::
    (   get(F, mode, wait_user)
    ->  send(F, slot, request, Request),
        get(F, thread, Thread),
        send(F, mode, replied),
        (   pce_thread(Thread)
        ->  send(F, return_action, request)
        ;   thread_debug_queue(Thread, Queue),
            thread_send_message(Queue, '$trace'(action(Request), action))
        )
    ;   send(F, report, warning, 'Busy'),
        fail
    ).

next_request(F, Request:prolog) :<-
    "Wait for a request if I run in the same thread"::
    send(F, prepare_action),
    get(F, confirm, Reply),
    (   Reply == request
    ->  get(F, request, Request)
    ;   Request = quit                  % window is gone
    ).

:- pce_group(actions).

up(F) :->
    "Go to the goal that called the current one"::
    send(F, move, up).

down(F) :->
    "Go to the first goal called by the current one"::
    send(F, move, down(1)).

previous(F) :->
    "Go to the previous goal of the same clause"::
    send(F, move, sibling(-1)).

next(F) :->
    "Go to the next goal of the same clause"::
    send(F, move, sibling(1)).

move(F, Move:prolog) :->
    "Go to a nearby goal in the tree we show"::
    get(F, member, stack, Tree),
    (   get(Tree, shows, all)
    ->  send(F, request, move(Move))
    ;   get(Tree, neighbour, Move, Path)
    ->  send(F, request, move(path(Path)))
    ;   send(F, report, warning, 'There is no such goal')
    ).

top(F) :->
    "Go to the query"::
    send(F, request, move(top)).

search(F, Path:[name]) :->
    "Show all calls made by a goal.  Default is the current one"::
    (   Path \== @default
    ->  child_path(Path, s, Calls),
        send(F, request, move(path(Calls)))
    ;   get(F, can_search, @on)
    ->  send(F, request, move(search))
    ;   send(F, report, warning, 'Already showing all calls')
    ).

next_answer(F) :->
    "Ask for the next answer of the query"::
    (   get(F, can_ask_next, @on)
    ->  send(F, request, next)
    ;   send(F, report, warning, 'There are no more answers')
    ).

quit(F) :->
    "Stop browsing"::
    (   get(F, mode, wait_user)
    ->  send(F, request, quit)
    ;   send(F, destroy)
    ).

release(F) :->
    "My window is closed: stop browsing"::
    send(F, request, quit).

forget(F) :->
    "My window is closed while the thread is killed"::
    retractall(recording_view(_, _, F)).

interrupt(F) :->
    "Stop running a goal to find the goals it called"::
    get(F, thread, Thread),
    thread_signal(Thread, prolog_recording:interrupt).

filter(F) :->
    "Type a filter for the goals"::
    get(F, window, prolog_recording_filter, D),
    send(D, start).

apply_filter(F) :->
    "Ask to find goals if what the user wants to see changed"::
    get(F, member, stack, Tree),
    (   get(F, mode, wait_user),
        \+ get(Tree, current, @nil),
        get(Tree, wanted, Wanted),
        \+ get(Tree, applied, Wanted)
    ->  send(Tree, slot, applied, Wanted),
        send(F, request, Wanted)
    ;   true
    ).

details(F) :->
    "Show the value of the variable at the caret or the current goal"::
    get(F, source, V),
    get(V, caret, Caret),
    (   get(V?text_buffer, find_fragment,
            and(message(@arg1, has_send_method, view_value),
                message(@arg1, overlap, Caret)),
            Fragment)
    ->  send(Fragment, view_value)
    ;   send(F, view_goal)
    ).

view_goal(F, Path:[name]) :->
    "Show a goal in the term viewer"::
    get(F, member, stack, Tree),
    (   Path == @default
    ->  get(Tree, current, ThePath)
    ;   ThePath = Path
    ),
    (   \+ get(F, mode, wait_user)
    ->  send(F, report, warning, 'Busy')
    ;   new(Source, prolog_recorded_goal(F, ThePath)),
        get(Source, value, Goal)
    ->  get(Tree, goal_text, ThePath, Comment),
        view_term(Goal, [ label('Goal'),
                          comment(Comment),
                          source_object(Source),
                          expose(true)
                        ])
    ;   send(F, report, warning, 'Could not get this goal')
    ).

residual(F, Path:[name]) :->
    "Show the residual program for an undefined goal"::
    get(F, member, stack, Tree),
    (   Path == @default
    ->  get(Tree, current, ThePath)
    ;   ThePath = Path
    ),
    (   \+ get(F, mode, wait_user)
    ->  send(F, report, warning, 'Busy')
    ;   catch(in_debug_thread(F, residual_program(ThePath, Clauses)),
              Ex, true)
    ->  (   var(Ex)
        ->  get(Tree, goal_text, ThePath, Goal),
            show_residual_program(Goal, Clauses)
        ;   message_to_string(Ex, Message),
            send(F, report, warning, '%s', Message)
        )
    ;   send(F, report, warning, 'This goal is not undefined')
    ).

%   Incremental tabling maintains the dependencies.  For other tables, the
%   thread that recorded the goal must run the clauses again.

dependencies(F, Path:name) :->
    "Show the dependencies between the tables for a goal"::
    get(F, member, stack, Tree),
    goal_predicate(Tree, Path, PI),
    get(F, thread, Thread),
    (   idg_scope(Thread, PI, Scope)
    ->  send(@prolog_ide, idg_viewer, Scope, PI)
    ;   predicate_has_property(PI, tabled)
    ->  (   send(F, request, tables(Path))
        ->  send(F, report, progress, 'Finding dependencies ...')
        ;   true
        )
    ;   send(F, report, warning, 'This predicate has no dependencies')
    ).

show_tables(F, Id:name, PI:prolog) :->
    "Show the dependencies found for request tables(Path)"::
    send(F, report, done),
    send(@prolog_ide, idg_viewer, Id, PI).

file_call_graph(F, Path:name) :->
    "Show the predicate of a goal in the call graph of its file"::
    get(F, member, stack, Tree),
    goal_predicate(Tree, Path, PI),
    (   predicate_source(PI, File)
    ->  send(@prolog_ide, xref, File, PI)
    ;   send(F, report, warning, 'This predicate has no source')
    ).

refresh_bindings(F) :->
    "Update after changing how values are shown"::
    get(F, member, stack, Tree),
    get(Tree, current, Path),
    ignore(send(F, request, move(path(Path)))).

copy_goal(F) :->
    "Copy the current goal"::
    get(F, member, stack, Tree),
    get(Tree, current, Path),
    Path \== @nil,
    get(Tree, goal_text, Path, Goal),
    send(@display, copy, Goal),
    send(F, report, inform, 'Copied goal to clipboard').

:- pce_group(show).

show_goal(F, Description:prolog) :->
    "Show a goal as described by description/3"::
    get(F, member, stack, Tree),
    send(Tree, show_goal, Description),
    Sources = #{definition:Description.definition, call:Description.call},
    send(F, slot, sources, Sources),
    send(F, update_source),
    (   goal_result(Description, undefined)
    ->  send(F, slot, undefined, @on)
    ;   get_dict(undefined_count, Description, _)
    ->  send(F, slot, undefined, @on)
    ;   send(F, slot, undefined, @off)
    ),
    (   Description.kind == call
    ->  send(F, slot, can_search, @off)
    ;   send(F, slot, can_search, @on)
    ),
    (   Description.next == true
    ->  send(F, slot, can_ask_next, @on)
    ;   send(F, slot, can_ask_next, @off)
    ),
    show_status(Description, F).

show_source(F, What:[{definition,call}]) :->
    "Show the definition or the call.  Default is the other one"::
    (   What \== @default
    ->  Show = What
    ;   get(F, shown_source, Shown),
        other_source(Shown, Show)
    ),
    get(F, sources, Sources),
    (   _ = Sources.Show.get(source)
    ->  send(F, slot, show_source, Show),
        send(F, update_source)
    ;   Show == call
    ->  send(F, report, warning, 'No source for the call')
    ;   send(F, report, warning, 'No source for the definition')
    ).

shown_source(F, Shown:{definition,call}) :<-
    "What we show.  This may not be what the user wants"::
    get(F, sources, Sources),
    get(F, show_source, Show),
    (   _ = Sources.Show.get(source)
    ->  Shown = Show
    ;   other_source(Show, Shown)
    ).

update_source(F) :->
    "Show the definition or the call in the source window"::
    get(F, sources, Sources),
    get(F, shown_source, Shown),
    get(F, window, prolog_recording_location, L),
    send(L, show, Sources, Shown),
    (   get_dict(source, Sources.Shown, Source)
    ->  show_source(Source, F),
        show_notes(Sources.Shown.notes, F)
    ;   show_source(none, F)
    ).

show_filter(F, Result:prolog) :->
    "Show the goals found by filter/4"::
    get(F, member, stack, Tree),
    send(Tree, show_filter, Result),
    (   get_dict(tables, Result, Tables)
    ->  get(Tree, matches, Matches),
        tables_status(Tables, Result, Matches, Text),
        send(F, report, status, '%s', Text)
    ;   get_dict(count, Result, Count)
    ->  get(Tree, matches, Matches),
        Shown = Result.shown,
        (   Matches == 0,
            get(F, can_search, @on)
        ->  send(F, report, status,
                 'No matching goals in the proof of this answer \c
                  (s: all calls made by the current goal)')
        ;   Shown < Count
        ->  send(F, report, status, '%d matching goals (first %d shown)',
                 Count, Shown)
        ;   Matches == 1
        ->  send(F, report, status, '1 matching goal')
        ;   send(F, report, status, '%d matching goals', Matches)
        )
    ;   send(F, report, status, '')
    ).

tables_status(Tables, Result, Matches, Text) :-
    (   Result.text \== ""
    ->  (   Result.which == key
        ->  Kind = "goals for key predicates"
        ;   Kind = "tabled goals"
        ),
        format(string(Text0), '~D matching ~s', [Matches, Kind])
    ;   Result.which == key
    ->  (   Tables.goals == []
        ->  Text0 = "No goals for other key predicates below the query"
        ;   Text0 = "Only goals for key predicates"
        )
    ;   Result.which == tabled
    ->  Text0 = "Only tabled goals"
    ;   Tables.goals == []
    ->  Text0 = "No undefined tabled goals below the query"
    ;   length(Tables.goals, Count),
        format(string(Text0), '~D undefined tabled goals', [Count])
    ),
    (   Tables.more == true
    ->  string_concat(Text0, " (there are more)", Text)
    ;   Text = Text0
    ).

show_source(range(File, CharA, CharZ, Style), F) =>
    send(F, show_range, File, CharA, CharZ, Style).
show_source(line(File, Line, Style), F) =>
    send(F, show_line, File, Line, Style).
show_source(clauses(File, Marks), F) =>
    Marks = [mark(CharA, CharZ, Style, Head)|More],
    send(F, show_range, File, CharA, CharZ, Style),
    get(F, source, V),
    forall(member(mark(A, Z, S, _), More),
           send(V, mark_range, A, Z, S)),
    aggregate_all(min(H), member(mark(_,_,_,H), Marks), First),
    aggregate_all(max(Z), member(mark(_,Z,_,_), Marks), Last),
    send(V, normalise, First, Last),    % try to show all
    send(V, normalise, Head, CharZ),
    send(V, normalise, CharA, CharZ).
show_source(none, F) =>
    ignore(send(F, send_hyper, fragment, free)).

show_notes(Notes, F) :-
    get(F, source, V),
    forall(member(Note, Notes), show_note(Note, V)).

show_note(note(Start, Length, unbound(Places)), V) :-
    !,
    forall(member(Place, [Start|Places]),
           send(V, note, prolog_unbound_variable(V, Place, Length))).
show_note(note(Start, Length, What), V) :-
    note_markup(What, Markup),
    (   What = value(Clause, Name, _, Places)
    ->  new(A, prolog_value_annotation(V, Start, Length, Markup,
                                       Name, Clause)),
        send(V, note, A),
        forall(member(Place, Places),
               send(V, note,
                    prolog_value_occurrence(V, Place, Length, A)))
    ;   send(V, note, annotation_fragment(V, Start, Length, Markup))
    ).

other_source(definition, call).
other_source(call, definition).

show_status(Description, F), Description.message \== "" =>
    send(F, report, warning, '%s', Description.message).
show_status(Description, F), get_dict(no_children, Description, Why) =>
    send(F, report, status, '%s', Why).
show_status(Description, F) =>
    status_text(Description, Text),
    send(F, report, status, '%s', Text).

status_text(Description, Text) :-
    call_text(Description, Text),
    !.
status_text(Description, "Undefined") :-
    get_dict(undefined, Description, true),
    !.
status_text(_, "True").

:- pce_end_class(prolog_recording_view).


                /*******************************
                *            BUTTONS           *
                *******************************/

:- pce_begin_class(prolog_recording_buttons, prolog_button_dialog,
                   "Buttons to browse recorded goals").

recording_button(+up,          [0'k,0'u,cursor_up],  'stack_up.svg',
                 'Go to the caller').
recording_button(+down,        [0'j,cursor_down],    'stack_down.svg',
                 'Go to the first goal called').
recording_button(+previous,    [0'h,cursor_left],    'tool/nav-backward.svg',
                 'Previous goal of the clause').
recording_button(+next,        [0'l,cursor_right],   'tool/nav-forward.svg',
                 'Next goal of the clause').
recording_button(+top,         [0't],                'tool/up.svg',
                 'Go to the query').
recording_button(gap,          -,                    -, -).
recording_button(+search,      [0's],                'all_calls.svg',
                 'Show all calls made by this goal').
recording_button(+next_answer, [0'n],                'retry.svg',
                 'Next answer of the query').
recording_button(+quit,        [0'q],                'finish.svg',
                 'Quit, using this answer').
recording_button(+interrupt,   [0'i],                'interrupt.svg',
                 'Stop running a goal').
recording_button(gap,          -,                    -, -).
recording_button(+details,     [0'v],                'details.svg',
                 'Show value of the variable at the caret or the goal').
recording_button(+residual,    [0'r],                'residual.svg',
                 'Show residual program of undefined goal').
recording_button(+terminal,    [0'B],                'terminal.svg',
                 'Open new terminal').
recording_button(gap,          -,                    -, -).
recording_button(+edit,        [0'e],                'tool/pencil.svg',
                 'Toggle read-only/edit-mode').

resource(Name, image, image(SVG)) :-
    recording_button(_, _, SVG, _),
    file_name_extension(Name, svg, SVG).

button_specs(_D, Specs:prolog) :<-
    "Buttons to show"::
    findall(button(Action, Keys, Image, Balloon),
            ( recording_button(Action, Keys, SVG, Balloon),
              button_image(SVG, Image)
            ),
            Specs).

button_image(-, Image) =>
    Image = (-).
button_image(SVG, Image) =>
    file_name_extension(Name, svg, SVG),
    new(Image, image(resource(Name))).

running(D, Running:bool) :->
    "Make buttons (in)active"::
    get(Running, negate, NotRunning),
    forall(member(Name, [up,down,previous,next,top,quit,details]),
           ( get(D, button, Name, Button),
             send(Button, active, NotRunning)
           )),
    forall(member(Name-Test, [ next_answer-can_ask_next,
                               residual-undefined,
                               search-can_search
                             ]),
           ( get(D, button, Name, Button),
             (   NotRunning == @on,
                 get(D, container, prolog_recording_view, View),
                 get(View, Test, @on)
             ->  send(Button, active, @on)
             ;   send(Button, active, @off)
             )
           )),
    get(D, button, interrupt, Interrupt),
    send(Interrupt, active, Running).

:- pce_end_class(prolog_recording_buttons).


                /*******************************
                *             GOALS            *
                *******************************/

/* The nodes are identified by their path.  Children are created if the
user goes to a node.  Closing a node hides them, so opening it again does
not need the recorded data.

The goals we know about are in seen_goal/5.  If there is a filter, the tree
shows only the goals that match and their callers.  These are found by the
debugged thread.  The children of a tabled goal are not recorded, but only
found if the user goes to this goal.  If the filter is removed we create the tree again.
*/

:- dynamic
    seen_goal/5,                        % Tree, Parent, Step, Path, Dict
    complete/3,                         % Tree, Path, HiddenCount
    tabled_goal/4,                      % Tree, Parent, Path, Dict
    open_table/2.                       % Tree, Path

resource(goal_true,      image, image('port_exit.svg')).
resource(goal_failed,    image, image('port_fail.svg')).
resource(goal_raised,    image, image('port_except.svg')).
resource(goal_undefined, image, image('port_undefined.svg')).

resource(key_goals,       image, image('key_goals.svg')).

resource(table_true,      image, image('table_exit.svg')).
resource(table_failed,    image, image('table_fail.svg')).
resource(table_raised,    image, image('table_except.svg')).
resource(table_undefined, image, image('table_undefined.svg')).

:- pce_begin_class(prolog_recording_tree, toc_window,
                   "Tree of recorded goals").

variable(current, name*, get, "Path of the current goal").
variable(text,    prolog, get, "Text to filter on").
variable(scope,   name := top, get, "Only filter goals below this path").
variable(applied, prolog, get, "Last filter we asked for").
variable(which,   {all,key,tabled,undefined} := all, get,
         "Goals the user wants to see").
variable(shows,   {all,key,tabled,undefined} := all, get,
         "Goals I am showing").
variable(expand,  name*, get, "User asked to see the children of this").
variable(matches, int := 0, get, "Number of matching goals").

initialise(T) :->
    send_super(T, initialise),
    send(T, name, stack),
    send(T, slot, text, ""),
    send(T, slot, applied, filter("", top, all)),
    get(@pce, convert, normal, font, Font),
    get(Font, ex, Ex),
    send(T, size, size(60*Ex, 100)),
    send(T, hor_stretch, 100).

unlink(T) :->
    forget(T),
    send_super(T, unlink).

clear(T) :->
    "Remove all goals"::
    forget(T),
    send(T, slot, current, @nil),
    send(T, slot, shows, all),
    send(T, slot, applied, filter("", top, all)),
    send(T, scope, top),
    send_super(T, clear).

forget(T) :-
    retractall(seen_goal(T, _, _, _, _)),
    retractall(complete(T, _, _)),
    forget_tables(T).

forget_tables(T) :-
    retractall(tabled_goal(T, _, _, _)),
    retractall(open_table(T, _)).

event(T, Ev:event) :->
    "Use the keys of the buttons"::
    (   send(Ev, is_a, keyboard),
        get(T, container, prolog_execution_view, View),
        send(View, source_typed, Ev)
    ->  true
    ;   send(Ev, is_down)
    ->  stop_filtering(T),
        send_super(T, event, Ev)
    ;   send_super(T, event, Ev)
    ).

%   The tree does not want the keyboard, so clicking it does not take the
%   keyboard from the filter.

stop_filtering(T) :-
    (   get(T, container, prolog_recording_view, View),
        send(View, filtering)
    ->  send(View, current, T)
    ;   true
    ).

:- pce_group(popup).

popup(T, Id:name, Popup:popup) :<-
    "Actions on a goal"::
    \+ more_node(_, Id),
    get(T, container, prolog_recording_view, View),
    new(Popup, popup),
    send_list(Popup, append,
              [ menu_item(residual_program,
                          message(View, residual, Id),
                          condition := message(T, undefined, Id)),
                menu_item(show_all_calls,
                          message(View, search, Id),
                          condition := message(T, can_search, Id),
                          end_group := @on),
                menu_item(show_file_call_graph,
                          message(View, file_call_graph, Id),
                          condition := message(T, has_source, Id)),
                menu_item(show_dependencies,
                          message(View, dependencies, Id),
                          condition := message(T, has_dependencies, Id),
                          end_group := @on),
                menu_item(view_goal,
                          message(View, view_goal, Id)),
                menu_item(copy_goal,
                          message(View, copy_goal), @default, @on),
                menu_item(filter_below_this_goal,
                          message(T, filter_below, Id)),
                menu_item(filter_all_goals,
                          message(T, filter_below, top),
                          condition := T?scope \== top)
              ]).

undefined(T, Id:name) :->
    "True if the goal or one of its answers is undefined"::
    goal_description(T, Id, Description),
    (   goal_result(Description, undefined)
    ->  true
    ;   get_dict(undefined_count, Description, _)
    ).

can_search(T, Id:name) :->
    "True if we can ask for all calls made by this goal"::
    goal_description(T, Id, Description),
    Description.kind \== call.

has_source(T, Id:name) :->
    "True if the predicate of the goal is defined in a file"::
    goal_predicate(T, Id, PI),
    predicate_source(PI, _).

has_dependencies(T, Id:name) :->
    "True if the goal is tabled or incremental"::
    current_prolog_flag(threads, true), % needed by the viewer
    goal_predicate(T, Id, PI),
    (   predicate_has_property(PI, tabled)
    ->  true
    ;   predicate_has_property(PI, incremental)
    ).

goal_predicate(T, Id, PI) :-
    goal_description(T, Id, Description),
    get_dict(predicate, Description, PI).

goal_text(T, Id:name, Text:prolog) :<-
    "Text of a goal"::
    goal_description(T, Id, Description),
    Text = Description.goal.

goal_description(T, Id, Description) :-
    (   seen_goal(T, _, _, Id, Description0)
    ->  Description = Description0
    ;   tabled_goal(T, _, Id, Description0)
    ->  Description = Description0
    ).

:- pce_group(filter).

wanted(T, Filter:prolog) :<-
    "Filter the user wants to see"::
    get(T, text, Text),
    (   Text == ""
    ->  Scope = top
    ;   get(T, scope, Scope)
    ),
    get(T, which, Which),
    Filter = filter(Text, Scope, Which).

which(T, Which:{all,key,tabled,undefined}) :->
    "Show all goals or only some"::
    send(T, slot, which, Which),
    get(T, container, prolog_recording_view, View),
    get(View, window, prolog_recording_filter, D),
    send(D, which, Which),
    send(View, apply_filter).

filter(T, Text:prolog) :->
    "Show goals that match Text.  Show all if Text is \"\""::
    send(T, slot, text, Text),
    get(T, container, prolog_recording_view, View),
    send(View, apply_filter).

filter_below(T, Id:name) :->
    "Filter the goals below a goal"::
    send(T, scope, Id),
    get(T, container, prolog_recording_view, View),
    send(View, apply_filter),
    in_pce_thread(late_start(View)).    % closing the popup moves the focus

late_start(View) :-
    (   object(View)
    ->  send(View, filter)
    ;   true
    ).

scope(T, Id:name) :->
    "Set the goal below which we filter"::
    send(T, slot, scope, Id),
    (   get(T, container, prolog_recording_view, View),
        get(View, window, prolog_recording_filter, D)
    ->  (   Id \== top,
            get(T, goal_text, Id, Goal)
        ->  send(D, below, Goal)
        ;   send(D, below, @nil)
        )
    ;   true
    ).

show_filter(T, Result:prolog) :->
    "Show the goals found by filter/4 or all goals"::
    Callers = Result.get(callers, []),
    forall(member(Caller, Callers), remember(Caller, T)),
    send_super(T, clear),
    Which = Result.which,
    send(T, slot, shows, Which),
    shows_label(Which, Label),
    send(T, label, Label),
    (   get_dict(tables, Result, Tables)
    ->  show_goal(top, T),
        show_tables(Tables, T)
    ;   Result.text == ""
    ->  send(T, slot, matches, 0),
        show_goal(top, T),
        forall(member(Caller, Callers),
               show_children(Caller.path, T))
    ;   show_matches(Result, T)
    ),
    get(T, current, Current),
    (   nearest_node(T, Current, Id, CurrentNode)
    ->  send(T, selection, Id),
        send(T, normalise, CurrentNode?image, y)
    ;   true
    ).

shows_label(all,       'Goals').
shows_label(key,       'Goals for key predicates').
shows_label(tabled,    'Tabled goals').
shows_label(undefined, 'Undefined tabled goals').

%   The current goal need not be in the tree if we do not show all goals.

nearest_node(T, Path, Id, Node) :-
    (   get(T, node, Path, Node0)
    ->  Id = Path,
        Node = Node0
    ;   get(T, shows, Shows),
        Shows \== all,
        parent_path(Path, Parent),
        Parent \== '',
        nearest_node(T, Parent, Id, Node)
    ).

show_matches(Result, T) :-
    Scope = Result.scope,
    show_goal(Scope, T),
    forall(member(Goal, Result.goals),
           ( remember_goal(Goal, T),
             show_goal(Goal.path, T)
           )),
    findall(Goal, ( member(Goal, Result.goals),
                    get_dict(match, Goal, true)
                  ), Goals),
    length(Goals, Count),
    send(T, slot, matches, Count),
    forall(member(Goal, Goals), show_match(Goal.path, Goal, T)).

show_match(Path, Description, T) :-
    show_goal(Path, T),
    get(T, node, Path, Node),
    mark_match(Node, Description, T).

mark_match(Node, Description, T) :-
    get(T, applied, filter(Text, _, _)),
    get(Node?image, label_text, Label),
    (   dd_query_prefix(Text, _, _)
    ->  send(Label, match, @default)
    ;   get_dict(hidden_match, Description, Hidden)
    ->  send(Label, match, Text, Hidden)
    ;   send(Label, match, Text)
    ).

%   True if the goal at Path matches the current filter.  The thread that is
%   debugged tells this.  As the filter may change, this must not be used for
%   descriptions from seen_goal/5.

is_match(Path, Description, T) :-
    get_dict(match, Description, true),
    get(T, applied, filter(_, Scope, _)),
    below(Scope, Path).

%   The goal of a step `s` is the goal it is below.

below(_, Path) :-
    path_step(Path, s),
    !,
    fail.
below(top, Path) :-
    !,
    Path \== top.
below(Scope, Path) :-
    atom_concat(Scope, '.', Prefix),
    sub_atom(Path, 0, _, _, Prefix).

is_filtered(T) :-
    get(T, applied, filter(Text, _, _)),
    Text \== "".

:- pce_group(tables).

%   If we only show tabled goals, the tree is made from tabled_goal/4.  The
%   thread that is debugged finds the goals below a goal if the user goes
%   there, using dd_outline/4.

show_tables(Tables, T) :-
    (   get_dict(reset, Tables, true)
    ->  forget_tables(T)
    ;   true
    ),
    forall(member(Goal, Tables.goals), remember_table(Goal, T)),
    forall(member(Path, Tables.opened),
           (   open_table(T, Path)
           ->  true
           ;   assertz(open_table(T, Path))
           )),
    (   is_filtered(T)
    ->  findall(Path-Goal,
                ( tabled_goal(T, _, Path, Goal),
                  is_match(Path, Goal, T)
                ), Goals),
        length(Goals, Count),
        send(T, slot, matches, Count),
        forall(member(Path-Goal, Goals), show_table_match(Path, Goal, T))
    ;   send(T, slot, matches, 0),
        forall(member(Path, Tables.opened), show_tables_below(Path, T))
    ).

remember_table(Goal, T) :-
    Path = Goal.path,
    (   tabled_goal(T, _, Path, _)
    ->  true
    ;   assertz(tabled_goal(T, Goal.parent, Path, Goal))
    ).

show_table_match(Path, Description, T) :-
    show_table(Path, T),
    get(T, node, Path, Node),
    mark_match(Node, Description, T).

show_tables_below(Parent, T) :-
    findall(Path, tabled_goal(T, Parent, Path, _), Paths),
    (   Paths == []
    ->  (   get(T, node, Parent, Node)
        ->  send(Node, can_expand, @off)
        ;   true
        )
    ;   forall(member(Path, Paths), show_table(Path, T))
    ).

%   Make sure there is a node for Path and the goals above it.

show_table(Path, T) :-
    get(T, node, Path, _),
    !.
show_table(Path, T) :-
    tabled_goal(T, Parent, Path, Goal),
    !,
    show_table(Parent, T),
    new_table_node(Path, Goal, Node, T),
    send(T, son, Parent, Node),
    get(T, node, Parent, ParentNode),
    send(ParentNode, collapsed, @off).

new_table_node(Path, Goal, Node, T) :-
    table_label(Path, Goal, Label),
    goal_result(Goal, Result0),
    (   get_dict(negated, Goal, true)
    ->  negated_result(Result0, Result)
    ;   Result = Result0
    ),
    result_image(Goal, Result, ImageName),
    pce_image(ImageName, Image),
    (   can_open_table(Path, Goal, T)
    ->  CanExpand = @on
    ;   CanExpand = @off
    ),
    new(Node, toc_folder(Label, Path, Image, Image, CanExpand)).

can_open_table(Path, Goal, T) :-
    (   open_table(T, Path)
    ->  tabled_goal(T, Path, _, _)
    ;   \+ get_dict(seen, Goal, _)
    ).

%   The goal above a negated goal depends on `not Goal`.  So, we show whether
%   this is true.

negated_result(true,      failed).
negated_result(failed,    true).
negated_result(undefined, undefined).
negated_result(raised,    raised).

table_label(Path, Goal, Label) :-
    (   get_dict(negated, Goal, true)
    ->  Prefix = "not"
    ;   path_step(Path, s)
    ->  Prefix = "All calls:"
    ;   Prefix = @default
    ),
    findall(Remark, table_remark(Goal, Remark), Remarks),
    (   Remarks == []
    ->  Remark = @default
    ;   atomic_list_concat(Remarks, ', ', Remark)
    ),
    remark_warning(Goal, Warning),
    Label = goal_text(Goal.goal, Prefix, Remark, Warning).

table_remark(Goal, Remark) :-
    (   get_dict(negated, Goal, true),
        get_dict(answer_count, Goal, 0)
    ->  Remark = "no answers"
    ;   call_text(Goal, Remark)
    ).
table_remark(Goal, "seen") :-
    get_dict(seen, Goal, _).

neighbour(T, Move:prolog, Path:name) :<-
    "Path of a nearby goal if we only show tabled goals"::
    get(T, current, Current),
    nearest_node(T, Current, Id, _),
    neighbour(Move, Id, T, Path).

neighbour(up, Id, T, Path) :-
    tabled_goal(T, Path, Id, _),
    !.
neighbour(down(1), Id, T, Path) :-
    tabled_goal(T, Id, Path0, Goal),
    !,
    first_seen(Goal, Path0, Path).
neighbour(sibling(Offset), Id, T, Path) :-
    tabled_goal(T, Parent, Id, _),
    !,
    findall(Path1, ( tabled_goal(T, Parent, Path1, Goal),
                     (   Path1 == Id
                     ->  true
                     ;   \+ get_dict(seen, Goal, _)
                     )
                   ), Paths),
    nth1(I0, Paths, Id),
    !,
    I is I0+Offset,
    nth1(I, Paths, Path).

%   Go to the place where the goal is open.

first_seen(Goal, _, Path), get_dict(seen, Goal, Seen) =>
    Path = Seen.
first_seen(_, Path0, Path) =>
    Path = Path0.

:- pce_group(browse).

select_node(T, Id:name) :->
    "Go to the goal the user clicked"::
    get(T, container, prolog_recording_view, View),
    (   more_node(Path, Id)
    ->  Request = more(Path)
    ;   \+ get(T, shows, all),
        tabled_goal(T, _, Id, Goal)
    ->  first_seen(Goal, Id, First),
        Request = move(path(First))
    ;   Request = move(path(Id))
    ),
    (   get(T, current, Id)
    ->  true
    ;   send(View, request, Request)
    ->  true
    ;   get(T, current, Current),       % busy
        Current \== @nil
    ->  send(T, selection, Current)
    ;   true
    ).

expand_node(T, Id:name) :->
    "Go to a goal to find its children, unless we have them"::
    (   get(T, node, Id, Node),
        send(Node?sons, empty)
    ->  (   \+ get(T, shows, all),
            open_table(T, Id)
        ->  show_tables_below(Id, T)
        ;   get(T, shows, all),
            complete(T, Id, _)
        ->  show_children(Id, T)
        ;   get(T, container, prolog_recording_view, View),
            send(T, slot, expand, Id),
            ignore(send(View, request, move(path(Id))))
        )
    ;   true
    ).

collapse_node(_T, _Id:name) :->
    "Keep the children"::
    true.

show_goal(T, Description:prolog) :->
    "Add the current goal and its children and select it"::
    (   get_dict(tables, Description, Tables)
    ->  remember(Description, T),
        show_tables(Tables, T),
        send(T, slot, expand, @nil),
        Path = Description.path,
        send(T, slot, current, Path),
        nearest_node(T, Path, Id, Node),
        send(T, selection, Id),
        send(T, normalise, Node?image, y)
    ;   show_any_goal(Description, T)
    ).

show_any_goal(Description, T) :-
    Path = Description.path,
    (   is_filtered(T),
        \+ complete(T, Path, _),
        \+ get(T, expand, Path),
        adds_goals(Path, Description)
    ->  Refresh = true
    ;   Refresh = false
    ),
    remember(Description, T),
    show_goal(Path, T),
    get(T, node, Path, Node),
    (   is_filtered(T),
        \+ get(T, expand, Path)
    ->  forall(( member(Child, Description.children),
                 child_path(Path, Child.step, ChildPath),
                 is_match(ChildPath, Child, T)
               ),
               show_match(ChildPath, Child, T))
    ;   show_children(Path, T)
    ),
    send(T, slot, expand, @nil),
    (   Refresh == true
    ->  send(T, slot, applied, none)    % so ->apply_filter runs it again
    ;   true
    ),
    (   \+ send(Node?sons, empty)
    ->  open_node_(Node)
    ;   seen_goal(T, Path, _, _, _)     % hidden by the filter
    ->  true
    ;   Description.message == ""
    ->  send(Node, can_expand, @off)
    ;   true                            % move failed: no change
    ),
    send(T, slot, current, Path),
    send(T, selection, Path),
    send(T, normalise, Node?image, y).

%   True if going to a goal the first time makes goals available that could
%   not be found before.

adds_goals(Path, _) :-
    path_step(Path, s),
    !.
adds_goals(_, Description) :-
    get_dict(tabled, Description, true).

%   Remember a goal and its children.

remember(Description, T) :-
    Path = Description.path,
    remember_goal(Description, T),
    forall(member(Child, Description.children),
           ( child_path(Path, Child.step, ChildPath),
             remember_goal(Child.put(path, ChildPath), T)
           )),
    (   Description.message \== ""
    ->  true
    ;   length(Description.children, Shown),
        Hidden is Description.get(child_count, Shown)-Shown,
        retractall(complete(T, Path, _)),
        assertz(complete(T, Path, Hidden))
    ).

remember_goal(Description, T) :-
    Path = Description.path,
    (   seen_goal(T, _, _, Path, _)
    ->  true
    ;   parent_path(Path, Parent),
        path_step(Path, Step),
        assertz(seen_goal(T, Parent, Step, Path, Description))
    ).

%   Show the children we know if the goal was visited.  Before that we may
%   know only those that match some filter.

show_children(Parent, T) :-
    (   complete(T, Parent, _)
    ->  findall(Step-Path, seen_goal(T, Parent, Step, Path, _), Pairs0),
        keysort(Pairs0, Pairs),
        forall(member(_-Path, Pairs), show_goal(Path, T)),
        show_more(Parent, T)
    ;   true
    ).

show_more(Path, T) :-
    more_node(Path, More),
    (   get(T, node, More, MoreNode)
    ->  send(MoreNode, delete_tree)
    ;   true
    ),
    (   complete(T, Path, Hidden),
        Hidden > 0
    ->  format(string(Label), '... ~D more goals', [Hidden]),
        get(T, node, Path, Node),
        send(Node, son, toc_file(Label, More))
    ;   true
    ).

open_node_(Node) :-
    (   send(Node?sons, empty)
    ->  true
    ;   send(Node, collapsed, @off)
    ).

%   Make sure there is a node for Path, creating its callers if needed.

show_goal(Path, T) :-
    get(T, node, Path, _),
    !.
show_goal(Path, T) :-
    seen_goal(T, Parent, Step, Path, Description),
    !,
    new_node(Path, Description, Node, T),
    (   Parent == ''
    ->  send(T, root, Node)
    ;   show_goal(Parent, T),
        send(T, son, Parent, Node),
        get(T, node, Parent, ParentNode),
        order_son(ParentNode, Node, Step),
        send(ParentNode, collapsed, @off)
    ).

%   Sons are ordered by their step.

order_son(Parent, Node, Step) :-
    get(Parent?sons, size, Size),
    (   Size > 1,
        get(Parent?sons, nth1, Size-1, Previous),
        \+ before(Previous, Step)
    ->  chain_list(Parent?sons, Sons),
        findall(Son, ( member(Son, Sons),
                       Son \== Node,
                       before(Son, Step)
                     ), Before),
        (   last(Before, After)
        ->  send(Node, move_after, After)
        ;   send(Node, move_after, @nil)
        )
    ;   true
    ).

before(Son, Step) :-
    get(Son, identifier, Id),
    \+ more_node(_, Id),
    path_step(Id, Step0),
    Step0 @< Step.

new_node(Path, Description, Node, T) :-
    (   path_step(Path, s)
    ->  Prefix = "All calls:"
    ;   Prefix = @default
    ),
    (   call_text(Description, Remark0)
    ->  Remark = Remark0
    ;   Remark = @default
    ),
    remark_warning(Description, Warning),
    Label = goal_text(Description.goal, Prefix, Remark, Warning),
    goal_image(Description, ImageName),
    pce_image(ImageName, Image),
    (   get_dict(trusted, Description, true)
    ->  CanExpand = @off
    ;   complete(T, Path, _),
        \+ seen_goal(T, Path, _, _, _)
    ->  CanExpand = @off
    ;   CanExpand = @on
    ),
    new(Node, toc_folder(Label, Path, Image, Image, CanExpand)).

pce_image(Name, Image) :-
    get(@pce, convert, normal, font, Font),
    get(Font, height, H),
    Size is round(H*0.8),
    new(Image, image(resource(Name), Size, Size)).

%   call_text(+Description, -Text) is semidet.
%
%   Describe the result of a call.  Fails for goals that are true.

call_text(Description, Text) :-
    get_dict(status, Description, Status),
    Count = Description.answer_count,
    call_text(Status, Count, Text0),
    (   get_dict(undefined_count, Description, Undefined)
    ->  (   Undefined == Count
        ->  format(string(Text), '~w, undefined', [Text0])
        ;   format(string(Text), '~w, ~D undefined', [Text0, Undefined])
        )
    ;   Text = Text0
    ).

call_text(raised, _, Text) =>
    Text = "raised an exception".
call_text(_, 0, Text) =>
    Text = "failed".
call_text(_, 1, Text) =>
    Text = "1 answer".
call_text(_, Count, Text) =>
    format(string(Text), '~D answers', [Count]).

%   Warning is @on if the remark must stand out.  As ddebug/1, this is the
%   case if the goal failed, raised an exception or is undefined.  A goal
%   that is called through negation is expected to fail.

remark_warning(Description, Warning) :-
    goal_result(Description, Result),
    (   (   Result == true
        ;   Result == failed,
            get_dict(negated, Description, true)
        )
    ->  Warning = @off
    ;   Warning = @on
    ).

%   goal_image(+Description, -Image)
%
%   Image is the name of a resource that tells the result of the goal.  Goals
%   for tabled predicates look like a table.

goal_image(Description, Image) :-
    goal_result(Description, Result),
    result_image(Description, Result, Image).

result_image(Description, Result, Image) :-
    (   get_dict(tabled, Description, true)
    ->  atom_concat(table_, Result, Image)
    ;   atom_concat(goal_, Result, Image)
    ).

goal_result(Description, Result) :-
    (   get_dict(undefined, Description, true)
    ->  Result = undefined
    ;   get_dict(status, Description, raised)
    ->  Result = raised
    ;   get_dict(undefined_count, Description, Count),
        get_dict(answer_count, Description, Count)
    ->  Result = undefined              % all answers
    ;   get_dict(answer_count, Description, 0)
    ->  Result = failed
    ;   Result = true
    ).

%   Paths are described with library(prolog_ddebug_session).

child_path(top, Step, Path) :-
    !,
    format(atom(Path), '~w', [Step]).
child_path(Parent, Step, Path) :-
    atomic_list_concat([Parent,Step], '.', Path).

parent_path(top, Parent) :-
    !,
    Parent = ''.
parent_path(Path, Parent) :-
    (   sub_atom(Path, B, _, A, '.'),
        \+ ( sub_atom(Path, B1, _, _, '.'), B1 > B ),
        A > 0
    ->  sub_atom(Path, 0, B, _, Parent)
    ;   Parent = top
    ).

%   Step is the last step of Path: an integer, `s` or `aN`.

path_step(Path, Step) :-
    file_name_extension(_, Last0, Path),
    (   Last0 == ''
    ->  Last = Path
    ;   Last = Last0
    ),
    (   atom_number(Last, Step)
    ->  true
    ;   Step = Last
    ).

more_node(Path, Id) :-
    atom_concat('more:', Path, Id).

:- pce_end_class(prolog_recording_tree).


                /*******************************
                *            FILTER            *
                *******************************/

%   tree_button(?Which, ?Key, -Image, -Balloon)
%
%   Buttons that select the goals to show.  At most one is active.

tree_button(key,       'K', key_goals,
            'Show only goals for key predicates').
tree_button(tabled,    'T', table_true,      'Show only tabled goals').
tree_button(undefined, 'U', table_undefined, 'Show only undefined tabled goals').

:- pce_begin_class(goal_filter_button, tool_status_button,
                   "Button that shows whether a filter is active").

class_variable(size, [size], size(18,18), "Leave room to show I am active").
class_variable(pressed_colour, colour, ui_accent, "Background if active").

:- pce_end_class(goal_filter_button).

:- pce_begin_class(goal_filter_bar, tool_bar,
                   "Buttons that are centered on the filter text").

initialise(TB, Client:object) :->
    send_super(TB, initialise, Client),
    send(TB, name, tool_bar).

reference(TB, Ref:point) :<-
    "Center me relative to the text item"::
    (   get(TB, device, Dev),
        Dev \== @nil,
        get(Dev, member, filter, F)
    ->  get(F?reference, y, FY),
        get(F, height, FH),
        get(TB, height, H),
        Y is FY + (H-FH)//2,
        new(Ref, point(0, Y))
    ;   get_super(TB, reference, Ref)
    ).

:- pce_end_class(goal_filter_bar).

%   Ways to find goals.  The label is also the prefix in the text field.  See
%   dd_query/3.

filter_mode(text, 'Text',
            'Goals whose text contains what you type').
filter_mode(=,    '=',
            'Goals that unify with a pattern, optionally followed by a \c
             condition.\nExample: = member(_,L), length(L,N), N > 1000').
filter_mode(==,   '==',
            'Goals that are equal to a term (==)\n\c
             Example: == member(x,[x,y])').
filter_mode(=@=,  '=@=',
            'Goals that are a variant of a term, i.e., have variables at \c
             the same places (=@=)\nExample: =@= append(_,_,[a])').

:- pce_begin_class(goal_filter_mode, menu,
                   "How to find goals: text or a pattern").

initialise(M, Message:code) :->
    send_super(M, initialise, mode, cycle, Message),
    send(M, show_label, @off),
    forall(filter_mode(Mode, Label, Help),
           ( send(M, append, new(MI, menu_item(Mode, @default, Label))),
             send(MI, help_message, tag, Help)
           )).

follow(M, Text:prolog) :->
    "Show the mode that belongs to the text of the filter"::
    (   dd_query_prefix(Text, Compare, _)
    ->  Mode = Compare
    ;   Mode = text
    ),
    (   get(M, selection, Mode)
    ->  true
    ;   send(M, selection, Mode)
    ).

:- pce_end_class(goal_filter_mode).

:- pce_begin_class(prolog_recording_filter, dialog,
                   "Filter the recorded goals").

class_variable(border, size, size(0,0)).

initialise(D) :->
    send_super(D, initialise),
    send(D, gap, size(5,2)),
    send(D, pen, 0),
    send(D, append, new(TB, goal_filter_bar(D))),
    forall(tree_button(Which, Key, Image, Balloon),
           ( format(atom(Help), '~w (~w)', [Balloon, Key]),
             send(TB, append,
                  goal_filter_button(message(D, show_only, Which, @arg1),
                                     image(resource(Image)), Help,
                                     name := Which))
           )),
    send(D, append, new(M, goal_filter_mode(message(D, mode, @arg1))), right),
    send(D, append, new(F, goal_filter_item(filter, message(D, filter, @arg1))),
         right),
    send(TB, alignment, left),
    send(M, alignment, left),
    send(F, alignment, left),
    send(F, show_label, @off),
    send(D, below, @nil).

resize(D) :->
    send(D, layout, D?visible?size).

below(D, Goal:prolog) :->
    "Tell we search below Goal.  Use @nil for all goals"::
    get(D, member, filter, F),
    (   Goal == @nil
    ->  send(F, placeholder, 'Filter goals (/)')
    ;   send(F, placeholder, string('Filter goals below %s', Goal))
    ).

mode(D, Mode:{text,=,==,=@=}) :->
    "Start the text with the prefix for Mode, keeping the pattern"::
    get(D, member, filter, F),
    get(F, filter_text, Text0),
    (   dd_query_prefix(Text0, _, Pattern0)
    ->  split_string(Pattern0, "", " \t", [Pattern])
    ;   Pattern = Text0
    ),
    (   Mode == text
    ->  Text = Pattern
    ;   format(string(Text), '~w ~w', [Mode, Pattern])
    ),
    send(F, selection, Text),
    send(F, caret, @default),
    send(F, apply_filter),
    send(D, start).

filter(D, Text:prolog) :->
    "Show goals that match Text"::
    get(D, container, prolog_recording_view, View),
    get(View, member, stack, Tree),
    send(Tree, filter, Text).

show_only(D, Which:{key,tabled,undefined}, Only:bool) :->
    "Show only some goals or, if Only is @off, all goals"::
    get(D, container, prolog_recording_view, View),
    get(View, member, stack, Tree),
    (   Only == @on
    ->  send(Tree, which, Which)
    ;   send(Tree, which, all)
    ),
    send(D, stop).                      % clicking a button gave us the keyboard

which(D, Which:{all,key,tabled,undefined}) :->
    "Update the buttons"::
    get(D, member, tool_bar, TB),
    forall(tree_button(Name, _, _, _),
           ( get(TB, member, Name, Button),
             (   Name == Which
             ->  send(Button, value, @on)
             ;   send(Button, value, @off)
             )
           )).

button_typed(D, Typed:'event|event_id') :->
    "Handle the keys of the buttons"::
    (   send(Typed, instance_of, event)
    ->  \+ send(Typed, is_a, meta),
        get(Typed, id, Id)
    ;   Id = Typed
    ),
    integer(Id),
    char_code(Key, Id),
    (   Key == (/)
    ->  send(D, start)
    ;   tree_button(Name, Key, _, _),
        get(D, member, tool_bar, TB),
        get(TB, member, Name, Button),
        send(Button, execute)
    ).

start(D) :->
    "Give the keyboard to the filter"::
    get(D, member, filter, F),
    send(D, keyboard_focus, F),
    get(D, container, prolog_recording_view, View),
    send(View, current, D).

stop(D) :->
    "Give the keyboard back to the goals"::
    get(D, container, prolog_recording_view, View),
    get(View, member, stack, Tree),
    send(View, current, Tree).

:- pce_end_class(prolog_recording_filter).

:- pce_begin_class(goal_filter_item, filter_item,
                   "Filter using plain text").

typed(FI, Id:'event|event_id') :->
    "Return goes to the goals, escape also clears the filter"::
    (   send(Id, instance_of, event)
    ->  get(Id, id, Key)
    ;   Key = Id
    ),
    (   Key == 'RET'
    ->  (   send(FI, apply_filter, @on)
        ->  send(FI?device, stop)
        ;   true                        % syntax error
        )
    ;   Key == 'ESC'
    ->  send(FI, clear),
        send(FI?device, stop)
    ;   send_super(FI, typed, Id)
    ).

filter_text(FI, Text:prolog) :<-
    "What is typed as a string"::
    get(FI?displayed_value, value, Text0),
    atom_string(Text0, Text).

%   We do not use a pattern while it is being typed.  Most of the time this
%   is not valid and we do not want to run half of a condition.

apply_filter(FI, Return:[bool]) :->
    "Call <-filter_message with the text.  A pattern needs Return"::
    get(FI, filter_text, Text),
    get(FI?device, member, mode, Menu),
    send(Menu, follow, Text),
    (   dd_query_prefix(Text, _, _)
    ->  query_state(Text, State),
        apply_pattern(State, Return, Text, FI)
    ;   send(FI, forward_filter, Text)
    ).

forward_filter(FI, Text:prolog) :->
    get(FI, filter_message, Message),
    send(Message, forward, prolog(Text)).

:- pce_end_class(goal_filter_item).

%   query_state(+Text, -State)
%
%   State is `valid` or error(Message).

query_state(Text, State) :-
    catch(dd_query(Text, _, []), Error, true),
    (   var(Error)
    ->  State = valid
    ;   query_error(Error, Message),
        State = error(Message)
    ).

query_error(error(syntax_error(_), _), Message) =>
    Message = "Syntax error in pattern".
query_error(Error, Message) =>
    message_to_string(Error, Message).

apply_pattern(valid, @on, Text, FI) =>
    send(FI, forward_filter, Text).
apply_pattern(valid, _, _, FI) =>
    send(FI, report, status, 'Press Return to find matching goals').
apply_pattern(error(Message), @on, _, FI) =>
    send(FI, report, warning, '%s', Message),
    fail.
apply_pattern(error(_), _, _, FI) =>
    send(FI, report, status, 'Incomplete pattern').


                /*******************************
                *        RESIDUAL PROGRAM      *
                *******************************/

%!  show_residual_program(+Goal:text, +Clauses) is det.
%
%   Show Clauses in a PceEmacs buffer in Prolog mode.  There is a buffer for
%   each goal, so we can compare them.  Asking again for the same goal fills
%   the buffer again.

show_residual_program(Goal, Clauses) :-
    start_emacs,
    format(string(Title), '*Residual: ~w*', [Goal]),
    new(B, emacs_buffer(@nil, Title)),
    send(B, mode, prolog),
    send(B, clear),
    setup_call_cleanup(
        pce_open(B, write, Out),
        ( format(Out, '% Residual program for ~w~n~n', [Goal]),
          forall(member(Clause, Clauses),
                 portray_clause(Out, Clause))
        ),
        close(Out)),
    send(B, modified, @off),
    send(B?editors, for_all, message(@arg1, caret, 0)),
    send(B, open, tab).


                /*******************************
                *           LOCATION           *
                *******************************/

:- pce_begin_class(source_link, text,
                   "Click to show the definition or the call").

initialise(L, What:{definition,call}, Help:char_array) :->
    send_super(L, initialise),
    send(L, name, What),
    send(L, help_message, tag, Help).

show(L, Label:char_array, Active:bool) :->
    "Show the text.  If not Active, this is a link"::
    send(L, string, Label),
    (   Active == @on
    ->  send(L, font, bold),
        send(L, colour, @default),
        send(L, underline, @off)
    ;   send(L, font, normal),
        send(L, colour, ui_link),
        send(L, underline, @on)
    ).

:- pce_global(@source_link_recogniser,
              new(click_gesture(left, '', single,
                                message(@receiver, clicked)))).

event(L, Ev:event) :->
    (   send_super(L, event, Ev)
    ->  true
    ;   send(@source_link_recogniser, event, Ev)
    ).

clicked(L) :->
    "Show what I tell"::
    get(L, container, prolog_recording_view, View),
    get(L, name, What),
    send(View, show_source, What).

:- pce_end_class(source_link).

:- pce_begin_class(prolog_recording_location, dialog,
                   "Tell what the source shows").

class_variable(border, size, size(0,0)).

initialise(D) :->
    send_super(D, initialise),
    send(D, gap, size(15,2)),
    send(D, pen, 0),
    send(D, display, source_link(definition, 'Show the definition (c)')),
    send(D, display, source_link(call, 'Show the call (c)')),
    get(@pce, convert, normal, font, Font),
    get(Font, height, H),
    send(D, ver_stretch, 0),
    send(D, ver_shrink, 0),
    send(D, height, H+4).

show(D, Sources:prolog, Shown:{definition,call}) :->
    "Update the text"::
    forall(member(What, [definition,call]),
           ( get(D, member, What, Link),
             (   get_dict(label, Sources.What, Label)
             ->  (   What == Shown
                 ->  Active = @on
                 ;   Active = @off
                 ),
                 send(Link, show, Label, Active),
                 send(Link, displayed, @on)
             ;   send(Link, displayed, @off)
             )
           )),
    get(D, member, definition, Definition),
    get(D, member, call, Call),
    send(Definition, set, 3, 2),
    (   get(Definition, displayed, @on)
    ->  send(Call, set, Definition?right_side+20, 2)
    ;   send(Call, set, 3, 2)
    ).

button_typed(D, Typed:'event|event_id') :->
    "Handle my key"::
    (   send(Typed, instance_of, event)
    ->  \+ send(Typed, is_a, meta),
        get(Typed, id, Id)
    ;   Id = Typed
    ),
    Id == 0'c,
    get(D, container, prolog_recording_view, View),
    send(View, show_source).

:- pce_end_class(prolog_recording_location).

                /*******************************
                *            VALUES            *
                *******************************/

:- pce_global(@prolog_value_popup, make_value_popup).

make_value_popup(P) :-
    new(P, popup),
    send_list(P, append,
              [ menu_item(view_value, message(@arg1, view_value)),
                menu_item(copy_value, message(@arg1, copy_value))
              ]).

:- pce_begin_class(prolog_value_annotation, annotation_fragment,
                   "Value of a variable of a recorded goal").

variable(name,    name,       get, "Name of the variable").
variable(clause,  prolog,     get, "Clause of the variable").
variable(tooltip, figure*,    get, "Shows the value").

initialise(A, TB:text_buffer, Start:int, Length:int, Markup:string,
           Name:name, Clause:prolog) :->
    send_super(A, initialise, TB, Start, Length, Markup),
    send(A, slot, name, Name),
    send(A, slot, clause, Clause).

unlink(A) :->
    "The tooltip may be visible"::
    get(A, tooltip, Tip),
    (   Tip == @nil
    ->  true
    ;   free(Tip)
    ),
    send_super(A, unlink).

view(A, View:prolog_recording_view) :<-
    "Window that shows me"::
    get(A, hypered, tracer, View).

value(A, Value:prolog) :<-
    "Ask the debugged thread for the value"::
    get(A, name, Name),
    get(A, clause, Clause),
    get(A, view, View),
    get(View, mode, wait_user),
    in_debug_thread(View, variable_value(Clause, Name, Value)).

popup(_A, Popup:popup) :<-
    "Actions on the value"::
    Popup = @prolog_value_popup.

help_message(A, What:{tag,summary}, Msg:graphical) :<-
    "Show the value using several lines if needed"::
    What == tag,
    get(A, tooltip, Tip),
    (   Tip == @nil
    ->  get(A, name, Name),
        get(A, clause, Clause),
        get(A, view, View),
        get(View, mode, wait_user),
        in_debug_thread(View, variable_text(Clause, Name, Text)),
        binding_markup(Name, Text, Markup),
        value_tip(Markup, Msg),
        send(A, slot, tooltip, Msg)
    ;   Msg = Tip
    ).

%   Tooltips may be dark while the theme is light.  The syntax colours need
%   the background of the editor, which the balloon uses for its margin.

value_tip(Markup, Tip) :-
    new(Tip, figure),
    send(Tip, background, ui_window_background),
    send(Tip, colour, ui_window_foreground),
    send(Tip, display, markup_text(Markup, @nil, fixed)).

view_value(A) :->
    "Show the value in the term viewer"::
    get(A, name, Name),
    (   get(A, value, Value)
    ->  format(string(Comment), 'Variable ~w', [Name]),
        view_term(Value, [ label(Comment),
                           comment(Comment),
                           source_object(A),
                           expose(true)
                         ])
    ;   send(A, busy)
    ).

copy_value(A) :->
    "Copy the value to the clipboard"::
    get(A, name, Name),
    (   get(A, value, Value)
    ->  \+ \+ ( numbervars(Value, 0, _, [attvar(skip)]),
                format(string(Text), '~q', [Value]),
                send(@display, copy, Text)
              ),
        get(A, view, View),
        send(View, report, status, 'Copied value of %s', Name)
    ;   send(A, busy)
    ).

busy(A) :->
    "We can only ask for values if the thread waits for us"::
    get(A, view, View),
    send(View, report, warning, 'Busy').

:- pce_end_class(prolog_value_annotation).

:- pce_begin_class(prolog_recorded_goal, object,
                   "Goal shown by the term viewer").

variable(view, prolog_recording_view, get, "Window that shows the goal").
variable(path, name,                  get, "Path of the goal").

initialise(G, View:prolog_recording_view, Path:name) :->
    send_super(G, initialise),
    send(G, slot, view, View),
    send(G, slot, path, Path).

value(G, Goal:prolog) :<-
    "Ask the debugged thread for the goal"::
    get(G, view, View),
    get(View, mode, wait_user),
    get(G, path, Path),
    in_debug_thread(View, goal_term(Path, Goal)).

:- pce_end_class(prolog_recorded_goal).

:- pce_begin_class(prolog_value_occurrence, fragment,
                   "Another occurrence of a variable").

variable(annotation, prolog_value_annotation, get, "Shows the value").

initialise(F, TB:text_buffer, Start:int, Length:int,
           Annotation:prolog_value_annotation) :->
    send_super(F, initialise, TB, Start, Length),
    send(F, slot, annotation, Annotation).

popup(F, Popup:popup) :<-
    "Actions on the value"::
    get(F?annotation, popup, Popup).

help_message(F, What:{tag,summary}, Msg:graphical) :<-
    "Show the value"::
    get(F?annotation, help_message, What, Msg).

view_value(F) :->
    "Show the value in the term viewer"::
    send(F?annotation, view_value).

copy_value(F) :->
    "Copy the value to the clipboard"::
    send(F?annotation, copy_value).

:- pce_end_class(prolog_value_occurrence).

:- pce_begin_class(prolog_unbound_variable, fragment,
                   "Occurrence of a variable that has no value").

help_message(_F, What:{tag,summary}, Msg:string) :<-
    "Tell the variable is unbound"::
    What == tag,
    new(Msg, string('(unbound)')).

:- pce_end_class(prolog_unbound_variable).
