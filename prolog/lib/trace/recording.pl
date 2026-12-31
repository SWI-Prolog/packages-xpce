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
:- use_module(trace).
:- use_module(gui).
:- use_module(util).
:- autoload(library(lists), [member/2, nth1/3]).
:- autoload(library(prolog_ddebug_session),
            [ dd_session/3, dd_current/2, dd_move/3, dd_describe/3
            ]).
:- autoload(library(prolog_diagnose),
            [ dd_kind/2, dd_goal/2, dd_clause/2, dd_location/2,
              dd_call_site/3, dd_bindings/2, dd_property/2
            ]).
:- autoload(library(terms), [term_size/2]).

/** <module> Browse recorded goals in the GUI tracer

This is the window of gddebug/1.  It shows goals that are recorded by
library(prolog_proof) and library(prolog_proof_search).  As the tracer, it
shows the goals, the source and the variables, but one can go in any
direction.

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
    open_view(View),
    send_tracer(View, clear),
    serve(#{session:Session, limit:Limit, next:Next, message:""},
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
%
%   While waiting, the global variable `prolog_recording` provides the state
%   for goals that are called from the GUI.  See argument_value/2.

serve(State, View, Action) :-
    b_setval(prolog_recording, State),
    description(State, View, Description),
    update_view(View, Description),
    next_request(View, Request),
    debug(recording, 'Request: ~p', [Request]),
    (   last_request(Request)
    ->  Action = Request,
        done(Action, View)
    ;   handle(Request, State, State1),
        serve(State1, View, Action)
    ).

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
    dd_move(Move, S0.session, Session),
    default_limit(Limit),
    S = S0.put(#{session:Session, limit:Limit}).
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

%   Find or create the view for this thread.

open_view(View) :-
    current_view(View),
    !.
open_view(View) :-
    thread_self_id(Thread),
    current_break_level(Level),
    (   send_pce(send(new(View, prolog_recording_view(Level, Thread)), open))
    ->  true
    ;   throw(error(system_error(cannot_open(prolog_recording_view)), _))
    ).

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

update_view(View, Description) :-
    (   object(View)
    ->  ignore(send_tracer(View, show_goal(Description)))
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
%     - source
%       What to show in the source window: range(File, CharA, CharZ, Style),
%       line(File, Line, Style) or `none`.
%     - variables
%       One of bindings(List) or arguments(List), using the format of
%       `prolog_bindings_view ->bindings`.
%     - next, message

description(State, View, Description) :-
    Session = State.session,
    dd_current(Session, Node),
    dd_describe(Session, Description0,
                [ max_children(State.limit),
                  max_answers(1),
                  max_depth(6)
                ]),
    node_source(Node, Description0, View, Source),
    node_variables(Node, Variables),
    Description = Description0.put(#{ source:Source,
                                      variables:Variables,
                                      next:State.next,
                                      message:State.message
                                    }).

%   For a proof or answer, show the clause that was used.  Otherwise, show
%   the call.

node_source(Node, Description, View, Source) :-
    node_style(Description, Style),
    (   dd_clause(Node, Clause),
        clause_range(View, Clause, unify, File, CharA, CharZ)
    ->  Source = range(File, CharA, CharZ, Style)
    ;   dd_call_site(Node, Clause, PC),
        clause_range(View, Clause, PC, File, CharA, CharZ)
    ->  Source = range(File, CharA, CharZ, Style)
    ;   dd_location(Node, File:Line)
    ->  Source = line(File, Line, Style)
    ;   Source = none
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

%   Variables of the clause or, if there is no clause, the arguments.  We
%   get the value of large terms if the user asks for details.

node_variables(Node, Variables) :-
    node_values(Node, Type, Values0),
    copy_term(Values0, Values1),
    limit_values(Values1, Values),
    (   Type == bindings,
        setting(cluster_variables, true)
    ->  cluster_bindings(Values, Clustered),
        Variables = bindings(Clustered)
    ;   Variables =.. [Type,Values]
    ).

node_values(Node, bindings, Values) :-
    dd_bindings(Node, Bindings),
    !,
    findall(Name:I, nth1(I, Bindings, Name=_), Ids),
    named_values(Ids, Bindings, Values).
node_values(Node, arguments, Values) :-
    dd_goal(Node, Goal0),
    strip_module(Goal0, _, Goal),
    (   compound(Goal)
    ->  compound_name_arguments(Goal, _, Args)
    ;   Args = []
    ),
    argument_values(Args, 1, Values).

named_values([], [], []).
named_values([Id|T0], [_=Value|T1], [Id=Value|T]) :-
    named_values(T0, T1, T).

argument_values([], _, []).
argument_values([Value|T0], I, [[I:I]=Value|T]) :-
    I2 is I+1,
    argument_values(T0, I2, T).

limit_values([], []).
limit_values([Id=Value0|T0], [Id=Value|T]) :-
    limit_value(Value0, Value),
    limit_values(T0, T).

limit_value(Value0, Value) :-
    term_size(Value0, Size),
    (   Size =< 10 000
    ->  Value = Value0
    ;   format(string(Value), '<term of ~D cells>', [Size])
    ).

%!  argument_value(+I, -Value) is semidet.
%
%   Value is the value of the I-th variable of the current node.  Runs in
%   the thread that is being debugged while this waits for a request.

argument_value(I, Value) :-
    b_getval(prolog_recording, State),
    dd_current(State.session, Node),
    node_values(Node, _, Values),
    member(Id=Value0, Values),
    value_index(Id, I),
    !,
    Value = Value0.

value_index([_:I0], I) => I = I0.
value_index(_:I0, I)   => I = I0.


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

initialise(F, Level:int, Thread:'int|name') :->
    send_super(F, initialise, recording, Level, Thread),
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
    send(T, label, 'Goals').

create_bindings(_F, B:prolog_recording_bindings) :<-
    "Variables of the clause of the current goal"::
    new(B, prolog_recording_bindings).

pane_label(F, Label:name) :<-
    "What my tab is called"::
    get(F, thread, Thread),
    (   Thread == main
    ->  Label = 'Recording'
    ;   get(string('Recording [%s]', Thread), value, Label)
    ).

menu_bar_key(_F, Key:name) :<-
    "All recordings ask for the same menu bar"::
    Key = recording.

:- pce_group(request).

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
    send(F, request, move(up)).

down(F) :->
    "Go to the first goal called by the current one"::
    send(F, request, move(down(1))).

previous(F) :->
    "Go to the previous goal of the same clause"::
    send(F, request, move(sibling(-1))).

next(F) :->
    "Go to the next goal of the same clause"::
    send(F, request, move(sibling(1))).

top(F) :->
    "Go to the query"::
    send(F, request, move(top)).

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

interrupt(F) :->
    "Stop running a goal to find the goals it called"::
    get(F, thread, Thread),
    thread_signal(Thread, prolog_recording:interrupt).

refresh_bindings(F) :->
    "Update after changing how values are shown"::
    get(F, member, stack, Tree),
    get(Tree, current, Path),
    ignore(send(F, request, move(path(Path)))).

copy_goal(F) :->
    "Copy the current goal"::
    get(F, member, bindings, Bindings),
    get(Bindings, goal, Goal),
    send(@display, copy, Goal),
    send(F, report, inform, 'Copied goal to clipboard').

:- pce_group(show).

show_goal(F, Description:prolog) :->
    "Show a goal as described by description/3"::
    get(F, member, stack, Tree),
    send(Tree, show_goal, Description),
    show_variables(Description, F),
    show_source(Description.source, F),
    (   Description.next == true
    ->  send(F, slot, can_ask_next, @on)
    ;   send(F, slot, can_ask_next, @off)
    ),
    show_status(Description, F).

show_variables(Description, F) :-
    get(F, member, bindings, B),
    send(B, clear),
    send(B, goal, Description.goal),
    (   Description.variables = bindings(List)
    ->  send(B, label, 'Bindings')
    ;   Description.variables = arguments(List),
        send(B, label, 'Arguments')
    ),
    send(B, bindings, List).

show_source(range(File, CharA, CharZ, Style), F) =>
    send(F, show_range, File, CharA, CharZ, Style).
show_source(line(File, Line, Style), F) =>
    send(F, show_line, File, Line, Style).
show_source(none, F) =>
    ignore(send(F, send_hyper, fragment, free)).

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
recording_button(+next_answer, [0'n],                'retry.svg',
                 'Next answer of the query').
recording_button(+quit,        [0'q],                'finish.svg',
                 'Quit, using this answer').
recording_button(+interrupt,   [0'i],                'interrupt.svg',
                 'Stop running a goal').
recording_button(gap,          -,                    -, -).
recording_button(+details,     [0'v],                'details.svg',
                 'Show value of the selected variable').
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
    get(D, button, next_answer, NextAnswer),
    (   NotRunning == @on,
        get(D, container, prolog_recording_view, View),
        get(View, can_ask_next, @on)
    ->  send(NextAnswer, active, @on)
    ;   send(NextAnswer, active, @off)
    ),
    get(D, button, interrupt, Interrupt),
    send(Interrupt, active, Running).

:- pce_end_class(prolog_recording_buttons).


                /*******************************
                *             GOALS            *
                *******************************/

/* The nodes are identified by their path.  Children are created if the
user goes to a node.  Closing a node hides them, so opening it again does
not need the recorded data.
*/

resource(goal_true,      image, image('port_exit.svg')).
resource(goal_failed,    image, image('port_fail.svg')).
resource(goal_raised,    image, image('port_except.svg')).
resource(goal_undefined, image, image('undefined.svg')).

resource(table_true,      image, image('table_exit.svg')).
resource(table_failed,    image, image('table_fail.svg')).
resource(table_raised,    image, image('table_except.svg')).
resource(table_undefined, image, image('table_undefined.svg')).

:- pce_begin_class(prolog_recording_tree, toc_window,
                   "Tree of recorded goals").

variable(current, name*, get, "Path of the current goal").

initialise(T) :->
    send_super(T, initialise),
    send(T, name, stack),
    get(@pce, convert, normal, font, Font),
    get(Font, ex, Ex),
    send(T, size, size(60*Ex, 100)),
    send(T, hor_stretch, 100).

clear(T) :->
    "Remove all goals"::
    send(T, slot, current, @nil),
    send_super(T, clear).

event(T, Ev:event) :->
    "Use the keys of the buttons"::
    (   send(Ev, is_a, keyboard),
        get(T, container, prolog_execution_view, View),
        send(View, source_typed, Ev)
    ->  true
    ;   send_super(T, event, Ev)
    ).

select_node(T, Id:name) :->
    "Go to the goal the user clicked"::
    get(T, container, prolog_recording_view, View),
    (   more_node(Path, Id)
    ->  Request = more(Path)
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
    ->  get(T, container, prolog_recording_view, View),
        ignore(send(View, request, move(path(Id))))
    ;   true
    ).

collapse_node(_T, _Id:name) :->
    "Keep the children"::
    true.

show_goal(T, Description:prolog) :->
    "Add the current goal and its children and select it"::
    Path = Description.path,
    add_node(Path, Description, T),
    get(T, node, Path, Node),
    more_node(Path, More),
    (   get(T, node, More, MoreNode)
    ->  send(MoreNode, delete_tree)
    ;   true
    ),
    forall(( member(Child, Description.children),
             child_path(Path, Child.step, ChildPath)
           ),
           add_node(ChildPath, Child, T)),
    (   get_dict(child_count, Description, Count)
    ->  length(Description.children, Shown),
        Hidden is Count-Shown,
        format(string(Label), '... ~D more goals', [Hidden]),
        send(Node, son, toc_file(Label, More))
    ;   true
    ),
    (   send(Node?sons, empty)
    ->  (   Description.message == ""
        ->  send(Node, can_expand, @off)
        ;   true                        % move failed: no change
        )
    ;   send(Node, collapsed, @off)
    ),
    send(T, slot, current, Path),
    send(T, selection, Path),
    send(T, normalise, Node?image, y).

add_node(Path, _, T) :-
    get(T, node, Path, _),
    !.
add_node(Path, Description, T) :-
    goal_label(Description, Label),
    goal_image(Description, ImageName),
    pce_image(ImageName, Image),
    (   get_dict(trusted, Description, true)
    ->  CanExpand = @off
    ;   CanExpand = @on
    ),
    new(Node, toc_folder(Label, Path, Image, Image, CanExpand)),
    (   Path == top
    ->  send(T, root, Node)
    ;   parent_path(Path, Parent),
        send(T, son, Parent, Node)
    ).

pce_image(Name, Image) :-
    get(@pce, convert, normal, font, Font),
    get(Font, height, H),
    Size is round(H*0.8),
    new(Image, image(resource(Name), Size, Size)).

goal_label(Description, Label) :-
    (   call_text(Description, Text)
    ->  format(string(Label), '~s  (~s)', [Description.goal, Text])
    ;   Label = Description.goal
    ).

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

%   goal_image(+Description, -Image)
%
%   Image is the name of a resource that tells the result of the goal.  Goals
%   for tabled predicates look like a table.

goal_image(Description, Image) :-
    goal_result(Description, Result),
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

parent_path(Path, Parent) :-
    (   sub_atom(Path, B, _, A, '.'),
        \+ ( sub_atom(Path, B1, _, _, '.'), B1 > B ),
        A > 0
    ->  sub_atom(Path, 0, B, _, Parent)
    ;   Parent = top
    ).

more_node(Path, Id) :-
    atom_concat('more:', Path, Id).

:- pce_end_class(prolog_recording_tree).


                /*******************************
                *            VALUES            *
                *******************************/

:- pce_begin_class(prolog_recording_bindings, prolog_bindings_view,
                   "Variables of a recorded goal").

class_variable(size, size, size(35,11), "Initial size").

variable(goal, string*, both, "Text of the goal I show the variables of").

check_goal(B) :->
    "We can only ask for values if the thread waits for us"::
    (   get(B, container, prolog_recording_view, View),
        get(View, mode, wait_user)
    ->  true
    ;   send(B, report, warning, 'Busy'),
        fail
    ).

goal_description(B, Text:prolog) :<-
    "Description for the title of a value"::
    get(B?goal, value, Text).

argument_value(B, I:int, Value:prolog) :<-
    "Value of a displayed variable"::
    in_debug_thread(B, argument_value(I, Value)).

:- pce_end_class(prolog_recording_bindings).
