/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        jan@swi-prolog.org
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

:- module(prolog_gui,
          [ prolog_tracer/2,            % +Thread, -GUI
            tracer_gui/3,               % ?Thread, ?Break, ?GUI
            send_tracer/2,              % +Thread, :Goal
            send_if_tracer/2,           % +Thread, :Goal
            get_tracer/3,               % +Thread, :Goal, -Result
            send_tracer/1,              % :Goal
            send_if_tracer/1,           % :Goal
            get_tracer/2,               % :Goal, -Result
            in_debug_thread/2,          % +ObjOrThread, :Goal
            send_pce/1,                 % :Goal
            send_pce_async/1,           % :Goal
            thread_debug_queue/2,       % +Thread, -Queue
            prolog_frame_attribute/4,   % +GUI, +Frame, +Attr, -Value
            prolog_choice_attribute/4,  % +GUI, +Choice, +Attr, -Value
            notify_gui/0,
            prolog_tracer/3             % +Thread, -Ref, +Create
          ]).
:- use_module(library(pce)).
:- use_module(library(pce_theme), [theme_colours/1]).

:- theme_colours([ debug_inactive_background = grey80
                 ]).
:- use_module(library(lists)).
:- use_module(library(toolbar)).
:- use_module(library(pce_report)).
:- use_module(library(pce_util)).
:- use_module(library(persistent_frame)).
:- use_module(library(pane_frame)).
:- use_module(library(debug)).
:- if(exists_source(library(threadutil))).
:- use_module(library(threadutil)).
:- endif.
:- use_module(library(pprint)).
:- use_module(trace).
:- use_module(clause).
:- use_module(util).
:- use_module(source).
:- consult([ settings,
             stack,
             viewterm
           ]).
:- require([ make/0,
	     acyclic_term/1,
	     current_predicate/1,
	     notrace/1,
	     pce_image_directory/1,
	     portray_text/1,
             set_portray_text/3,
	     prolog_ide/1,
	     thread_self/1,
	     atomic_list_concat/2,
	     file_directory_name/2,
	     pce_help_file/2,
	     predicate_name/2,
	     prolog_listen/2,
	     prolog_unlisten/2,
	     string_codes/2,
	     term_attvars/2,
	     unify_with_occurs_check/2,
	     with_mutex/2,
	     '$factorize_term'/3,
	     '$get_predicate_attribute'/3,
	     absolute_file_name/3,
	     atomic_list_concat/3,
	     file_name_extension/3,
	     maplist/3,
	     numbervars/4,
             start_emacs/0
	   ]).

:- if(current_prolog_flag(threads, true)).
:- require([ message_queue_create/1,
	     message_queue_destroy/1,
	     thread_get_message/2,
	     thread_property/2,
	     thread_send_message/2,
	     thread_signal/2
           ]).
:- endif.

:- multifile
    user:message_hook/3.

:- meta_predicate
    in_debug_thread(+, 0),
    send_pce(0),
    send_pce_async(0).

register_directories :-
    source_file(register_directories, File),
    (   member(SpyBase, ['icons/nospy', library('trace/icons/nospy')]),
        absolute_file_name(SpyBase,
                           [ extensions([svg]),
                             access(read),
                             relative_to(File)
                           ],
                           SpyIcon)
    ->  file_directory_name(SpyIcon, Icons),
        pce_image_directory(Icons)
    ),
    (   member(HlpBase, ['pltracer', library('trace/pltracer')]),
        absolute_file_name(HlpBase,
                           [ extensions([hlp]),
                             access(read),
                             relative_to(File)
                           ],
                           HlpFile)
    ->  pce_help_file(pltracer, HlpFile)
    ).

:- initialization register_directories.


                 /*******************************
                 *            RESOURCES         *
                 *******************************/

resource(Name,  image,  image(SVG)) :-
    button(_, _, SVG, _),
    file_name_extension(Name, _Ext, SVG).

                 /*******************************
                 *           TOPLEVEL           *
                 *******************************/

:- dynamic
    gui/3,                          % +Thread, +BreakLevel, -Gui
    notify/0.                       % see

%!  notify_gui
%
%   Notify changes.  Currently used for blocked background threads.

notify_gui :-
    asserta(notify, Ref),
    erase(Ref).

%!  prolog_tracer(+Thread, -Ref) is det.
%!  prolog_tracer(+Thread, -Ref, +Create) is semidet.
%
%   Get the Prolog debugger window for Thread.

prolog_tracer(Thread, Ref) :-
    prolog_tracer(Thread, Ref, true).

% (*) (Windows) we must start Emacs first because Emacs tries to setup a
% DDE   service   on   Windows,   but    send_pce/1   eventually   calls
% thread_get_message/2, which causes the  main  thread   to  block  on a
% condition variable using SleepConditionVariableCS(),   which  does not
% process Windows messages and sleeps for  15 seconds before continuing.
% In contrast, start_emacs/0 uses  in_pce_thread_sync/1   which  uses  a
% normal message loop to wait for xpce  to   do  its  job. Note that the
% debugger cannot use in_pce_thread_sync/1 because  it requires a method
% to wait that allows for callbacks.

prolog_tracer(Thread, Ref, Create) :-
    break_level(Level),
    (   gui(Thread, Level, Ref)
    ->  true
    ;   Create == true
    ->  debug(gtrace(gui),
              'New GUI for thread ~p, break level ~p', [Thread, Level]),
        start_emacs,		% see (*)
        send_pce(send(new(Ref, prolog_debugger(Level, Thread)), open))
    ).

%!  tracer_gui(?Thread, ?BreakLevel, ?GUI) is nondet.
%
%   True when GUI (an xpce object) is tracing Thread at BreakLevel.

tracer_gui(Thread, BreakLevel, GUI) :-
    gui(Thread, BreakLevel, GUI).

%!  break_level(-Level) is det.
%
%   Current break-level. Level is left unbound   if the caller is an
%   engine. In that case we  use  the   break  level  of  the client
%   thread.

break_level(Level) :-
    current_prolog_flag(break_level, Level),
    !.
break_level(_Level) :-
    thread_self(Me),
    thread_property(Me, engine(true)),
    !.
break_level(-1).                                % non-interactive thread.


%!  send_tracer(+ThreadOrGUI, +Term) is semidet.
%!  send_if_tracer(+Thread, +Term) is semidet.
%!  get_tracer(+Thread, +Term, -Reply) is semidet.
%
%   Send messages to the XPCE tracer window.
%
%   @param Thread: calling thread.

send_tracer(Term) :-
    notrace(send_tracer_(Term)).

send_tracer_(Term) :-
    thread_self_id(Thread),
    send_tracer(Thread, Term).

send_tracer(GUI, Term) :-
    object(GUI),
    !,
    send_pce(send(GUI, Term)).
send_tracer(Thread, Term) :-
    prolog_tracer(Thread, Ref),
    send_pce(send(Ref, Term)).

send_if_tracer(Term) :-
    thread_self_id(Thread),
    send_if_tracer(Thread, Term).
send_if_tracer(Thread, Term) :-
    (   prolog_tracer(Thread, Ref, false)
    ->  send_pce(send(Ref, Term))
    ;   true
    ).

get_tracer(Term, Result) :-
    thread_self_id(Thread),
    get_tracer(Thread, Term, Result).

get_tracer(GUI, Term, Result) :-
    object(GUI),
    !,
    get(GUI, Term, Result).
get_tracer(Thread, Term, Result) :-
    prolog_tracer(Thread, Ref),
    get(Ref, Term, Result).


                 /*******************************
                 *    THREAD SYNCHRONISATION    *
                 *******************************/

%!  thread_debug_queue(+Thread, -Queue) is det.
%
%   Queue is the debugging queue for Thread.  We do not use the main
%   queue to avoid interference with user-messages.

:- dynamic
    thread_debug_queue_store/2.

thread_debug_queue(Thread, Queue) :-
    with_mutex(debug_msg_queue,
               thread_debug_queue_locked(Thread, Queue)).

thread_debug_queue_locked(Thread, Queue) :-
    (   thread_debug_queue_store(Thread, Q)
    ->  Queue = Q
    ;   message_queue_create(Q),
        assert(thread_debug_queue_store(Thread, Q)),
        Queue = Q
    ).

:- initialization
    (   current_prolog_flag(threads, true)
    ->  prolog_unlisten(thread_exit, thread_finished),
        prolog_listen(thread_exit, thread_finished)
    ;   true
    ).

thread_finished(TID) :-
    destroy_thread_debug_gui(TID),
    forall(retract(thread_debug_queue_store(TID, Queue)),
           message_queue_destroy(Queue)).

msg_id(Id) :-
    with_mutex(debug_msg_id,
               msg_id_locked(Id)).

:- dynamic
    trace_msg_id/1.

msg_id_locked(Id) :-
    (   retract(trace_msg_id(Id0))
    ->  NId is Id0+1
    ;   NId = 1
    ),
    assert(trace_msg_id(NId)),
    Id = NId.


%!  send_pce(:Goal)
%
%   Run Goal in XPCE thread. Wait  for completion. In the meanwhile,
%   allow the XPCE thread to call in_debug_thread/1.

send_pce(Goal) :-
    thread_self_id(Me),
    pce_thread(Me),
    !,
    Goal.
send_pce(Goal) :-
    thread_self_id(Self),
    term_variables(Goal, GVars),
    msg_id(Id),
    in_pce_thread(run_pce(Goal, GVars, Self, Id)),
    thread_debug_queue(Self, Queue),
    repeat,
    thread_get_message(Queue, '$trace'(Result, Id2)),
    debug(gtrace(thread),
          ' ---> ~w: send_pce: result = ~p', [Id2, Result]),
    (   Result = call(CallBack, CBVars, Caller)
    ->  run_pce(CallBack, CBVars, Caller, Id2),
        fail
    ;   Id \== Id2                          % stale message for an aborted
    ->  fail                                % thread that had our id
    ;   (   Result = true(BGVars)
        ->  !, BGVars = GVars
        ;   Result == false
        ->  !, fail
        ;   Result = error(E)
        ->  throw(E)
        ;   assertion(false)
        )
    ).

run_pce(Goal, Vars, Caller, Id) :-
    debug(gtrace(thread), '~w: running ~p for thread ~p',
          [Id, Goal, Caller]),
    (   catch(Goal, Error, true)
    ->  (   var(Error)
        ->  Result = true(Vars)
        ;   Result = error(Error)
        )
    ;   Result = false
    ),
    debug(gtrace(thread), '~w: ok, returning ~p', [Id, Result]),
    thread_debug_queue(Caller, Queue),
    thread_send_message(Queue, '$trace'(Result, Id)).

%!  in_debug_thread(+Thread, :Goal) is semidet.
%!  in_debug_thread(+Object, :Goal) is semidet.
%
%   Run Goal in the thread  being   debugged.  The first argument is
%   either an XPCE object that is part  of the debugger window, or a
%   thread identifier.

in_debug_thread(Object, Goal) :-
    object(Object),
    !,
    get(Object, container, prolog_execution_view, View), % not <-frame:
    get(View, thread, Thread),                  % that is a window of the
                                                % IDE now
    in_debug_thread(Thread, Goal).
in_debug_thread(Thread, Goal) :-
    thread_self_id(Thread),
    !,
    Goal,
    !.
in_debug_thread(Thread, Goal) :-
    thread_self_id(Self),
    msg_id(Id),
    debug(gtrace(thread), 'Call [Thread ~p] ~p', [Thread, Goal]),
    term_variables(Goal, GVars),
    thread_debug_queue(Thread, Queue),
    thread_send_message(Queue, '$trace'(call(Goal, GVars, Self), Id)),
    thread_debug_queue(Self, MyQueue),
    thread_get_message(MyQueue, '$trace'(Result, Id)),
    debug(gtrace(thread),
          ' ---> in_debug_thread: result = ~p', [Result]),
    (   Result = error(E)
    ->  throw(E)
    ;   Result = true(BGVars)
    ->  GVars = BGVars
    ).


%!  send_pce_async(:Goal) is det.
%
%   Send to the debug thread asynchronously.

send_pce_async(Goal) :-
    thread_self_id(Me),
    pce_thread(Me),
    !,
    Goal.
send_pce_async(Goal) :-
    in_pce_thread(Goal).


%!  prolog_frame_attribute(+GUI, +Frame, +Attribute, -Value) is det.
%!  prolog_frame_attribute(+Thread, +Frame, +Attribute, -Value) is det.
%
%   As prolog_frame_attribute/3, but calling in the thread debugged
%   by GUI.

prolog_frame_attribute(Thread, Frame, Attribute, Value) :-
    in_debug_thread(Thread,
                    prolog_frame_attribute(Frame, Attribute, Value)).

prolog_choice_attribute(GUI, Choice, Attribute, Value) :-
    in_debug_thread(GUI,
                    prolog_choice_attribute(Choice, Attribute, Value)).



                 /*******************************
                 *     DEBUGGER APPLICATION     *
                 *******************************/

:- pce_global(@prolog_gui, new(prolog_gui)).

:- pce_begin_class(prolog_gui, application,
                   "Toplevel driver for the Prolog GUI").

initialise(App) :->
    send_super(App, initialise, 'Prolog Debugger GUI'),
    send(App, kind, service).       % Do not debug in this

:- pce_end_class.


                 /*******************************
                 *         DEBUGGER FRAME       *
                 *******************************/

/* The debugger as a pane.

It used to be a frame of its own, holding the buttons, the bindings, the
call stack, the source and a reporter under a menu bar.  It is a
`tool_pane' now -- see library(pane_frame) -- so it sits in a tab of a
window of the IDE beside the terminal running the goal, and its menu goes
on the bar of that window.

What it takes to look at execution is in `prolog_execution_view': the four
windows, the menu, waiting for the user and talking to the thread that is
debugged.  A subclass says what the execution is.  `prolog_debugger' is
the live tracer.  A subclass must define

  - <-create_buttons and <-create_navigator to make the windows that
    differ.  The navigator is where the user selects a goal.  It is the
    member `stack' and must define ->clear, ->up and ->down.
  - ->quit, called if the user wants to close me while the thread is
    waiting.
  - ->refresh_bindings and ->copy_goal, used from the menu.

and may define <-create_bindings.  If this fails there is no window for the
bindings.
*/

:- pce_begin_class(prolog_execution_view, tool_pane,
                   "Show goals, bindings and source of a thread").

variable(source,        any,            both, "Source view").
variable(break_level,   int,            get,  "Break-level I'm associated to").
variable(thread,        'int|name*',    get,  "Associated thread").
variable(quitted,       bool := @off,   both, "Asked to quit").
variable(mode,          name := created,get,  "Current mode").
variable(return_value,  any*,           both, "Action the user picked").

running_in_pce_thread :-
    pce_thread(Pce), thread_self_id(Pce).

initialise(F, Name:name, Level:int, Thread:'int|name') :->
    "Create for thread and break level"::
    assertion(running_in_pce_thread),
    send(F, slot, break_level, Level),
    send(F, slot, thread, Thread),
    send_super(F, initialise, Name),
    get(F, create_buttons, D),
    send(F, append_window, D),
    send(D, name, buttons),

    %  The bindings and the navigator are paired before either is taken
    %  in, so that they share a row and the source goes across the bottom
    %  rather than under the bindings alone.

    get(F, create_navigator, S),
    send(S, name, stack),
    (   get(F, create_bindings, V)
    ->  send(V, label, 'Bindings'),
        send(V, name, bindings),
        send(S, right, V),
        send(V, below, D),
        Above = V
    ;   send(S, below, D),
        Above = S
    ),
    send(new(Src, prolog_source_view), below, Above),
    send(F, source, Src).

unlink(F) :->
    clear_clause_info_cache,        % safety first
    send_super(F, unlink).

create_bindings(_F, V:prolog_bindings_view) :<-
    "Window for the variables of the selected goal"::
    new(V, prolog_bindings_view).

                 /*******************************
                 *             PANE             *
                 *******************************/

%       Where I go the first time I am shown.  A debugger belongs to a
%       thread, so the window I am put in is the one that thread is
%       talking in rather than whichever window of the IDE comes first.
%       How I am put there -- a tab, or beside what is already in it --
%       is `prolog_ide <-placement's to say, as it is for any tool; only
%       the window is mine to choose.  A thread with no window of its own
%       leaves me to be placed as any other tool is.

open(F, Pos:[point], Display:[display]) :->
    "Show me in the window running the thread I debug"::
    (   \+ get(F, pane_tab, _),         % I am in no window yet
        get(F, thread, Thread),
        Thread \== @nil,
        get(@prolog_ide, thread_frame, Thread, Frame)
    ->  send(@prolog_ide, place_pane, F, Frame),
        send(@prolog_ide, expose_tool, F)
    ;   send_super(F, open, Pos, Display)
    ).

%       The keyboard belongs to the source while I am the pane the user
%       is working in: every key it does not use itself is an action for
%       the tracer -- see `prolog_source_view ->post_event' -- and a caret
%       drawn as if nothing had the focus says otherwise.  Which of my
%       windows gets it is <-current's to say: make the source the
%       current one and hand the focus on again.

input_focus(F, Focus:bool) :->
    "Give the keyboard to the source"::
    send_super(F, input_focus, Focus),
    (   Focus == @on,
        get(F, source, Src),
        Src \== @nil,
        get(F, current, Current),
        Current \== Src
    ->  send(F, current, Src),          % and hand it on again, now that
        send_super(F, input_focus, Focus)   % <-current is the source
    ;   true
    ).

member(F, Name:name, Window:window) :<-
    "The window of mine with that name, as class frame did"::
    get(F, members, Windows),
    get(Windows, find, @arg1?name == Name, Window).

%       Closing my tab while the tracer is waiting for an answer would
%       leave the thread waiting for ever, so it asks what to do instead
%       and lets the answer take me away.

can_close(F, Ask:[bool]) :->
    "Only when nobody is waiting for me"::
    (   get(F, mode, wait_user)
    ->  (   Ask == @off
        ->  true
        ;   send(F, quit)
        ),
        fail
    ;   true
    ).

%       If my window is closed, the thread that is waiting for me is killed
%       if its console is in the same window or this ends Prolog.  In this
%       case it must not continue the goal.  Otherwise it must not wait for
%       me.

close_warnings(F, Ends:bool, Warnings:chain) :<-
    "What happens to the thread that is waiting for me"::
    new(Warnings, chain),
    (   get(F, mode, wait_user),
        \+ closes_with_thread(F),       % told by the console
        get(F, close_warning, Ends, Why)
    ->  get(F, pane_label, Label),
        send(Warnings, append, string('%s: %s', Label, Why))
    ;   true
    ).

close_warning(_F, _Ends:bool, _Why:name) :<-
    "What happens if I am closed while my thread is waiting"::
    fail.

close_confirmed(F, Ends:bool) :->
    "Do not make my thread wait for me"::
    (   \+ get(F, mode, wait_user)
    ->  true
    ;   (   Ends == @on
        ;   closes_with_thread(F)
        )
    ->  send(F, forget)
    ;   send(F, release)
    ).

forget(_F) :->
    "I am closed while my thread is killed"::
    true.

release(_F) :->
    "I am closed: tell my thread to continue"::
    true.

closes_with_thread(F) :-
    get(F, thread, Thread),
    Thread \== @nil,
    get(@prolog_ide, thread_frame, Thread, Frame),
    get(F, frame, Frame).

                 /*******************************
                 *        WAITING FOR ONE       *
                 *******************************/

/* The tracer waits here for the user to say what to do next.  `frame
   <-confirm' runs a nested event loop until `frame ->return' and a pane
   has no loop of its own, so it borrows the one of the window it is in.
   Which answer belongs to which debugger is kept here rather than in the
   window: two threads can be traced at once and their debuggers can
   share a window.
*/

confirm(F, Action:any) :<-
    "Wait for the user to pick an action"::
    get(F, frame, Window),
    send(F, slot, return_value, @nil),
    repeat,
      (   get(Window, confirm, _)      % somebody answered, but it may
      ->  get(F, slot, return_value, Action),   % have been another
          Action \== @nil                       % debugger in this window
      ;   Action = nodebug             % the window is gone: do not spin
      ),
    !.

return_action(F, Result:any) :->
    "Give <-confirm the answer it is waiting for"::
    send(F, slot, return_value, Result),
    (   get(F, frame, Window),
        Window \== @nil
    ->  send(Window, return, Result)
    ;   true
    ).

                 /*******************************
                 *            ACTIONS           *
                 *******************************/

%       My tab is named after the thread I trace -- see <-pane_label --
%       and the window I am in makes its title out of that, so there is
%       nothing to put a label on.

label(_F, _Label:char_array) :->
    "The tab says which thread I trace"::
    true.

clear(F, Content:[bool]) :->
    "Deactivate all views"::
    ignore(send(F, send_hyper, fragment, free)),
    get(F, member, stack, StackView),
    send(StackView, clear),
    (   get(F, member, bindings, BindingView)
    ->  send(BindingView, clear, Content)
    ;   true
    ).

%       One popup of my own on the bar of the window I am in.  Its four
%       menus were named tool, edit, view and compile, which are names an
%       editor sharing the window uses for menus of its own.

fill_menu_bar(F, MD:tool_dialog) :->
    "Put my menu on the bar of the window I am in"::
    get(MD, popup, settings, @on, Settings),
    send(Settings, append,
         menu_item(debugger, message(F, settings))),
    get(MD, popup, debugger, @on, Popup),
    send_list(Popup, append,
              [ menu_item(clear_source_cache,
                          message(@prolog, clear_clause_info_cache),
                          end_group := @on),
                menu_item(breakpoints,
                          message(F, breakpoints)),
                menu_item(exceptions,
                          message(F, exceptions),
                          end_group := @on),
                menu_item(toggle_edit_mode,
                          message(F, edit)),
                menu_item(copy_goal,
                          message(F, copy_goal),
                          end_group := @on)
              ]),
    send(Popup, append, new(View, popup(view))),
    send_list(View, append,
              [ menu_item(threads,
                          message(F, show_threads)),
                new(PT, menu_item(portray_code_lists,
                                  message(F, portray_text)))
              ]),
    send(View, show_current, @on),
    send(View, multiple_selection, @on),
    send(PT, condition, message(F, update_portray_text, PT)),
    send_list(Popup, append,
              [ menu_item(make,
                          message(F, make),
                          end_group := @on),
                menu_item(help_on_debugger,
                          message(F, help)),
                menu_item(quit,
                          message(F, quit))
              ]).

settings(_F) :->
    "Edit the preferences"::
    trace_settings.

help(_) :->
    "Show window with help-text"::
    send(@helper, give_help, pltracer, main).

show_threads(_GUI) :->
    "Open Thread monitor"::
    prolog_ide(thread_monitor).

portray_text(GUI) :->
    "Toggle portray of text"::
    portraying_text(Old),
    negate(Old, New),
    portray_text(New),
    send(GUI, refresh_bindings),
    send(GUI, report, status, 'Portray code-list as text: %s', New).

negate(true, false).
negate(false, true).

update_portray_text(_GUI, MI:menu_item) :->
    "Update selected of portray text item"::
    portraying_text(Bool),
    send(MI, selected, Bool).

%!  portraying_text(-Bool) is det.
%
%   Whether or not portraying text is enabled. The first checks that the
%   library is loaded.

portraying_text(Bool) :-
    current_predicate(portray_text:set_portray_text/3),
    !,
    set_portray_text(enabled, Bool, Bool).
portraying_text(false).

                 /*******************************
                 *            EVENT             *
                 *******************************/

source_typed(Frame, Typed:'event|event_id') :->
    "Forward a typing event to the button-dialog"::
    get(Frame, member, buttons, Dialog),
    send(Dialog, typed, Typed).


                 /*******************************
                 *           ACTIONS            *
                 *******************************/

window_pos_for_button(F, ButtonName:name, Pos:point) :<-
    "Return position for transient window reacting on Button"::
    get(F, member, buttons, Dialog),
    get(Dialog, button, ButtonName, Button),
    get(Button, display_position, ButtonPos),
    get(ButtonPos, plus, point(0, 25), Pos).

prepare_action(Frame) :->
    "Prepare for reading an action"::
    send(Frame, open),              % make sure
    get(Frame, display, Display),
    send(Display, busy_cursor, @nil),
    send(Frame, mode, wait_user).

action(Frame, Action:name) :<-
    "Wait for the user to return an action"::
    send(Frame, prepare_action),
    get(Frame, confirm, Action),
    (   get(Frame, quitted, @on)
    ->  send(Frame, destroy)
    ;   true
    ).

return(Frame, Result:any) :->
    "Return user action"::
    (   get(Frame, mode, wait_user)
    ->  get(Frame, thread, Thread),
        send(Frame, mode, replied),
        (   pce_thread(Thread)
        ->  send(Frame, return_action, Result)
        ;   (   get(Frame, quitted, @on)
            ->  send(Frame, destroy)
            ;   true
            ),
            debug(gtrace(thread),
                  ' ---> frame for thread = ~p: result = ~p',
                  [Thread, Result]),
            thread_debug_queue(Thread, Queue),
            thread_send_message(Queue, '$trace'(action(Result), action))
        )
    ;   get(Frame, quitted, @on)
    ->  send(Frame, destroy)
    ;   send(Frame, report, warning, 'Not waiting')
    ).

                 /*******************************
                 *  ACTIONS OF THE SOURCE VIEW  *
                 *******************************/

:- pce_group(actions).

edit(F) :->
    "(Toggle) Edit-mode of source-window"::
    send(F?source, edit).

breakpoints(_F) :->
    "Edit spy/break/trace-points"::
    prolog_ide(open_debug_status).

exceptions(_F) :->
    "Edit exceptions"::
    prolog_ide(open_exceptions).

make(_) :->
    "Run Prolog make"::
    (   object(@emacs)
    ->  send(@emacs, save_some_buffers)
    ;   true
    ),
    make.

browse(_F) :->
    "Provides overview for edit/spy/break"::
    prolog_ide(open_navigator).

stop_at(F) :->
    "Set stop at caret"::
    get(F, source, SourceWindow),
    send(SourceWindow, stop_at).

up(F) :->
    "Select child frame"::
    get(F, member, stack, Stack),
    send(Stack, up).

down(F) :->
    "Select parent frame"::
    get(F, member, stack, Stack),
    send(Stack, down).

details(F) :->
    "Show (variable) details"::
    get(F, member, bindings, Bindings),
    send(Bindings, details).

query(F) :->
    "Enter and run a query"::
    send(F, check_console),
    send(F, report, status,
         'Started toplevel in console.  Type Control-D to resume debugging'),
    in_debug_thread(F, prolog),
    send(F, report, status,
         'Toplevel has terminated; resuming debugger').

check_console(F) :->
    "See whether the debugged thread has a console"::
    (   in_debug_thread(F, thread_has_console)
    ->  true
    ;   send(@display, inform, F, "GUI Tracer",
             'The debugged thread is not attached to a console.\n\c
                  Cannot run an interactive session in the debuggee.'),
        fail
    ).

terminal(F) :->
    "Open a new terminal in a low pane below the debugger"::
    get(F, frame, Window),
    send(@prolog_ide, new_terminal, Window, below, @default, F, 0.25).

:- pce_group(delegate).

file(F, File:'name|emacs_buffer*') :->
    "Attach to indicated file"::
    send(F?source, source, File).

show_range(F, File:'name|text_buffer', From:int, To:int, Style:name) :->
    "Show indicated region using Style"::
    send(F?source, show_range, File, From, To, Style).

show_line(F, File:'name|text_buffer', Line:int, Style:name) :->
    "Show numbered line"::
    send(F?source, show_line, File, Line, Style).

listing(F, Module:name, Predicate:name, Arity:int) :->
    "List the specified predicate"::
    send(F?source, listing, Module, Predicate, Arity).

mode(F, Mode:name) :->
    "Switch modes"::
    send(F, slot, mode, Mode),
    (   get(F, member, buttons, D)
    ->  (   Mode == wait_user
        ->  send(D, running, @off)
        ;   send(D, running, @on)
        )
    ;   true
    ).

:- pce_end_class(prolog_execution_view).


/* The live tracer.  There is one per traced thread and break level.
*/

:- pce_begin_class(prolog_debugger, prolog_execution_view,
                   "Toplevel driver for the debugger").

class_variable(pane_icon, name*, 'ide/tools/debugger.svg',
               "Image shown on my tab").

variable(trap_frame,    int*,           get,  "Last trapped frame").
variable(trap_port,     name*,          get,  "Last trapped port").
variable(current_frame, int*,           both, "The most recent frame").

initialise(F, Level:int, Thread:'int|name') :->
    send_super(F, initialise, debugger, Level, Thread),
    ignore(send(F, frame_finished, 0)),     % FR_WATCHED issue
    asserta(gui(Thread, Level, F)).

create_buttons(_F, D:prolog_button_dialog) :<-
    "The buttons that control execution"::
    new(D, prolog_button_dialog).

create_navigator(_F, S:prolog_stack_view) :<-
    "The goals to select from are the call stack"::
    new(S, prolog_stack_view),
    send(S, label, 'Call Stack').

unlink(F) :->
    retractall(gui(_, _, F)),
    send_super(F, unlink).

                 /*******************************
                 *             PANE             *
                 *******************************/

pane_label(F, Label:name) :<-
    "What my tab is called"::
    get(F, thread, Thread),
    (   Thread == main
    ->  Label = 'Debugger'
    ;   get(string('Debugger [%s]', Thread), value, Label)
    ).

menu_bar_key(_F, Key:name) :<-
    "Every debugger asks for the same menu bar"::
    Key = debugger.

                 /*******************************
                 *            ACTIONS           *
                 *******************************/

quit(F) :->
    "User initiated quit"::
    (   (   get(F, mode, thread_finished)
        ;   get(F, mode, query_finished)
        ;   get(F, mode, aborted)
        ;   get(F, mode, replied)
        )
    ->  send(F, destroy)
    ;   get(F, tracer_quitted, Action),
        (   Action == cancel
        ->  true
        ;   send(F, return, Action)
        )
    ).

close_warning(_F, Ends:bool, Why:name) :<-
    "What happens if I am closed while my thread is waiting"::
    (   Ends == @on
    ->  Why = 'The goal being debugged is stopped'
    ;   Why = 'The goal continues without debugging'
    ).

release(F) :->
    "Continue without debugging"::
    send(F, return, nodebug).

clear_stack_window(F) :->
    "Clear the stack window"::
    get(F, member, stack, StackView),
    send(StackView, clear).

show_frame(GUI, Frame:int, PC:prolog) :->
    "Show the variables of this frame"::
    (   get(GUI, trap_frame, Frame)         % the initial trapped port
    ->  get(GUI, trap_port, Style)
    ;   PC = choice(_)                      % A choice-point
    ->  Style = choice
    ;   Style = frame                       % Somewhere up the stack
    ),
    prolog_show_frame(Frame, [ gui(GUI), pc(PC),
                               source, bindings,
                               style(Style)
                             ]).

show_stack(GUI, CallFrames:prolog, ChoiceFrames:prolog) :->
    "Show the stack and choicepoints"::
    get(GUI, member, stack, StackWindow),
    send(StackWindow, clear),
    display_stack(StackWindow, CallFrames, ChoiceFrames).

trapped_location(GUI, StartFrame:int, Frame:int, Port:name) :->
    "The last trapped location"::
    send(GUI, slot, trap_frame, Frame),
    send(GUI, slot, trap_port, Port),
    send(GUI, current_frame, StartFrame).

refresh_bindings(GUI) :->
    "Refresch the binding view after changing parameters"::
    (   get(GUI, member, bindings, Bindings),
        get(Bindings, prolog_frame, Frame),
        Frame \== @nil
    ->  prolog_show_frame(Frame, [ gui(GUI),
                                   bindings
                                 ])
    ;   true
    ).


%!  tracer_quitted(+Thread, -Action) is semidet.
%
%   Ask the user what to  do  after   a  user-initiated  quit of the
%   debugger.

tracer_quitted(Frame, Action) :<-
    "Confirm user requested quit"::
    get(Frame, thread, Thread),
    (   Thread == main
    ->  Label = 'Tracer quitted'
    ;   Label = string('[Thread %s] Tracer quitted', Thread)
    ),
    new(D, dialog(Label)),
    send(D, application, @prolog_gui),
    send(D, append,
         button(continue_without_debugging,
                message(D, return, nodebug))),
    send(D, append,
         button(abort,
                message(D, return, abort))),
    (   Thread == main
    ->  send(D, append,
             button(exit_prolog,
                    message(D, return, halt)))
    ;   true
    ),
    send(D, append,
         button(cancel,
                message(D, return, cancel))),
    get(Frame, frame, Window),          % the window I am a pane of
    send(D, transient_for, Window),
    send(D, modal, transient),
    get(D, confirm_centered, Window?area?center, Action),
    send(D, destroy),
    (   Action == cancel
    ->  true
    ;   send(Frame, quitted, @on)
    ).


selected_frame(F, Frame:int) :<-
    "Prolog frame selected by user in stack window"::
    get(F, member, stack, Browser),
    get(Browser, selection, Frame).


                 /*******************************
                 *  ACTIONS OF THE SOURCE VIEW  *
                 *******************************/

:- pce_group(actions).

goal(F, Goal:prolog) :<-
    "Return qualitied term for selected frame"::
    get(F, selected_frame, Frame),
    prolog_frame_attribute(F, Frame, goal, Goal0),
    (   Goal0 = _:_
    ->  Goal = Goal0
    ;   Goal = user:Goal0
    ).

nostop_or_spy(F) :->
    "Clear break- or spy-point"::
    (   send(F?source, delete_selected_stop)
    ->  true
    ;   (   get(F, current_frame, Frame)
        ;   get(F, selected_frame, Frame)
        ),
        Frame \== @nil,
        prolog_frame_attribute(F, Frame, goal, Goal0),
        (   Goal0 = _:_
        ->  Goal = Goal0
        ;   Goal = user:Goal0
        ),
        '$get_predicate_attribute'(Goal, spy, 1)
    ->  nospy(Goal),
        predicate_name(Goal, Pred),
        send(F, report, warning,
             'Removed spy-point for %s', Pred)
    ;   send(F, report, warning,
             'No selected break or current spy-point')
    ).

nodebug(F) :->
    "User hit n(odebug)"::
    (   setting(auto_close, true)
    ->  send(F, quitted, @on)
    ;   true
    ),
    send(F, return, nodebug).

abort(F) :->
    "User hit a(bort)"::
    (   setting(auto_close, true)
    ->  send(F, quitted, @on)
    ;   true
    ),
    send(F, return, abort).

interrupt(F) :->
    "User hit t (interrupt, trace)"::
    get(F, thread, Thread),
    thread_signal(Thread, trace).

copy_goal(F) :->
    "Copy the current goal into the copy-buffer"::
    get(F, selected_frame, Frame),
    (   Frame \== @nil
    ->  true
    ;   send(F, report, warning, 'No current frame'),
        fail
    ),
    prolog_frame_attribute(F, Frame, goal, Goal),
    prolog_frame_attribute(F, Frame, predicate_indicator, PI),
    (   numbervars(Goal, 0, _, [attvar(skip)]),
        format(string(Text), '~q', [Goal]),
        send(@display, copy, Text),
        fail
    ;   true
    ),
    format(atom(PIA), '~q', [PI]),
    send(F, report, inform, 'Copied goal (%s) to clipboard', PIA).

/* NOTE: lazy creation of this message interferes with call_cleanup/2 used
   by findall/3 from XPCE's lazy  method   binder.  Therefore  we make a
   dummy call to this method in ->initialise.
*/

frame_finished(F, Frame:int) :->
    "This frame was terminated; remove it"::
    get(F, member, stack, StackView),
    send(StackView, frame_finished, Frame),
    (   get(F, member, bindings, Bindings),
        get(Bindings, prolog_frame, Frame)
    ->  send(Bindings, background,
             ?(Bindings, class_variable_value, background_inactive)),
        send(Bindings, slot, prolog_frame, @nil),
        ignore(send(F, send_hyper, fragment, free))
    ;   true
    ),
    (   get(F, current_frame, Frame)
    ->  send(F, current_frame, @nil)
    ;   true
    ).

aborted(F) :->
    "User has aborted the query"::
    send(F, clear, @off),
    send(F, mode, aborted),
    send(F, report, status, 'Execution aborted').

thread_finished(F, Status:prolog) :->
    "Thread I'm associated with finished"::
    send(F, clear),
    send(F, mode, thread_finished),
    format(string(String), '~q', Status),
    send(F, report, status, 'Thread finished: %s', String).

query_finished(F, Message:char_array) :->
    "Toplevel query finished"::
    send(F, clear),
    send(F, mode, query_finished),
    send(F, report, status, Message).

:- pce_end_class(prolog_debugger).

:- multifile
    pce_preferences:preferences/2,
    pce_preferences:edit_type/3.

%   The preferences a user may want to change for the debugger.  See
%   library(pce_preferences) and the class variable editor.  Most are
%   class variables of prolog_debug_settings (see library(trace/util)),
%   which are also edited in Settings/Debugger.

pce_preferences:preferences(prolog_debugger,
    [ prolog_debug_settings - [ show_unbound, cluster_variables,
                                portray_text, portray_text_length,
                                stack_depth, choice_depth,
                                list_max_clauses, other_threads,
                                auto_raise, auto_close, use_pce_emacs
                              ],
      prolog_bindings_view  - [ font, background_inactive ],
      prolog_source_view    - [ call_style, exit_style, redo_style,
                                fail_style, exception_style,
                                undefined_style, unify_style,
                                break_style, choice_style, frame_style
                              ]
    ]).

pce_preferences:edit_type(prolog_debug_settings, portray_text_length,
                          '10..200').
pce_preferences:edit_type(prolog_debug_settings, stack_depth,      '2..50').
pce_preferences:edit_type(prolog_debug_settings, choice_depth,     '0..50').
pce_preferences:edit_type(prolog_debug_settings, list_max_clauses, '2..100').

                 /*******************************
                 *            BUTTONS           *
                 *******************************/

:- pce_begin_class(prolog_button_dialog, dialog,
                   "Dialog holding the function buttons").

%       button(Action, Keys, Image, Balloon)
%
%       If action is +Action, send message Action to the frame.  Otherwise
%       return Action to the caller.  Keys is a string or a list of character
%       codes and names of keys, e.g., cursor_up.  Image is the name of an SVG
%       file or an image object.

button(into,           "i",   'into.svg',            'Show unification').
button(creep,          "\n ", 'creep.svg',           'Step').
button(skip,           "s",   'skip.svg',            'Skip over this goal').
button(finish,         "f",   'finish.svg',          'Finish selected goal').
button(leap,           "l",   'leap.svg',            'Continue to spy- or breakpoint').
button(+nodebug,       "n",   'nodebug.svg',         'Continue without debugging').
button(gap,            -,     -,                     -).
button(retry,          "r",   'retry.svg',           'Retry selected goal').
button(fail,           "F",   'fail.svg',            'Force query to fail').
button(gap,            -,     -,                     -).
button(+abort,         "a",   'abort.svg',           'Abort to the Prolog toplevel').
button(+interrupt,     "t",   'interrupt.svg',       'Interrupt (trace)').
button(gap,            -,     -,                     -).
button(+up,            "u",   'stack_up.svg',        'Select parent frame').
button(+down,          "d",   'stack_down.svg',      'Select child frame').
button(gap,            -,     -,                     -).
button(+breakpoints,   "+",   'spy.svg',             'Edit spy- and breakpoints').
button(+stop_at,       "!",   'stop.svg',            'Set Stop at caret').
button(+nostop_or_spy, "-",   'nostopspy.svg',       'Delete break- or spy-point').
button(gap,            -,     -,                     -).
button(+details,       "v",   'details.svg',         'Show (variable) details').
button(+browse,        "",    'butterfly.svg',       'Browse program structure').
button(+terminal,      "B",   'terminal.svg',        'Open new terminal').
button(gap,            -,     -,                     -).
button(+edit,          "e",   'tool/pencil.svg',     'Toggle read-only/edit-mode').

tag_balloon(Balloon0, Keys, Balloon) :-
    maplist(key_name, Keys, Names),
    atomic_list_concat(Names, ', ', Tag),
    atomic_list_concat([Balloon0, ' (', Tag, ')'], Balloon).

key_name(10, return) :- !.
key_name(32,  space) :- !.
key_name(Key, Name) :-
    atom(Key),
    !,
    (   atom_concat(cursor_, Name0, Key)
    ->  Name = Name0
    ;   Name = Key
    ).
key_name(C, A) :-
    char_code(A, C).

button_specs(_D, Specs:prolog) :<-
    "List of button(Action, Keys, Image, Balloon) to show"::
    findall(button(Action, Keys, Image, Balloon),
            button(Action, Keys, Image, Balloon),
            Specs).

initialise(D) :->
    send_super(D, initialise),
    send(D, pen, 0),
    send(D, gap, size(0,0)),
    send(D, append, new(TB, tool_bar)),  % every button carries its own
                                        % message; there is no client to
                                        % fall back on
    get(D, button_specs, Specs),
    (   member(button(Action, KeyString, Image, Balloon0), Specs),
        (   is_list(KeyString)
        ->  Keys = KeyString
        ;   string_codes(KeyString, Keys)
        ),
        (   Action == gap
        ->  send(TB, append, gap)
        ;   tag_balloon(Balloon0, Keys, Balloon),
            make_message(Action, Name, D, Message),
            button_image(Image, Label),
            send(TB, append,
                 new(B, tool_button(Message,
                                    Label,
                                    Balloon,
                                    name := Name))),
            chain_list(KL, Keys),
            send(B, attribute, keys, KL)
        ),
        fail
    ;   true
    ).

%   button_image(+Image, -Label)
%
%   Image is the file of one of our resources.  As resources are resolved
%   in the module that uses them, a subclass must provide the image object.

button_image(Image, Label), atom(Image) =>
    file_name_extension(Resource, _, Image),
    Label = resource(Resource).
button_image(Image, Label) =>
    Label = Image.

make_message(+Action, Action, D,
             message(?(D, container, prolog_execution_view), Action)) :- !.
make_message(Action,  Action, D,
             message(?(D, container, prolog_execution_view), return, Action)).
%       Not `message(D, return, Action)': a dialog hands ->return to its
%       <-frame, which was the debugger while the debugger was a frame.
%       It is a window of the IDE now, and its ->return would end the
%       wait without ever telling the tracer what was picked.

%       plain_key(+EventOrId, -Key) is semidet.
%
%       Key is the character typed without the meta key held.

plain_key(Ev, Key) :-
    blob(Ev, pce),                      % an event object
    !,
    \+ send(Ev, is_a, meta),
    get(Ev, id, Key).
plain_key(Key, Key).

typed(D, Id:'event|event_id', Delegate:[bool]) :->
    "Handle typing"::
    (   plain_key(Id, Key),
        get(D, find, @default,
            and(message(@arg1, has_get_method, keys),
                message(@arg1?keys, member, Key)),
            Button)
    ->  send(Button, execute)
    ;   Delegate == @on
    ->  send_super(D, typed, Id, Delegate)
    ).

event(D, Ev:event) :->
    (   send(Ev, is_a, keyboard)
    ->  send(D, typed, Ev)
    ;   send_super(D, event, Ev)
    ).

button(D, Name:name, Button:button) :<-
    "Find button from its name"::
    get(D, member, tool_bar, TB),
    get(TB, member, Name, Button).

running(D, Running:bool) :->
    "Make some buttons (in)active"::
    get(Running, negate, NotRunning),
    forall(running_button(Name),
           (   get(D, button, Name, Button)
           ->  send(Button, active, NotRunning)
           ;   format('No button ~w~n', [Name])
           )),
    (   get(D, button, interrupt, Interrupt)
    ->  send(Interrupt, active, Running)
    ;   true
    ).

running_button(into).
running_button(creep).
running_button(skip).
running_button(retry).
running_button(finish).
running_button(nodebug).
running_button(abort).

:- pce_end_class(prolog_button_dialog).


                 /*******************************
                 *           VARIABLES          *
                 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
We use a view with some tweaks   to  display the bindings. Originally we
used a browser, but a view has  two   advantages.  First  of all, we can
write directly to it by opening it as   a stream and second the user can
use search and selection on the view to   analyse it or export text from
it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

:- pce_begin_class(prolog_bindings_view, view,
                   "Overview of bindings of the current frame").

class_variable(font,    font,   normal, "Font for bindings").
class_variable(size,    size,   size(40,11), "Initial size").

variable(prolog_frame, int*, both, "Frame who's variables we are showing").

class_variable(background_active,   colour, ui_window_background).
class_variable(background_inactive, colour, debug_inactive_background).

:- pce_global(@prolog_binding_recogniser,
              make_prolog_binding_recogniser).
:- pce_global(@prolog_binding_popup,
              make_prolog_binding_popup).

make_prolog_binding_recogniser(G) :-
    new(View, @event?window),
    new(Index, ?(@event?receiver, index, @event)),
    new(C1, click_gesture(left, '', single,
                          message(View, on_click, Index))),
    new(C2, click_gesture(left, '', double,
                          message(View, details))),
    new(C3, popup_gesture(@prolog_binding_popup)),
    send(@prolog_binding_popup, update_message,
         message(View, on_click, Index)),
    new(G, handler_group(C1, C2, C3)).

make_prolog_binding_popup(P) :-
    new(P, popup),
    send_list(P, append,
              [ menu_item(details, message(@arg1?window, details)),
                menu_item(copy,    message(@arg1?window, details,
                                           @default, copy))
              ]).

initialise(B) :->
    send_super(B, initialise),
    send(B?text_buffer, undo_buffer_size, 0),
    send(B, update_tab_stops),
    send(B, wrap, none),
    send(B?text_image, recogniser, @prolog_binding_recogniser),
    send(B, editable, @off),
    send(B, style, constraint, style(colour := blue)),
    send(B?text_cursor, displayed, @off),
    send(B, ver_stretch, 0).

font(B, Font:font) :->
    "Use Font; the tab stops depend on it"::
    send(B?editor, font, Font),
    send(B, update_tab_stops).

update_tab_stops(B) :->
    "Set the tab stops at 15 times the width of an x"::
    get(B, font, Font),
    get(Font, ex, Ex),
    Tab is 15 * Ex,
    send(B?text_image, tab_stops, vector(Tab)).

clear(B, Content:[bool]) :->
    send(B, prolog_frame, @nil),
    (   Content == @off
    ->  send(B, background, ?(B, class_variable_value, background_inactive))
    ;   send_super(B, clear)
    ).

scroll_to_end(B) :->
    "Scroll the last line to the bottom"::
    get(B, editor, E),
    get(E, size, size(_,Lines)),
    send(E, scroll_to, @default, Lines).

details(B, Fragment:[prolog_frame_var_fragment], Action:[{view,copy}]) :->
    "View details of the binding"::
    send(B, check_goal),
    (   Fragment == @default
    ->  (   get(B, selected_fragment, Frag),
            Frag \== @nil
        ->  true
        ;   send(B, report, warning, 'No selected variable'),
            fail
        )
    ;   Frag = Fragment
    ),
    (   get(Frag, var_name, VarName)
    ->  get(Frag, value, Value),
        get(B, goal_description, GoalText),
        (   send(Frag, instance_of, prolog_frame_constraint_fragment)
        ->  VarType = ''
        ;   integer(VarName)
        ->  VarType = 'Argument'
        ;   VarType = 'Variable'
        ),
        format(string(Label), '~w ~w of ~w',
               [ VarType, VarName, GoalText ]),
        (   VarType == ''
        ->  format(string(TabLabel), '~w', [VarName])
        ;   format(string(TabLabel), '~w ~w', [VarType, VarName])
        ),
        debug(gtrace(bindings), 'Action ~w on ~w', [Action, Value]),
        (   Action == copy
        ->  (   numbervars(Value, 0, _, [attvar(skip)]),
                format(string(Text), '~q', [Value]),
                send(@display, copy, Text),
                fail
            ;   send(B, report, status, Label)
            )
        ;   view_term(Value,
                      [ label(TabLabel),
                        comment(Label),
                        source_object(Frag),
                        expose(true)
                      ])
        )
    ;   send(B, report, warning, 'Not a variable value')
    ).

post_event(B, Ev:event) :->
    "Use the keys of the buttons, also if I have the focus"::
    (   send(Ev, is_a, keyboard),
        get(B, container, prolog_execution_view, View),
        send(View, source_typed, Ev)
    ->  true
    ;   send_super(B, post_event, Ev)
    ).

check_goal(B) :->
    "True if I show a goal whose values we can get"::
    (   get(B, prolog_frame, Frame),
        Frame \== @nil
    ->  true
    ;   send(B, report, warning, 'No current frame'),
        fail
    ).

goal_description(B, Text:prolog) :<-
    "Description of the goal for the title of a value"::
    get(B, prolog_frame, Frame),
    prolog_frame_attribute(B, Frame, level, Level),
    prolog_frame_attribute(B, Frame, goal, Goal),
    predicate_name(Goal, PredName),
    format(string(Text), 'frame at level ~d running ~w',
           [Level, PredName]).

argument_value(B, ArgN:int, Value:prolog) :<-
    "Value of a displayed variable"::
    get(B, prolog_frame, Frame), Frame \== @nil,
    prolog_frame_attribute(B, Frame, argument(ArgN), Value).

on_click(B, Index:int) :->
    "Select fragment clicked"::
    get(B, text_buffer, TB),
    send(B, selection, Index, Index),           % do not move
    (   get(TB, find_fragment, message(@arg1, overlap, Index), Frag)
    ->  send(B, selected_fragment, Frag)
    ;   send(B, selected_fragment, @nil)
    ).

% Bindings is a list of Vars = Value,   where Vars is a list of variable
% identifiers that take the form Name:ArgN,   were  Name is the variable
% name (atom) and ArgN is the location in the frame.

bindings(B, Bindings:prolog) :->
    "Display complete list of bindings"::
    (   term_attvars(Bindings, [])
    ->  Plain = Bindings,
        Constraints = []
    ;   copy_term(Bindings, Plain, Constraints)
    ),
    debug(gtrace(bindings), 'Plain = ~p, Constraints = ~p', [Plain, Constraints]),
    bind_vars(Plain),
    cycles(Plain, Template, Cycles, Plain),
    send(B, background, ?(B, class_variable_value, background_active)),
    pce_open(B, write, Fd),
    (   forall(member(Vars=Value, Template),
               send(B, append_binding, Vars, value(Value), Fd)),
        forall(member(C, Constraints),
               send(B, append_extra, C, Fd, constraint)),
        forall(member(C, Cycles),
               send(B, append_extra, C, Fd, cycle)),
        fail
    ;   true
    ),
    close(Fd),
    send(B, scroll_to_end).

bind_vars([]).
bind_vars([Vars=Value|T]) :-
    (   var(Value)
    ->  (   Vars = [Name:_|_]       % clustered
        ->  Value = '$VAR'(Name)
        ;   Vars = Name:_           % non-clustered
        ->  Value = '$VAR'(Name)
        )
    ;   true
    ),
    bind_vars(T).

cycles(Term, Template, Cycles, _) :-
    acyclic_term(Term),
    !,
    Template = Term,
    Cycles = [].
cycles(Term, Template, Cycles, Bindings) :-
    '$factorize_term'(Term, Template, Factors),
    bind_non_cycles(Factors, Cycles),
    name_cycle_vars(Cycles, 1, Bindings).

bind_non_cycles([], []).
bind_non_cycles([V=Term|T], L) :-
    unify_with_occurs_check(V, Term),
    !,
    bind_non_cycles(T, L).
bind_non_cycles([H|T0], [H|T]) :-
    bind_non_cycles(T0, T).


name_cycle_vars([], _, _).
name_cycle_vars([H|T], I, Bindings) :-
    H = (Var=_Value),
    (   member(Vars=VarsValue, Bindings),
        VarsValue == Var,
        Vars = [Name:_|_]
    ->  I2 = I
    ;   atom_concat('_S', I, Name),
        I2 is I + 1
    ),
    Var = '$VAR'(Name),
    name_cycle_vars(T, I2, Bindings).


append_binding(B, Names0:prolog, ValueTerm:prolog, Fd:prolog) :->
    "Add a binding to the browser"::
    ValueTerm = value(Value0),      % protect :=, ?, etc.
    (   Value0 = '$VAR'(Name),
        (   Names0 = [Name:_]
        ;   Names0 = Name:_
        )
    ->  (   setting(show_unbound, false)
        ->  true
        ;   format(Fd, '~w\t= _~n', [Name])
        )
    ;   (   Value0 = '$VAR'(_), Names0 = [_,_|_]
        ->  append(Names, [VarN:_], Names0),
            Value = '$VAR'(VarN)
        ;   Names = Names0,
            Value = Value0
        ),
        get(B, text_buffer, TB),
        get(TB, size, S0),
        (   Names = VarName:ArgN
        ->  format(Fd, '~w', [VarName])
        ;   Names = [VarName:ArgN|_],
            write_varnames(Fd, Names)
        ),
        current_prolog_flag(answer_write_options, Options),
        format(Fd, '\t= ~W~n', [Value, Options]),
        flush_output(Fd),
        get(TB, size, S1),
        new(_, prolog_frame_var_fragment(TB, S0, S1, VarName, ArgN))
    ).

write_varnames(Fd, [N:_]) :-
    !,
    format(Fd, '~w', N).
write_varnames(Fd, [N:_|T]) :-
    format(Fd, '~w = ', N),
    write_varnames(Fd, T).

append_extra(B, Constraint:prolog, Fd:prolog, Comment:name) :->
    "Display current constraints"::
    get(B, text_buffer, TB),
    current_prolog_flag(answer_write_options, Options),
    get(TB, size, S0),
    format(Fd, '(~w)\t~W~n', [Comment, Constraint, Options]),
    flush_output(Fd),
    get(TB, size, S1),
    new(_, prolog_frame_constraint_fragment(TB, S0, S1, Comment, Constraint)).

:- pce_end_class(prolog_bindings_view).


:- pce_begin_class(prolog_frame_var_fragment, fragment,
                   "Represent a variable in a frame").

variable(var_name, name, get, "Name of displayed variable").
variable(argn,     int,  get, "Slot in frame").

initialise(F, TB:text_buffer, From:int, To:int, Name:name, ArgN:int) :->
    Len is To-From,
    send_super(F, initialise, TB, From, Len, frame),
    send(F, slot, var_name, Name),
    send(F, slot, argn, ArgN).

%       Issue: this copies really big values

value(F, Value:prolog) :<-
    "Get current value of the variable"::
    get(F, text_buffer, TB),
    get(TB?editors, head, Editor),
    get(Editor, window, View),
    get(F, argn, ArgN),
    get(View, argument_value, ArgN, Value).

:- pce_end_class(prolog_frame_var_fragment).


:- pce_begin_class(prolog_frame_constraint_fragment, fragment,
                   "Represent a contraint on a frame").

variable(var_name, name,   get, "Comment annotation").
variable(value,    prolog, get, "Displayed term").

initialise(F, TB:text_buffer, From:int, To:int, Name, Term:prolog) :->
    Len is To-From,
    send_super(F, initialise, TB, From, Len, constraint),
    send(F, slot, var_name, Name),
    term_size(Term, Size),
    (   Size < 100_000
    ->  send(F, slot, value, Term)
    ;   send(F, slot, value, 'Term is too large')
    ).

:- pce_end_class(prolog_frame_constraint_fragment).


                 /*******************************
                 *             EVENTS           *
                 *******************************/

:- initialization
    prolog_unlisten(frame_finished, frame_finished),
    prolog_listen(frame_finished, frame_finished).

frame_finished(Frame) :-
    thread_self_id(Thread),
    gui(Thread, _, Gui),            % has a gui
    send_pce_async(send(Gui, frame_finished(Frame))).

destroy_thread_debug_gui(Thread) :-
    (   gui(Thread, _, Gui)
    ->  thread_property(Thread, status(Status)),
        send_pce_async(send(Gui, thread_finished(Status)))
    ;   true
    ).

:- multifile prolog:message_action/2.

prolog:message_action:message_hook(unwind(abort), _) :-
    aborted.
prolog:message_action(query(YesNo), _) :-
    query_finished(YesNo).
prolog:message_action(break(end, Level), _) :-
    thread_self_id(Thread),
    gui(Thread, Level, Gui),
    send_pce_async(send(Gui, destroy)).

aborted :-
    thread_self_id(Thread),
    gui(Thread, Level, Gui),
    (   Level \== 0
    ->  Message = destroy
    ;   Message = aborted
    ),
    send_pce_async(send(Gui, Message)).

query_finished(YesNo) :-
    finished(YesNo, Message),
    thread_self_id(Thread),
    break_level(Level),
    gui(Thread, Level, Gui),
    send_pce_async(send(Gui, query_finished(Message))).

finished(no, 'Query failed').
finished(yes, 'Query succeeded').
finished(done, 'User ended query').
finished(yes(_), 'Query succeeded with result').
finished(more(_), 'Query succeeded non-deterministically with result').
