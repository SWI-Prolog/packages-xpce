/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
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

:- module(test_epilog_tabs, [test_epilog_tabs/0]).
:- encoding(utf8).

/** <module> Tests for the tabs of an Epilog window

An Epilog window holds its terminals in tabs, and a tab holds one or more
of them side by side (see library(tab_frame)).  These test that the tabs
are made and named, that splitting stays inside a tab, and that closing a
terminal, a tab and the last tab do the right thing.

The frames are never opened: a terminal connects to a Prolog thread when
it is created, and none of this needs one.

Run with:

    swipl -g test_epilog_tabs -t halt \
          packages/xpce/tests/test_epilog_tabs.pl
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(epilog)).
:- use_module(library(pce_util), [member_chain/2]).
:- use_module(library(lists), [member/2, memberchk/2, subtract/3]).

test_epilog_tabs :-
    setup_call_cleanup(
        use_posix_shell(Old),
        run_tests([ epilog_main,
                    epilog_thread,
                    epilog_tabs,
                    epilog_split,
                    epilog_move,
                    epilog_close,
                    epilog_label,
                    epilog_focus
                  ]),
        restore_shell(Old)).

%!  use_posix_shell(-Old) is det.
%!  restore_shell(+Old) is det.
%
%   The terminals run the shell of the Prolog flag `shell`, else $SHELL.
%   The user's shell may read files that change what the tests look
%   at.  For example, the default ~/.bashrc of Debian and Ubuntu sets
%   the window title in its prompt.  We therefore run the POSIX shell,
%   which reads no such files if it is not a login shell.

use_posix_shell(Old) :-
    (   current_prolog_flag(shell, Old)
    ->  true
    ;   Old = (-)
    ),
    current_prolog_flag(posix_shell, Shell),
    create_prolog_flag(shell, Shell, []).

restore_shell(-) :-
    !,
    (   getenv('SHELL', Shell)
    ->  true
    ;   current_prolog_flag(posix_shell, Shell)
    ),
    set_prolog_flag(shell, Shell).
restore_shell(Old) :-
    set_prolog_flag(shell, Old).

                 /*******************************
                 *            HELPERS           *
                 *******************************/

%!  epilog(-Frame, -Window) is det.
%
%   An Epilog frame with one tab holding one terminal.

epilog(F, W) :-
    epilog_frame(@default, @default, @default, @off, @default, F),
    get(F, current_pane, W).

%!  tabs(+Frame, -Tabs) is det.
%
%   Label and terminal count of every tab, in order.

tabs(F, Tabs) :-
    get(F, tabs, TW),
    get(TW, tabs, Chain),
    findall(Label-Count,
            ( member_chain(Tab, Chain),
              get(Tab, label, Label),
              get(Tab?windows, size, Count)
            ),
            Tabs).

%!  tab_names(+Frame, -Names) is det.
%
%   The name of every tab, in order.

tab_names(F, Names) :-
    get(F, tabs, TW),
    get(TW, tabs, Chain),
    findall(Name, (member_chain(Tab, Chain), get(Tab, name, Name)), Names).

%!  terminals(+Frame, -Count) is det.

terminals(F, Count) :-
    get(F?panes, size, Count).

%!  process_groups is semidet.
%
%   True if a terminal knows the process group in its foreground.

process_groups :-
    \+ current_prolog_flag(windows, true).

%!  process_names is semidet.
%
%   True if a terminal can tell the name of the program in its
%   foreground (see terminal_image <-foreground_command).

process_names :-
    current_prolog_flag(arch, Arch),
    (   sub_atom(Arch, _, _, _, linux)
    ;   sub_atom(Arch, _, _, _, darwin)
    ;   sub_atom(Arch, _, _, _, freebsd)
    ),
    !.

%!  wait_until(:Goal) is semidet.
%
%   Wait at most 10 seconds for Goal, a condition another process makes
%   true, handling the events meanwhile.

wait_until(Goal) :-
    get_time(T0),
    Deadline is T0+10,
    wait_until(Goal, Deadline).

wait_until(Goal, _) :-
    call(Goal),
    !.
wait_until(Goal, Deadline) :-
    get_time(Now),
    Now < Deadline,
    pce_principal:pce_dispatch(-1, 0.05),
    wait_until(Goal, Deadline).

%!  expose(+Frame, +Window) is det.
%
%   Bring the tab holding Window to the front, as clicking it does.

expose(F, W) :-
    get(F, tabs, TW),
    send(TW, on_top, W).

%!  at_edge(+Window, +Where, -Pos) is det.
%
%   A point just inside an edge of Window, in the coordinates its tab lays
%   its windows out in: what a drop there would be told.

at_edge(W, Where, point(X, Y)) :-
    (   get(W, decoration, D),
        D \== @nil
    ->  Decor = D
    ;   Decor = W
    ),
    get(Decor, area, area(AX, AY, AW, AH)),
    edge(Where, AX, AY, AW, AH, X, Y).

edge(left,  AX, AY, _AW, AH, X, Y) :- X is AX+5,    Y is AY+AH//2.
edge(right, AX, AY, AW,  AH, X, Y) :- X is AX+AW-5, Y is AY+AH//2.

%!  split_orientation(+Window, -Orientation) is semidet.
%
%   A terminal split off below its neighbour sits in a vertical tile, one
%   split off beside it in a horizontal one.

split_orientation(W, Orientation) :-
    get(W, tile, T),
    get(T, super, Super),
    Super \== @nil,
    get(Super, orientation, Orientation).


%       boot/toplevel.pl starts the console with `epilog([main(true)])',
%       and epilog/1 holds the main thread in ep_wait/1 only while the
%       frame says it is the main one.  Getting that wrong drops swipl-win
%       through into the ordinary toplevel.

%!  console_child(+Parent, -Debug, -Class) is det.
%
%   Make a thread the way a console is made, from a thread that is not
%   debuggable itself, and answer for a thread created in it.

console_child(Parent, Debug, Class) :-
    epilog:console_thread_options(Parent, con_test, Options0),
    subtract(Options0, [at_exit(_), detached(_)], Options),
    message_queue_create(Q),
    setup_call_cleanup(
        thread_create(console_child_(Q), Console, [detached(false)|Options]),
        ( thread_get_message(Q, child(Debug, Class)),
          thread_join(Console, _)
        ),
        message_queue_destroy(Q)).

console_child_(Q) :-
    thread_create(thread_get_message(_), Kid, []),
    thread_property(Kid, debug(Debug)),
    thread_property(Kid, class(Class)),
    thread_send_message(Q, child(Debug, Class)),
    thread_send_message(Kid, done).

:- begin_tests(epilog_main).

test(a_console_asked_for_as_the_main_one_says_so, true(Main == @on)) :-
    epilog_frame(@default, @default, @default, true, @default, F),
    get(F, attribute, main, Main).

test(and_xpce_s_way_of_saying_it_too, true(Main == @on)) :-
    epilog_frame(@default, @default, @default, @on, @default, F),
    get(F, attribute, main, Main).

test(an_ordinary_console_does_not, [fail]) :-
    epilog_frame(@default, @default, @default, @off, @default, F),
    get(F, attribute, main, _).

%   The main console is called `main', however it was asked for:
%   boot/toplevel.pl says main(true).

test(the_main_console_is_called_main, Names == [main, main]) :-
    findall(N, ( member(Main, [true, @on]),
                 epilog:epilog_name(@default, Main, N)
               ), Names).
test(an_ordinary_console_is_numbered, true(Name \== main)) :-
    epilog:epilog_name(@default, @off, Name).

:- end_tests(epilog_main).


/* The thread a console runs in.

A thread is created debuggable or not as the thread it inherits from is,
and the main thread turns its own debugging off while it sits in the
event loop -- see `ep_wait/1'.  A console asked for what it inherits and
so was made undebuggable, and so was everything the user created in it:
`thread_create(rtest_chats(10000), Id)' typed in a console gave a thread
threads/0 marks as not debuggable.
*/

:- begin_tests(epilog_thread).

test(a_console_is_debuggable, true(Debug == true)) :-
    epilog:console_thread_options(main, con_test, Options),
    memberchk(debug(Debug), Options).

test(and_takes_the_rest_from_the_console_it_was_opened_from,
     true(Asked == [inherit_from(parent), alias(con_test), class(console)])) :-
    epilog:console_thread_options(parent, con_test, Options),
    findall(O,
            ( member(O, Options),
              memberchk(O, [inherit_from(_), alias(_), class(_)])
            ),
            Asked).

%       Which is what the thread the user creates in a console inherits:
%       thread_create/3 hands the flag of the thread that creates one on.

test(so_a_thread_created_in_one_is_debuggable_too,
     true(Debug-Class == true-user)) :-
    thread_self(Me),
    setup_call_cleanup(
        set_thread(self, debug(false)),         % as ep_wait/1 leaves main
        console_child(Me, Debug, Class),
        set_thread(self, debug(true))).

:- end_tests(epilog_thread).


:- begin_tests(epilog_tabs).

test(a_window_starts_with_one_tab_named_after_its_profile) :-
    epilog(F, _W),
    tabs(F, ['Prolog'-1]).

%   A terminal is a subwindow of the tabbed window now, and a subwindow
%   is created with the window it is displayed on (see window ->create).
%   The dummy driver paints nothing, so no test here reaches that call:
%   check that the override takes the argument.

test(create_takes_the_parent_window) :-
    get(class(epilog_window), send_method, create, Method),
    get(Method?types, size, 1).

test(a_new_tab_is_labelled_after_what_it_runs) :-
    epilog(F, W),
    send(W, new_tab),
    tabs(F, ['Prolog'-1, 'Prolog'-1]).

%       A tab is named when it is added, which is before its terminal has
%       a thread.  Once the thread is there a Prolog toplevel goes by its
%       alias, so renaming the thread renames the tab.

test(a_prolog_tab_takes_the_name_of_its_thread) :-
    epilog(F, W1),
    send(W1, new_tab),
    get(F, current_pane, W2),
    send(W1, thread_connected, con1),
    send(W2, thread_connected, con2),
    tabs(F, [con1-1, con2-1]).

test(while_another_profile_keeps_the_name_of_what_it_runs) :-
    epilog(F, _W),
    send(F, new_pane, shell),
    get(F, current_pane, Shell),
    \+ send(Shell, thread_connected, con2),
    tabs(F, ['Prolog'-1, 'OS shell'-1]).

test(and_a_tab_the_user_named_keeps_the_name_they_gave_it) :-
    epilog(F, W),
    get(W, container, tab_frame, Tab),
    send(Tab, label_edited, mine),
    \+ send(W, thread_connected, con1),
    tabs(F, [mine-1]).

test(a_new_tab_can_take_another_profile) :-
    epilog(F, _W),
    send(F, new_pane, shell),
    tabs(F, ['Prolog'-1, 'OS shell'-1]).

%       epilog/1 builds the window before it says what the terminal runs,
%       so the tab it is given says Prolog whatever the profile is.

test(a_window_opened_with_a_profile_says_so_on_its_tab) :-
    epilog([profile(shell), object(F)]),
    tabs(F, ['OS shell'-1]).

%       Two tabs may carry the same label, but not the same name: a tab
%       is found by its name.  A name that is taken gets a number.

%       epilog/1 names the first tab before it knows the profile, so
%       that one is called Prolog whatever it says.

test(a_second_tab_of_the_same_kind_shares_the_label,
     Names == ['Prolog', 'OS shell']) :-
    epilog([profile(shell), object(F)]),
    send(F, new_pane, shell),
    tabs(F, ['OS shell'-1, 'OS shell'-1]),
    tab_names(F, Names).

test(a_name_that_is_taken_is_numbered,
     Names == ['OS shell', 'OS shell 2', 'Prolog']) :-
    epilog(F, W),
    send(W?terminal, profile, shell),
    send(F, new_pane, shell),
    send(F, new_pane, shell),
    get(F, tabs, TW),
    get(TW, tab, 'Prolog', First),
    send(First, free),
    send(F, new_pane, prolog),
    tab_names(F, Names).

test(a_tab_is_found_by_its_name, Label == 'OS shell') :-
    epilog(F, _),
    send(F, new_pane, shell),
    get(F, current_pane, Shell1),
    send(F, new_pane, shell),
    get(F, tabs, TW),
    send(TW, on_top, 'OS shell'),
    get(TW, on_top, Tab),
    get(Tab, label, Label),
    get(Tab, current, Shell1).

%       A tab coming to the front takes the name of what it runs, which
%       it may only know then.  A client that has asked for a title -- a
%       shell running something that sets one -- has said what the tab is
%       to be called, and going to another tab and back must not talk over
%       it with the name of the shell it runs.

test(a_title_a_client_asked_for_outlives_a_look_at_another_tab) :-
    epilog(F, W),
    send(W, window_label, claude),
    send(F, new_pane, shell),
    tabs(F, [claude-1, 'OS shell'-1]),
    expose(F, W),
    tabs(F, [claude-1, 'OS shell'-1]).

test(terminal_windows_counts_over_all_tabs) :-
    epilog(F, W),
    send(W, split, horizontally),
    send(W, new_tab),
    terminals(F, 3),
    tabs(F, ['Prolog'-2, 'Prolog'-1]).

:- end_tests(epilog_tabs).


:- begin_tests(epilog_split).

test(split_horizontally_adds_a_terminal_below) :-
    epilog(F, W),
    send(W, split, horizontally),
    tabs(F, ['Prolog'-2]),
    split_orientation(W, vertical).

test(split_vertically_adds_a_terminal_beside) :-
    epilog(F, W),
    send(W, split, vertically),
    tabs(F, ['Prolog'-2]),
    split_orientation(W, horizontal).

test(a_split_terminal_continues_the_one_it_came_from) :-
    epilog(F, W),
    send(W?terminal, profile, shell),
    send(W?terminal, goal, prolog),
    send(W, split, horizontally),
    get(F, current_pane, New),
    New \== W,
    get(New?terminal, profile, shell),
    get(New?terminal, goal, prolog).

test(splitting_stays_in_the_tab) :-
    epilog(F, W),
    send(W, split, horizontally),
    get(F, current_pane, New),
    send(New, split, vertically),
    tabs(F, ['Prolog'-3]).

:- end_tests(epilog_split).


:- begin_tests(epilog_move).

%   A terminal carries the grip of library(tab_frame), so it can be taken
%   to another tab or another Epilog window.  The terminal fills the
%   window, so the grip is drawn over it, clear of the scrollbar.

%   A client that asks for no title at all is asking for the label the
%   tab was given back, not for a blank tab, nor for its name, which may
%   carry a number to keep it unique.

test(an_empty_title_puts_the_tab_label_back,
     [Name, Label] == ['Prolog 2', 'Prolog']) :-
    epilog(F, W),
    send(W, new_tab),
    get(F, current_pane, New),
    get(New, container, tab_frame, Tab),
    get(Tab, name, Name),
    send(Tab, window_label, 'claude'),
    get(Tab, label, claude),
    send(Tab, window_label, ''),
    get(Tab, label, Label),
    get(Tab, window_label, @nil).

test(a_terminal_tab_carries_a_close_button) :-
    epilog(F, W),
    send(W, new_tab),
    get(W, container, tab_frame, Tab),
    get(Tab, closable, @on),
    get(Tab, hypered, close_button, B),
    get(B, area, area(X, Y, BW, BH)),
    CX is X+BW//2,
    CY is Y+BH//2,
    get(B?device, window, Window),
    send(event(ms_left_down, Window, CX, CY), post, B),
    send(event(ms_left_up, Window, CX, CY), post, B),
    terminals(F, 1),                    % it closed the terminal with it
    tab_names(F, ['Prolog 2']).

test(the_tab_bar_offers_a_new_terminal) :-
    epilog(F, W),
    send(W, new_tab),
    get(F, tabs, TW),
    get(TW, new_tab_message, Message),
    Message \== @nil,
    send(Message, forward),
    terminals(F, 3).

test(a_terminal_tab_can_be_renamed) :-
    epilog(F, W),
    send(W, new_tab),                   % a lone tab shows no label
    get(W, container, tab_frame, Tab),
    get(Tab, editable_label, @on),
    send(Tab, edit_label),
    get(Tab, device, Stack),
    get(Stack, member, tab_label_item, Item),
    send(Item, selection, 'build log'),
    send(Item, execute),
    get(Tab, label, 'build log'),
    tabs(F, ['build log'-1, 'Prolog'-1]).

%   Editing the label takes the keyboard from the terminal and gives it
%   back.  A frame on dummy-SDL never gets the input focus from the window
%   system, so it is told it has it: without that nothing is activated or
%   deactivated at all.

test(renaming_a_tab_deactivates_the_terminal_and_restores_it) :-
    epilog(F, W),
    send(W, new_tab),
    setup_call_cleanup(
        send(F, input_focus, @on),
        rename_with_focus(F),
        send(F, input_focus, @off)).

%   A click on the label makes the window the tabs are on the frame's
%   focus before the double click opens the editor; it passes the focus
%   on to the terminal, which is where it has to go back to.

test(renaming_after_a_click_on_the_labels_restores_the_terminal) :-
    epilog(F, W),
    send(W, new_tab),
    setup_call_cleanup(
        send(F, input_focus, @on),
        rename_with_focus(F, labels),
        send(F, input_focus, @off)).

rename_with_focus(F) :-
    rename_with_focus(F, terminal).

rename_with_focus(F, Clicked) :-
    get(F, current_pane, T),
    send(F, keyboard_focus, T),
    (   Clicked == labels
    ->  get(F, tabs, TW),
        send(F, keyboard_focus, TW),
        get(T, input_focus, @on)        % the tabbed window passed it on
    ;   true
    ),
    get(T, input_focus, @on),
    get(T, container, tab_frame, Tab),
    send(Tab, edit_label),
    get(T, input_focus, @off),
    get(Tab?device, member, tab_label_item, Item),
    send(Item, selection, renamed),
    send(Item, modified, @on),
    send(Item, typed, 'RET'),
    get(Tab, label, renamed),
    get(F, keyboard_focus, T),
    get(T, input_focus, @on).

test(a_terminal_carries_a_grip) :-
    epilog(_F, W),
    get(W, member, split_handle, H),
    get(H, help_message, tag, Tag),
    get(Tag, size, Len),
    Len > 0.

test(a_terminal_moves_to_another_tab) :-
    epilog(F, W),
    send(W, new_tab),
    get(F, current_pane, Other),
    get(Other, container, tab_frame, Tab),
    at_edge(Other, right, Pos),
    send(Tab, drop, W, Pos),
    %  The tab it left was emptied, and the one it arrived in is named
    %  after it: a tab carries the name of the pane the user is working
    %  in, so that a tab holding two of them says which.
    tabs(F, ['Prolog'-2]),
    terminals(F, 2),
    get(W, tile_manager, Tab).

test(a_terminal_moves_to_another_window) :-
    epilog(F1, W1),
    epilog(_F2, W2),
    get(W1, container, tab_frame, Tab),
    at_edge(W1, right, Pos),
    send(Tab, drop, W2, Pos),
    tabs(F1, ['Prolog'-2]),
    terminals(F1, 2),
    get(W2, frame, F1).

test(the_terminals_of_a_moved_window_still_answer) :-
    epilog(F1, W1),
    epilog(_F2, W2),
    send(W2?terminal, profile, shell),
    get(W1, container, tab_frame, Tab),
    at_edge(W1, right, Pos),
    send(Tab, drop, W2, Pos),
    get(F1, panes, Chain),
    send(Chain, member, W2),
    get(W2?terminal, profile, shell).

:- end_tests(epilog_move).


:- begin_tests(epilog_close).

test(closing_one_terminal_leaves_the_others) :-
    epilog(F, W),
    send(W, split, horizontally),
    send(W?terminal, close),
    tabs(F, ['Prolog'-1]),
    terminals(F, 1).

%       \C-x 0 closes a terminal as long as the window shows something
%       else.

test(delete_window_leaves_the_others) :-
    epilog(F, W),
    send(W, split, horizontally),
    send(W?terminal, delete_window),
    tabs(F, ['Prolog'-1]),
    terminals(F, 1).

test(delete_window_closes_the_only_terminal_of_a_tab) :-
    epilog(F, W),
    send(W, new_tab),
    tab_names(F, ['Prolog', 'Prolog 2']),
    send(W?terminal, delete_window),
    tab_names(F, ['Prolog 2']).

test(delete_window_keeps_the_last_terminal) :-
    epilog(F, W),
    send(W?terminal, delete_window),
    tabs(F, ['Prolog'-1]),
    terminals(F, 1).

test(closing_a_tab_closes_its_terminals) :-
    epilog(F, W),
    send(W, split, horizontally),
    send(W, new_tab),
    get(F, current_pane, Other),
    get(W, container, tab_frame, Tab),
    send(Tab, close),
    tab_names(F, ['Prolog 2']),
    get(F, current_pane, Other).

test(close_other_tabs_leaves_just_this_one) :-
    epilog(F, W),
    send(W, split, horizontally),
    send(W, new_tab),
    send(F, new_pane, shell),
    tabs(F, ['Prolog'-2, 'Prolog'-1, 'OS shell'-1]),
    get(W, container, tab_frame, Tab),
    send(Tab, close_other_tabs),
    tabs(F, ['Prolog'-2]).

test(closing_the_last_tab_ends_the_window) :-
    epilog(F, W),
    get(W, container, tab_frame, Tab),
    send(Tab, close),
    \+ object(F).

test(closing_the_last_terminal_ends_the_window) :-
    epilog(F, W),
    send(W?terminal, close),
    \+ object(F).

%       A shell waiting for a command loses nothing when its terminal
%       closes, but a command it runs may.  An interactive shell runs a
%       command in a process group of its own, which then holds the
%       terminal.  Windows has no process groups that hold a terminal,
%       so terminal<-foreground_process always fails there.

test(an_idle_shell_closes_without_asking,
     [ condition(process_groups)
     ]) :-
    epilog([profile(shell), object(F)]),
    get(F, current_pane, W),
    get(W, terminal, PT),
    wait_until(get(PT, foreground_process, _)),
    send(W, can_close, @off).

test(a_command_in_a_shell_asks_before_closing,
     [ condition(process_groups),
       cleanup(send(PT, send, '\x3\'))
     ]) :-
    epilog([profile(shell), object(F)]),
    get(F, current_pane, W),
    get(W, terminal, PT),
    wait_until(get(PT, foreground_process, _)),
    get(PT, foreground_process, Shell),
    send(PT, send, 'sleep 30\n'),
    wait_until(( get(PT, foreground_process, Group), Group \== Shell )),
    \+ send(W, can_close, @off).

:- end_tests(epilog_close).


                 /*******************************
                 *            LABELS            *
                 *******************************/

:- begin_tests(epilog_label).

%       The toplevel marks its prompts with OSC 133 (see library(editline)).
%       Here we write those marks ourselves, as the toplevel would.

prompt(PT, Prompt) :-
    format(atom(Out), '\e]133;D\a\e]133;A\a~w\e]133;B\a', [Prompt]),
    send(PT, insert, Out).

enter(PT, Line) :-
    format(atom(Out), '~w\r\n\e]133;C\a', [Line]),
    send(PT, insert, Out).

tab_icon(W, Icon) :-
    get(W, container, tab_frame, Tab),
    get(Tab, icon, Icon).

test(a_query_labels_its_tab_and_keeps_it,
     [Running, Done] == ['member(X, [a,b])'-1, 'member(X, [a,b])'-1]) :-
    epilog(F, W),
    get(W, terminal, PT),
    prompt(PT, '?- '),
    enter(PT, 'member(X, [a,b]).'),
    tabs(F, [Running]),
    prompt(PT, '?- '),
    tabs(F, [Done]).

test(the_icon_says_whether_the_query_runs,
     [Running, Done] == [@pce_image, @epilog_done_icon]) :-
    epilog(_F, W),
    get(W, terminal, PT),
    prompt(PT, '?- '),
    enter(PT, 'true.'),
    tab_icon(W, Running),
    prompt(PT, '?- '),
    tab_icon(W, Done).

test(a_renamed_tab_still_shows_the_state, Icon == @epilog_done_icon) :-
    epilog(_F, W),
    get(W, container, tab_frame, Tab),
    send(Tab, label_edited, mine),
    get(W, terminal, PT),
    prompt(PT, '?- '),
    enter(PT, 'true.'),
    prompt(PT, '?- '),
    tab_icon(W, Icon).

test(a_line_read_by_the_query_is_not_a_query,
     Tabs == ['sleep(1)'-1]) :-
    epilog(F, W),
    get(W, terminal, PT),
    prompt(PT, '?- '),
    enter(PT, 'sleep(1).'),
    prompt(PT, '|: '),
    enter(PT, 'hello.'),
    tabs(F, Tabs).

%       The Solutions menu rewrites the query being edited.  Its items are
%       active if there is a valid query to which they apply.

solutions(PT, Active) :-
    get(PT?frame, menu_bar, MB),
    get(MB, member, solutions, Popup),
    send(PT, update_solutions, Popup),
    findall(W,
            ( member_chain(I, Popup?members),
              get(I, active, @on),
              get(I, value, W)
            ), Active).

test(solutions_menu_follows_the_query,
     [Empty, Query, NoVars, Error, Read] ==
     [ [],
       [count, order_by, distinct, limit, time, profile, gtrace, gddebug],
       [count, distinct, limit, time, profile, gtrace, gddebug],
       [], [] ]) :-
    epilog(_F, W),
    get(W, terminal, PT),
    prompt(PT, '?- '),
    solutions(PT, Empty),
    send(PT, insert, 'p(X)'),
    solutions(PT, Query),
    enter(PT, '.'),
    prompt(PT, '?- '),
    send(PT, insert, 'p(a)'),
    solutions(PT, NoVars),
    enter(PT, '.'),
    prompt(PT, '?- '),
    send(PT, insert, 'p(a'),
    solutions(PT, Error),
    enter(PT, ').'),
    prompt(PT, '|: '),                  % read/1, called by the query
    send(PT, insert, 'p(X)'),
    solutions(PT, Read).

%       The label says all of it; the tab stack shows it shortened if
%       it is wider than `pane_tab_stack.max_label_width'.

long_query('between(1, 1000000000, X), X > 999999999, format("~w~n", [X])').

test(a_long_query_is_shown_shortened_at_its_end,
     [ Label == Query,
       Shown == true
     ]) :-
    long_query(Query),
    epilog(F, W),
    send(W, new_tab),                   % a lone tab shows no label
    get(W, terminal, PT),
    prompt(PT, '?- '),
    atom_concat(Query, '.', Line),
    enter(PT, Line),
    tabs(F, [Label-1, _]),
    get(W, container, tab_frame, Tab),
    get(Tab, shown_label, ShownObj),
    get(ShownObj, value, ShownText),
    (   sub_atom(ShownText, 0, _, _, 'between'),
        sub_atom(ShownText, _, 1, 0, '\u2026')
    ->  Shown = true
    ;   Shown = ShownText
    ).

test(a_renamed_tab_does_not_follow_the_query, Tabs == [mine-1]) :-
    epilog(F, W),
    get(W, container, tab_frame, Tab),
    send(Tab, label_edited, mine),
    get(W, terminal, PT),
    prompt(PT, '?- '),
    enter(PT, 'true.'),
    tabs(F, Tabs).

test(a_tab_can_be_told_not_to_follow, Tabs == ['Prolog'-1]) :-
    get(class(epilog_window), class_variable, follow_activity, CV),
    setup_call_cleanup(
        send(CV, value, @off),
        ( epilog(F, W),
          get(W, terminal, PT),
          prompt(PT, '?- '),
          enter(PT, 'true.'),
          tabs(F, Tabs)
        ),
        send(CV, value, @on)).

%       A shell runs in a process of its own.  While it waits for a
%       command its tab says where it is; while it runs one, what it
%       runs.

shell_tab(Dir, F, W, PT) :-
    epilog([profile(shell), cwd(Dir), object(F)]),
    get(F, current_pane, W),
    get(W, terminal, PT),
    wait_until(get(PT, foreground_process, _)).

tab_says(F, Label) :-
    wait_until(tabs(F, [Label-1])).

%   The OS may name a directory by its real path (macOS: /tmp is
%   /private/tmp), so we compare directories as files.

tab_says_dir(F, Dir) :-
    wait_until(( tabs(F, [Label-1]), same_file(Label, Dir) )).

test(an_idle_shell_labels_its_tab_with_its_directory,
     [ condition(process_groups)
     ]) :-
    shell_tab(/, F, _W, _PT),
    tab_says(F, /).

%       Unless the shell reports it (OSC 7), nothing tells us it changed
%       directory: we look after it was given a line.

test(a_shell_tab_follows_cd,
     [ condition(process_groups)
     ]) :-
    shell_tab(/, F, _W, PT),
    tab_says(F, /),
    send(PT, send, 'cd /tmp\n'),
    tab_says_dir(F, '/tmp').

%       A directory is shortened at its start: where it ends is where
%       the shell is.

test(a_long_directory_is_shown_shortened_at_its_start,
     [ condition(process_groups),
       setup(long_directory(Dir)),
       cleanup(delete_directory(Dir)),
       Shown == true
     ]) :-
    shell_tab(Dir, _F, W, PT),
    tab_label_says_dir(W, Dir),
    get(W, container, tab_frame, Tab),
    wait_until(( get(Tab, shown_label, S), S \== @nil )),
    get(Tab, shown_label, ShownObj),
    get(ShownObj, value, ShownText),
    (   sub_atom(ShownText, 0, 1, _, '\u2026'),
        sub_atom(ShownText, _, _, 0, '_tab')
    ->  Shown = true
    ;   Shown = ShownText
    ),
    send(PT, send, 'exit\n').

long_directory(Dir) :-
    tmp_file(epilog, Tmp),
    atom_concat(Tmp, '_a_directory_with_a_name_too_long_for_a_tab', Dir),
    make_directory(Dir).

tab_label_says_dir(W, Dir) :-
    get(W, container, tab_frame, Tab),
    wait_until(( get(Tab, label, Label), same_file(Label, Dir) )).

test(a_program_labels_its_tab_while_it_runs,
     [ condition(process_names)
     ]) :-
    shell_tab(/, F, W, PT),
    send(PT, send, 'sleep 30\n'),
    tab_says(F, sleep),
    tab_icon(W, @epilog_process_icon),
    send(PT, send, '\x3\'),
    tab_says(F, /).

test(the_title_of_a_program_goes_with_it,
     [ condition(process_groups)
     ]) :-
    shell_tab(/, F, _W, PT),
    send(PT, send, 'sh -c \'printf "\\033]0;claude\\007"; sleep 30\'\n'),
    tab_says(F, claude),
    send(PT, send, '\x3\'),
    tab_says(F, /).

test(a_title_the_shell_asks_for_is_not_shown,
     [ condition(process_groups),
       Tabs == [(/)-1]
     ]) :-
    shell_tab(/, F, W, PT),
    send(PT, send, 'printf "\\033]0;mine\\007"\n'),
    wait_until(get(W, window_label, mine)),
    tabs(F, Tabs).

test(a_terminal_tells_the_program_it_runs,
     [ condition(process_names),
       cleanup(send(PT, send, '\x3\')),
       Command == sleep
     ]) :-
    epilog([profile(shell), object(F)]),
    get(F, current_pane, W),
    get(W, terminal, PT),
    wait_until(get(PT, foreground_process, _)),
    get(PT, foreground_process, Shell),
    send(PT, send, 'sleep 30\n'),
    %  The shell puts the child in the foreground before it runs sleep:
    %  until the exec its command is still the shell's.
    wait_until(( get(PT, foreground_process, Group), Group \== Shell,
                 get(PT, foreground_command, sleep) )),
    get(PT, foreground_command, Command).

:- end_tests(epilog_label).


                 /*******************************
                 *            FOCUS             *
                 *******************************/

/* Who is told that a terminal has the keyboard.

A terminal in a window of the IDE tells the frame, which brings its tab
to the front; a terminal that is in none only notes that it is the one
being worked in.  A terminal is in none more often than it looks:
`epilog_window ->initialise' gives every window a plain frame of its own
by naming it, and the window keeps that frame until it is put in a tab
and again after it is taken back out.  Telling *that* frame anything
about terminals is an error -- see `prolog_terminal ->event'.
*/

:- begin_tests(epilog_focus).

test(focus_in_a_window_of_the_ide_makes_the_terminal_current) :-
    epilog(F, W),
    send(W, split, horizontally),
    get(F, current_pane, New),
    New \== W,
    get(W, terminal, PT),
    pce_catch_error(no_behaviour, send(W, input_focus, @on)),
    get(F, current_terminal, PT).

test(focus_on_a_terminal_in_no_window_of_the_ide_is_silent) :-
    new(W, epilog_window),
    get(W, terminal, PT),
    pce_catch_error(no_behaviour, send(W, input_focus, @on)),
    current_epilog(PT).

:- end_tests(epilog_focus).
