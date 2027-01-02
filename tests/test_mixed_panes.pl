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


:- module(test_mixed_panes, [test_mixed_panes/0]).
:- encoding(utf8).

/** <module> A terminal and an editor in one window

This is what library(pane_frame) exists for: an Epilog terminal and a
PceEmacs editor as panes of the same window, with the menu bar following
whichever of them the user is working in.

The frames are never opened; a terminal connects to a Prolog thread when
it is created and none of this needs one.

Run with:

    swipl -g test_mixed_panes -t halt \
          packages/xpce/tests/test_mixed_panes.pl
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

%   Opening PceEmacs and the IDE windows writes the bookmarks, window
%   arrangements and geometry to the user's xpce configuration.  Use a
%   configuration of our own.

:- use_module(xpce_test_sandbox).
:- initialization(sandbox_app_config(_), now).

:- use_module(library(pce)).
:- initialization(remove_sandbox_at_exit, now).
:- use_module(library(plunit)).
:- use_module(close_frame_util).
:- use_module(library(epilog)).
:- use_module(library(swi_ide)).
:- use_module(library(pane_frame), [open_pane_frame/3]).
:- use_module(library(pane_layouts),
              [remember_arrangement/1, forget_arrangements/0]).
:- use_module(library(emacs/emacs)).
:- use_module(library(emacs/bookmarks), []).
:- use_module(library(emacs/buffer_menu), []).
:- use_module(library(pce_util), [member_chain/2]).
:- use_module(library(lists), [member/2, subtract/3, length/2,
                               memberchk/2]).
:- use_module(library(filesex), [directory_file_path/3]).

test_mixed_panes :-
    run_tests([ mixed_panes,
                mixed_panes_term,
                mixed_panes_unsaved,
                mixed_panes_emacs_tools
              ]).

%       PceEmacs must not take the address of the PceEmacs of whoever
%       runs the tests, nor leave one behind.

emacs :-
    (   object(@emacs)
    ->  true
    ;   set_prolog_flag(emacs_server, false),
        start_emacs
    ).

no_frames :-
    get(@prolog_ide, members, Members),
    forall(( member_chain(F, Members),
             send(F, instance_of, pane_frame)
           ),
           send(F, destroy)).

%!  classes(+Frame, -Classes) is det.

classes(F, Classes) :-
    get(F, panes, Chain),
    findall(C, (member_chain(P, Chain), get(P, class_name, C)), Classes).

%!  menus(+Frame, -Names) is det.
%
%   The menus on the bar, in the order they are drawn.

menus(F, Names) :-
    get(F, menu_bar, MB),
    get(MB, buttons, Chain),
    findall(N, (member_chain(B, Chain), get(B, name, N)), Names).

%!  editor(+Frame, -View) is det.
%!  terminal(+Frame, -Window) is det.

%       PceEmacs is one pane holding a tab per source, so the views are
%       windows *of* a pane rather than panes -- see `emacs_pane'.
%       windows/2 is every window the user works in, whichever it is.

windows(F, Windows) :-
    get(F, panes, Chain),
    findall(W, ( member_chain(P, Chain), pane_window(P, W) ), Windows).

pane_window(P, W) :-
    (   send(P, instance_of, emacs_pane)
    ->  get(P, members, Chain),
        member_chain(W, Chain)
    ;   W = P
    ).

editor(F, V) :-
    windows(F, Windows),
    member(V, Windows), send(V, instance_of, emacs_view), !.

editor_pane(F, EP) :-
    get(F, panes, Chain), member_chain(EP, Chain), send(EP, instance_of, emacs_pane), !.

terminal(F, W) :-
    get(F, panes, Chain), member_chain(W, Chain), send(W, instance_of, epilog_window), !.


%       The warning the search used to give -- <-text_buffer sent to a
%       terminal -- costs nothing but noise, so no outcome betrays it.  A
%       pane that says when it is asked does.

:- dynamic asked/1.

%!  source_of_our_own(-File) is det.
%
%   A Prolog file of its own to open, with a body indented by four, so
%   that PceEmacs works the layout out and says so.

:- dynamic
    source_count/1.

source_of_our_own(File) :-
    (   retract(source_count(N0))
    ->  N is N0+1
    ;   N = 1
    ),
    assertz(source_count(N)),
    current_prolog_flag(tmp_dir, Tmp),
    format(atom(Base), 'test_mixed_source_~d.pl', [N]),
    directory_file_path(Tmp, Base, File),
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, 'answer(X) :-~n    X = 42.~n', []),
        close(Out)).

%!  with_placement(+Placement, :Goal) is semidet.
%
%   Run Goal with the IDE set to open new things in Placement.

:- meta_predicate with_placement(+, 0).

with_placement(Placement, Goal) :-
    get(@pce, convert, prolog_ide, class, Class),
    get(Class, class_variable, tool_placement, Var),
    get(Var, value, Old),
    setup_call_cleanup(
        send(Class, class_variable_value, tool_placement, Placement),
        Goal,
        send(Class, class_variable_value, tool_placement, Old)).

:- pce_begin_class(nosy_pane, window,
                   "A pane that records being asked for a buffer").

text_buffer(P, TB:text_buffer) :<-
    "I have none, but I remember the question"::
    assertz(test_mixed_panes:asked(P)),
    fail,
    TB = @nil.                          % never reached; types the method

:- pce_end_class(nosy_pane).


:- begin_tests(mixed_panes).
test(an_epilog_window_takes_an_editor, Classes == [epilog_window, emacs_pane]) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    classes(F, Classes).

test(a_pcemacs_window_takes_a_terminal, Classes == [emacs_pane, epilog_window]) :-
    emacs,
    new(B, emacs_buffer(@nil, '*mixed-1*')),
    get(@emacs, frame, B, F),
    send(@prolog_ide, new_terminal, F),
    classes(F, Classes).

%       Control-X 1 in an editor closes what is beside it: the other
%       view of its source in the tab of the editor and the terminal
%       beside the editor in the tab of the window.

test(only_pane_from_a_split_editor, [Classes, Views] == [[emacs_pane], 1]) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F, @on),
    editor(F, V),
    send(V?editor?mode, split_view, horizontally),
    send(V, only_pane),
    classes(F, Classes),
    editor_pane(F, EP),
    get(EP?members, size, Views).

%       In swipl-win, closing the terminal would end Prolog, as the editor
%       left does not keep it alive.  Control-X 1 moves it to a tab of its
%       own instead.

test(only_pane_keeps_the_last_terminal,
     [Alive, Tabs] == [true, [[emacs_pane], [epilog_window]]]) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F, @on),
    terminal(F, T),
    editor(F, V),
    setup_call_cleanup(
        send(@prolog_ide, exit_when_idle, @on),
        send(V, only_pane),
        send(@prolog_ide, exit_when_idle, @off)),
    (   object(T) -> Alive = true ; Alive = false ),
    get(F?tabs, tabs, Chain),
    findall(Classes,
            ( member_chain(Tab, Chain),
              get(Tab, windows, Ws),
              findall(C, (member_chain(W, Ws), get(W, class_name, C)),
                      Classes)
            ), Tabs).

%       Both panes are dragged by a grip of their own.  A grip shows
%       itself only on a window its frame calls a pane (see `split_handle
%       ->update_displayed'), so it is the editor that shows one and the
%       views inside it that hide theirs.

test(both_panes_show_the_grip_they_are_dragged_by,
     true(Shown == [@on, @on])) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    send(F, resize),
    editor_pane(F, EP),
    terminal(F, T),
    findall(Displayed,
            ( member(W, [EP, T]),
              grip(W, Handle),
              send(Handle, compute),
              get(Handle, displayed, Displayed)
            ),
            Shown).

%       A pane that holds windows keeps its grip on the window in its
%       corner, so it is asked for it rather than searched for one.

grip(W, Handle) :-
    (   send(W, has_get_method, grip),
        get(W, grip, Handle),
        Handle \== @nil
    ->  true
    ;   get(W, fixed_graphicals, Graphicals),
        get(Graphicals, find,
            message(@arg1, instance_of, split_handle), Handle)
    ).

%       A source the user asks to see -- edit/1 -- goes in the window
%       they are in, even when that window holds no editor: a console can
%       take a tab or a split like any other.  It used to want a window
%       with an editor in it and made one of its own when there was none.

test(a_source_opens_in_the_console_the_user_is_in,
     Classes == [epilog_window, emacs_pane]) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(F, open),
    source_of_our_own(File),
    with_placement(tab, send(@emacs, goto_source_location,
                             source_location(File, 1))),
    classes(F, Classes).

test(and_beside_the_terminal_when_that_is_the_setting,
     true(Tabs-Panes == 1-2)) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(F, open),
    source_of_our_own(File),
    with_placement(split, send(@emacs, goto_source_location,
                               source_location(File, 1))),
    get(F?tabs?tabs, size, Tabs),
    classes(F, Cs),
    length(Cs, Panes).

%       A source asked for from a window holding only a tool -- edit/1
%       typed while the navigator is all there is -- goes where the
%       arrangements say an editor goes, here a window of its own.  The
%       window it was asked from keeps the navigator as its current pane,
%       and that used to be taken for the view to go to the line in:
%       "No implementation for: <-editor".

test(a_source_arranged_elsewhere_is_found_where_it_went,
     true(Kinds-TB == [prolog_navigator]-B)) :-
    no_frames,
    emacs,
    new(F, pane_frame(@prolog_ide, 'Navigator', new(_, prolog_navigator))),
    send(F, open),
    source_of_our_own(File),
    setup_call_cleanup(
        remember_arrangement(pane_frame([], [tab([], editor)])),
        with_placement(as_arranged,
                       send(@emacs, goto_source_location,
                            source_location(File, 1))),
        forget_arrangements),
    findall(K, ( member_chain(P, F?panes), pane_kind(P, K) ), Kinds),
    new(B, emacs_buffer(File)),
    get(B?editors, head, E),
    get(E, text_buffer, TB).

%       The layout PceEmacs works out from the file is a remark: it goes
%       on the status bar of the window when there is one to say it on,
%       and is dropped when there is not -- a view is made before the
%       window it goes in.  As `inform' it was a message box that had to
%       be clicked away before the file appeared, and this test hung.

test(what_it_makes_of_the_layout_does_not_stop_for_an_answer,
     true(Indentation-Tabs == 4-(@off))) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(F, open),
    source_of_our_own(File),
    with_placement(tab, send(@emacs, goto_source_location,
                             source_location(File, 1))),
    editor(F, View),
    get(View, mode, Mode),
    get(Mode, body_indentation, Indentation),
    get(View?editor, indent_tabs, Tabs).

%       Where the user asked from is remembered, so that `Back' returns
%       to it.  Where they were is an editor, and the pane they are in
%       need not be one: a terminal has no editor to remember a place in,
%       nor has a tool of the IDE, and asking one for it lost the place
%       -- and said so.  ->open_file works from the same view.
%
%       The one place remembered is the caret the user left: arriving at
%       the head of a file is not worth remembering -- see `emacs_mode
%       ->history_not_interesting'.

test(where_a_source_was_asked_for_from_is_remembered,
     true(Places == 1)) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(F, open),
    source_with_room(Asking),
    with_placement(tab, send(@emacs, goto_source_location,
                             source_location(Asking, 1))),
    editor(F, View),
    get(View, editor, Editor),           % away from the place arriving
    get(Editor, scan, 0, line, 60, start, Caret),  % there remembered
    send(Editor, caret, Caret),
    terminal(F, T),
    send(F, current_pane, T),            % the pane the user is in is not
    source_of_our_own(Asked),            % the one that holds the source
    with_placement(tab, send(@emacs, goto_source_location,
                             source_location(Asked, 1))),
    history_places(Asking, Places).

%!  source_with_room(-File) is det.
%
%   A source long enough to move the caret away in: a place close to the
%   last one remembered is not worth remembering again.

source_with_room(File) :-
    source_of_our_own(File),
    setup_call_cleanup(
        open(File, write, Out),
        forall(between(1, 60, I),
               format(Out, 'answer(~d, X) :-~n    X = ~d.~n~n', [I, I])),
        close(Out)).

%!  history_places(+File, -Count) is det.
%
%   How many places PceEmacs remembers in File.

history_places(File, Count) :-
    get(@emacs?history, backward_list, Chain),
    findall(HE,
            ( member_chain(HE, Chain),
              get(HE, get_hyper, fragment, text_buffer, TB),
              get(TB, file, PceFile),
              PceFile \== @nil,
              get(PceFile, name, File)
            ),
            Ours),
    length(Ours, Count).

%       The two history buttons are the editor's chrome, and they go at
%       the right of the row the menus are in -- two buttons are not
%       worth a strip of their own.  See `pane_menu_dialog ->place_bars',
%       which is what puts the menus at the left and the buttons at the
%       right, and `emacs_view ->fill_tool_bar', which puts them there.

test(the_history_buttons_go_at_the_right_of_the_menus,
     true(SameRow-AtRight == true-true)) :-
    emacs,
    mixed_window(F),
    get(F, menu_dialog, MD),
    get(MD, menu_bar, @on, MB),
    get(MD, tool_bar, @on, TB),
    get(TB?graphicals, size, Buttons),
    Buttons > 0,
    get(MB, area, area(_, MenusY, _, _)),
    get(TB, area, area(ButtonsX, ButtonsY, ButtonsW, _)),
    (   MenusY =:= ButtonsY
    ->  SameRow = true
    ;   SameRow = MenusY-ButtonsY
    ),
    get(MD, width, Width),
    (   ButtonsX+ButtonsW =:= Width
    ->  AtRight = true
    ;   AtRight = ButtonsX+ButtonsW-Width
    ).

%       They belong to the pane in view: a window showing a terminal has
%       no history to walk.  The bar is emptied and filled again with the
%       menus, so they come and go with the editor rather than sitting
%       there once put.

test(and_go_away_when_a_terminal_comes_into_view, Shown == [@on, @off, @on]) :-
    emacs,
    mixed_window(F),
    get(F, menu_dialog, MD),
    get(MD, tool_bar, @on, TB),
    get(TB, displayed, WithEditor),
    editor(F, V),
    terminal(F, T),
    send(F, current_pane, T),
    get(TB, displayed, WithTerminal),
    send(F, current_pane, V),
    get(TB, displayed, Again),
    Shown = [WithEditor, WithTerminal, Again].

test(and_the_strip_gives_the_room_back, true(Grown-Back == true-true)) :-
    emacs,
    mixed_window(F),
    get(F, menu_dialog, MD),
    get(MD, menu_bar, @on, MB),
    get(MB, height, Menus),
    get(MD, height, WithButtons),
    (   WithButtons > Menus
    ->  Grown = true
    ;   Grown = WithButtons-Menus
    ),
    terminal(F, T),
    send(F, current_pane, T),
    get(MD, height, Without),
    (   Without =:= Menus
    ->  Back = true
    ;   Back = Without-Menus
    ).

%       The bar of a window says what the pane in view has to say.  The
%       line the caret is on is the editor's, so it goes when another pane
%       comes into view and is said again when the editor comes back --
%       `emacs_view ->pane_exposed' asks the mode.

test(the_line_the_caret_is_on_goes_with_the_editor,
     true(OnTerminal-Back == ''-'Line: 5')) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(F, open),
    source_with_room(File),
    with_placement(split, send(@emacs, goto_source_location,
                               source_location(File, 5))),
    get(F, current_pane, View),
    terminal(F, T),
    send(F, current_pane, T),
    bar_line(F, OnTerminal),
    send(F, current_pane, View),
    bar_line(F, Back).

%!  bar_line(+Frame, -Line) is det.
%
%   What the bar of Frame says about the line the caret is on.

bar_line(F, Line) :-
    (   get(F, status_dialog, SD)
    ->  get(SD, member, line, Text),
        get(Text?string, value, Line)
    ;   Line = ''
    ).

%       What the editor has to say goes on the bar too.  A report climbs
%       from the window that made it to the frame, and the editor is a
%       window *of* a pane rather than a pane: PceEmacs holds its sources
%       in tabs of one pane, so `emacs_pane' lies on the way up.  See
%       `pane_in_view' in library(pane_frame).

test(what_the_editor_reports_reaches_the_bar, true(Said == 'Hello there')) :-
    emacs,
    mixed_window(F),
    get(F, current_pane, View),
    send(View?editor, report, status, 'Hello there'),
    bar_report(F, Said).

%       Feedback while the user is typing: an incremental search says
%       what it is looking for and whether it found it, from C.

test(an_incremental_search_says_what_it_is_looking_for,
     true(Started-Typing-Failing ==
          'ISearch forward (type to search)'-
          'Isearch forward an'-
          'Failing ISearch: anz')) :-
    emacs,
    mixed_window(F),
    get(F, current_pane, View),
    get(View, editor, E),
    send(E?text_buffer, insert, 0, 'an answer\n'),
    send(E, caret, 0),                  % search forward from the start
    send(E, isearch_forward),
    bar_report(F, Started),
    send(E, typed, 0'a),
    send(E, typed, 0'n),
    bar_report(F, Typing),
    send(E, typed, 0'z),
    bar_report(F, Failing).

%       Only the pane in view has the bar: a source in another tab of the
%       editor keeps what it has to say to itself.

test(a_source_in_another_tab_does_not_write_on_the_bar,
     true(Said == 'From the front')) :-
    emacs,
    mixed_window(F),
    get(F, current_pane, Front),
    new(B, emacs_buffer(@nil, '*mixed-report*')),
    get(B, open, tab, Behind),
    send(F, current_pane, Front),
    send(Front?editor, report, status, 'From the front'),
    send(Behind?editor, report, status, 'From behind'),
    bar_report(F, Said).

%       A pane says again what it said last when it comes back into view,
%       but a click in the pane in view sets the keyboard focus without
%       changing the pane, and must not repeat an old warning.

test(a_click_does_not_repeat_a_warning, true(Said == '')) :-
    emacs,
    mixed_window(F),
    get(F, current_pane, View),
    send(F, keyboard_focus, View),      % the user works in View
    send(View?editor, report, warning, 'An old warning'),
    get(F, status_dialog, SD),
    send(SD, clear),                    % as when it times out
    send(F, keyboard_focus, View),      % what a click does
    bar_report(F, Said).

%!  bar_report(+Frame, -Message) is det.
%
%   What the bar of Frame was last told to say.  For a markup, this is
%   the text without the markup.

bar_report(F, Message) :-
    (   get(F, status_dialog, SD),
        get(SD, member, reporter, Label),
        get(Label, selection, Selection),
        Selection \== @nil
    ->  (   send(Selection, instance_of, markup)
        ->  get(Selection?text, value, Message)
        ;   send(Selection, instance_of, char_array)
        ->  get(Selection, value, Message)
        ;   Message = Selection
        )
    ;   Message = ''
    ).

test(the_mode_menus_come_and_go_with_the_editor) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    menus(F, WithTerminal),
    send(@prolog_ide, new_editor, F),
    menus(F, WithEditor),
    subtract(WithEditor, WithTerminal, Added),
    Added \== [],                        % the mode brought menus of its own
    terminal(F, T),
    send(F, current_pane, T),
    menus(F, Back),
    Back == WithTerminal.                % and took them away again

%       What the window offers, the mode does not offer again: editing
%       breakpoints and exceptions and viewing the threads and the debug
%       messages are on the Tools menu of every window of the IDE, and an
%       editor is a pane of one.

test(the_mode_leaves_the_ide_tools_to_the_window,
     [ forall(member(Item, [edit_breakpoints, edit_exceptions,
                            view_threads, view_debug_messages])),
       fail
     ]) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    get(F, menu_bar, MB),
    get(MB, member, prolog, Popup),
    get(Popup, member, Item, _).

test(and_the_window_offers_two_of_them_on_its_debug_menu) :-
    epilog_frame(@default, @default, @default, @off, @default, F),
    get(F, menu_bar, MB),
    get(MB, member, debug, Debug),
    get(Debug, member, edit_breakpoints, _),
    get(Debug, member, edit_exceptions, _).

test(a_terminal_carries_its_own_menus_into_a_pcemacs_window) :-
    emacs,
    new(B, emacs_buffer(@nil, '*mixed-2*')),
    get(@emacs, frame, B, F),
    send(@prolog_ide, new_terminal, F),
    terminal(F, T),
    send(F, current_pane, T),
    get(F, menu_bar, MB),
    get(MB, member, debug, Debug),
    get(Debug, member, trace_mode, _).  % the terminal's part of Debug

test(both_kinds_of_pane_side_by_side_in_one_tab, true(N == 2)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F, @on),  % split, rather than a tab of its own
    editor_pane(F, EP),
    get(EP, container, tab_frame, Tab),
    get(Tab?windows, size, N).

test(the_menu_bar_follows_the_focus_inside_one_tab) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F, @on),
    editor(F, V),
    terminal(F, T),
    send(F, keyboard_focus, V),
    menus(F, WithEditor),
    send(F, keyboard_focus, T),
    menus(F, WithTerminal),
    WithEditor \== WithTerminal.

%       The title is made out of the label of the tab in view and a
%       format.  The pane the user is working in may say what that format
%       is, so an editor still names its window PceEmacs's wherever it
%       sits, and a terminal leaves the name to the application.

test(an_editor_names_the_window_it_is_in, true(Label == Expected)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    get(F, tab_label, TabLabel),
    get(string('PceEmacs -- %s', TabLabel), value, Expected),
    get(F, label, Label).

test(and_a_terminal_leaves_it_to_the_application, true(Label == Expected)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    terminal(F, T),
    send(F, current_pane, T),
    get(F, tab_label, TabLabel),
    get(string('SWI-Prolog -- %s', TabLabel), value, Expected),
    get(F, label, Label).

%       The bar is assembled from two sides -- the application first,
%       then the pane in view -- so where a menu lands is the bar's
%       business rather than the order the two halves happen to append
%       in.  `pane_menu_bar <-menu_order' names it; Help is last on
%       either bar.  Asserted outright: the whole point is the order.

test(the_menus_of_an_editor_come_out_in_the_order_the_bar_names,
     Names == [file, settings, tools, debug, 'GUI',
               edit, browse, compile, prolog, help]) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    menus(F, Names).

test(and_so_do_the_menus_of_a_terminal,
     Names == [file, settings, tools, solutions, debug, 'GUI', help]) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    terminal(F, T),
    send(F, current_pane, T),
    menus(F, Names).

%       <-buttons is what XPCE draws; <-members is what the native menu
%       bar of MacOS walks and what ->key steps through.  Comparing them
%       is the only way to see from here that the native bar agrees.

test(the_bar_walks_the_menus_in_the_order_it_draws_them,
     true(Members == Buttons)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    menus(F, Buttons),
    get(F, menu_bar, MB),
    findall(N, (member_chain(P, MB?members), get(P, name, N)), Members).

%       The point of one application for the whole IDE: dropping a
%       terminal onto an editor and dropping an editor onto a terminal
%       must leave the same window.

test(the_two_ways_round_give_the_same_menus,
     true(FromTerminal == FromEditor)) :-
    emacs,
    %  a window that started as a terminal and gained an editor
    epilog_frame(@default, @default, @default, @off, @default, F1),
    send(@prolog_ide, new_editor, F1),
    %  and one that started as an editor and gained a terminal
    new(B, emacs_buffer(@nil, '*symmetry*')),
    get(@emacs, frame, B, F2),
    send(@prolog_ide, new_terminal, F2),
    %  compared with the terminal current in both
    terminal(F1, T1), send(F1, current_pane, T1), menus(F1, FromTerminal),
    terminal(F2, T2), send(F2, current_pane, T2), menus(F2, FromEditor).

%       Both editors are made the same way, so that the mode menus they
%       bring are the same and any difference left is the window's.

test(and_the_same_menus_with_the_editor_current,
     true(FromTerminal == FromEditor)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F1),
    send(@prolog_ide, new_editor, F1),
    get(F1, current_pane, V1),
    new(B, emacs_buffer(@nil, '*symmetry-2*')),
    get(@emacs, frame, B, F2),
    send(@prolog_ide, new_editor, F2),
    get(F2, current_pane, V2),
    send(F1, current_pane, V1), menus(F1, FromTerminal),
    send(F2, current_pane, V2), menus(F2, FromEditor).

test(a_window_that_started_as_a_terminal_grows_a_bar_for_its_editor,
     true(Bar == yes)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    \+ get(F, status_dialog, _),        % a window of terminals has none
    send(@prolog_ide, new_editor, F),
    send(F, show_line_number, 3),       % what an editor does as you type
    (   get(F, status_dialog, _) ->  Bar = yes ;  Bar = no ).

%       Every window of the IDE belongs to @prolog_ide, so being a member
%       no longer says a window is one PceEmacs can put a buffer in.
%       Holding an editor does.

test(a_buffer_is_not_shown_in_a_window_of_terminals, true(Landed == own)) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, FT),
    new(B, emacs_buffer(@nil, '*not-here*')),
    get(B, open, tab, V),
    get(V, frame, F),
    (   F == FT ->  Landed = terminal_window ;  Landed = own ).

test(and_a_window_of_terminals_is_not_the_current_frame, [fail]) :-
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, FT),
    get(@emacs, current_frame, FT).

%       Opening a buffer in a window that holds a terminal as well as an
%       editor.  Each of the three routes has to pick the editor out of
%       the panes rather than take the first one it finds.

test(a_buffer_opens_in_a_window_that_also_holds_a_terminal,
     true(Landed == same_window)) :-
    emacs,
    mixed_window(F),
    new(B, emacs_buffer(@nil, '*mixed-open*')),
    get(B, open, tab, V),
    get(V, frame, In),
    (   In == F ->  Landed = same_window ;  Landed = elsewhere ).

%       The point of the editor holding its own tabs: a second source
%       takes one of those, so the window keeps its one layout and the
%       terminal beside the editor stays on the screen.

test(a_second_source_takes_a_tab_of_the_editor,
     true(Layouts-Panes-Sources == 1-2-2)) :-
    emacs,
    mixed_window(F),
    new(B, emacs_buffer(@nil, '*mixed-tab*')),
    send(@emacs, show_buffer, F, B, as_arranged),
    get(F?tabs?tabs, size, Layouts),
    classes(F, Classes),
    length(Classes, Panes),
    editor_pane(F, EP),
    get(EP?tabs, size, Sources).

test(and_asking_twice_goes_back_to_the_view_it_made, true(Views == 1)) :-
    emacs,
    mixed_window(F),
    new(B, emacs_buffer(@nil, '*mixed-twice*')),
    get(B, open, tab, V),
    get(B, open, tab, V),                % the same view, in the same frame
    get(V, frame, F),
    windows(F, Panes),
    aggregate_all(count,
                  ( member(P, Panes),
                    send(P, instance_of, emacs_view),
                    get(P, text_buffer, TB),
                    TB == B
                  ),
                  Views).

test(and_here_uses_the_editor_even_from_the_terminal, true(TB == B)) :-
    emacs,
    mixed_window(F),
    terminal(F, T),
    send(F, current_pane, T),           % the terminal has the focus
    new(B, emacs_buffer(@nil, '*mixed-here*')),
    send(@emacs, show_buffer, F, B, here),
    editor(F, V),
    get(V, text_buffer, TB).

test(only_editors_are_asked_which_buffer_they_hold, true(Asked == [])) :-
    emacs,
    mixed_window(F),
    send(F, append_pane, new(nosy_pane), nosy, @off),
    retractall(test_mixed_panes:asked(_)),
    new(B, emacs_buffer(@nil, '*mixed-nosy*')),
    send(@emacs, show_buffer, F, B, tab),
    findall(P, test_mixed_panes:asked(P), Asked).

%       Dropping a pane onto another gives it the focus: that is where
%       the mouse is.  The pane it came from has to lose it in the same
%       breath.  ->input_focus is edge-triggered, so a pane left switched
%       on can never be switched on again -- what the user sees is that
%       clicking either pane does nothing and only leaving the application
%       and coming back repairs it.  That symptom is a ws_enable_text_input
%       that is never re-issued and cannot be seen from here; that exactly
%       one pane holds the focus is the invariant behind it.

test(a_dropped_pane_takes_the_focus, true(Focused == [V])) :-
    emacs,
    tabbed_window_pair(F, _T, V),
    editor_pane(F, EP),                 % the editor is the pane; V is the
    send(F, input_focus, @on),          % view in it that gets the focus
    drop_onto(F, EP),
    focused(F, Focused).

test(and_the_focus_follows_a_click_afterwards, true(Focused == [T])) :-
    emacs,
    tabbed_window_pair(F, T, _V),
    editor_pane(F, EP),
    send(F, input_focus, @on),
    drop_onto(F, EP),
    ignore(send(T, post_event, event(ms_left_down, T, 20, 20))),
    ignore(send(T, post_event, event(ms_left_up, T, 20, 20))),
    focused(F, Focused).

%       edit/1 in a window where an editor sits beside a terminal.  The
%       buffer opens in a tab of its own, and that tab has to stay in
%       front: the terminal is told it has the keyboard as its own tab
%       goes away, and used to answer by pulling it back.

test(edit_opens_a_tab_and_it_stays_in_front, true(Pane == view)) :-
    emacs,
    mixed_window(F),
    terminal(F, T),
    send(F, current_pane, T),
    new(B, emacs_buffer(@nil, '*edit*')),
    send(@emacs, show_buffer, F, B, tab),
    get(F, current_pane, Current),
    (   send(Current, instance_of, emacs_view)
    ->  Pane = view
    ;   Pane = terminal
    ).

test(and_the_editor_it_opens_is_the_one_it_asked_for, true(TB == B)) :-
    emacs,
    mixed_window(F),
    terminal(F, T),
    send(F, current_pane, T),
    new(B, emacs_buffer(@nil, '*edit2*')),
    send(@emacs, show_buffer, F, B, tab),
    get(F, current_pane, View),
    get(View, text_buffer, TB).

%!  tabbed_window_pair(-Frame, -Terminal, -View) is det.
%
%   A window with a terminal and an editor in tabs of their own, the
%   terminal current.  This is `swipl-win' plus edit/1.

tabbed_window_pair(F, T, V) :-
    no_frames,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(F, open),
    new(B, emacs_buffer(@nil, '*dropped*')),
    send(@emacs, show_buffer, F, B, tab),
    editor(F, V),
    terminal(F, T),
    send(F, current_pane, T).

%!  drop_onto(+Frame, +Window) is det.
%
%   Drag Window onto the bottom half of the pane that is current.

drop_onto(F, Window) :-
    get(F, current_pane, Target),
    get(Target, container, tab_frame, Tab),
    get(Target, size, size(W, H)),
    X is W//2,
    Y is H-10,
    send(Tab, drop, Window, point(X, Y)).

%!  focused(+Frame, -Panes) is det.
%
%   The panes of Frame that hold the keyboard focus.  Exactly one should.

focused(F, Panes) :-
    windows(F, All),
    findall(P,
            ( member(P, All),
              get(P, input_focus, @on)
            ),
            Panes).

%!  mixed_window(-Frame) is det.
%
%   A window with a terminal and an editor below it.

mixed_window(F) :-
    no_frames,                          % it is the window PceEmacs finds
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F, @on),
    send(F, open).

%       When Epilog runs as the main program, Prolog halts once no window
%       keeps the application alive.  Closing the tab with the last
%       terminal does that even if another tab holds an editor, so the
%       IDE says so and the tab asks first.

ends(F, Panes, IdleExit) :-
    setup_call_cleanup(
        send(@prolog_ide, exit_when_idle, IdleExit),
        send(@prolog_ide, closing_ends_application, F, chain(Panes)),
        send(@prolog_ide, exit_when_idle, @off)).

terminal_and_editor(F, T, EP) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @off, @default, F),
    send(@prolog_ide, new_editor, F),
    terminal(F, T),
    editor_pane(F, EP).

test(closing_the_last_terminal_ends_prolog) :-
    terminal_and_editor(F, T, _),
    ends(F, T, @on).
test(only_if_prolog_halts_when_idle, fail) :-
    terminal_and_editor(F, T, _),
    ends(F, T, @off).
test(closing_an_editor_does_not, fail) :-
    terminal_and_editor(F, _, EP),
    ends(F, EP, @on).
test(nor_does_closing_one_of_two_terminals, fail) :-
    terminal_and_editor(F, T, _),
    send(@prolog_ide, new_terminal, F),
    ends(F, T, @on).
test(nor_with_a_terminal_in_another_window, fail) :-
    terminal_and_editor(F, T, _),
    epilog_frame(@default, @default, @default, @off, @default, F2),
    send(F2, open),
    ends(F, T, @on).

%       Dragging the only pane of the main console to another window
%       empties the console window while the terminal is in no window.
%       This used to be taken for closing the console: Prolog halted or,
%       if a third window kept it alive, asked what to do with the open
%       windows.  As halt/0 ends the tests with status 0, i.e., as if they
%       passed, the tests have such a third window.

test(moving_the_console_to_a_split, [Classes, Main, Old, Asked] ==
                                    [[picture,epilog_window], @on,
                                     false, false]) :-
    console_and_tool(F, T, F2),
    drop_onto(F2, T),
    moved_console(F, F2, Classes, Main, Old, Asked).
test(moving_the_console_to_a_tab, [Classes, Main, Old, Asked] ==
                                  [[picture,epilog_window], @on,
                                   false, false]) :-
    console_and_tool(F, T, F2),
    send(F2?tabs, drop, T, point(1000, 5)),
    moved_console(F, F2, Classes, Main, Old, Asked).
test(moving_one_of_two_panes, [Classes, Main, To] ==
                              [[picture,epilog_window], @on, @nil]) :-
    console_and_tool(F, T, F2),
    send(@prolog_ide, new_editor, F),
    drop_onto(F2, T),
    get(F, attribute, main, Main),
    get(F, moving_to, To),
    send(F, attribute, main, @off),     % we are not the main program
    classes(F2, Classes).

console_and_tool(F, T, F2) :-
    no_frames,
    emacs,
    epilog_frame(@default, @default, @default, @on, @default, F),
    send(F, open),
    terminal(F, T),
    new(F2, pane_frame(@prolog_ide, tool, new(picture))),
    send(F2, open),
    epilog_frame(@default, @default, @default, @off, @default, F3),
    send(F3, open).

moved_console(F, F2, Classes, Main, Old, Asked) :-
    classes(F2, Classes),
    (   get(F2, attribute, main, Main) -> true ; Main = @off ),
    send(F2, attribute, main, @off),    % we are not the main program
    (   object(F) -> Old = true ; Old = false ),
    (   get(@display?frames, find,
            message(@arg1?members?head, instance_of, confirm_open_frames),
            Dialog)
    ->  Asked = true,
        send(Dialog, destroy)
    ;   Asked = false
    ).

:- end_tests(mixed_panes).


%       If closing the window ends Prolog, the question includes what to do
%       with the editors that are not saved.

:- begin_tests(mixed_panes_unsaved).

test(cancel, [ Questions-Alive-Saved == [Text]-true-false,
       cleanup(forget_changes) ]) :-
    unsaved(F, File),
    when_idle(close_frame(F, cancel, Questions)),
    unsaved_text('Closing this window with 2 tabs ends Prolog.', File, Text),
    alive(F, Alive),
    saved(File, Saved).
test(save, [ Asked-Alive-Saved-Unsaved == 1-false-true-0,
       cleanup(forget_changes) ]) :-
    unsaved(F, File),
    when_idle(close_frame(F, 'Save and quit', Questions)),
    length(Questions, Asked),
    alive(F, Alive),
    saved(File, Saved),
    get(@emacs?unsaved_buffers, size, Unsaved).
test(discard, [ Asked-Alive-Saved-Discards == 1-false-false-[true,false],
       cleanup(forget_changes) ]) :-
    unsaved(F, File),
    when_idle(close_frame(F, 'Quit without saving', Questions)),
    length(Questions, Asked),
    alive(F, Alive),
    saved(File, Saved),
    discards(D1),                       % halt does not ask
    discards(D2),                       % unless it was cancelled
    Discards = [D1,D2].
test(cannot_save, [ Alive-Unsaved == true-1,
       cleanup(forget_changes) ]) :-
    unsaved(F, File),
    get(@emacs?unsaved_buffers, head, B),
    directory_file_path(File, no_dir, Bad),
    send(B, slot, file, file(Bad)),
    when_idle(close_frame(F, 'Save and quit', _)),
    alive(F, Alive),
    get(@emacs?unsaved_buffers, size, Unsaved).
test(not_the_end, [ Questions == ['Close this window with 2 tabs?'],
       cleanup(forget_changes) ]) :-
    unsaved(F, _File),
    close_frame(F, cancel, Questions).
test(tab, [ Questions-Alive == [Text]-true,
       cleanup(forget_changes) ]) :-
    unsaved(F, File, @on),
    get(F, tab, Tab),
    when_idle(close_and_answer(message(Tab, close_tab), cancel, Questions)),
    get(Tab, label, Label),
    format(atom(Question), 'Closing tab "~w" ends Prolog.', [Label]),
    unsaved_text(Question, File, Text),
    alive(F, Alive).

%   unsaved(-Frame, -File) is det.
%
%   Frame has a terminal and an editor with unsaved changes to File.

unsaved(F, File) :-
    unsaved(F, File, @off).

unsaved(F, File, Split) :-
    no_frames,
    emacs,
    forget_changes,
    epilog_frame(@default, @default, @default, @off, @default, F),
    source_of_our_own(File),
    new(B, emacs_buffer(File)),
    send(@prolog_ide, new_editor, F, Split),
    editor(F, V),
    send(V, text_buffer, B),
    send(B, insert, 0, '% changed\n').

%   Without this, halt asks what to do.

forget_changes :-
    send(@emacs?unsaved_buffers, for_all, message(@arg1, modified, @off)).

unsaved_text(Question, File, Text) :-
    file_base_name(File, Base),
    format(atom(Text), '~w\n  \u2022 ~w: Unsaved changes', [Question, Base]).

alive(F, Alive) :-
    (   object(F) -> Alive = true ; Alive = false ).

saved(File, Saved) :-
    read_file_to_string(File, String, []),
    (   sub_string(String, _, _, _, changed)
    ->  Saved = true
    ;   Saved = false
    ).

discards(Discards) :-
    (   send(@emacs, discards_unsaved_buffers)
    ->  Discards = true
    ;   Discards = false
    ).

:- meta_predicate when_idle(0).

when_idle(Goal) :-
    setup_call_cleanup(
        send(@prolog_ide, exit_when_idle, @on),
        Goal,
        send(@prolog_ide, exit_when_idle, @off)).

:- end_tests(mixed_panes_unsaved).

                 /*******************************
                 *          PANE TERM           *
                 *******************************/

/* Writing a window of both kinds down and building it back.  What an
   editor and a terminal have to say about themselves is theirs -- see
   `emacs_view <-pane_term' and `epilog_window <-pane_term' -- so this is
   where the two are checked, beside each other in one window.
*/

:- begin_tests(mixed_panes_term).

%!  mixed(-Frame, -File) is det.
%
%   A window of an editor on a source of our own, over a terminal.

mixed(F, File) :-
    emacs,
    source_of_our_own(File),
    open_pane_frame(pane_frame([],
                               [ tab([], vertical([ 0.6-editor([file(File)]),
                                                    0.4-terminal([]) ]))
                               ]),
                    F, [open(false)]).

%!  same_but_shares(+Term1, +Term2) is semidet.
%
%   The terms are the same but for their shares.  A share is pixels of
%   the room, rounded to three decimals, and laying it out again rounds
%   it to pixels: in a room of less than 1000 pixels, a share may come
%   back 0.001 off.

same_but_shares(T1, T2) :-
    float(T1),
    !,
    float(T2),
    abs(T1-T2) =< 0.0011.
same_but_shares(T1, T2) :-
    compound(T1),
    !,
    compound(T2),
    T1 =.. [Name|Args1],
    T2 =.. [Name|Args2],
    maplist(same_but_shares, Args1, Args2).
same_but_shares(T1, T2) :-
    T1 == T2.

test(an_editor_says_which_source_it_shows) :-
    mixed(F, File),
    editor(F, V),
    get(V, pane_term, Options),
    assertion(memberchk(file(File), Options)),
    assertion(memberchk(mode(prolog), Options)).

test(a_terminal_says_which_profile_it_runs) :-
    mixed(F, _File),
    terminal(F, W),
    get(W, pane_term, Options),
    assertion(memberchk(profile(prolog), Options)).

test(an_editor_is_written_by_what_it_is, Kind == editor) :-
    mixed(F, _File),
    editor(F, V),
    get(V, pane_kind, Kind).

test(a_terminal_is_written_by_what_it_is, Kind == terminal) :-
    mixed(F, _File),
    terminal(F, W),
    get(W, pane_kind, Kind).

%       A window that is not open yet has still been given a size, and
%       the shares are shares of that.  Fitting one lays every pane out
%       at the least it will take, which leaves the tab exactly the room
%       its panes insist on: no arrangement of it is possible, and the
%       term it gives back is not the one it was built from.

test(and_gives_back_the_shares_it_was_asked_for,
     true(same_but_shares(Shares, [0.6, 0.4]))) :-
    mixed(F, _File),
    get(F, pane_term, pane_frame(_, [tab(_, vertical(Tree))])),
    findall(Share, member(Share-_, Tree), Shares).

test(a_window_of_both_kinds_gives_the_same_term_back) :-
    mixed(F, _File),
    get(F, pane_term, Term),
    open_pane_frame(Term, F2, [open(false)]),
    get(F2, pane_term, Again),
    assertion(same_but_shares(Term, Again)).

test(an_editor_with_tabs_of_its_own_gives_the_same_term_back) :-
    mixed(F, _File),
    editor_pane(F, EP),
    new(B, emacs_buffer(@nil, '*second-source*')),
    send(EP, append_view, emacs_view(B)),
    get(F, pane_term, Term),
    open_pane_frame(Term, F2, [open(false)]),
    get(F2, pane_term, Again),
    assertion(same_but_shares(Term, Again)).

test(the_caret_comes_back_where_it_was, Line == 2) :-
    mixed(F, _File),
    editor(F, V),
    send(V, line_number, 2),
    get(F, pane_term, Term),
    open_pane_frame(Term, F2, [open(false)]),
    editor(F2, V2),
    get(V2, caret, Caret),
    get(V2, line_number, Caret, Line).

%       A source that is no longer there is opened as a new file, which is
%       what PceEmacs does for one anywhere else.  The rest of the window
%       comes back around it.

test(a_source_that_has_gone_leaves_the_rest_standing, Classes == [emacs_pane, epilog_window]) :-
    emacs,
    source_of_our_own(File),
    delete_file(File),
    open_pane_frame(pane_frame([],
                               [ tab([], vertical([ 0.5-editor([file(File)]),
                                                    0.5-terminal([]) ]))
                               ]),
                    F, [open(false)]),
    classes(F, Classes).

%       A profile that is no longer defined is reported and the terminal
%       falls back on `prolog', rather than the window losing a pane.

test(a_profile_that_has_gone_falls_back, Profile == prolog) :-
    open_pane_frame(pane_frame([],
                               [ tab([], terminal([profile(no_such_profile)]))
                               ]),
                    F, [open(false)]),
    terminal(F, W),
    get(W, terminal, PT),
    get(PT, profile, Profile).

test(a_source_that_has_gone_is_still_said_to_be_gone) :-
    emacs,
    source_of_our_own(File),
    delete_file(File),
    new(V, emacs_view),
    send(V, pane_term, [file(File)]),
    get(V, pane_term, Options),
    assertion(memberchk(file(File), Options)).

:- end_tests(mixed_panes_term).


                 /*******************************
                 *         EMACS TOOLS          *
                 *******************************/

/* Every window of the IDE belongs to @prolog_ide, the bookmark editor and
   the buffer menu among them.  What they ask of *PceEmacs* -- which
   buffers are open, opening a source -- has to go to @emacs all the same:
   @prolog_ide answers none of it, and asking it warns and takes the wrong
   branch.
*/

:- begin_tests(mixed_panes_emacs_tools).

%!  bookmarks(-Editor) is det.

bookmarks(BM) :-
    emacs,
    new(BM, emacs_bookmark_editor).

%!  hits(+Editor, -Bookmarks) is det.

hits(BM, Marks) :-
    get(BM, tree, Tree),
    get(Tree, root, Root),
    findall(M, node_bookmark(Root, M), Marks).

node_bookmark(Node, M) :-
    get(Node, sons, Sons),
    Sons \== @nil,
    member_chain(Son, Sons),
    (   get(Son, identifier, M),
        send(M, instance_of, emacs_bookmark)
    ;   node_bookmark(Son, M)
    ).

%       A hit in a file that is open is linked to the buffer showing it,
%       and its title comes from that buffer.  With the question put to
%       @prolog_ide the file counted as not open, and the hit came back
%       unlinked, with its title read off the disk.

test(a_hit_in_an_open_file_is_linked_to_its_buffer) :-
    source_of_our_own(File),
    new(_B, emacs_buffer(File)),
    bookmarks(BM),
    send(BM, lsp_add, File,
         #{ start: #{line:1, character:4},
            end:   #{line:1, character:5} }, @nil),
    hits(BM, [Mark|_]),
    assertion(get(Mark, hypered, fragment, _)),
    get(Mark, title, Title),
    assertion(send(Title, sub, 'X = 42')).

test(a_hit_in_a_file_that_is_not_open_is_a_plain_bookmark) :-
    source_of_our_own(File),
    bookmarks(BM),
    send(BM, lsp_add, File,
         #{ start: #{line:1, character:4},
            end:   #{line:1, character:5} }, @nil),
    hits(BM, [Mark|_]),
    assertion(\+ get(Mark, hypered, fragment, _)).

%       The title of a hit may be left to the caller, said outright, or
%       given as @nil for none: the type has to allow all three.

test(a_hit_can_be_given_no_title_at_all, Title == '') :-
    source_of_our_own(File),
    bookmarks(BM),
    send(BM, lsp_add, File,
         #{ start: #{line:0, character:0},
            end:   #{line:0, character:1} }, @nil),
    hits(BM, [Mark|_]),
    get(Mark?title, value, Title).

%       Files dropped on the buffer menu are opened by PceEmacs, not by
%       the IDE the window belongs to.

test(files_dropped_on_the_buffer_menu_are_opened) :-
    emacs,
    source_of_our_own(File),
    new(Menu, emacs_buffer_menu(@emacs)),
    get(Menu, browser, Browser),
    send(Browser, drop_files, chain(file(File)), point(0,0)),
    assertion(get(@emacs, file_buffer, File, _)).

:- end_tests(mixed_panes_emacs_tools).
