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

:- module(test_recording_view, [test_recording_view/0]).

/** <module> Test gddebug/1: browsing recorded goals in the GUI

The goal runs in a thread, while the main thread runs the GUI and plays the
user.
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).
:- use_module(library(pce)).
:- autoload(library(swi/table_graph), [table_graph/4]).
:- use_module(library(plunit)).
:- use_module(close_frame_util).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(gui_tracer)).

test_recording_view :-
    gui_tracer:load_recording,
    run_tests([ recording_view
              ]).

isort([], []).
isort([H|T], L) :- isort(T, L0), insert(H, L0, L).
insert(X, [], [X]).
insert(X, [H|T], [X,H|T]) :- X =< H.
insert(X, [H|T], [H|R]) :- X > H, insert2(X, T, R).
insert2(X, T, [X|T]).                   % bug

num(1).
num(2).
big(X) :- num(X), X > 2.

haystack :- hay(f(g(h(i(j(k(l(needle))))))), [f(g(h(i(j(k(l(straw)))))))]),
            hay(needle, x).
hay(_, _).

%   Failure driven loop

driver :- driver2.
driver2 :- num(X), X > 2.
driver2.

graded :- grade(1, low).
grade(X, high) :- num(X), X > 5.
grade(X, low) :- num(X), X < 0.
grade(_, none).

many(Max) :- numlist(1, Max, List), maplist(ok, List).
ok(_).

%   Position 1 and 2 are undefined.  See also test_tabling.

:- table win/1.
win(X) :- move(X, Y), tnot(win(Y)).
no_win(X) :- num(X), tnot(win(X)).
move(1, 2).
move(2, 1).
move(2, 3).
move(3, 4).

:- dynamic counter/1.

:- dynamic([inc_data/1], [incremental(true)]).
inc_data(1).
inc_plain(X) :- inc_data(X).

effect(X) :- retractall(counter(_)), assertz(counter(1)), num(X), X > 1.

%   browse(:Goal, :User, -Result)
%
%   Run gddebug(Goal) in a thread while calling call(User, View) after the
%   window appears.  If User leaves the window open, we quit.

:- meta_predicate browse(0, 1, -).

browse(Goal, User, Result) :-
    message_queue_create(Queue),
    thread_create(run_goal(Goal, Queue), Thread),
    call_cleanup(( view(View),
                   call(User, View),
                   (   object(View)
                   ->  send(View, quit)
                   ;   true
                   ),
                   wait_until(thread_peek_message(Queue, _)),
                   thread_get_message(Queue, Result)
                 ),
                 ( ignore(catch(thread_signal(Thread, abort), _, true)),
                   catch(thread_join(Thread, _), _, true),
                   message_queue_destroy(Queue)
                 )).

run_goal(Goal, Queue) :-
    (   catch(gddebug(Goal), Ex, true)
    ->  (   var(Ex)
        ->  Goal = _:Plain,
            Result = true(Plain)
        ;   Result = ex(Ex)
        )
    ;   Result = false
    ),
    thread_send_message(Queue, Result).

view(View) :-
    wait_until(( prolog_recording:recording_view(_, _, View),
                 object(View),
                 get(View, mode, wait_user)
               )).

%   ask(+View, +Message)
%
%   Do as if the user hits a button and wait for the result.

ask(View, Message) :-
    send(View, Message),
    wait_until(get(View, mode, wait_user)).

%   wait_until(:Goal) is semidet.
%
%   Handle events until Goal is true.  Fails after 10 minutes, but not
%   before 100 rounds.  This is only there to stop if something hangs: the
%   tests must pass on really slow hardware, using valgrind, etc.  The first test loads the GUI.  On a busy machine
%   handling one event may take longer than any reasonable time limit, after
%   which the other thread still needs time to reply.

:- meta_predicate wait_until(0).

wait_until(Goal) :-
    get_time(Now),
    Deadline is Now+600,
    wait_until(Goal, Deadline, 100).

wait_until(Goal, _, _) :-
    call(Goal),
    !.
wait_until(Goal, Deadline, Rounds) :-
    (   Rounds > 0
    ->  true
    ;   get_time(Now),
        Now < Deadline
    ),
    pce_principal:pce_dispatch(-1, 0.02),
    Rounds1 is Rounds-1,
    wait_until(Goal, Deadline, Rounds1).

current(View, Path) :-
    get(View, member, stack, Tree),
    get(Tree, current, Path).

%   Labels of the children of the node Path.

goals(View, Path, Labels) :-
    get(View, member, stack, Tree),
    get(Tree, node, Path, Node),
    get(Node?sons, map, @arg1?image?label, Chain),
    chain_list(Chain, Strings),
    maplist(text, Strings, Labels).

text(String, Atom) :-
    get(String, value, Text0),
    unqualified(Text0, Atom).

%   Goals have a module as this is not `user`.

unqualified(Text0, Text) :-
    atomic_list_concat(Parts, 'test_recording_view:', Text0),
    atomic_list_concat(Parts, Text).

%   Notes as Word-Text, where Word is the first word of the line.

notes(View, Notes) :-
    get(View?source, text_buffer, TB),
    get(TB, annotations, Chain),
    chain_list(Chain, List),
    findall(Start-(Word-Text),
            ( member(A, List),
              get(A?text, value, Text),
              get(A, start, Start),
              get(TB, scan, Start, line, 0, start, SOL),
              get(TB, scan, SOL, line, 0, end, EOL),
              get(TB?contents, sub, SOL, EOL, Line),
              get(Line, value, LineText),
              split_string(LineText, " ", " ", [Word0|_]),
              atom_string(Word, Word0)
            ), Pairs0),
    keysort(Pairs0, Pairs),
    pairs_values(Pairs, Notes).

bindings(View, Text) :-
    notes(View, Notes),
    pairs_values(Notes, Values),
    atomic_list_concat(Values, ' ', Text).

text_goal(X) :- atom_length(X, _).
boot_goal :- print_message(silent, test).

unbound_goal(X) :- no_value(X).
no_value(_).

:- begin_tests(recording_view).

test(quit, [ Result == true(isort([2,1], [1,2])) ]) :-
    browse(isort([2,1], _), true, Result).

true(_).

%   The tab is named after the goal, also if the window is used again.

test(tab_label, [ Label-Next == 'num(1)'-'num(2)' ]) :-
    browse(num(_), tab_label(Label, Next), _).
%   The status line tells about the goal until the user moves the caret.

test(caret_status, [ Shown-Clicked == 'True'-'Variable' ]) :-
    browse(isort([2,1], _), caret_status(Shown, Clicked), _).

caret_status(Shown, Clicked, View) :-
    status(View, Shown),
    get(View, source, V),
    send(V?editor, auto_colourise_buffer),
    get(V, text_buffer, TB),
    get(TB, find, 0, 'insert(H, L0', 1, start, Start),
    Caret is Start+7,                   % H
    send(V?editor, caret, Caret),
    status(View, Clicked).

%   Clicking sets the mark.  This must not select the text up to the goal we
%   move to.

test(no_selection, [ Before-After == [3,10]-[] ]) :-
    browse(isort([2,1], _), no_selection(Before, After), _).

no_selection(Before, After, View) :-
    get(View?source, editor, E),
    send(E, selection, 3, 10, active),
    selection(E, Before),
    ask(View, down),
    selection(E, After).

selection(E, Selection) :-
    (   get(E, selection, point(Start, End))
    ->  Selection = [Start,End]
    ;   Selection = []
    ).

status(View, Text) :-
    get(View?frame?status_dialog, member, reporter, Label),
    get(Label?selection, value, Text).

test(tab_label_failed, Label == 'big(_)') :-
    browse(big(_), tab_label(Label), _).

tab_label(Label, View) :-
    get(View?pane_tab, label, Label).

tab_label(Label, Next, View) :-
    tab_label(Label, View),
    ask(View, next_answer),
    tab_label(Next, View).

test(close, [ Result == true(isort([2,1], [1,2])) ]) :-
    browse(isort([2,1], _), close_view, Result).

close_view(View) :-
    send(View, destroy).

test(browse, [ Seen == [ top, '1', '1.1', '1.2', '1', top ]-
                       [ 'isort([1, 2, 3], [1, 2, 3])',
                         'insert(4, [1, 2, 3], [1, 4, 2, 3])'
                       ]-
                       'H = 1 T = [2, 3] L = [1, 2, 3] L0 = [2, 3]'
             ]) :-
    browse(isort([4,1,2,3], _), browse(Seen), _).

browse(Paths-Goals-Bindings, View) :-
    current(View, P1),
    goals(View, top, Goals),
    ask(View, down),
    current(View, P2),
    bindings(View, Bindings),
    ask(View, down),
    current(View, P3),
    ask(View, next),
    current(View, P4),
    ask(View, up),
    current(View, P5),
    ask(View, top),
    current(View, P6),
    Paths = [P1,P2,P3,P4,P5,P6].

test(source, [ Text == 'insert(X, [H|T], [H|R])' ]) :-
    browse(isort([4,1,2,3], _), source(Text), _).

source(Text, View) :-
    ask(View, request(move(path('2')))),
    marks(View, [_-Text]).

%   For a call, show what happened to the clauses.  `c` switches to the
%   call and back.

test(definition, [ Shown == [ [ fail-'X < 0', no_match-'grade(X, high)',
                                no_match-'grade(_, none)' ],
                              [ fail-'grade(1, low)' ],
                              [ fail-'X < 0', no_match-'grade(X, high)',
                                no_match-'grade(_, none)' ]
                            ],
                   Labels == [ 'grade/2: 1 of 3 clauses match',
                               'Called from graded/0' ] ]) :-
    browse(graded, definition(Shown, Labels), _).

definition([S1,S2,S3], [L1,L2], View) :-
    ask(View, request(move(path('1')))),
    marks(View, S1),
    get(View, window, prolog_recording_location, D),
    source_label(D, definition, L1),
    source_label(D, call, L2),
    send(View, source_typed, 0'c),
    marks(View, S2),
    send_link(D, call),       % already shown
    marks(View, S2),
    send_link(D, definition),
    marks(View, S3).

send_link(D, What) :-
    get(D, member, What, Link),
    send(Link, clicked).

%   Marked text in the source and its style, sorted by style.

marks(View, Marks) :-
    get(View?all_hypers, find_all, @arg1?forward_name == fragment, Hypers),
    chain_list(Hypers, List),
    findall(Style-Text,
            ( member(Hyper, List),
              get(Hyper, to, Fragment),
              \+ send(Fragment, instance_of, annotation_fragment),
              \+ send(Fragment, instance_of, prolog_value_occurrence),
              get(Fragment, style, Style),
              get(Fragment?string, value, Text)
            ), Marks0),
    msort(Marks0, Marks).

%   The label without the location of the call.

source_label(D, What, Label) :-
    get(D, member, What, Link),
    get(Link?string, value, Label0),
    atomic_list_concat([Label|_], ', ', Label0).

%   Notes in the source: bindings and, for calls, the results of the goals.

test(notes, [ Notes == [ 'insert(X,'-'X = 4', 'insert(X,'-'H = 1',
                         'insert(X,'-'T = [2, 3]',
                         'insert(X,'-'R = [4, 2, 3]'
                       ] ]) :-
    browse(isort([4,1,2,3], _), proof_notes(Notes), _).
test(notes, [ N1-N2-N3 ==
              [ 'grade(X,'-'X = 1', 'grade(X,'-'1 answer', 'grade(X,'-failed ]-
              []-
              [ 'grade(X,'-'X = 1', 'grade(X,'-'1 answer', 'grade(X,'-failed ]
            ]) :-
    browse(graded, call_notes(N1, N2, N3), _).

proof_notes(Notes, View) :-
    ask(View, request(move(path('2')))),
    notes(View, Notes).

call_notes(N1, N2, N3, View) :-
    ask(View, request(move(path('1')))),
    notes(View, N1),
    send(View, show_source),
    notes(View, N2),
    send(View, show_source),
    notes(View, N3).

%   Proofs show the clause and built-in predicates show the call.

test(definition, [ Labels == ['Clause 3 of insert/3']-['Called from insert/3'] ]) :-
    browse(isort([4,1,2,3], _), definition_proof(Labels), _).

definition_proof([L1]-[L2], View) :-
    get(View, window, prolog_recording_location, D),
    ask(View, request(move(path('2')))),
    assertion(get(View, shown_source, definition)),
    source_label(D, definition, L1),
    ask(View, request(move(path('2.1')))),
    assertion(get(View, shown_source, call)),
    source_label(D, call, L2).

test(value, [ Value == [2,3] ]) :-
    browse(isort([4,1,2,3], _), value('T', Value), _).
test(value, [ Value == 1 ]) :-          % clause tried by a call
    browse(graded, call_value('X', Value), _).

value(Name, Value, View) :-
    ask(View, request(move(path('1')))),
    get(View, thread, Thread),
    assertion(\+ thread_self(Thread)),
    value_annotation(View, Name, A),
    get(A, value, Value).

call_value(Name, Value, View) :-
    ask(View, request(move(path('1')))),
    value_annotation(View, Name, A),
    get(A, value, Value).

value_annotation(View, Name, A) :-
    get(View?source, text_buffer, TB),
    get(TB?annotations, find,
        and(message(@arg1, instance_of, prolog_value_annotation),
            @arg1?name == Name),
        A).

test(unbound, Texts == ["(unbound)"]) :-
    browse(unbound_goal(_), unbound_tips(Texts), _).

unbound_tips(Texts, View) :-
    get(View?source?text_buffer, find_all_fragments,
        message(@arg1, instance_of, prolog_unbound_variable), Chain),
    chain_list(Chain, Fragments),
    findall(Text,
            ( member(F, Fragments),
              get(F, help_message, tag, Msg),
              get(Msg, value, Text0),
              atom_string(Text0, Text)
            ), Texts0),
    sort(Texts0, Texts).

%   The tooltip and the popup are the same for all occurrences.

test(tooltip, [ Text-Same-Count == 'T = [2, 3]'-true-1 ]) :-
    browse(isort([4,1,2,3], _), tooltip('T', Text, Same, Count), _).

tooltip(Name, Text, Same, Count, View) :-
    ask(View, request(move(path('1')))),
    value_annotation(View, Name, A),
    get(A, help_message, tag, Tip),
    get(Tip?graphicals?head, text, String),
    get(String, value, Text),
    get(View?source?text_buffer, find_all_fragments,
        and(message(@arg1, instance_of, prolog_value_occurrence),
            @arg1?annotation == A), Chain),
    get(Chain, size, Count),
    get(Chain, head, Occurrence),
    get(Occurrence, popup, Popup),
    (   get(Occurrence, help_message, tag, Tip),
        get(A, popup, Popup)
    ->  Same = true
    ;   Same = false
    ).

test(copy_value, [ Text == '[2,3]' ]) :-
    browse(isort([4,1,2,3], _), copy_value('T', Text), _).

copy_value(Name, Text, View) :-
    ask(View, request(move(path('1')))),
    value_annotation(View, Name, A),
    send(A, copy_value),
    get(@display, paste, clipboard, String),
    get(String, value, Text).

test(colours, [ Tree-Note == true-true ]) :-
    browse(text_goal('A b'), colours(Tree, Note), _).

colours(Tree, Note, View) :-
    goal_markup(View, '1', Markup),    % top is selected
    coloured(Markup, '\'A b\'', quoted_atom, Tree),
    prolog_term_markup:data_markup("f('A b')", Markup2),
    coloured(Markup2, '\'A b\'', quoted_atom, Note).

goal_markup(View, Path, Markup) :-
    get(View, member, stack, Tree),
    get(Tree, node, Path, Node),
    get(Node?image?graphicals, find,
        message(@arg1, instance_of, goal_text), Label),
    get(Label?markup, value, Markup).

coloured(Markup, Text, Class, Bool) :-
    format(atom(Span), 'foreground="syntax_~w">~w<', [Class, Text]),
    (   sub_atom(Markup, _, _, _, Span)
    ->  Bool = true
    ;   Bool = false
    ).

test(goal_term, [ Goal = _:isort([1,2,3], [1,2,3]) ]) :-
    browse(isort([4,1,2,3], _), goal_term(Goal), _).

goal_term(Goal, View) :-                % need not be the current goal
    send(View, view_goal, '1'),
    get(@prolog_ide, tool, term_viewer, Viewer),
    get(Viewer, term, Goal),
    send(Viewer, destroy).

%   Goals that have no children do not have a [+].

test(leafs, [ C1-C2 == [@nil,@nil]-[@on,@on] ]) :-
    browse(isort([1], _), collapsed(C1), _),
    browse(isort([4,1], _), collapsed(C2), _).

collapsed(Collapsed, View) :-
    get(View, member, stack, Tree),
    findall(Value,
            ( member(Path, ['1','2']),
              get(Tree, node, Path, Node),
              get(Node, collapsed, Value)
            ), Collapsed).

test(no_goal, [ Path-Goals == top-[] ]) :-
    browse(num(1), no_goal(Path, Goals), _).

no_goal(Path, Goals, View) :-
    ask(View, down),
    current(View, Path),
    goals(View, top, Goals).

test(next, [ Result-Goals ==
             true(num(2))-['num(1)', 'num(2)'] ]) :-
    browse(num(_), next(Goals), Result).

next([G1,G2], View) :-
    root_goal(View, G1),
    ask(View, next_answer),
    root_goal(View, G2).

root_goal(View, Goal) :-
    get(View, member, stack, Tree),
    get(Tree, node, top, Node),
    get(Node?image?label, value, Goal0),
    unqualified(Goal0, Goal).

test(failed, [ Result-Goals ==
               false-[ 'num(_)  (2 answers)', '1>2  (failed)',
                       '2>2  (failed)'
                     ] ]) :-
    browse(big(_), root_goals(Goals), Result).

root_goals(Goals, View) :-
    goals(View, top, Goals).

%   Tabled goals and undefined results have their own icons.

test(tabled, [ Images-Goals ==
               [table_undefined, goal_undefined, table_undefined]-
               [ 'move(2, _)  (2 answers)',
                 'tnot(win(1))  (1 answer, undefined)',
                 'tnot(win(3))  (failed)'
               ] ]) :-
    browse(win(1), tabled(Images, Goals), _).
test(false, [ Images-Goals == [table_failed]-['move(4, _)  (failed)'] ]) :-
    browse(win(4), false(Images, Goals), _).

tabled([I1,I2,I3], Goals, View) :-
    image(View, I1),
    ask(View, request(move(path('2')))),
    image(View, I2),
    ask(View, down),
    image(View, I3),
    current(View, Path),
    goals(View, Path, Goals).

false([I], Goals, View) :-
    image(View, I),
    goals(View, top, Goals).

%   Image is the resource for the icon of the current goal.

image(View, Image) :-
    get(View, member, stack, Tree),
    get(Tree, current, Path),
    get(Tree, node, Path, Node),
    get(Node?image?image, name, Image).

test(more, [ Counts-Last == [101,150]-'ok(150)' ]) :-
    browse(many(150), more(Counts, Last), _).

more([C1,C2], Last, View) :-
    ask(View, request(move(path('2')))),        % to maplist/2
    goals(View, '2', L1),
    length(L1, C1),
    get(View, member, stack, Tree),
    get(Tree, node, '2', Node),
    get(Node?sons?tail, identifier, More),
    send(Tree, select_node, More),
    wait_until(get(View, mode, wait_user)),
    goals(View, '2', L2),
    length(L2, C2),
    last(L2, Last).

%   Filtering.  Typing `1.1` here means the text, not a regex.

test(filter, [ Trees == [ [top,'1','1.1','1.1.1','1.1.1.1'],
                          ['1.1.1.1']
                        ]-[top,'1','2']-top ]) :-
    browse(isort([4,1,2,3], _), filter(Trees), _).

filter([All,Bold]-Restored-Current, View) :-
    type_filter(View, "isort([], "),
    paths(View, All),
    bold_paths(View, Bold),
    current(View, Current),
    type_filter(View, ""),
    paths(View, Restored).

%   Clearing the filter shows the goal we went to while it was active.

test(filter_move, [ P1-Path-P2 ==
                    [top,'1','1.1']-'1.1'-[top,'1','1.1','1.1.1','1.1.2','1.2','2'] ]) :-
    browse(isort([4,1,2,3], _), filter_move(P1, Path, P2), _).

filter_move(P1, Path, P2, View) :-
    type_filter(View, "isort([2, 3]"),
    paths(View, P1),
    ask(View, request(move(path('1.1')))),
    type_filter(View, ""),
    current(View, Path),
    paths(View, P2).

%   Showing only tabled goals.  The proof of no_win(1) calls win(1), which
%   depends on win(2) and the other way around.

test(tabled, [ T1-Labels-Path == [top,'2.1','2.1.2.1','2.1.2.1.2.1',
                                  '2.1.2.1.3.1']-
                                 ['not win(1)  (1 answer, undefined)']-
                                 '2.1' ]) :-
    browse(no_win(1), tabled(T1, Labels, Path), _).

tabled(T1, Labels, Path, View) :-
    ask(View, source_typed(0'T)),
    paths(View, T1),
    goals(View, top, Labels),
    ask(View, down),
    current(View, Path).

%   As above, for goals of key predicates.  These are no_win/1 and win/1.

test(key_goals, [ Paths-Labels ==
                  [top,'2.1','2.1.2.1','2.1.2.1.2.1',
                   '2.1.2.1.3.1']-
                  ['not win(1)  (1 answer, undefined)'] ]) :-
    browse(no_win(1), key_goals(Paths, Labels), _).

key_goals(Paths, Labels, View) :-
    ask(View, source_typed(0'K)),
    paths(View, Paths),
    goals(View, top, Labels).

%   Only one of the buttons is active

test(tree_buttons, [ V0-V1-V2-V3 == (off-off)-(on-off)-(off-on)-(off-off) ]) :-
    browse(no_win(1), tree_buttons(V0, V1, V2, V3), _).

tree_buttons(V0, V1, V2, V3, View) :-
    button_values(View, V0),
    ask(View, source_typed(0'T)),
    button_values(View, V1),
    ask(View, source_typed(0'U)),
    button_values(View, V2),
    ask(View, source_typed(0'U)),
    button_values(View, V3),
    assertion(\+ send(View, filtering)).

button_values(View, Tabled-Undefined) :-
    get(View, window, prolog_recording_filter, D),
    get(D, member, tool_bar, TB),
    get(?(TB, member, tabled), value, @Tabled),
    get(?(TB, member, undefined), value, @Undefined).

test(undefined_goals, [ U-Current-All-Which ==
                        [top,'2.1','2.1.2.1','2.1.2.1.2.1']-'2.1'-true-all ]) :-
    browse(no_win(1), undefined_goals(U, Current, All, Which), _).

undefined_goals(U, Current, All, Which, View) :-
    ask(View, source_typed(0'U)),
    paths(View, U),
    get(View, member, stack, Tree),
    ask(View, down),
    send(Tree, select_node, '2.1.2.1.2.1'),     % seen: go to the first
    wait_until(get(View, mode, wait_user)),
    current(View, Current),
    ask(View, source_typed(0'U)),
    paths(View, Paths),
    (   subset([top,'1','2','2.1','2.1.1','2.1.2'], Paths)
    ->  All = true
    ;   All = Paths
    ),
    get(Tree, shows, Which).

%   Finds goals that were not shown, as for all goals.

test(tabled_filter, [ P1-B1-P2 == [top,'2.1','2.1.2.1']-['2.1.2.1']-
                               [top,'2.1','2.1.2.1','2.1.2.1.2.1',
                                '2.1.2.1.3.1'] ]) :-
    browse(no_win(1), tabled_filter(P1, B1, P2), _).

tabled_filter(P1, B1, P2, View) :-
    ask(View, source_typed(0'T)),
    type_filter(View, "win(2)"),
    paths(View, P1),
    bold_paths(View, B1),
    type_filter(View, ""),
    paths(View, P2).

test(filter_below, [ P1-P2 == [top,'2','2.1','2.1.1']-[top,'1','2','2.1','2.1.1'] ]) :-
    browse(win(1), filter_below(P1, P2), _).

%   The children of a tabled goal are only found after opening it.

filter_below(P1, P2, View) :-
    ask(View, request(move(path('2')))),
    ask(View, down),
    current(View, Below),
    paths(View, _),
    get(View, member, stack, Tree),
    send(Tree, filter_below, Below),
    type_filter(View, "move(2"),
    paths(View, P1),
    send(Tree, filter_below, top),
    wait_filter(View),
    type_filter(View, "move("),
    paths(View, P2).

%   The proof has no failed goals.  We find them, without opening goals, after
%   asking for all calls.

test(filter_all_calls, [ P1-P2 == [top]-[top,'1','1.1'] ]) :-
    browse(driver, filter_all_calls(P1, P2), _).

filter_all_calls(P1, P2, View) :-
    type_filter(View, "num("),
    paths(View, P1),
    ask(View, next_answer),
    wait_filter(View),
    paths(View, P2).

%   As above, using `s` for all calls of a goal in the proof.  The goals must
%   also be found from the top and clearing the filter must show the calls.

test(search, [ P1-P2-Label ==
               [top,'1','1.s','1.s.1']-
               [top,'1','1.s','1.s.1','1.s.2','1.s.3']-
               'All calls: driver2  (1 answer)' ]) :-
    browse(driver, search(P1, P2, Label), _).

search(P1, P2, Label, View) :-
    type_filter(View, "num("),
    ask(View, down),
    assertion(get(View, can_search, @on)),
    ask(View, search),
    wait_filter(View),
    assertion(get(View, can_search, @off)),
    paths(View, P1),
    type_filter(View, ""),
    paths(View, P2),
    get(View, member, stack, Tree),
    get(Tree, node, '1.s', Node),
    get(Node?image?label, value, Label0),
    unqualified(Label0, Label).

%   Conditions for opening other tools on the predicate of a goal.  A
%   negated goal is about the predicate that is negated.

test(tools, [ Tools == ['1'-(test_recording_view:inc_data/1)-true-true] ]) :-
    browse(inc_plain(_), tools(Tools), _).
test(tools, [ Tools == ['1'-(test_recording_view:num/1)-true-false,
                        '2'-(test_recording_view:win/1)-true-true] ]) :-
    browse(no_win(1), tools(Tools), _).
test(tools, [ Tools == ['1'-(system:atom_length/2)-false-false] ]) :-
    browse(text_goal(a), tools(Tools), _).

test(tools, [ Tools == ['1'-('$messages':print_message/2)-false-false] ]) :-
    browse(boot_goal, tools(Tools), _).

tools(Tools, View) :-
    get(View, member, stack, Tree),
    get(Tree, node, top, Node),
    get(Node?sons, map, @arg1?identifier, Chain),
    chain_list(Chain, Ids),
    findall(Id-PI-Source-Deps,
            ( member(Id, Ids),
              prolog_recording:goal_predicate(Tree, Id, PI),
              truth(send(Tree, has_source, Id), Source),
              truth(send(Tree, has_dependencies, Id), Deps)
            ), Tools).

:- meta_predicate truth(0, -).

truth(Goal, Truth) :-
    (   call(Goal)
    ->  Truth = true
    ;   Truth = false
    ).

%   The dependencies of a table that is not incremental are found by the
%   thread that is being debugged.

test(dependencies, [ Graph-Thread == Expected-Owner ]) :-
    Win = test_recording_view:win/1,
    Expected = idg([node(Win,4,2)], [edge(Win,Win,negative(4,4))]),
    browse(win(1), dependencies(Graph, Thread, Owner), _).

dependencies(Graph, Thread, Owner, View) :-
    get(View, thread, Owner),
    send(View, dependencies, top),
    wait_until(( get(@prolog_ide, tool, prolog_idg_viewer, Viewer),
                 get(Viewer, tables, Id),
                 Id \== @nil,
                 get(Viewer, graph, Graph),
                 Graph \= idg([], _)
               )),
    table_graph(Id, Thread, _, _),
    send(Viewer, destroy),
    assertion(\+ table_graph(Id, _, _, _)),
    wait_until(get(View, mode, wait_user)).

test(search_popup, [ Path-Yes == '1.s'-['1'] ]) :-
    browse(driver, search_popup(Path, Yes), _).

search_popup(Path, Yes, View) :-
    get(View, member, stack, Tree),
    ask(View, search('1')),
    current(View, Path),
    include(can_search(Tree), ['1','1.s'], Yes).

can_search(Tree, Path) :-
    send(Tree, can_search, Path).

test(filter_none, [ P == [top] ]) :-
    browse(isort([4,1,2,3], _), filter_none(P), _).

filter_none(P, View) :-
    type_filter(View, "nomatch"),
    paths(View, P).

%   Typing while the thread is busy applies the last text.

test(filter_busy, [ P == [top,'2'] ]) :-
    browse(isort([4,1,2,3], _), filter_busy(P), _).

filter_busy(P, View) :-
    get(View, member, stack, Tree),
    send(View, request, move(path('1'))),
    send(Tree, filter, "ins"),
    send(Tree, filter, "insert(4"),
    wait_filter(View),
    paths(View, P).

%   The filter must keep the keyboard while the goals are updated.

test(filter_focus, [ Focus == prolog_recording_filter ]) :-
    browse(isort([4,1,2,3], _), filter_focus(Focus), _).

filter_focus(Focus, View) :-
    send(View, filter),
    send(View, input_focus, @off),
    send(View, input_focus, @on),
    type_filter(View, "ins"),
    get(View?current, class_name, Focus).

%   Keys that are used for the buttons, here `j` for ->down, must not run
%   the button while typing in the filter.

test(filter_keys, [ Paths == [top, '1'] ]) :-
    browse(isort([4,1,2,3], _), filter_keys(Paths), _).

filter_keys([P1,P2], View) :-
    send(View, filter),
    ignore(send(View, source_typed, 0'j)),
    wait_until(get(View, mode, wait_user)),
    current(View, P1),
    get(View, window, prolog_recording_filter, D),
    send(D, stop),
    send(View, source_typed, 0'j),
    wait_until(get(View, mode, wait_user)),
    current(View, P2).

%   Clicking the tree while typing in the filter makes the keys work again.

test(filter_click, [ Before-After-Path == true-false-'1' ]) :-
    browse(isort([4,1,2,3], _), filter_click(Before, After, Path), _).

filter_click(Before, After, Path, View) :-
    type_filter(View, "ins"),
    send(View, filter),
    filtering(View, Before),
    get(View, member, stack, Tree),
    ignore(send(Tree, event, event(ms_left_down, Tree, 1, 1))),
    ignore(send(Tree, event, event(ms_left_up, Tree, 1, 1))),
    filtering(View, After),
    ask(View, source_typed(0'j)),
    current(View, Path).

filtering(View, Bool) :-
    (   send(View, filtering)
    ->  Bool = true
    ;   Bool = false
    ).

%   Patterns.  These are applied by Return.  The goals of the proof are
%   matched, so the last argument is bound.

test(pattern, [ Before-P1-B1 == [top,'1','2']-[top,'1','1.1','1.1.2']-['1.1.2'] ]) :-
    browse(isort([4,1,2,3], _), pattern(Before, P1, B1), _).

pattern(Before, P1, B1, View) :-
    type_filter(View, "= insert(_,L,_), length(L,1)"),
    paths(View, Before),
    press_return(View),
    paths(View, P1),
    bold_paths(View, B1).

%   Goals we find by going to them must also be compared to the pattern.

test(pattern_move, [ P1-B1 == [top,'1','1.s','1.s.1']-['1.s.1'] ]) :-
    browse(driver, pattern_move(P1, B1), _).

pattern_move(P1, B1, View) :-
    type_filter(View, "=@= num(_)"),
    press_return(View),
    ask(View, down),
    ask(View, search),
    wait_filter(View),
    paths(View, P1),
    bold_paths(View, B1).

test(pattern_tabled, [ P1-B1 == [top,'2.1','2.1.2.1']-['2.1.2.1'] ]) :-
    browse(no_win(1), pattern_tabled(P1, B1), _).

pattern_tabled(P1, B1, View) :-
    ask(View, source_typed(0'T)),
    type_filter(View, "== win(2)"),
    press_return(View),
    paths(View, P1),
    bold_paths(View, B1).

%   An error keeps the goals we show and we can continue.

test(pattern_error, [ P1-P2-P3 == [top,'1','2']-[top,'1','2']-[top,'2'] ]) :-
    browse(isort([4,1,2,3], _), pattern_error(P1, P2, P3), _).

pattern_error(P1, P2, P3, View) :-
    filter_item(View, Item),
    type_filter(View, "= insert(4"),
    assertion(\+ send(Item, apply_filter, @on)),
    paths(View, P1),
    type_filter(View, "= insert(X,_,_), no_such_predicate(X)"),
    press_return(View),
    paths(View, P2),
    type_filter(View, "= insert(4,_,_)"),
    press_return(View),
    paths(View, P3).

%   The menu inserts the prefix and follows what is typed.

test(filter_mode, [ Texts == ["foo", "= foo", "=@= foo", "foo"],
                    Modes == [text, ==, text, =] ]) :-
    browse(isort([1], _), filter_mode(Texts, Modes), _).

filter_mode(["foo"|Texts], Modes, View) :-
    filter_item(View, Item),
    get(View, window, prolog_recording_filter, D),
    get(D, member, mode, Menu),
    type_filter(View, "foo"),
    maplist(select_mode(Menu, Item), [=,=@=,text], Texts),
    maplist(typed_mode(Menu, View), ["foo", "== f", "=.. f", "="], Modes).

select_mode(Menu, Item, Mode, Text) :-
    send(Menu, selection, Mode),
    get(Menu, message, Message),
    send(Message, forward, Mode),
    get(Item, filter_text, Text).

typed_mode(Menu, View, Text, Mode) :-
    type_filter(View, Text),
    get(Menu, selection, Mode).

%   The tooltip of the menu explains the current mode

test(filter_mode_help, [ Help == ['Goals whose text contains what you type',
                                  'Goals that are equal'] ]) :-
    browse(isort([1], _), filter_mode_help(Help), _).

filter_mode_help([H1,H2], View) :-
    get(View, window, prolog_recording_filter, D),
    get(D, member, mode, Menu),
    get(Menu, help_message, tag, H10),
    get(H10, value, H1),
    type_filter(View, "== f"),
    get(Menu, help_message, tag, H20),
    get(H20, value, Text),
    sub_atom(Text, 0, 20, _, H2).

filter_item(View, Item) :-
    get(View, window, prolog_recording_filter, D),
    get(D, member, filter, Item).

press_return(View) :-
    filter_item(View, Item),
    send(Item, typed, 'RET'),
    wait_filter(View).

type_filter(View, Text) :-
    get(View, window, prolog_recording_filter, D),
    get(D, member, filter, Item),
    send(Item, selection, Text),
    send(Item, apply_filter),
    wait_filter(View).

wait_filter(View) :-
    get(View, member, stack, Tree),
    wait_until(( get(View, mode, wait_user),
                 get(Tree, wanted, Filter),
                 get(Tree, applied, Filter)
               )).

%   Paths of the nodes in the tree, depth first.

paths(View, Paths) :-
    get(View, member, stack, Tree),
    get(Tree, node, top, Root),
    phrase(node_paths(Root), Paths).

node_paths(Node) -->
    { get(Node, identifier, Id),
      chain_list(Node?sons, Sons)
    },
    [Id],
    foldl(node_paths, Sons).

bold_paths(View, Bold) :-
    paths(View, Paths),
    get(View, member, stack, Tree),
    include(is_bold(Tree), Paths, Bold).

is_bold(Tree, Path) :-
    get(Tree, node, Path, Node),
    get(Node?image?label_text, match, Match),
    Match \== @nil.

%   The residual program of an undefined goal.

test(residual, [ Text == 'win(1) :- tnot(win(2)). win(2) :- tnot(win(1)).',
                 Again == Text,
                 Mode-Coloured-Modified == prolog-true-(@off)
               ]) :-
    browse(win(1), residual(Text, Again, Mode-Coloured-Modified), _).

residual(Text, Again, Mode-Coloured-Modified, View) :-
    assertion(get(View, undefined, @on)),
    send(View, residual),
    get(View, member, stack, Tree),
    assertion(send(Tree, undefined, top)),
    wait_until(residual_buffer(B)),
    program_text(B, Text),
    get(B, mode, Mode),
    get(B, modified, Modified),
    (   get(B, find_fragment,
            and(message(@arg1, instance_of, emacs_goal_fragment),
                @arg1?name == tnot),
            _)
    ->  Coloured = true
    ;   Coloured = false
    ),
    send(View, residual),
    program_text(B, Again),
    send(B, kill).

%   The text without the comment that says what this is and layout.

program_text(B, Text) :-
    get(B?contents, value, Text0),
    split_string(Text0, "\n", "", [Comment|Lines]),
    assertion(sub_string(Comment, 0, _, _, "% Residual program for ")),
    atomic_list_concat(Lines, ' ', Text1),
    split_string(Text1, "\t ", "", Parts0),
    exclude(==(""), Parts0, Parts),
    atomic_list_concat(Parts, ' ', Text2),
    unqualified(Text2, Text).

residual_buffer(B) :-
    get(@emacs_buffers, find,
        message(@arg1?key, prefix, '*Residual: '), Item),
    get(Item, object, B).

test(not_residual) :-
    browse(num(1), not_residual, _).

not_residual(View) :-
    assertion(get(View, undefined, @off)),
    get(View, member, buttons, Buttons),
    get(Buttons, button, residual, Button),
    assertion(get(Button, active, @off)),
    ignore(send(View, residual)),
    assertion(\+ residual_buffer(_)).

test(abort) :-
    thread_create(gddebug(num(_)), Thread),
    view(View),
    thread_signal(Thread, abort),
    wait_until(\+ object(View)),
    thread_join(Thread, _).

%   Loading the GUI must not enable the GUI tracer.

test(gui_tracer, [ Flag == false ]) :-
    browse(num(1), true, _),
    current_prolog_flag(gui_tracer, Flag).

%   Labels of the goals.

test(goal_text, [ Text == 'not p(\'A&B\', X, "s")  (<1 answer>)' ]) :-
    goal_text(["m:p('A&B', X, \"s\")", "not", "<1 answer>"], GT),
    get(GT?string, value, Text).
test(goal_text_tooltip, [ Tip == 'm:p(1)' ]) :-
    goal_text(["m:p(1)"], GT),
    get(GT, help_message, tag, Msg),
    get(Msg, value, Tip).
test(goal_text_bold, [ Bold == [p,'=&lt;',is,p] ]) :-
    maplist(bold,
            ["m:p(q(1))", "1=<2", "X is 1<<2", "p(..., a b)"], Bold).
test(goal_text_match, [ Matches == ['b(X, c','foo(x)',a] ]) :-
    maplist(matched,
            ["a(b(X, c))"-"b(X,c", "m:foo(x)"-"m:f", "a&b"-"a"],
            Matches).
test(goal_text_match_hidden, [ Text-All == '\u2026'-'goal(f(g(h(i(\u2026)))))' ]) :-
    goal_text(["goal(f(g(h(i(\u2026)))))"], GT),
    send(GT, match, "xyz", chain(13)),
    marked(GT, 'background="ui_isearch_background"', Text),
    send(GT, match, "xyz"),
    marked(GT, 'background="ui_isearch_background"', All).

%   The text we search for is not visible because the goal is abbreviated.

test(filter_hidden, Marked == ['\u2026',needle]) :-
    browse(haystack, filter_hidden(Marked), _).

filter_hidden(Marked, View) :-
    type_filter(View, "needle"),
    get(View, member, stack, Tree),
    findall(Text, ( member(Path, ['1','2']),
                    get(Tree, node, Path, Node),
                    get(Node?image, label_text, Label),
                    marked(Label, 'background="ui_isearch_background"', Text)
                  ), Marked).

test(goal_text_selected, [ On-Text-Colours == @on-'1 > 2  (failed)'-1 ]) :-
    goal_text(["1 > 2", @default, "failed", @on], GT),
    send(GT, selected, @on),
    get(GT, selected, On),
    get(GT?string, value, Text),
    get(GT?markup, value, Markup),      % only the colour of the selection
    aggregate_all(count, sub_atom(Markup, _, _, _, 'foreground='), Colours).

%   Closing the window that holds the recording

test(close_window, Result-Tabs-Mode-Asked == true(num(1))-2-wait_user-2) :-
    browse(num(_), close_window(Tabs, Mode, Asked), Result).

close_window(Tabs, Mode, Asked, View) :-
    get(View, frame, Frame),
    send(Frame, append_pane, new(picture), other),
    close_frame(Frame, cancel, Asked1),
    get(Frame?tabs?tabs, size, Tabs),
    get(View, mode, Mode),              % still browsing
    close_frame(Frame, close_window, Asked2),
    append(Asked1, Asked2, Questions),
    length(Questions, Asked),
    \+ object(View).

bold(Goal, Text) :-
    goal_text([Goal], GT),
    marked(GT, 'weight="bold"', Text).

matched(Goal-Match, Text) :-
    goal_text([Goal], GT),
    send(GT, match, Match),
    marked(GT, 'background="ui_isearch_background"', Text).

%   Text that has Attribute, joining the parts.

marked(GT, Attribute, Text) :-
    get(GT?markup, value, Markup),
    atomic_list_concat([_|Spans], '<span', Markup),
    findall(Part,
            ( member(Span, Spans),
              once(sub_atom(Span, B, _, _, >)),
              sub_atom(Span, 0, B, _, Attributes),
              once(sub_atom(Attributes, _, _, _, Attribute)),
              S is B+1,
              once(sub_atom(Span, E, _, _, '</span>')),
              Len is E-S,
              sub_atom(Span, S, Len, _, Part)
            ), Parts),
    atomic_list_concat(Parts, Text).

goal_text(Args, GT) :-
    GTTerm =.. [goal_text|Args],
    new(GT, GTTerm).

:- end_tests(recording_view).
