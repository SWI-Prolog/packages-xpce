/*  Part of XPCE --- The SWI-Prolog GUI toolkit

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

:- module(test_xref_gui, [test_xref_gui/0]).

/** <module> Test the cross-referencer GUI, library(pce_xref)
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).
:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(pce_xref)).
:- use_module(library(prolog_xref), [xref_source/2]).

test_xref_gui :-
    run_tests([ xref_gui
              ]).

%   A configuration directory of our own, so the test does not depend
%   on the user's.

config_dir(Dir) :-
    tmp_file(xref_config, Dir),
    make_directory(Dir).

:- begin_tests(xref_gui).

test(config_file, [In, Out] == [true, false]) :-
    config_dir(Dir),
    setup_call_cleanup(
        asserta(user:file_search_path(user_app_config, Dir), Ref),
        ( directory_file_path(Dir, 'init.pl', Init),
          ( pce_xref_gui:config_file(Init) -> In = true ; In = false ),
          tmp_file(other, Other0),
          file_name_extension(Other0, pl, Other),
          ( pce_xref_gui:config_file(Other) -> Out = true ; Out = false )
        ),
        ( erase(Ref),
          delete_directory(Dir)
        )).

test(details_tab, Label == "File details") :-
    module_property(test_xref_gui, file(File)),
    new(T, xref_tool),
    send(T, file_details, File),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    get(Tabs, member, file_details, W),
    get(W, container, tab, Tab),
    get(Tab, label, Label0),
    atom_string(Label0, Label),
    free(T).

test(closable, Closable == @on) :-
    new(T, xref_tool),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    get(Tabs, member, dependencies, W),
    get(W, container, tab, Tab),
    get(Tab, closable, Closable),
    free(T).
test(drop_file, Exposed == file_details) :-
    module_property(test_xref_gui, file(File)),
    new(T, xref_tool),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    send(Tabs, drop, xref_file_text(File)),
    get(Tabs, member, file_details, W),
    get(W, container, tab, Tab),
    get(Tab, status, Status),
    (   Status == on_top
    ->  Exposed = file_details
    ;   Exposed = Status
    ),
    free(T).
test(drop_directory, [Recreated, HasNodes] == [true, true]) :-
    module_property(test_xref_gui, file(File)),
    file_directory_name(File, Dir),
    new(T, xref_tool),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    get(Tabs, member, dependencies, G0),
    get(G0, container, tab, Tab0),
    send(Tab0, close_tab),
    send(Tabs, drop, xref_directory_text(Dir)),
    (   get(Tabs, member, dependencies, G)
    ->  Recreated = true
    ;   Recreated = false
    ),
    (   get(G, files, [_|_])
    ->  HasNodes = true
    ;   HasNodes = false
    ),
    free(T).

test(insert_block, New == "/* c\n*/\n\n:- module(m, []).\n\np.\n") :-
    pce_xref_gui:insert_module_header("/* c\n*/\np.\n",
                                      ":- module(m, []).\n", New).
test(insert_percent, New == "#!x\n% a\n% b\n\n:- module(m, []).\n\np.\n") :-
    pce_xref_gui:insert_module_header("#!x\n% a\n% b\n\np.\n",
                                      ":- module(m, []).\n", New).
test(insert_none, New == ":- module(m, []).\n\np.\n") :-
    pce_xref_gui:insert_module_header("p.\n", ":- module(m, []).\n", New).

test(add_header, [Module, Kept] == [true, true]) :-
    tmp_file(xref_dir, Dir),
    make_directory(Dir),
    directory_file_path(Dir, 'conv.pl', File),
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, "/* Header comment */~n~np :- q.~nq.~n", []),
        close(Out)),
    xref_source(File, [silent(true)]),
    pce_xref_gui:module_header_text(File, Header),
    pce_xref_gui:add_header_to_file(File, Header),
    read_file_to_string(File, Text, []),
    (   sub_string(Text, 0, _, _, "/* Header comment */\n\n:- module(conv,")
    ->  Module = true
    ;   Module = false
    ),
    (   sub_string(Text, _, _, 0, "\n\np :-\n    q.\nq.\n")
    ->  Kept = true
    ;   sub_string(Text, _, _, 0, "\n\np :- q.\nq.\n")
    ->  Kept = true
    ;   Kept = false
    ),
    delete_file(File),
    delete_directory(Dir).

test(header_condition, [Module, Plain] == [false, true]) :-
    module_property(test_xref_gui, file(File)),
    xref_source(File, [silent(true)]),
    (   send(xref_file_text(File), non_module_file)
    ->  Module = true
    ;   Module = false
    ),
    tmp_file(plain, Plain0),
    file_name_extension(Plain0, pl, PlainFile),
    setup_call_cleanup(
        open(PlainFile, write, Out),
        format(Out, "p.~n", []),
        close(Out)),
    xref_source(PlainFile, [silent(true)]),
    (   send(xref_file_text(PlainFile), non_module_file)
    ->  Plain = true
    ;   Plain = false
    ),
    delete_file(PlainFile).

%   Two files: dep_b.pl uses p/0 from the module file dep_a.pl.

dep_files(Dir, A, B) :-
    tmp_file(xref_dep, Dir),
    make_directory(Dir),
    directory_file_path(Dir, 'dep_a.pl', A),
    directory_file_path(Dir, 'dep_b.pl', B),
    write_file(A, ":- module(dep_a, [p/0, q/0]).\np.\nq.\n"),
    write_file(B, ":- use_module(dep_a).\nr :- p, q.\n"),
    xref_source(A, [silent(true)]),
    xref_source(B, [silent(true)]).

write_file(File, Text) :-
    setup_call_cleanup(open(File, write, Out),
                       write(Out, Text),
                       close(Out)).

remove_dep_files(Dir, A, B) :-
    delete_file(A),
    delete_file(B),
    delete_directory(Dir).

depgraph(G) :-
    new(G, xref_depgraph),
    send(G, slot, engine, dot).

test(depgraph, [ condition(has_dot),
                 [Label, InTip, EdgeLabel, Red] ==
                 ["dep_a.pl", true, "2", 204]
               ]) :-
    dep_files(Dir, A, B),
    depgraph(G),
    send(G, add_files, [A, B], always),
    get(G, ids, Ids),
    memberchk(AId-A, Ids),
    get(G?xdot, member, AId, Node),
    get(Node, outline, Outline),
    get(Outline?fill, red, Red),        % xref_node_background is grey80
    get(Node?graphicals, find, message(@arg1, instance_of, text), T),
    get(T?string, value, Label0),
    atom_string(Label0, Label),
    get(Node, help_message, tag, TipStr),
    get(TipStr, value, Tip),
    (   sub_atom(Tip, _, _, _, A) -> InTip = true ; InTip = false ),
    get(G?xdot?graphicals, find,
        message(@arg1, instance_of, graphviz_edge), E),
    get(E?label?string, value, EL),
    atom_string(EL, EdgeLabel),
    free(G),
    remove_dep_files(Dir, A, B).
test(depgraph_hide, [condition(has_dot), Files == [B]]) :-
    dep_files(Dir, A, B),
    depgraph(G),
    send(G, add_files, [A, B], always),
    get(G, ids, Ids),
    memberchk(AId-A, Ids),
    get(G?xdot, member, AId, Node),
    send(G, hide, Node),
    get(G, files, Files),
    free(G),
    remove_dep_files(Dir, A, B).
test(depgraph_engine, [condition(has_dot), Engine == neato]) :-
    dep_files(Dir, A, B),
    depgraph(G),
    send(G, add_files, [A, B], always),
    send(G, engine, neato),
    get(G?xdot, engine, Engine),
    free(G),
    remove_dep_files(Dir, A, B).
test(depgraph_export, [condition(has_dot), Svg == true]) :-
    dep_files(Dir, A, B),
    depgraph(G),
    send(G, add_files, [A, B], always),
    directory_file_path(Dir, 'graph.svg', SvgFile),
    send(G, export, SvgFile),
    read_file_to_string(SvgFile, Text, []),
    (   sub_string(Text, _, _, _, "<svg") -> Svg = true ; Svg = false ),
    delete_file(SvgFile),
    free(G),
    remove_dep_files(Dir, A, B).

test(depgraph_export_menu, Formats == [pdf, svg]) :-
    depgraph(G),
    get(G, popup, P),
    get(P, member, export_as, MI),
    get(MI?popup?members, map, @arg1?value, Chain),
    chain_list(Chain, Formats),
    free(G).

test(callables_popup, Items == 2) :-
    dep_files(Dir, A, B),
    pce_xref_gui:export_link(A, B, Callables),
    pce_xref_gui:callables_popup(A, B, Callables, P),
    get(P?members, size, Items),
    free(P),
    remove_dep_files(Dir, A, B).

test(edge_popup, [condition(has_dot), Items == 2]) :-
    dep_files(Dir, A, B),
    depgraph(G),
    send(G, add_files, [A, B], always),
    get(G?xdot?graphicals, find,
        message(@arg1, instance_of, graphviz_edge), E),
    get(E, popup, P),
    send(P, update, E),
    get(P?members, size, Items),
    free(G),
    remove_dep_files(Dir, A, B).

%   The user moves both files, B left of A where dot puts it right of
%   A.  Drawing the graph again keeps them there, until an engine is
%   chosen.

test(depgraph_moved, [condition(has_dot), [Kept, Manual] == [true, []]]) :-
    dep_files(Dir, A, B),
    depgraph(G),
    send(G, add_files, [A, B], always),
    move_file(G, A, point(500, 300)),
    move_file(G, B, point(100, 300)),
    send(G, render),
    (   file_at(G, A, point(500, 300)),
        file_at(G, B, point(100, 300))
    ->  Kept = true
    ;   Kept = false
    ),
    send(G, engine, dot),               % lays out everything again
    get(G, places, Manual),
    free(G),
    remove_dep_files(Dir, A, B).

%   Adding a file places it around the files the user moved.

test(depgraph_add_moved, [condition(has_dot), Kept == true]) :-
    dep_files(Dir, A, B),
    directory_file_path(Dir, 'dep_c.pl', C),
    write_file(C, ":- use_module(dep_a).\ns :- p.\n"),
    xref_source(C, [silent(true)]),
    depgraph(G),
    send(G, add_files, [A, B], always),
    move_file(G, A, point(500, 300)),
    move_file(G, B, point(100, 300)),
    send(G, add_files, [C], always),
    (   file_at(G, A, point(500, 300)),
        file_at(G, B, point(100, 300))
    ->  Kept = true
    ;   Kept = false
    ),
    free(G),
    delete_file(C),
    remove_dep_files(Dir, A, B).

move_file(G, File, Point) :-
    get(G, ids, Ids),
    memberchk(Id-File, Ids),
    get(G?xdot, member, Id, Node),
    send(Node, center, Point),
    send(G, node_moved, Node).          % as if the user dragged it

file_at(G, File, point(X, Y)) :-
    get(G, ids, Ids),
    memberchk(Id-File, Ids),
    get(G?xdot, member, Id, Node),
    get(Node?area, center, point(NX, NY)),
    abs(NX-X) =< 1,
    abs(NY-Y) =< 1.

test(structure, [condition(has_dot), [Shown, File] == [structure, File]]) :-
    module_property(test_xref_gui, file(File)),
    new(T, xref_tool),
    send(T, file_structure, File),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    get(Tabs, member, structure, W),
    get(W, shown, Shown),
    get(W, file, File),
    free(T).

%   The marked predicate is shown with a star, also if it is hidden in a
%   group of the summary, and remains so if the window is updated.

test(structure_mark, [condition(has_dot),
                      Stars == [true,true,true,false]]) :-
    module_property(test_xref_gui, file(File)),
    PI = test_xref_gui:tip_callee/0,
    new(T, xref_tool),
    send(T, file_structure, File, structure, PI),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    get(Tabs, member, structure, W),
    marked(W, PI, S1),
    send(T, file_structure, File, overview, PI),
    marked(W, PI, S2),
    send(W, update),
    marked(W, PI, S3),
    send(T, file_structure, File),
    marked(W, PI, S4),
    Stars = [S1,S2,S3,S4],
    free(T).

marked(W, PI, Marked) :-
    send(W, finish_transition),
    get(W, ids, Ids),
    (   memberchk(Id-PI, Ids),
        get(W?xdot, member, star, Star),
        get(W?xdot, member, Id, Node),
        get(Star?area, center, point(SX,SY)),
        get(Node?area, center, point(NX,NY)),
        abs(SX-NX) =< 2,
        abs(SY-NY) =< 2
    ->  Marked = true
    ;   Marked = false
    ).

test(structure_tab, [condition(has_dot),
                     Labels == ['test_xref_gui.pl: call graph',
                                'test_xref_gui.pl: summary']]) :-
    module_property(test_xref_gui, file(File)),
    new(T, xref_tool),
    send(T, file_structure, File, structure),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    get(Tabs, member, structure, W),
    get(W, container, tab, Tab),
    get(Tab, label, L1),
    send(W, show, overview),
    get(Tab, label, L2),
    Labels = [L1, L2],
    free(T).
test(tab_icons, Icons == [true, true]) :-
    module_property(test_xref_gui, file(File)),
    new(T, xref_tool),
    send(T, file_details, File),
    pce_xref_gui:tabbed(T, workspaces, Tabs),
    findall(I,
            ( member(Which, [dependencies, file_details]),
              get(Tabs, member, Which, W),
              get(W, container, tab, Tab),
              (   get(Tab, icon, Img), Img \== @nil
              ->  I = true
              ;   I = false
              )
            ), Icons),
    free(T).
test(depgraph_summary, [condition(has_dot), Shown == overview]) :-
    module_property(test_xref_gui, file(File)),
    new(T, xref_tool),
    pce_xref_gui:tabbed(T, workspaces, WTabs),
    get(WTabs, member, dependencies, G),
    send(G, slot, engine, dot),
    send(G, add_files, [File], always),
    get(G, ids, Ids),
    memberchk(Id-File, Ids),
    get(G?xdot, member, Id, Node),
    send(G, call_graph_summary, Node),
    get(WTabs, member, structure, W),
    get(W, shown, Shown),
    free(T).

test(labels, Labels == [ 'a:p/1', 'b:p/1', 'q/0', 'user:r/0 (f1.pl)',
                         'user:r/0 (f2.pl)'
                       ]) :-
    Items = [ 'p/1'-item(a:p(_), defined, '/x/a.pl'),
              'p/1'-item(b:p(_), defined, '/x/b.pl'),
              'q/0'-item(q, defined, '/x/a.pl'),
              'r/0'-item(user:r, defined, '/x/f1.pl'),
              'r/0'-item(user:r, undefined, '/x/f2.pl')
            ],
    pce_xref_gui:labelled_items(Items, Labelled),
    findall(L, member(item(L, _, _, _), Labelled), Labels).
test(predicates, [Shown, Filtered] == [true, ['tip_callee/0']]) :-
    predicates_tool(T, PL),
    truth(get(PL, member, 'tip_caller/0', _), Shown),
    send(PL, filter_predicates, regex(tip_callee)),
    get(PL?dict?members, map, @arg1?key, Chain),
    chain_list(Chain, Filtered),
    free(T).
test(filter_dialog, Shown == ['tip_callee/0']) :-
    predicates_tool(T, PL),
    pce_xref_gui:tabbed(T, browsers, Tabs),
    send(Tabs, on_top, predicates),
    get(T?members, find, @arg1?name == filter_dialog, D),
    send(D, filter_file_name, regex(tip_callee)),
    get(PL?dict?members, map, @arg1?key, Chain),
    chain_list(Chain, Shown),
    free(T).
test(filter_label, [Labels, Outdated] == [ ['Filter on predicate:',
                                             'Filter on filename:'],
                                           [@on, @off] ]) :-
    predicates_tool(T, _PL),
    pce_xref_gui:tabbed(T, browsers, Tabs),
    get(T?members, find, @arg1?name == filter_dialog, D),
    get(D, member, filter_on_filename, Item),
    send(Tabs, on_top, predicates),
    get(Item, label, L1),
    send(D, filter_file_name, regex(tip_callee)),
    get(D, tree_outdated, O1),
    send(Tabs, on_top, files),
    get(Item, label, L2),
    get(D, tree_outdated, O2),
    Labels = [L1, L2],
    Outdated = [O1, O2],
    free(T).
%   The browser and its items must not redefine methods of xpce: the
%   frame sends ->focus to the browser on every mouse event, so the
%   popup did not open.

test(builtin_methods, Class == xref_predicate_dict_item) :-
    predicates_tool(T, PL),
    send(PL, focus, @nil),
    get(PL, list_browser, LB),
    get(LB, member, 'tip_caller/0', DI),
    get(DI?class, name, Class),
    free(T).
test(predicate_once, Labels == ['tip_dyn/1']) :-
    predicates_tool(T, PL),
    get(PL, items, Items),
    findall(L, ( member(item(L, _, _, _), Items),
                 sub_atom(L, _, _, _, tip_dyn)
               ), Labels),
    free(T).
test(predicate_tip, Keys == ["Called by"]) :-
    predicates_tool(T, PL),
    get(PL, member, 'tip_callee/0', DI),
    get(DI, help_message, tag, Tip),
    send(Tip, instance_of, device),
    get(Tip, graphicals, Grs),
    chain_list(Grs, List),
    findall(K, ( member(K, ["Called by", "File"]),
                 member(Gr, List),
                 send(Gr, instance_of, text),
                 get(Gr, string, Str),
                 get(Str, value, V),
                 atom_string(V, K)
               ), Keys),
    free(T).
test(predicate_focus, [condition(has_dot), Shown == focus(test_xref_gui:tip_callee/0)]) :-
    predicates_tool(T, PL),
    get(PL, member, 'tip_callee/0', DI),
    send(PL, show_focus, DI),
    pce_xref_gui:tabbed(T, workspaces, WTabs),
    get(WTabs, member, structure, W),
    get(W, shown, Shown),
    free(T).

predicates_tool(T, PL) :-
    module_property(test_xref_gui, file(File)),
    xref_source(File, [silent(true)]),
    new(T, xref_tool),
    get(T, browser, predicates, PL),
    send(PL, update).

truth(Goal, Truth) :-
    (   call(Goal)
    ->  Truth = true
    ;   Truth = false
    ).

has_dot :-
    absolute_file_name(path(dot), _, [access(execute), file_errors(fail)]).

:- end_tests(xref_gui).

% A predicate and its caller for the tests of the predicate browser.

tip_caller :- tip_callee.
tip_callee.

% xref_defined/3 reports tip_dyn/1 twice: dynamic and with a clause.

:- dynamic tip_dyn/1.
tip_dyn(1).
