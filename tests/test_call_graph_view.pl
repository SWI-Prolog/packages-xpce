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

:- module(test_call_graph_view, [test_call_graph_view/0]).
:- encoding(utf8).

/** <module> Test library(swi/pce_call_graph)
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).
:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(swi/pce_call_graph)).
:- use_module(library(settings)).
:- use_module(library(predicate_options)).
:- use_module(library(readutil), []).    % test(foreign_node)

test_call_graph_view :-
    run_tests([ call_graph_view
              ]).

% The code shown.  lr/1 is left recursive, m1/1 and m2/1 are mutually
% recursive and hub/0 has more callees than are shown.

%!  lr(-X)
%
%   Left recursive test predicate.

lr(X) :- lr(Y), e(Y, X).
lr(X) :- e(_, X).
e(1, 2).
m1(X) :- w, m2(X).
m2(X) :- w, m1(X), !.
w.
hub :- c1, c2, c3, c4, c5, c6, c7, c8, lr(_).
c1. c2. c3. c4. c5. c6. c7. c8.
% g2/0 is only called by g1/0, so it is in the group of g1/0 in the
% overview; shared/0 is not.
g1 :- g2.
g2 :- shared.
g3 :- shared.
shared.
% '$gen1'/0 and '$gen2'/0 are not called from outside the $-predicates,
% so they are hidden; '$priv'/0 is called and remains.
'$gen1' :- '$gen2'.
'$gen2'.
uses_priv :- '$priv'.
'$priv'.
% store/1 is dynamic: put/1 asserts and retracts it, fetch/1 calls it.
:- dynamic store/1.
put(X) :- retractall(store(_)), assertz(store(X)).
fetch(X) :- store(X).
% A setting is a data node: level/1 reads it and set_level/1 updates it.
% The clauses of predicate_options:option_decl/3 are hidden.
:- setting(test_level, nonneg, 3, 'A test setting').
level(X) :- setting(test_level, X).
set_level(X) :- set_setting(test_level, X).
:- predicate_options(opt/2, 2, [verbose(boolean)]).
opt(_, _).

% attr_unify_hook/2 is a hook, although it is not multifile.
attr_unify_hook(_, _).

% Calls to inl/0 are expanded away.  It is defined for systems that do
% not expand.
goal_expansion(inl, true).
inl.
uses_inl :- inl.

% Declarations of library(qpforeign) are hidden.
foreign_resource(test_resource, [c_twice]).
foreign(c_twice, c, twice(+integer, [-integer])).

model(Model) :-
    call_graph_model([module(test_call_graph_view)], [], Model).

term(Show, Limits, Ids, Items, Edges) :-
    model(Model),
    call_graph_term(Model, Show, Limits, [], ids(Ids, graph(_, Items, Edges))).

node_id(Ids, Name, Id) :-
    memberchk(Id-(test_call_graph_view:Name), Ids).

:- begin_tests(call_graph_view).

test(private, Private == ['$priv'/0]) :-
    model(Model),
    findall(Name/Arity,
            ( member(test_call_graph_view:Name/Arity, Model.vertices),
              sub_atom(Name, 0, _, _, $)
            ), Private).
test(dynamic_model, [Vertex, DB] == [true, [put/1-store/1-assert,
                                            put/1-store/1-retract]]) :-
    model(Model),
    truth(memberchk(test_call_graph_view:store/1, Model.vertices), Vertex),
    findall(F-T-K, ( member(db(_:F, _:T, K, [_]), Model.db) ), DB0),
    msort(DB0, DB).
test(dynamic_node, [Colour, Status, Asserted, Called] ==
                   [C, "Dynamic", "put/1", "fetch/1"]) :-
    pce_call_graph:dynamic_colour(C),
    term(structure, -, Ids, Items, _),
    node_id(Ids, store/1, Id),
    once(sub_item(Items, node(Id, Attrs))),
    memberchk(color=Colour, Attrs),
    node_tip(structure, store/1, tip(_, _, Pairs, _)),
    memberchk("Status"-Status, Pairs),
    memberchk("Asserted by"-Asserted, Pairs),
    memberchk("Called by"-Called, Pairs).
test(qp_hidden, Hidden == []) :-
    model(Model),
    findall(N/A, ( member(test_call_graph_view:N/A, Model.vertices),
                   memberchk(N, [foreign, foreign_resource])
                 ), Hidden).
test(qp_c_function, F == c_twice) :-
    pce_call_graph:qp_c_function(test_call_graph_view:twice/2, F).
test(foreign_node, [ condition(predicate_property(
                                   read_util:read_line_to_codes(_,_),
                                   foreign)),
                     [Colour, Status] == [C, "Foreign"]
                   ]) :-
    pce_call_graph:foreign_colour(C),
    module_property(read_util, file(File)),
    call_graph_model([files(File)], [], Model),
    call_graph_term(Model, structure, -, [],
                    ids(Ids, graph(_, Items, _))),
    memberchk(Id-(read_util:read_line_to_codes/2), Ids),
    once(sub_item(Items, node(Id, Attrs))),
    memberchk(color=Colour, Attrs),
    memberchk(tooltip=tip(PI, Rows), Attrs),
    pce_call_graph:tip_content(Model, PI, Rows, tip(_, _, Pairs, _)),
    memberchk("Status"-Status0, Pairs),
    split_string(Status0, "\n", "", [Status|_]).
test(db_edge, [Label, Style] == ["\u00b1", dashed]) :-
    term(structure, -, Ids, _, Edges),
    node_id(Ids, put/1, Put),
    node_id(Ids, store/1, Store),
    memberchk(edge(Put, Store, Attrs), Edges),
    memberchk(label=Label, Attrs),
    memberchk(style=Style, Attrs).
test(outline, Pen == 2) :-
    term(structure, -, _, _, _),
    model(Model),
    call_graph_term(Model, structure, -, [], ids(_, graph(Options, _, _))),
    memberchk(node(NodeDefs), Options),
    memberchk(penwidth=Pen, NodeDefs).
test(dynamic_overview, [Shown, DBEdge] == [true, true]) :-
    model(Model),
    call_graph_term(Model, overview, _, [], ids(Ids, graph(_, _, Edges))),
    truth(memberchk(_-(test_call_graph_view:store/1), Ids), Shown),
    node_id(Ids, put/1, Put),
    node_id(Ids, store/1, Store),
    truth(( member(edge(Put, Store, A), Edges), memberchk(style=dashed, A) ),
          DBEdge).
test(data_model, [Data, Calls, Hidden] ==
                 [ [setting(test_call_graph_view:test_level)],
                   [ level/1-read, set_level/1-update ],
                   []
                 ]) :-
    model(Model),
    Data = Model.data,
    findall(F-A, member(dc(_:F, _, A, [_]), Model.data_calls), Calls0),
    msort(Calls0, Calls),
    findall(PI, ( member(PI, Model.vertices),
                  PI = M:_,
                  memberchk(M, [settings, predicate_options])
                ), Hidden).
test(data_files, [Data, Hidden] ==
                 [[setting(test_call_graph_view:test_level)], []]) :-
    module_property(test_call_graph_view, file(File)),
    call_graph_model([files(File)], [], Model),
    Data = Model.data,
    findall(PI, ( member(PI, Model.vertices),
                  PI = M:_,
                  memberchk(M, [settings, predicate_options])
                ), Hidden).
test(data_node, [Shape, Read, Update] == [folder, solid, dashed]) :-
    term(structure, -, Ids, Items, Edges),
    memberchk(SId-data(setting(_)), Ids),
    once(sub_item(Items, node(SId, Attrs))),
    memberchk(shape=Shape, Attrs),
    node_id(Ids, level/1, Level),
    node_id(Ids, set_level/1, SetLevel),
    memberchk(edge(Level, SId, RA), Edges),
    memberchk(edge(SetLevel, SId, UA), Edges),
    ( memberchk(style=Read, RA) -> true ; Read = solid ),
    memberchk(style=Update, UA).
test(data_tip, Content ==
     tip("Setting test_call_graph_view:test_level", "A test setting",
         [ "Type"-"nonneg", "Default"-"3",
           "Read by"-"level/1", "Updated by"-"set_level/1"
         ], "")) :-
    model(Model),
    pce_call_graph:data_tip_content(Model,
                                    setting(test_call_graph_view:test_level),
                                    Content).
test(data_pred_tip, Settings == "test_call_graph_view:test_level") :-
    node_tip(structure, level/1, tip(_, _, Pairs, _)),
    memberchk("Settings"-Settings, Pairs).
test(callers, Callers == [(test_call_graph_view:hub/0)-1,
                          (test_call_graph_view:lr/1)-1]) :-
    model(Model),
    get_assoc(test_call_graph_view:lr/1, Model.callers, Callers0),
    msort(Callers0, Callers).
test(sccs, Members == [[lr/1], [m1/1, m2/1]]) :-
    model(Model),
    findall(Ms,
            ( member(SCC, Model.sccs),
              findall(PI, member(test_call_graph_view:PI, SCC.members),
                      Ms0),
              msort(Ms0, Ms)
            ), Members0),
    msort(Members0, Members).
test(focus, [First, Colour] == [n0-(test_call_graph_view:lr/1), '#d00000']) :-
    term(focus(test_call_graph_view:lr/1), limits(2,2,6,12,30),
         Ids, _, Edges),
    Ids = [First|_],
    node_id(Ids, lr/1, Id),
    memberchk(edge(Id, Id, Attrs), Edges),
    memberchk(color=Colour, Attrs).
test(selected, Fill == '#ffc060') :-
    term(focus(test_call_graph_view:lr/1), limits(2,2,6,12,30),
         Ids, Items, _),
    node_id(Ids, lr/1, Id),
    memberchk(node(Id, Attrs), Items),
    memberchk(fillcolor=Fill, Attrs).
test(more, [Count, Shown] == [7, 3]) :-
    term(focus(test_call_graph_view:hub/0), limits(2,2,2,2,30),
         Ids, _, _),
    memberchk(_-more(down, _, Count), Ids),
    aggregate_all(count, member(_-(test_call_graph_view:_), Ids), Shown).
test(clusters, [Labels, Pruned] == [["1 recursive"-1,
                                     "2 mutually recursive"-2], true]) :-
    term(sccs, limits(2,2,6,12,30), Ids, Items, Edges),
    findall(Label-N,
            ( member(cluster(_, Attrs, Nodes), Items),
              memberchk(label=Label0, Attrs),
              (   Label0 == "recursive"
              ->  Label = "1 recursive"
              ;   Label = Label0
              ),
              length(Nodes, N)
            ), Labels0),
    msort(Labels0, Labels),
    node_id(Ids, m2/1, M2),
    node_id(Ids, m1/1, M1),
    memberchk(edge(M2, M1, EAttrs), Edges),
    (   memberchk(label=L, EAttrs), sub_string(L, _, _, _, "!")
    ->  Pruned = true
    ;   Pruned = false
    ).
test(view, [Class, Movable] == [call_graph_viewer, @on]) :-
    call_graph_view(test_call_graph_view:lr/1),
    get(@display?frames, find, @arg1?class_name == call_graph_viewer, F),
    get(F, class_name, Class),
    get(F, member, call_graph_window, W),
    get(W?xdot, movable_nodes, Movable),
    send(F, destroy).

test(overview_group, Label == "hub/0\n+10") :-
    model(Model),
    call_graph_term(Model, overview, _, [], ids(Ids, graph(_, Items, _))),
    memberchk(Id-(test_call_graph_view:hub/0), Ids),
    once(sub_item(Items, node(Id, Attrs))),
    memberchk(label=Label0, Attrs),
    atom_string(Label0, Label).
%   Expanding hub/0 shows c1/0 ... c8/0 and lr/1, which holds e/2.

test(overview_expand, Children == 9) :-
    model(Model),
    call_graph_term(Model, overview, _, [test_call_graph_view:hub/0],
                    ids(Ids, graph(_, Items, _))),
    memberchk(Id-(test_call_graph_view:hub/0), Ids),
    sub_item(Items, cluster(_, _, Nodes)),
    memberchk(node(Id, _), Nodes),
    !,
    aggregate_all(count, (member(node(N, _), Nodes), N \== Id), Children).
test(overview_tooltip, [Untipped, Tip] == [0, "hub/0 \u2192 lr/1\n1 call (right-click to show them)"]) :-
    model(Model),
    call_graph_term(Model, overview, _, [test_call_graph_view:hub/0],
                    ids(Ids, graph(_, _, Edges))),
    aggregate_all(count,
                  ( member(edge(_, _, A), Edges),
                    \+ memberchk(tooltip=_, A)
                  ), Untipped),
    node_id(Ids, hub/0, Hub),
    node_id(Ids, lr/1, LR),
    memberchk(edge(Hub, LR, Attrs), Edges),
    memberchk(tooltip=Tip0, Attrs),
    string(Tip0), Tip = Tip0.
test(summary_tooltip,
     Content == tip("lr/1", "Left recursive test predicate.",
                    [ "Recursion"-"Recursive",
                      "Called by"-"hub/0",
                      "Calls"-"e/2"
                    ], "")) :-
    node_tip(structure, lr/1, Content).
test(node_tooltip, Rows == [recursion(1)]) :-
    term(structure, -, Ids, Items, _),
    node_id(Ids, m1/1, Id),
    once(sub_item(Items, node(Id, Attrs))),
    memberchk(tooltip=tip(_, Rows), Attrs).
test(status_tooltip, Status == "Not called from the file") :-
    node_tip(structure, hub/0, tip(_, _, Pairs, _)),
    memberchk("Status"-Status, Pairs).
test(inlined, Status == "Calls are replaced by goal_expansion/2 when compiled") :-
    node_tip(structure, inl/0, tip(_, _, Pairs, _)),
    memberchk("Status"-Status, Pairs).
test(xref_hook, Status == "Hook: called from outside the file") :-
    node_tip(structure, attr_unify_hook/2, tip(_, _, Pairs, _)),
    memberchk("Status"-Status, Pairs).
test(group_tooltip, [Group, Hint] == ["1 predicate is only used through this one:\ng2/0", true]) :-
    node_tip(overview, g1/0, tip(_, _, Pairs, Note)),
    memberchk("Group"-Group, Pairs),
    truth(Note \== "", Hint).
test(name_list, [Lines, Long, More] == [4, false, true]) :-
    numlist(1, 17, Ns),
    findall(m:Name/1, (member(N, Ns), format(atom(Name), 'pred_~d', [N])),
            PIs),
    pce_call_graph:name_list(m, PIs, Text),
    split_string(Text, "\n", "", Parts),
    length(Parts, Lines),
    truth(( member(P, Parts), string_length(P, L), L > 51 ), Long),
    truth(sub_string(Text, _, _, _, "\u2026 and 2 more"), More).
test(name_order, Text == "a/0, b/0, '_x'/0") :-
    pce_call_graph:name_list(m, [m:'_x'/0, m:b/0, m:a/0, m:b/0], Text).
test(tip_graphical, Texts == ["Called by", "Calls",
                              "Left recursive test predicate.",
                              "Recursion", "Recursive", "e/2", "hub/0",
                              "lr/1"]) :-
    node_tip(structure, lr/1, Content),
    pce_call_graph:tip_graphical(Content, D),
    get(D?graphicals, find_all, message(@arg1, instance_of, text), Chain),
    chain_list(Chain, Ts),
    findall(S, ( member(T, Ts),
                 get(T, string, Str),
                 get(Str, value, A),
                 atom_string(A, S)
               ), Texts0),
    msort(Texts0, Texts),
    free(D).
test(lazy_node_tip, [condition(has_dot), Class == device]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, ids, Ids),
    node_id(Ids, lr/1, Id),
    get(W?xdot, member, Id, Node),
    get(Node, help_message, tag, Tip),
    get(Tip, class_name, Class),
    free(W).
test(background_labels, Labels == ['Extract utilities', 'Hide modules',
                                   'Include utilities', 'Show modules']) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, popup, P),
    findall(L,
            ( member(Modules-Utils, [@on-(@off), @off-(@on)]),
              send(W, slot, show_modules, Modules),
              send(W, slot, hide_utilities, Utils),
              send(W, update_background_popup, P),
              member(Item, [modules, utilities]),
              get(P, member, Item, MI),
              get(MI, label, L)
            ), Labels0),
    msort(Labels0, Labels),
    free(W).
test(structure_clusters, Clusters == [[m1/1, m2/1]]) :-
    model(Model),
    call_graph_term(Model, structure, _, [], ids(Ids, graph(_, Items, _))),
    findall(PIs,
            ( member(cluster(_, _, Nodes), Items),
              findall(PI, ( member(node(Id, _), Nodes),
                            memberchk(Id-(test_call_graph_view:PI), Ids)
                          ), PIs0),
              msort(PIs0, PIs)
            ), Clusters).

test(edge_calls, [Callee, LineOK] == [test_call_graph_view:lr/1, true]) :-
    model(Model),
    pce_call_graph:edge_calls(Model, structure, [],
                              test_call_graph_view:hub/0,
                              test_call_graph_view:lr/1,
                              [call(_, Callee, [Line])]),
    ( integer(Line) -> LineOK = true ; LineOK = false ).
test(module_edge_calls, Callee == pce_call_graph:call_graph_model/3) :-
    model(Model),
    pce_call_graph:edge_calls(Model, structure, [],
                              test_call_graph_view:model/1,
                              module(pce_call_graph), Calls),
    memberchk(call(_, Callee, _), Calls).
test(group_calls, Count == 11) :-
    model(Model),
    pce_call_graph:edge_calls(Model, overview, [],
                              test_call_graph_view:hub/0,
                              test_call_graph_view:hub/0, Calls),
    length(Calls, Count).
test(module_counts, Count == 1) :-
    model(Model),
    memberchk(((test_call_graph_view:model/1)-pce_call_graph)-Count,
              Model.external).
test(utilities, [Utils, ToU, ToH] == [[u], 0, 5]) :-
    Callers = [a, b, c, d, e],
    findall(node(N, []), member(N, [h, u, x, y|Callers]), Nodes),
    findall(edge(C, T, []), (member(C, Callers), member(T, [u, h])), E1),
    append(E1, [edge(h, x, []), edge(h, y, [])], Edges),
    pce_call_graph:hide_utilities(5, [], [], [], graph([], Nodes, Edges),
                                  graph(_, Items, Edges2)),
    findall(U, ( member(cluster(cluster_utilities, _, UNodes), Items),
                 member(node(U, _), UNodes)
               ), Utils),
    aggregate_all(count, member(edge(_, u, _), Edges2), ToU),
    aggregate_all(count, member(edge(_, h, _), Edges2), ToH).
test(edge_path, Path == [g1/0-g2/0, g2/0-shared/0]) :-
    model(Model),
    pce_call_graph:edge_paths(Model, overview, [],
                              test_call_graph_view:g1/0,
                              test_call_graph_view:shared/0,
                              [path(Hops, test_call_graph_view:shared/0)]),
    findall(P-Q, member(hop(_:P, _:Q, _), Hops), Path).
test(path_label, Label == "g1/0 \u2192 g2/0 \u2192 shared/0") :-
    model(Model),
    pce_call_graph:edge_paths(Model, overview, [],
                              test_call_graph_view:g1/0,
                              test_call_graph_view:shared/0, [Path]),
    pce_call_graph:path_label(Model, Path, Label0),
    atom_string(Label0, Label).
test(expand_to_show, Rep == test_call_graph_view:g2/0) :-
    model(Model),
    pce_call_graph:expand_to_show(Model, [], [test_call_graph_view:g2/0],
                                  Expanded),
    pce_call_graph:overview_representatives(Model, Expanded, Assoc),
    get_assoc(test_call_graph_view:g2/0, Assoc, Rep).
test(included_utility, [Clusters, ToU] == [[], 5]) :-
    Callers = [a, b, c, d, e],
    findall(node(N, []), member(N, [h, u, x, y|Callers]), Nodes),
    findall(edge(C, T, []), (member(C, Callers), member(T, [u, h])), E1),
    append(E1, [edge(h, x, []), edge(h, y, [])], Edges),
    pce_call_graph:hide_utilities(5, [u-(m:u/0), h-(m:h/0)], [m:u/0], [],
                                  graph([], Nodes, Edges),
                                  graph(_, Items, Edges2)),
    findall(C, member(cluster(C, _, _), Items), Clusters),
    aggregate_all(count, member(edge(_, u, _), Edges2), ToU).
test(manual_utility, [Utils, ToU] == [[x], 0]) :-
    findall(node(N, []), member(N, [h, x, y]), Nodes),
    Edges = [edge(h, x, []), edge(h, y, [])],
    pce_call_graph:hide_utilities(inf, [x-(m:x/0)], [], [m:x/0],
                                  graph([], Nodes, Edges),
                                  graph(_, Items, Edges2)),
    findall(U, ( member(cluster(cluster_utilities, _, UNodes), Items),
                 member(node(U, _), UNodes)
               ), Utils),
    aggregate_all(count, member(edge(_, x, _), Edges2), ToU).
test(extract_leaf, [condition(has_dot), [Before, Extracted, After] == [false, true, false]]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, ids, Ids),
    node_id(Ids, e/2, Id),
    get(W?xdot, member, Id, N0),
    truth(send(W, is_utility, N0), Before),
    send(W, can_extract, N0),
    send(W, extract_utility, N0),
    get(W?xdot, member, Id, N1),
    truth(send(W, is_utility, N1), Extracted),
    send(W, include_utility, N1),
    get(W?xdot, member, Id, N2),
    truth(send(W, is_utility, N2), After),
    free(W).
test(focus_group, [condition(has_dot),
                   [Labels, Shown] == [['Predicate properties',
                                        'Show callers and callees'],
                                       focus(test_call_graph_view:g1/0)]]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, overview),
    get(W?xdot, node_popup, P),
    findall(L, ( member(I, [focus, info]),
                 get(P, member, I, MI),
                 get(MI, label, L)
               ), Labels0),
    msort(Labels0, Labels),
    get(W, ids, Ids),
    node_id(Ids, g1/0, Id),
    get(W?xdot, member, Id, Node),
    send(W, focus_node, Node),
    get(W, shown, Shown),
    free(W).
test(group_clicks, [ condition(has_dot),
                     [Expanded, Collapsed, Shown] ==
                     [ [test_call_graph_view:g1/0], [],
                       focus(test_call_graph_view:g1/0) ] ]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, overview),
    send(W, slot, expanded, []),
    send(W, render),
    get(W, ids, Ids),
    node_id(Ids, g1/0, Id),
    get(W?xdot, member, Id, N0),
    send(W, clicked, N0),               % expand the group
    get(W, expanded, Expanded),
    atom_concat(cluster_, Id, CId),
    get(W?xdot, member, CId, C),
    send(W, clicked, C),                % the cluster collapses it
    get(W, expanded, Collapsed),
    send(W, slot, expanded, Expanded),
    send(W, render),
    get(W?xdot, member, Id, N1),
    send(W, clicked, N1),               % the predicate in the cluster
    get(W, shown, Shown),
    free(W).
%   ->back returns to the summary as it was before the click, with the
%   group still expanded; Backspace does the same.

test(back, [ condition(has_dot),
             [Shown1, Depth, Shown2, Expanded, Empty, Shown3] ==
             [ focus(test_call_graph_view:g1/0), 1,
               overview, [test_call_graph_view:g1/0], [],
               overview ] ]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, overview),
    send(W, slot, expanded, [test_call_graph_view:g1/0]),
    send(W, render),
    get(W, ids, Ids),
    node_id(Ids, g1/0, Id),
    get(W?xdot, member, Id, N),
    send(W, clicked, N),
    get(W, shown, Shown1),
    get(W, history, History),
    length(History, Depth),
    send(W, back),
    get(W, shown, Shown2),
    get(W, expanded, Expanded),
    get(W, history, Empty),
    get(W?xdot, member, Id, N2),
    send(W, clicked, N2),
    new(Ev, event('BS', W)),            % Backspace goes back as well
    send(W, event, Ev),
    get(W, shown, Shown3),
    free(W).
%   Showing the view that is shown changes nothing, so a second click
%   on a predicate does not take a second Back.  Forward undoes Back
%   until the user goes elsewhere.

test(same_view_once, [condition(has_dot), Depth == 1]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, overview),
    send(W, show, focus(test_call_graph_view:g1/0)),
    send(W, show, focus(test_call_graph_view:g1/0)),
    get(W, history, History),
    length(History, Depth),
    free(W).
test(forward, [ condition(has_dot),
                [Back, Forward, Future] ==
                [overview, focus(test_call_graph_view:g1/0), []] ]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, overview),
    send(W, show, focus(test_call_graph_view:g1/0)),
    send(W, back),
    get(W, shown, Back),
    send(W, forward),
    get(W, shown, Forward),
    send(W, back),
    send(W, show, sccs),
    get(W, future, Future),
    free(W).

%   The toolbar says what can be done: Back only with a view to go back
%   to, the shown view selected and the module and utility switches
%   only for the full graph and its summary.  Clicking a tool does what
%   it says.

test(toolbar, [ condition(has_dot),
                [ Back0, Back1, Selected, Modules, Shown ] ==
                [ @off, @on, [sccs], @off, overview ] ]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, overview),
    get(W, toolbar, TB),
    get(TB, tool, back, B),
    get(B, is_active, Back0),
    send(W, show, sccs),
    send(W, finish_transition),
    get(B, is_active, Back1),
    findall(V, ( member(V, [overview, structure, sccs]),
                 get(TB, tool, V, T),
                 get(T, member, selection, Sel),
                 get(Sel, displayed, @on)
               ), Selected),
    get(TB, tool, modules, M),
    get(M, is_active, Modules),
    send(B, execute),
    get(W, shown, Shown),
    free(W).
test(zoom_tool, [condition(has_dot), true(Z1 > Z0)]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    send(W, finish_transition),
    scale(W, Z0),
    get(W?toolbar, tool, zoom_in, T),
    send(T, execute),
    scale(W, Z1),
    free(W).

%   The export tool opens its popup through a popup_gesture: only that
%   ->execute's the item chosen in it.  Opening the popup by hand showed
%   the menu, but choosing a format did nothing.

test(export_tool, [ condition(has_dot),
                    [Receiver, Selector, Formats] == [W, export_as, [pdf, svg]]
                  ]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W?toolbar, tool, export, T),
    get(T?all_recognisers, find, message(@arg1, instance_of, popup_gesture),
        G),
    get(G, popup, P),
    get(P, message, Msg),
    get(Msg, receiver, Receiver),
    get(Msg, selector, Selector),
    get(P?members, map, @arg1?value, FC),
    chain_list(FC, Formats),
    free(W).

scale(W, Z) :-
    get(W?xdot, transform, T),
    (   T == @nil
    ->  Z = 1
    ;   get(T, xx, Z)
    ).

%   The legend is the call graph of a file whose predicates are named
%   after how they are shown.  Check that they are.

test(legend, [ condition(has_dot),
               [Statuses, Utilities, Help] ==
               [ [ exported-"Exported", hook-"Hook: called from outside the file",
                   inlined-"Calls are replaced by goal_expansion/2 when compiled",
                   not_called-"Not called from the file"
                 ],
                 [utility],
                 true
               ] ]) :-
    new(F, call_graph_legend),
    get(F, member, call_graph_window, W),
    get(W, model, Model),
    get(W, ids, Ids),
    findall(Name-Status,
            ( member(Name, [exported, hook, inlined, not_called]),
              memberchk(_-(pce_call_graph_legend:Name/0), Ids),
              pce_call_graph:structure_node_attrs(
                  Model, pce_call_graph_legend:Name/0, Attrs),
              memberchk(tooltip=tip(PI, Rows), Attrs),
              pce_call_graph:tip_content(Model, PI, Rows,
                                         tip(_, _, Pairs, _)),
              memberchk("Status"-Status, Pairs)
            ), Statuses),
    get(W, utilities, UIds),
    findall(U, ( member(UId, UIds),
                 memberchk(UId-(pce_call_graph_legend:U/0), Ids)
               ), Utilities),
    truth(get(F, member, picture, _), Help),
    send(F, destroy).
test(edge_popup, [condition(has_dot), Labels == ["Call hub/0 \u2192 lr/1"]]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, ids, Ids),
    memberchk(HubId-(test_call_graph_view:hub/0), Ids),
    memberchk(LrId-(test_call_graph_view:lr/1), Ids),
    get(W?xdot?graphicals, find,
        and(message(@arg1, instance_of, graphviz_edge),
            @arg1?tail == HubId, @arg1?head == LrId), E),
    get(E, popup, P),
    send(P, update, E),
    get(P?members, map, @arg1?label?value, Chain),
    chain_list(Chain, Labels0),
    maplist(call_label, Labels0, Labels),
    free(W).

test(export_menu, [Label, Items] == ['Export as', [pdf-'PDF', svg-'SVG']]) :-
    new(W, call_graph_window),
    get(W, popup, P),
    get(P, member, export_as, MI),
    get(MI, label, Label),
    get(MI, popup, EP),
    get(EP?members, map, create(tuple, @arg1?value, @arg1?label), Chain),
    chain_list(Chain, Tuples),
    findall(V-L, ( member(T, Tuples),
                   get(T, first, V),
                   get(T, second, L)
                 ), Items),
    free(W).
test(edit_items, [ condition(has_dot),
                   [Module, Pred, Files] == [true, true, [File]]
                 ]) :-
    module_property(test_call_graph_view, file(File)),
    call_graph_model([files(File)], [], Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, ids, Ids),
    memberchk(MId-module(lists), Ids),
    node_id(Ids, lr/1, PId),
    get(W?xdot, member, MId, MNode),
    get(W?xdot, member, PId, PNode),
    truth(send(W, can_edit, MNode), Module),
    truth(send(W, can_edit, PNode), Pred),
    get(W, files, Files),
    free(W).
test(edit_menu, Label == 'Edit') :-
    new(W, call_graph_window),
    get(W, popup, P),
    get(P, member, edit_file, MI),
    get(MI, label, Label),
    free(W).
test(export_file_name, Names == ['g.pdf', 'g.svg', 'g.PDF', 'g.v1.svg']) :-
    findall(N, ( member(F0-Fmt, [g-pdf, 'g.svg'-svg, 'g.PDF'-pdf,
                                 'g.v1'-svg]),
                 xdot:export_file_name(F0, Fmt, N)
               ), Names).
test(export_svg, [condition(has_dot), Svg == true]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    tmp_file(graph, File),
    send(W, export, File, svg),
    read_file_to_string(File, Text, []),
    delete_file(File),
    truth(sub_string(Text, _, _, _, "<svg"), Svg),
    free(W).

%   node_tip(+View, +PI, -Content)
%
%   Content is the tooltip of the node of PI in View (see tip_content/4).

node_tip(View, PI, Content) :-
    model(Model),
    call_graph_term(Model, View, -, [], ids(Ids, graph(_, Items, _))),
    node_id(Ids, PI, Id),
    once(sub_item(Items, node(Id, Attrs))),
    memberchk(tooltip=tip(QPI, Rows), Attrs),
    pce_call_graph:tip_content(Model, QPI, Rows, Content).

test(db_popup, [condition(has_dot),
                Labels == ["Assert store/1 in put/1",
                           "Retract store/1 in put/1"]]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, ids, Ids),
    node_id(Ids, put/1, Put),
    node_id(Ids, store/1, Store),
    get(W?xdot?graphicals, find,
        and(message(@arg1, instance_of, graphviz_edge),
            @arg1?tail == Put, @arg1?head == Store), E),
    get(E, popup, P),
    send(P, update, E),
    get(P?members, map, @arg1?label?value, Chain),
    chain_list(Chain, Labels0),
    maplist(call_label, Labels0, Labels1),
    msort(Labels1, Labels),
    free(W).

test(data_popup, [condition(has_dot),
                  Labels == ["Read test_call_graph_view:test_level in level/1"]]) :-
    model(Model),
    new(W, call_graph_window),
    send(W, model, Model),
    send(W, show, structure),
    get(W, ids, Ids),
    node_id(Ids, level/1, Level),
    memberchk(SId-data(_), Ids),
    get(W?xdot?graphicals, find,
        and(message(@arg1, instance_of, graphviz_edge),
            @arg1?tail == Level, @arg1?head == SId), E),
    get(E, popup, P),
    send(P, update, E),
    get(P?members, map, @arg1?label?value, Chain),
    chain_list(Chain, Labels0),
    maplist(call_label, Labels0, Labels),
    free(W).

call_label(Label0, Label) :-            % strip " at line N"
    sub_atom(Label0, B, _, _, ' at line '),
    !,
    sub_string(Label0, 0, B, _, Label).

truth(Goal, Truth) :-
    (   call(Goal)
    ->  Truth = true
    ;   Truth = false
    ).

has_dot :-
    absolute_file_name(path(dot), _, [access(execute), file_errors(fail)]).

sub_item(Items, Item) :-
    member(I, Items),
    (   I = Item
    ;   I = cluster(_, _, Sub),
        sub_item(Sub, Item)
    ).

:- end_tests(call_graph_view).
