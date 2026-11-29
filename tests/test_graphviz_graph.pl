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

:- module(test_graphviz_graph, [test_graphviz_graph/0]).
:- encoding(utf8).

/** <module> Test library(graphviz_graph) and library(focus_graph)
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).
:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(xdot)).
:- use_module(library(graphviz_graph)).
:- use_module(library(focus_graph)).
:- use_module(library(graphviz_layout)).

test_graphviz_graph :-
    run_tests([ graphviz_graph,
                focus_graph,
                graphviz_layout,
                movable_nodes
              ]).

has_dot :-
    absolute_file_name(path(dot), _, [access(execute), file_errors(fail)]).

graph(graph([ graph([rankdir='LR']),
              node([shape=box, style=filled, fillcolor=yellow])
            ],
            [ node(a, [label="A \"x\""]),
              cluster(cluster_1, [label=scc, color=red],
                      [ node(b, [tooltip=bee]),
                        node(c, [shape=ellipse, style=dashed])
                      ])
            ],
            [ edge(a, b, [label="2×"]),
              edge(b, c, [style=dashed, color=blue]),
              edge(c, b, [])
            ])).

:- begin_tests(graphviz_graph).

test(dot, Lines == [ "digraph g {",
                     "  graph [rankdir=\"LR\"];",
                     "  node [shape=\"box\" style=\"filled\" fillcolor=\"yellow\"];",
                     "  \"a\" [label=\"A \\\"x\\\"\"];",
                     "  subgraph \"cluster_1\" {",
                     "    label=\"scc\";",
                     "    color=\"red\";",
                     "  \"b\" [tooltip=\"bee\"];",
                     "  \"c\" [shape=\"ellipse\" style=\"dashed\"];",
                     "  }",
                     "  \"a\" -> \"b\" [label=\"2×\"];",
                     "  \"b\" -> \"c\" [style=\"dashed\" color=\"blue\"];",
                     "  \"c\" -> \"b\" [];",
                     "}",
                     ""
                   ]) :-
    graph(G),
    graphviz_graph_dot(G, Dot),
    split_string(Dot, "\n", "", Lines).

test(graphicals, [ condition(has_dot),
                   [Fill, Shape, Texture, InCluster, Edges, Placed] ==
                   [yellow, ellipse, dashed, cluster_1, 3, true]
                 ]) :-
    graph(G),
    new(F, graphviz_figure),
    graphviz_graph_display(F, G),
    get(F, member, b, B),
    get(B, outline, BO),
    get(BO?fill, name, Fill),
    get(F, member, c, C),
    get(C, outline, CO),
    get(CO?class, name, Shape),
    get(CO, texture, Texture),
    get(C?cluster, name, InCluster),
    get(F?graphicals, find_all,
        message(@arg1, instance_of, graphviz_edge), EdgeChain),
    get(EdgeChain, size, Edges),
    get(F, member, a, A),
    (   get(A, x, AX), get(B, x, BX), AX < BX
    ->  Placed = true
    ;   Placed = false
    ),
    free(F).

test(markup_tooltip_dot, Line == "  \"a\" [tooltip=\"x < y\"];") :-
    graphviz_graph_dot(graph([], [node(a, [tooltip=markup("<b>x</b> &lt; y")])],
                             []), Dot),
    split_string(Dot, "\n", "", Lines),
    member(Line, Lines),
    sub_string(Line, _, _, _, tooltip),
    !.
test(markup_tooltip, [condition(has_dot), [Class, Text] == [markup, "<b>x</b>"]]) :-
    new(F, graphviz_figure),
    graphviz_graph_display(F, graph([], [node(a, [tooltip=markup("<b>x</b>")])],
                                    [])),
    get(F, member, a, A),
    get(A, help_message, tag, Msg),
    get(Msg, class_name, Class),
    get(Msg, value, Text0),
    atom_string(Text0, Text),
    free(F).

%   A graphical(Closure) tooltip is made when it is first asked for and
%   kept.  Graphviz does not get it.

test(lazy_tooltip, [ condition(has_dot),
                     [Before, Class, Same, Calls] == [0, text, true, 1] ]) :-
    flag(tip_calls, _, 0),
    new(F, graphviz_figure),
    graphviz_graph_display(
        F, graph([], [node(a, [tooltip=graphical(test_graphviz_graph:tip)])],
                 [])),
    flag(tip_calls, Before, Before),
    get(F, member, a, A),
    get(A, help_message, tag, T1),
    get(A, help_message, tag, T2),
    get(T1, class_name, Class),
    truth(T1 == T2, Same),
    flag(tip_calls, Calls, Calls),
    free(F).
test(lazy_tooltip_dot, Dot == "  \"a\" [];") :-
    graphviz_graph_dot(graph([], [node(a, [tooltip=graphical(tip)])], []),
                       Dot0),
    split_string(Dot0, "\n", "", Lines),
    member(Dot, Lines),
    sub_string(Dot, _, _, _, "\"a\""),
    !.

:- end_tests(graphviz_graph).

tip(T) :-
    flag(tip_calls, N, N+1),
    new(T, text(tip)).

truth(Goal, true) :- call(Goal), !.
truth(_, false).

% A small graph for focus_graph/5: f is the focus, called by u1..u3
% and calling d1, which calls d2.

:- public rel/3.

rel(up, f, [relative(10, u1, x), relative(1, u2, y), relative(1, u3, z)]) :- !.
rel(down, f, [relative(5, d1, a)]) :- !.
rel(down, d1, [relative(5, d2, b), relative(1, f, c)]) :- !.
rel(_, _, []).

:- begin_tests(focus_graph).

test(nodes, [Nodes, Edges] ==
     [ [f, u1, u2, u3, d1, d2],
       [ edge(u1, f, 10, x), edge(u2, f, 1, y), edge(u3, f, 1, z),
         edge(f, d1, 5, a), edge(d1, d2, 5, b), edge(d1, f, 1, c)
       ]
     ]) :-
    focus_graph(rel, f, limits(2, 2, 6, 12, 30), Nodes, Edges).
test(prune, Nodes == [f, u1, d1, d2]) :-
    focus_graph(rel, f, limits(2, 2, 2, 12, 30), Nodes, _).
test(max_nodes, Nodes == [f, u1, u2, u3, d1]) :-
    focus_graph(rel, f, limits(2, 2, 6, 12, 5), Nodes, _).
test(hidden, [N, W] == [2, 2]) :-
    focus_hidden(rel, up, f, [f, u1, d1], N, W).
test(show_all, Nodes == [f, u1, u2, u3]) :-
    focus_show_all(rel, [up-f], [f, u1], Nodes).

:- end_tests(focus_graph).

% Three nodes on a row: the edge from a to b must go around c.

row_graph(Fixed,
          graph([splines=true],
                [ node(a, size(40,20), [pos=point(0,0)]),
                  node(b, size(40,20), [pos=point(200,0)]),
                  node(c, size(40,20), CAttrs)
                ],
                [ edge(a, b, []) ])) :-
    (   Fixed == true
    ->  CAttrs = [pos=point(100,0)]
    ;   CAttrs = []
    ).

place(Layout, Id, point(X, Y)) :-
    Layout = layout(_, Places, _),
    memberchk(node(Id, point(X0, Y0)), Places),
    X is round(X0),
    Y is round(Y0).

around(Layout) :-
    Layout = layout(_, _, [edge(a, b, route(Points, _, _, _))]),
    member(point(_, Y), Points),
    abs(Y) > 10,
    !.

:- begin_tests(graphviz_layout, [condition(has_neato)]).

test(fixed, [A, B, C, Around] == [point(0,0), point(200,0), point(100,0), true]) :-
    row_graph(true, G),
    graphviz_layout(G, L, [engine(nop2)]),
    place(L, a, A), place(L, b, B), place(L, c, C),
    ( around(L) -> Around = true ; Around = false ).
test(fixed_process, [A, Around] == [point(0,0), true]) :-
    row_graph(true, G),
    graphviz_layout(G, L, [engine(nop2), backend(process)]),
    place(L, a, A),
    ( around(L) -> Around = true ; Around = false ).
test(partly_fixed, [A, B] == [point(0,0), point(200,0)]) :-
    row_graph(false, G),
    graphviz_layout(G, L, [engine(neato)]),
    place(L, a, A), place(L, b, B).

%   nop2 does not place clusters; the library leaves their bounding box
%   uninitialised.

test(fixed_cluster, Clusters == []) :-
    graphviz_layout(graph([],
                          [ cluster(cl, [], [node(a, size(20,20), [pos=point(0,0)])]),
                            node(b, size(20,20), [pos=point(100,0)])
                          ],
                          [edge(a, b, [])]),
                    layout(_, Places, _), [engine(nop2)]),
    findall(C, member(cluster(C, _, _), Places), Clusters).

:- end_tests(graphviz_layout).

has_neato :-
    absolute_file_name(path(neato), _,
                       [access(execute), file_errors(fail)]).

%   A figure with nodes a, b and c, laid out from left to right, in a
%   picture.  The edge goes from a to b.

movable_figure(P, F) :-
    new(P, picture),
    new(F, graphviz_figure),
    send(F, movable_nodes, @on),
    send(P, display, F),
    graphviz_graph_display(F,
                           graph([graph([rankdir='LR'])],
                                 [node(a, []), node(b, []), node(c, [])],
                                 [edge(a, b, [])])).

centre(F, Name, point(X, Y)) :-
    get(F, member, Name, N),
    get(N?area, center, point(X, Y)).

route_bends(F) :-
    get(F?graphicals, find, message(@arg1, instance_of, graphviz_edge), E),
    get(E?graphicals, find_all, message(@arg1, instance_of, bezier_curve),
        Curves),
    chain_list(Curves, Cs),
    centre(F, a, point(_, AY)),
    member(C, Cs),
    get(C, control1, point(_, Y)),
    abs(Y-AY) > 10,
    !.

post(F, Name, Id, DX, DY) :-
    get(F, member, Name, N),
    get(N?area, center, point(X, Y)),
    get(F, window, W),
    EX is X+DX, EY is Y+DY,
    new(Ev, event(Id, W, EX, EY)),
    send(Ev, post, N).

:- begin_tests(movable_nodes, [condition(has_neato)]).

test(reroute, [Kept, Bends] == [true, true]) :-
    movable_figure(P, F),
    centre(F, a, point(AX, AY)),
    get(F, member, b, B),
    get(F, member, c, C),
    BX is AX+300,
    MX is AX+150,
    send(B, center, point(BX, AY)),
    send(C, center, point(MX, AY)),     % in the way of a -> b
    centre(F, a, A0),
    send(F, reroute),
    centre(F, a, A1),
    ( A0 == A1 -> Kept = true ; Kept = false ),
    ( route_bends(F) -> Bends = true ; Bends = false ),
    free(P).
test(drag, [Moved, Called, Routed] == [true, a, true]) :-
    movable_figure(P, F),
    send(F, node_moved, message(@prolog, nb_setval, moved, @arg1?name)),
    nb_setval(moved, none),
    centre(F, a, point(X0, Y0)),
    get(F, member, a, A),
    get(F, window, W),
    send(event(ms_left_down, W, X0, Y0), post, A),
    send(event(ms_left_drag, W, X0+30, Y0+40), post, A),
    send(event(ms_left_up, W, X0+30, Y0+40), post, A),
    centre(F, a, point(X1, Y1)),
    ( X1-X0 =:= 30, Y1-Y0 =:= 40 -> Moved = true ; Moved = false ),
    nb_getval(moved, Called),
    % graphviz clips the edge at the border of a; a straight line made
    % while dragging starts in its centre
    get(F?graphicals, find, message(@arg1, instance_of, graphviz_edge), E),
    get(E?graphicals, find, message(@arg1, instance_of, bezier_curve), B),
    get(B, start, point(SX, SY)),
    (   abs(SX-X1) + abs(SY-Y1) > 2
    ->  Routed = true
    ;   Routed = false
    ),
    free(P).
test(click, [Clicked, Kept] == [c, true]) :-
    movable_figure(P, F),
    send(F, node_clicked, message(@prolog, nb_setval, clicked, @arg1?name)),
    nb_setval(clicked, none),
    centre(F, c, C0),
    post(F, c, ms_left_down, 0, 0),
    post(F, c, ms_left_drag, 2, 1),     % less than drag_distance
    post(F, c, ms_left_up, 2, 1),
    centre(F, c, C1),
    ( C0 == C1 -> Kept = true ; Kept = false ),
    nb_getval(clicked, Clicked),
    free(P).

test(cluster_frame, Inside == true) :-
    new(P, picture),
    new(F, graphviz_figure),
    send(F, movable_nodes, @on),
    send(P, display, F),
    graphviz_graph_display(F,
                           graph([],
                                 [ cluster(cluster_1, [label=c1],
                                           [node(a, []), node(b, [])]),
                                   node(c, [])
                                 ],
                                 [edge(a, b, []), edge(b, c, [])])),
    get(F, member, a, A),
    get(A?area, center, point(X, Y)),
    send(A, center, point(X-200, Y-100)),
    send(F, reroute),
    get(F, member, cluster_1, C),
    get(C, member, frame, Frame),
    get(Frame, area, FA),
    get(A, area, AA),
    (   send(FA, inside, AA)
    ->  Inside = true
    ;   Inside = false
    ),
    free(P).

:- end_tests(movable_nodes).
