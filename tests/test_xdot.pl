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
:- module(test_xdot, [test_xdot/0]).
:- encoding(utf8).

/** <module> Test library(xdot)

Run with:

    swipl -g test_xdot -t halt packages/xpce/tests/test_xdot.pl
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(xdot)).
:- use_module(library(tab_frame), []).    % split_handle
:- use_module(library(graphviz_graph), [graphviz_graph_display/2]).

test_xdot :-
    run_tests([ xdot_labels,
                xdot_transition,
                xdot_toolbar,
                xdot_search,
                xdot_separate
              ]).

:- begin_tests(xdot_labels, [condition(has_dot)]).

%   Graphviz places an edge label beside the centre line of the edge,
%   regardless of the width of the line and its arrows.  The label is
%   drawn last, on a rounded, translucent box of the background, so
%   they cannot hide it.

test(label_on_top, Last == "10×") :-
    graph("digraph { a -> b [label=\"10×\" penwidth=5] }", W, E),
    get(E?graphicals, tail, T),
    get(T, string, S),
    get(S, value, Last0),
    atom_string(Last0, Last),
    free(W).
test(label_background, [ RGB == WRGB, Alpha == 160, true(Radius > 0),
                         Behind == true, Covers == true ]) :-
    graph("digraph { a -> b [label=\"10×\"] }", W, E),
    label(E, T),
    label_box(E, B),
    get(B, fill, BG),
    rgb(BG, RGB),
    get(BG, alpha, Alpha),
    get(B, radius, Radius),
    get(W, background, WBG),
    rgb(WBG, WRGB),
    (   get(E?graphicals, index, B, IB),
        get(E?graphicals, index, T, IT),
        IB =:= IT - 1
    ->  Behind = true
    ;   Behind = false
    ),
    (   get(B?area, union, T?area, U),
        send(U, equal, B?area)
    ->  Covers = true
    ;   Covers = false
    ),
    free(W).
test(graph_background, RGB == YRGB) :-
    graph("digraph { bgcolor=yellow; a -> b [label=\"10×\"] }", W, E),
    label_box(E, B),
    get(B, fill, BG),
    rgb(BG, RGB),
    get(@pce, convert, yellow, colour, Y),
    rgb(Y, YRGB),
    free(W).
test(transparent_labels, fail) :-
    get(class(xdot), class_variable, edge_label_alpha, CV),
    get(CV, value, Old),
    setup_call_cleanup(
        send(CV, value, 0),
        ( graph("digraph { a -> b [label=\"10×\"] }", W, E),
          call_cleanup(label_box(E, _), free(W))
        ),
        send(CV, value, Old)).

%   Hovering the label of an edge highlights the edge and its nodes as
%   hovering a node does; moving off the label restores them.

test(hover_label, [ [A1, B1, Line1, A2, Line2] ==
                    [red, red, red, Orig, OrigLine]
                  ]) :-
    graph("digraph { a -> b [label=\"10×\"] }", W, E),
    get(W, xdot, X),
    shape_colour(X, a, Orig),
    line_colour(E, OrigLine),
    label(E, T),
    get(T, display_position, point(TX, TY)),
    get(T, size, size(TW, TH)),
    CX is TX + TW//2, CY is TY + TH//2,
    ignore(send(event(loc_move, W, CX, CY), post, E)),
    shape_colour(X, a, A1),
    shape_colour(X, b, B1),
    line_colour(E, Line1),
    ignore(send(event(loc_move, W, 0, 0), post, E)),
    shape_colour(X, a, A2),
    line_colour(E, Line2),
    free(W).

shape_colour(X, Node, Colour) :-
    get(X, member, Node, N),
    get(N?graphicals, find, not(message(@arg1, instance_of, text)), S),
    get(S?colour, name, Colour).

line_colour(E, Colour) :-
    get(E?graphicals, find, message(@arg1, instance_of, bezier_curve), C),
    get(C?colour, name, Colour).

%   Home fits the graph again after it was zoomed.

test(home_fits, [Zoomed, Fitted] == [true, true]) :-
    graph("digraph { a -> b [label=\"x\"] }", W, _),
    send(W, fit),
    get(W?xdot, transform, T0),
    transform_list(T0, Fit),
    send(W?xdot, transform, transform(0.0, 0.3)),
    get(W?xdot, transform, T1),
    transform_list(T1, Small),
    ( Small \== Fit -> Zoomed = true ; Zoomed = false ),
    new(Ev, event(cursor_home, W)),
    send(W, event, Ev),
    get(W?xdot, transform, T2),
    transform_list(T2, Again),
    ( Again == Fit -> Fitted = true ; Fitted = Again-Fit ),
    free(W).

:- end_tests(xdot_labels).

%   A window that shows graphicals laid out by graphviz, as the call
%   graph, profiler and IDG viewers do.

:- pce_begin_class(test_graphical_window, xdot_window).
class_variable(renderer, {xdot,graphicals}, graphicals).
:- pce_end_class(test_graphical_window).

%   show(+Window, +Edges)
%
%   Show the graph of Edges, a list From-To of labels, as a viewer does
%   it: the node names are numbers, so a node is found again by its
%   label.

show(W, Edges) :-
    findall(L, (member(F-T, Edges), (L = F ; L = T)), Ls0),
    sort(Ls0, Ls),
    findall(L-Id, (nth0(I, Ls, L), format(atom(Id), 'n~w_~w', [I, L])),
            Ids),
    findall(node(Id, [label=L]), member(L-Id, Ids), Nodes),
    findall(edge(FI, TI, []),
            ( member(F-T, Edges),
              memberchk(F-FI, Ids),
              memberchk(T-TI, Ids)
            ), GEdges),
    get(W, xdot, X),
    graphviz_graph_display(X, graph([], Nodes, GEdges)).

node(W, Label, Node) :-
    get(W?xdot?graphicals, find,
        and(message(@arg1, instance_of, graphviz_node),
            @arg1?layout_key == Label), Node).

view_center(W, Label, point(X, Y)) :-
    node(W, Label, Node),
    get(Node, center, point(FX, FY)),
    get(W, xdot, F),
    xdot:figure_to_view(F, FX, FY, X0, Y0),
    X is round(X0), Y is round(Y0).

graph_window(W) :-
    new(W, test_graphical_window),
    send(W, size, size(400, 300)),
    show(W, [a-b]),
    send(W, fit).

:- begin_tests(xdot_transition, [condition(has_dot)]).

%   After the user zoomed, the zoom is kept and the node nearest to the
%   centre stays where it is on the screen.

test(keeps_place, [ true(abs(X1-X0) =< 1), true(abs(Y1-Y0) =< 1),
                    Scale == 2 ]) :-
    graph_window(W),
    send(W?xdot, transform, transform(0.0, 2)),
    view_center(W, b, point(X0, Y0)),
    show(W, [x-a, a-b, b-c, b-d]),
    send(W, transition),
    send(W, finish_transition),
    view_center(W, b, point(X1, Y1)),
    get(W?xdot?transform, xx, Scale),
    free(W).

%   A graph that was fitted is fitted again.

test(fits_again, true) :-
    graph_window(W),
    show(W, [x-a, a-b, b-c]),
    send(W, transition),
    send(W, finish_transition),
    send(W, is_fitted),
    free(W).

%   While they move, the nodes that were there start where they were
%   and the rest of the graph is hidden.  When done, everything is
%   where the layout put it.

test(animates, [ [Start, EdgeDuring, NewDuring, EdgeAfter, NewAfter] ==
                 [true, @off, @off, @on, @on] ]) :-
    graph_window(W),
    send(W?xdot, transform, transform(0.0, 2)),
    view_center(W, a, Old),
    show(W, [x-a, a-b]),
    node(W, a, A),
    get(A, center, End),
    send(W, transition),
    view_center(W, a, Now),
    ( Now == Old -> Start = true ; Start = Now-Old ),
    get(W?xdot?graphicals, find, message(@arg1, instance_of, graphviz_edge),
        E),
    get(E, displayed, EdgeDuring),
    node(W, x, X),
    get(X, displayed, NewDuring),
    send(W, finish_transition),
    get(E, displayed, EdgeAfter),
    get(X, displayed, NewAfter),
    get(A, center, End1),
    get(End, x, EX), get(End1, x, EX),
    free(W).

%   A click that changes the graph keeps what was clicked where it was
%   on the screen, also if it is not the node nearest to the centre.
%   When the graph has settled, a halo shows it, which fades away.

test(keeps_clicked, [ Clicked == e,
                      true(abs(X1-X0) =< 1), true(abs(Y1-Y0) =< 1) ]) :-
    clicked_window(W),
    view_center(W, e, point(X0, Y0)),
    click(W, e),
    nb_getval(test_xdot_clicked, Clicked),
    send(W, finish_transition),
    view_center(W, e, point(X1, Y1)),
    free(W).
test(no_halo, fail) :-                  % nothing was clicked
    clicked_window(W),
    show_more(W),
    send(W, finish_transition),
    call_cleanup(get(W?xdot, member, highlight, _), free(W)).
test(halo, [ Around == true, Faded == true ]) :-
    clicked_window(W),
    click(W, e),
    send(W, finish_transition),
    get(W?xdot, member, highlight, Halo),
    node(W, e, E),
    (   get(Halo?area, union, E?area, U),
        send(U, equal, Halo?area)
    ->  Around = true
    ;   Around = false
    ),
    forall(between(1, 1000, _), send(W, halo_step)),
    (   get(W?xdot, member, highlight, _)
    ->  Faded = false
    ;   Faded = true
    ),
    free(W).

:- end_tests(xdot_transition).

clicked_window(W) :-
    graph_window(W),
    show(W, [a-b, a-c, a-d, a-e]),
    send(W, transition),
    send(W, finish_transition),
    send(W?xdot, transform, transform(0.0, 1.5)),
    send(W?xdot, node_clicked,
         message(@prolog, show_more, W)).

show_more(W) :-
    show(W, [a-b, a-c, a-d, a-e, e-f, e-g, e-h, e-i, c-j, j-k]),
    get(W?xdot, previous_layout, layout(_, _, _, _, Clicked)),
    nb_setval(test_xdot_clicked, Clicked),
    send(W, transition).

%   click(+Window, +Label)
%
%   Click the node Label as the user does.

click(W, Label) :-
    node(W, Label, N),
    view_center(W, Label, point(VX, VY)),
    send(event(ms_left_down, W, VX, VY), post, N),
    send(event(ms_left_up, W, VX, VY), post, N).

%   Expanding a node into a cluster that is laid out separately leaves
%   the order of the other nodes as it was.

%   The toolbar floats in the upper-right corner, left of the grip that
%   a pane shows there.

:- begin_tests(xdot_toolbar).

test(clear_of_grip, [ true(TX+TW =< GX), true(TX+TW > VW-60) ]) :-
    new(W, xdot_window),
    send(W, size, size(500, 300)),
    get(W, view_tools, Tools),
    send(W, toolbar, Tools),
    send(W, display_fixed, new(G, split_handle)),
    send(G, place, W),
    send(W, resize),
    get(W, toolbar, TB),
    get(TB, area, area(TX, _, TW, _)),
    get(G, x, GX),
    get(W, visible, area(_, _, VW, _)),
    free(W).

:- end_tests(xdot_toolbar).

%   Typing in the search field marks the nodes whose label holds every
%   word typed, dims the rest and zooms in on them.  Tab steps through
%   the matches.  Enter closes the field and keeps the view while the
%   marks fade away; Escape closes it and restores the view.

:- begin_tests(xdot_search, [condition(has_dot)]).

test(marks, [ [Matches, Count, Marks] == [[alpha, alphabet], "2", 2],
              true(Dimmed < 1) ]) :-
    search_window(W),
    type(W, "alpha"),
    matches(W, Matches),
    count(W, Count),
    node(W, beta, B),
    get(B, opacity, Dimmed),
    marks(W, Marks),
    free(W).
test(words, Matches == [alphabet]) :-
    search_window(W),
    type(W, "BET al"),
    matches(W, Matches),
    free(W).
test(none, [ [Count, Colour] == ["none", red] ]) :-
    search_window(W),
    type(W, "zz"),
    count(W, Count),
    search_item(W, I),
    get(I?text_item?value_text?colour, name, Colour),
    free(W).
test(step, [ [Count, Current] == ["2/2", alphabet] ]) :-
    search_window(W),
    type(W, "alpha"),
    key(W, 9),
    key(W, cursor_down),
    key(W, cursor_up),
    key(W, 9),
    count(W, Count),
    get(W?xdot?graphicals, find,
        and(@arg1?name == search_mark, @arg1?pen == 3), Mark),
    get(Mark, attribute, mark_for, Gr),
    get(Gr, layout_key, Current),
    free(W).
test(escape, [ [Same, Marks, Open] == [true, 0, false],
               true(Opacity =:= 1) ]) :-
    search_window(W),
    get(W, view_state, Before),
    type(W, "alpha"),
    key(W, 27),
    get(W, view_state, After),
    ( After == Before -> Same = true ; Same = false ),
    marks(W, Marks),
    ( send(W, is_finding) -> Open = true ; Open = false ),
    node(W, beta, B),
    get(B, opacity, Opacity),
    free(W).
test(enter, [ [Same, Open, Fading, Marks, Gone] ==
              [true, false, true, 2, 0],
              true(Opacity =:= 1) ]) :-
    search_window(W),
    type(W, "alpha"),
    get(W, view_state, Zoomed),
    key(W, 13),
    get(W, view_state, After),
    ( After == Zoomed -> Same = true ; Same = false ),
    ( send(W, is_finding) -> Open = true ; Open = false ),
    send(W, fade_step),
    get(W?xdot?graphicals, find, @arg1?name == search_mark, Mark),
    get(Mark, opacity, MO),
    ( MO > 0, MO < 1 -> Fading = true ; Fading = MO ),
    marks(W, Marks),
    send(W, finish_fade),
    marks(W, Gone),
    node(W, beta, B),
    get(B, opacity, Opacity),
    free(W).
test(new_graph, Matches == [alphabet]) :-  % the marks follow the graph
    search_window(W),
    type(W, "alphabet"),
    show(W, [alphabet-gamma]),
    send(W, transition),
    send(W, finish_transition),
    matches(W, Matches),
    free(W).
test(keys, true) :-                    % "/" and Ctrl+F open the field
    search_window0(W),
    send(W, event, event(0'/, W)),
    send(W, is_finding),
    get(@xdot_window_keys, function, '\\C-f', _),
    free(W).

:- end_tests(xdot_search).

search_window(W) :-
    search_window0(W),
    send(W, find).

search_window0(W) :-
    new(W, test_graphical_window),
    send(W, size, size(400, 300)),
    show(W, [alpha-beta, beta-alphabet, alpha-gamma]),
    send(W, fit).

search_item(W, I) :-
    get(W, slot, search, search(I, _, _, _)).

type(W, String) :-
    search_item(W, I),
    get(I, text_item, TI),
    string_codes(String, Codes),
    forall(member(C, Codes), send(TI, typed, C)).

key(W, Key) :-
    search_item(W, I),
    get(I, text_item, TI),
    send(TI, typed, Key).

matches(W, Keys) :-
    get(W, slot, search, search(_, _, Matches, _)),
    findall(K, ( member(M, Matches), get(M, layout_key, K) ), Keys0),
    msort(Keys0, Keys).

count(W, Count) :-
    search_item(W, I),
    get(I, member, count, C),
    get(C?string, value, A),
    atom_string(A, Count).

marks(W, N) :-
    get(W?xdot?graphicals, find_all, @arg1?name == search_mark, Ch),
    get(Ch, size, N).

:- begin_tests(xdot_separate, [condition(has_dot)]).

test(keeps_order, Swapped == []) :-
    graph_window(W),
    sep_graph(W, collapsed),
    sep_places(W, Before),
    sep_graph(W, expanded),
    sep_places(W, After),
    findall(A-B,
            ( member(A-point(XA0,YA0), Before),
              member(B-point(XB0,YB0), Before),
              A @< B,
              memberchk(A-point(XA1,YA1), After),
              memberchk(B-point(XB1,YB1), After),
              (   swapped(XA0, XB0, XA1, XB1)
              ;   swapped(YA0, YB0, YA1, YB1)
              )
            ), Swapped),
    free(W).

%   The edges are routed by the layouts that place their nodes, so they
%   go around other nodes rather than straight through them.

test(curved_edges, true(Curved > 0)) :-
    graph_window(W),
    sep_graph(W, expanded),
    get(W?xdot?graphicals, find_all,
        message(@arg1, instance_of, graphviz_edge), Ch),
    chain_list(Ch, Edges),
    aggregate_all(count, ( member(E, Edges), curved(E) ), Curved),
    free(W).

:- end_tests(xdot_separate).

curved(E) :-
    get(E?graphicals, find_all,
        message(@arg1, instance_of, bezier_curve), Ch),
    chain_list(Ch, Curves),
    member(C, Curves),
    get(C, start, point(X0, Y0)),
    get(C, end, point(X1, Y1)),
    member(Ctl, [control1, control2]),
    get(C, Ctl, point(X, Y)),
    L is max(1, sqrt((X1-X0)**2 + (Y1-Y0)**2)),
    D is abs((X1-X0)*(Y0-Y) - (X0-X)*(Y1-Y0))/L,
    D > 2,
    !.

swapped(A0, B0, A1, B1) :-
    abs(A0-B0) > 5,
    abs(A1-B1) > 5,
    sign(A0-B0) =\= sign(A1-B1).

sep_graph(W, How) :-
    Others = [a,b,c,d,e,f,g,h],
    findall(node(N, [label=N]), member(N, Others), Nodes0),
    Calls = [a-b, a-c, b-d, c-d, c-e, d-f, e-g, g-h, f-h, b-g],
    findall(edge(F, T, []), member(F-T, Calls), Edges0),
    Inner = [x1, x2, x3, x4],
    (   How == collapsed
    ->  Nodes = [node(x, [label=x])|Nodes0],
        Users = [a-x, x-h, x-f, e-x, x-d],
        findall(edge(F, T, []), member(F-T, Users), Edges1)
    ;   findall(node(N, [label=N]), member(N, [x|Inner]), XNodes),
        Nodes = [cluster(cx, [label=x, separate=true], XNodes)|Nodes0],
        Users = [a-x, x1-h, x2-f, e-x, x3-d, x4-d],
        findall(edge(F, T, []),
                ( member(F-T, Users)
                ; member(T, Inner), F = x
                ), Edges1)
    ),
    append(Edges0, Edges1, Edges),
    get(W, xdot, X),
    graphviz_graph_display(X, graph([rankdir='LR'], Nodes, Edges)).

sep_places(W, Places) :-
    findall(N-C,
            ( member(N, [a,b,c,d,e,f,g,h]),
              node(W, N, Node),
              get(Node, center, C0),
              object(C0, C)
            ), Places).

transform_list(@nil, []) :- !.
transform_list(T, [A,B,C,D,X,Y]) :-
    get(T, xx, A), get(T, xy, B), get(T, yx, C), get(T, yy, D),
    get(T, tx, X), get(T, ty, Y).

has_dot :-
    absolute_file_name(path(dot), _, [access(execute), file_errors(fail)]).

%!  graph(+Dot, -Window, -Edge) is det.
%
%   Show the graph Dot in a new xdot_window and return its only edge.

graph(Dot, W, E) :-
    new(W, xdot_window),
    get(W, xdot, X),
    send(X, load, string(Dot)),
    get(X?graphicals, find, message(@arg1, instance_of, xdot_edge), E).

label(E, T) :-
    get(E?graphicals, find, message(@arg1, instance_of, text), T).

label_box(E, B) :-
    get(E?graphicals, find, message(@arg1, instance_of, box), B).

rgb(Colour, rgb(R,G,B)) :-
    get(Colour, red, R),
    get(Colour, green, G),
    get(Colour, blue, B).
