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

test_xdot :-
    run_tests([ xdot_labels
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
