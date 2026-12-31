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

:- module(test_toc, [test_toc/0]).

/** <module> Tests for library(pce_toc)

Run with:

    swipl -g test_toc -t halt packages/xpce/tests/test_toc.pl
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(pce_toc)).

test_toc :-
    run_tests([ toc ]).

%   toc_window(-Window, -Box)
%
%   Window has an expanded root with one son whose identifier is Box,
%   a graphical displayed elsewhere.  The visual hierarchy tool uses
%   graphicals as identifiers this way.

toc_window(W, B) :-
    new(W, toc_window),
    new(B, box(10, 10)),
    new(P, picture),
    send(P, display, B),
    send(W, root, toc_folder(root, root)),
    send(W, son, root, toc_file(box, B)),
    get(W, node, root, Root),
    send(Root, collapsed, @off).

:- begin_tests(toc).

test(select_graphical_id, [NodeSel-BoxSel == @on-(@off)]) :-
    toc_window(W, B),
    send(W, selection, B),
    get(W, node, B, Node),
    get(Node, image, Image),
    get(Image, selected, NodeSel),
    get(B, selected, BoxSel),
    get(B, device, P),
    send(P, free),
    send(W, free).

%   A toc_window does not scroll its tree out of view: scrolling left
%   stops at the origin and scrolling right stops where the end of the
%   longest label is at the right edge.

test(restrict_scroll, [ [Left, RightOK] == [0, true] ]) :-
    new(F, frame('Test')),
    send(F, append, new(W, toc_window)),
    send(W, size, size(120, 100)),
    send(W, root, toc_folder(root, root)),
    send(W, son, root,
         toc_file('a very long label that does not fit the window', f)),
    get(W, node, root, Root),
    send(Root, collapsed, @off),
    send(F, open),
    send(W, compute),
    forall(between(1, 10, _),
           send(W, scroll_horizontal, backwards, page, 900)),
    get(W?visible, x, Left),
    forall(between(1, 10, _),
           send(W, scroll_horizontal, forwards, page, 900)),
    get(W, visible, area(X, _, VW, _)),
    get(W?bounding_box, right_side, BR),
    (   X+VW =< BR + 1, X > 0 -> RightOK = true ; RightOK = X+VW-BR ),
    send(F, destroy).

%   Clearing the window deletes the nodes, so the window can be redrawn
%   before it gets a new root.

test(clear, [ [Root,Size] == [@nil,0] ]) :-
    toc_window(W, B),
    get(B, device, P),
    send(W, compute),
    send(W, clear),
    send(W, compute),
    get(W, tree, Tree),
    get(Tree, root, Root),
    get(Tree?nodes, size, Size),
    send(P, free),
    send(W, free).
test(refill, [ Ids == [root,son] ]) :-
    toc_window(W, B),
    get(B, device, P),
    send(W, clear),
    send(W, compute),
    send(W, root, toc_folder(root, root)),
    send(W, son, root, toc_file(son, son)),
    send(W, compute),
    get(W?tree, root, Root),
    get(Root?sons, head, Son),
    get(Root, identifier, Id1),
    get(Son, identifier, Id2),
    Ids = [Id1,Id2],
    send(P, free),
    send(W, free).

:- end_tests(toc).
