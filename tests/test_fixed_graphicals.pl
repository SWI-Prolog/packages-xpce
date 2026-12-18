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


:- module(test_fixed_graphicals, [test_fixed_graphicals/0]).
:- encoding(utf8).

/** <module> Graphicals of a window that do not scroll

`window ->display_fixed' puts a graphical in a layer painted after the
content and in the coordinates of what is on screen rather than of what
is being shown.  It is a graphical of the window in every other way --
<-device, ->compute, events -- but it stays where it is put however far
the window is scrolled, and it is not part of what the window can scroll
over.

That is what a grip in the corner of a pane needs: see class split_handle
in library(tab_frame).

Run with:

    swipl -g test_fixed_graphicals -t halt \
          packages/xpce/tests/test_fixed_graphicals.pl
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(pce_util), [member_chain/2]).

test_fixed_graphicals :-
    run_tests([ fixed_graphicals ]).

:- dynamic hit/1.
:- dynamic pointed/1.

:- pce_begin_class(tfg_box, box, "Records where it was clicked").

variable(tag, name := anonymous, both, "Which one I am").

event(B, Ev:event) :->
    (   send(Ev, is_a, ms_left_down)
    ->  get(B, tag, Tag),
        get(Ev, position, B, point(X, Y)),
        assertz(test_fixed_graphicals:hit(Tag-X-Y))
    ;   send(Ev, is_a, area_enter)
    ->  get(B, tag, Tag),
        assertz(test_fixed_graphicals:pointed(Tag-enter))
    ;   send(Ev, is_a, area_exit)
    ->  get(B, tag, Tag),
        assertz(test_fixed_graphicals:pointed(Tag-exit))
    ;   send_super(B, event, Ev)
    ).

:- pce_end_class(tfg_box).

%!  window(-Picture, -Ordinary, -Fixed) is det.
%
%   An open window scrolling over a tall box, with one ordinary
%   graphical at 100,2 and one fixed graphical at 200,2.

window(P, A, B) :-
    new(F, frame('test_fixed_graphicals')),
    send(F, append, new(P, picture)),
    send(P, display, new(_, box(400, 800)), point(10, 10)),
    send(P, display, new(A, tfg_box(16, 16)), point(100, 2)),
    send(A, tag, ordinary),
    send(P, display_fixed, new(B, tfg_box(16, 16)), point(200, 2)),
    send(B, tag, fixed),
    send(F, open).

%!  click(+Picture, +X, +Y, -What) is det.
%
%   Post a click at a position on screen and say what it reached.

click(P, X, Y, What) :-
    retractall(hit(_)),
    ignore(send(P, post_event, event(ms_left_down, P, X, Y))),
    (   hit(What) ->  true ;  What = nothing ).

%!  move_to(+Picture, +X, +Y, -Events) is det.
%
%   Move the pointer to a position on screen and say what the graphicals
%   under it were told.

move_to(P, X, Y, Events) :-
    retractall(pointed(_)),
    ignore(send(P, post_event, event(loc_move, P, X, Y))),
    findall(E, pointed(E), Events).

classes(Chain, Names) :-
    findall(N, (member_chain(G, Chain), get(G, class_name, N)), Names).

%!  device_window(-Picture) is det.
%
%   As window/3, with a fixed device at 200,40 holding a box.

device_window(P) :-
    window(P, _A, _B),
    send(P, display_fixed, new(D, device), point(200, 40)),
    send(D, display, new(C, tfg_box(16, 16)), point(0, 0)),
    send(C, tag, member),
    send(D, compute).                   % as painting it would


:- begin_tests(fixed_graphicals).

test(it_goes_into_a_chain_of_its_own, true(Names == [tfg_box])) :-
    window(P, _A, _B),
    get(P, fixed_graphicals, Chain),
    classes(Chain, Names).

test(and_not_among_the_ones_that_scroll, true(Names == [box, tfg_box])) :-
    window(P, _A, _B),
    get(P, graphicals, Chain),
    classes(Chain, Names).

test(the_window_is_still_its_device, true(Device == P)) :-
    window(P, _A, B),
    get(B, device, Device).

%       The point of the whole thing.

test(it_does_not_move_when_the_window_scrolls, true(After == Before)) :-
    window(P, _A, B),
    get(B, area, area(_, Before, _, _)),
    send(P, scroll_to, point(0, 300)),
    get(B, area, area(_, After, _, _)),
    get(P, visible, area(_, 300, _, _)).   % the viewport really moved

test(the_window_cannot_scroll_over_it, true(After == Before)) :-
    window(P, _A, B),
    get(P, bounding_box, area(_, _, _, Before)),
    send(B, set, @default, 4000),       % far below anything there is
    get(P, bounding_box, area(_, _, _, After)).

test(a_click_reaches_it, true(What == fixed-5-4)) :-
    window(P, _A, _B),
    click(P, 205, 6, What).

test(and_still_reaches_it_at_the_same_place_when_scrolled,
     true(What == fixed-5-4)) :-
    window(P, _A, _B),
    send(P, scroll_to, point(0, 300)),
    click(P, 205, 6, What).

test(while_a_graphical_that_scrolls_moves_away, true(What == nothing)) :-
    window(P, _A, _B),
    send(P, scroll_to, point(0, 300)),
    click(P, 105, 6, What).             % where the ordinary one used to be

test(erasing_it_takes_it_out_of_the_layer, true(Names == [])) :-
    window(P, _A, B),
    send(P, erase, B),
    get(P, fixed_graphicals, Chain),
    classes(Chain, Names).

%       <-content_area is where such a graphical belongs: what is visible
%       less any scrollbar the window draws itself.

%       Being pointed at.  A fixed graphical is hit against the viewport
%       here as well, or a grip in the corner of a pane never lights up.

test(the_pointer_entering_it_is_an_area_enter, true(Events == [fixed-enter])) :-
    window(P, _A, _B),
    move_to(P, 205, 5, Events).

test(and_leaving_it_an_area_exit, true(Events == [fixed-exit])) :-
    window(P, _A, _B),
    move_to(P, 205, 5, _),
    move_to(P, 300, 300, Events).

test(it_is_still_entered_at_that_place_when_scrolled,
     true(Events == [fixed-enter])) :-
    window(P, _A, _B),
    send(P, scroll_to, point(0, 100)),
    move_to(P, 205, 5, Events).

test(while_one_that_scrolls_is_entered_where_it_has_moved_to,
     true(Away-Along == []-[ordinary-enter])) :-
    window(P, _A, _B),
    send(P, scroll_to, point(50, 0)),   % it sits at 100,2 in the content
    move_to(P, 105, 5, Away),           % where it was on screen
    move_to(P, 55, 5, Along).           % where it is now

%       A device in the fixed layer passes events on to its members in
%       the coordinates of what is on screen, scrolled or not.  An
%       overlay_toolbar is such a device.

test(a_member_of_a_fixed_device_is_clicked, true(What == member-5-5)) :-
    device_window(P),
    click(P, 205, 45, What).

test(and_still_clicked_at_that_place_when_scrolled,
     true(What == member-5-5)) :-
    device_window(P),
    send(P, scroll_to, point(0, 300)),
    click(P, 205, 45, What).

test(and_still_entered_at_that_place_when_scrolled,
     true(Kinds == [member-enter])) :-
    device_window(P),
    send(P, scroll_to, point(0, 300)),
    move_to(P, 205, 45, Events),
    sort(Events, Kinds).                % a device passes area_enter on

test(content_area_is_visible_when_the_window_draws_no_bar,
     true(Same == true)) :-
    window(P, _A, _B),
    get(P, visible, area(_, _, VW, _)),
    get(P, content_area, area(_, _, CW, _)),
    (   VW =:= CW ->  Same = true ;  Same = false ).

test(and_less_the_bar_when_it_does, true(Narrower == true)) :-
    new(F, frame('test_fixed_graphicals')),
    send(F, append, new(P, picture)),
    send(P, display, new(SB, scroll_bar(P, vertical))),
    send(F, open),
    get(SB, width, BarW),               % a fraction of a pixel wide on a
    get(P, visible, area(_, _, VW, _)),  % scaled display
    get(P, content_area, area(_, _, CW, _)),
    (   CW < VW, VW-CW =< BarW+1
    ->  Narrower = true
    ;   Narrower = false
    ).

%       A view or browser draws no bar itself: the editor or list_browser
%       that fills it does.  A grip in its corner went on top of that bar.

test(a_view_is_less_the_bar_of_its_editor, true(Narrower == true)) :-
    new(V, view(@default, size(40, 5))),
    forall(between(1, 50, I), send(V, format, 'line ~w~n', [I])),
    send(V, open),
    get(V?editor?scroll_bar, width, BarW),
    narrower(V, BarW, Narrower),
    send(V, destroy).

test(a_browser_is_less_the_bar_of_its_list, true(Narrower == true)) :-
    new(B, browser(@default, size(20, 5))),
    forall(between(1, 50, I), send(B, append, I)),
    send(B, open),
    get(B?list_browser?scroll_bar, width, BarW),
    narrower(B, BarW, Narrower),
    send(B, destroy).

narrower(W, BarW, Narrower) :-
    get(W, visible, area(_, _, VW, _)),
    get(W, content_area, area(_, _, CW, _)),
    (   CW < VW, VW-CW =< BarW+1
    ->  Narrower = true
    ;   Narrower = false
    ).

%       A fixed graphical is a graphical of the window, so <-contains
%       answers it and ->destroy takes it with the window: a grip left
%       behind by the pane it belonged to shows up in checkpce/0 as a
%       chain of freed objects, which is how this was found.

test(it_is_among_what_the_window_contains,
     true(Names == [box, tfg_box, tfg_box])) :-
    window(P, _A, _B),
    get(P, contains, Chain),
    classes(Chain, Names).

test(a_browser_answers_it_as_well_as_its_dict,
     true(Names == [dict, tfg_box])) :-
    new(F, frame('test_fixed_graphicals')),
    send(F, append, new(B, browser)),
    send(B, display_fixed, new(_, tfg_box(16,16))),
    send(F, open),
    get(B, contains, Chain),
    classes(Chain, Names).

test(destroying_the_window_takes_it_along, true(Alive == false)) :-
    window(P, _A, B),
    send(P, destroy),
    (   object(B) ->  Alive = true ;  Alive = false ).

test(freeing_the_window_leaves_it_pointing_nowhere, true(Device == @nil)) :-
    window(P, _A, B),
    send(P, free),
    get(B, device, Device).

:- end_tests(fixed_graphicals).
