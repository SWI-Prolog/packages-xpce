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

:- module(pan_zoom,
          [ zoom_figure/4               % +Figure, +WindowX, +WindowY, +Scale
          ]).
:- use_module(library(pce)).

/** <module> Pan and zoom recogniser for figures

A pan_zoom_recogniser handles mouse-wheel and trackpad pinch zoom around
the cursor and left-button drag panning by editing the receiver
figure's `<-transform`.  These operations write the same six
coefficients so they compose cleanly.

Recognisers are attached per instance. The shared global
`@pan_zoom_recogniser` is stateless across calls (the drag anchor lives
on the figure as an attribute), so the same instance can be attached to
many figures, typically from the figure's `->initialise`:

    initialise(F) :->
        send_super(F, initialise),
        send(F, recogniser, @pan_zoom_recogniser).

The receiver of each event must respond to `->transform`, `->translate`
and `<-window`; xpce's figure class does.
*/

:- pce_global(@pan_zoom_recogniser, new(pan_zoom_recogniser)).

:- pce_begin_class(pan_zoom_recogniser, recogniser,
                   "Wheel and pinch zoom around cursor + left-drag pan").

event(R, Ev:event) :->
    "Dispatch wheel, pinch, ms_left_down and ms_left_drag; fail otherwise"::
    (   send(Ev, is_a, wheel)
    ->  send(R, zoom, Ev)
    ;   send(Ev, is_a, pinch)
    ->  (   send(Ev, is_a, pinch_update)
        ->  send(R, zoom, Ev)
        ;   true                        % pinch_begin and pinch_end
        )
    ;   send(Ev, is_a, ms_left_down)
    ->  send(R, pan_start, Ev)
    ;   send(Ev, is_a, ms_left_drag)
    ->  send(R, pan_drag, Ev)
    ;   fail
    ).

zoom(_R, Ev:event) :->
    "Scale the receiver figure around the cursor"::
    (   send(Ev, is_a, pinch)
    ->  get(Ev, scale, S)
    ;   get(Ev, rotation, Angle),
        S is (100 - Angle)/100
    ),
    zoom_by(Ev, S).

pan_start(_R, Ev:event) :->
    "Record the cursor anchor for a panning drag"::
    get(Ev, receiver, F),
    get(F, window, Win),
    get(Ev, position, Win, point(MX, MY)),
    ensure_transform(F, T),
    get(T, tx, TX0), get(T, ty, TY0),
    AX is MX - TX0, AY is MY - TY0,
    send(F, attribute, pan_anchor, point(AX, AY)).

pan_drag(_R, Ev:event) :->
    "Update the receiver's transform translation to keep the anchor fixed"::
    get(Ev, receiver, F),
    get(F, attribute, pan_anchor, point(AX, AY)),
    get(F, window, Win),
    get(Ev, position, Win, point(MX, MY)),
    get(F, transform, T),
    get(T, xx, A), get(T, xy, B),
    get(T, yx, C), get(T, yy, D),
    TX is MX - AX, TY is MY - AY,
    send(T, set, A, B, C, D, TX, TY),
    send(F, transform, T).

:- pce_end_class.

%!  zoom_by(+Event, +Scale) is det.
%
%   Scale the receiver of Event by Scale around the position of Event.
%   Zooming out stops when the figure would cover less than a third of
%   the window's width and height, as it then easily gets lost, and
%   zooming in stops at a zoom of 8.

zoom_by(Ev, S0) :-
    get(Ev, receiver, F),
    get(F, window, Win),
    get(Ev, position, Win, point(WX, WY)),
    zoom_figure(F, WX, WY, S0).

%!  zoom_figure(+Figure, +X, +Y, +Scale) is det.
%
%   Scale Figure by Scale around the point X,Y of its window, within the
%   limits of zoom_by/2.  This is what zooming with the wheel does, for
%   a button that zooms around the centre of the window.

zoom_figure(F, WX, WY, S0) :-
    get(F, window, Win),
    get(F, position, point(FX, FY)),
    X is WX - FX,                       % cursor in figure-origin coord
    Y is WY - FY,
    ensure_transform(F, T),
    get(T, xx, A0), get(T, xy, B0),
    get(T, yx, C0), get(T, yy, D0),
    get(T, tx, TX0), get(T, ty, TY0),
    get(F, area, area(_, _, FW, FH)),
    get(Win, visible, area(_, _, VW, VH)),
    Zoom0 is sqrt(abs(A0*D0 - B0*C0)),
    limit_zoom(S0, Zoom0, FW, FH, VW, VH, S),
    S =\= 1,
    !,
    A  is S*A0,  B  is S*B0,
    C  is S*C0,  D  is S*D0,
    TX is S*TX0 + (1-S)*X,
    TY is S*TY0 + (1-S)*Y,
    send(T, set, A, B, C, D, TX, TY),
    send(F, transform, T).
zoom_figure(_, _, _, _).

%!  limit_zoom(+S0, +Zoom, +FigW, +FigH, +ViewW, +ViewH, -S) is det.
%
%   S is the scale S0 asked for by the user, limited such that the
%   figure, now FigW x FigH on the screen at Zoom, is not scaled down
%   below min_fill of the view nor zoomed in beyond max_zoom.  A
%   figure that is already smaller is not scaled down any further.

min_fill(1/3).
max_zoom(8).

limit_zoom(S0, _Zoom, FW, FH, VW, VH, S) :-
    S0 < 1,
    !,
    min_fill(Min),
    (   VW > 0, VH > 0
    ->  Fill is max(FW/VW, FH/VH),
        S is min(1, max(S0, Min/max(Fill, 1.0e-6)))
    ;   S = S0
    ).
limit_zoom(S0, Zoom, _, _, _, _, S) :-
    max_zoom(Max),
    (   Zoom > 0
    ->  S is max(1, min(S0, Max/Zoom))
    ;   S = S0
    ).

%!  ensure_transform(+Figure, -Transform) is det.
%
%   Bind Transform to Figure's `<-transform`, lazily creating an
%   identity transform if the slot is still `@nil`.

ensure_transform(F, T) :-
    send(F, translate, 0, 0),
    get(F, transform, T).
