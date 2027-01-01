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

:- module(close_frame_util,
          [ close_frame/3,              % +Frame, +Answer, -Questions
            close_and_answer/3          % +Message, +Answer, -Questions
          ]).

/** <module> Close a window in a test, answering the questions asked
*/

:- use_module(library(pce)).

%!  close_frame(+Frame, +Answer, -Questions) is det.
%
%   Close Frame as the window manager does, pressing the button Answer in
%   each dialog that is shown.  Questions are the texts of the dialogs.

close_frame(F, Answer, Questions) :-
    close_and_answer(message(F, close), Answer, Questions).

%!  close_and_answer(+Message, +Answer, -Questions) is det.
%
%   As close_frame/3, executing Message.

:- dynamic question/1.

close_and_answer(Message, Answer, Questions) :-
    retractall(question(_)),
    new(T, timer(0.1, message(@prolog, press_in_confirm, Answer))),
    send(T, start),
    send(Message, forward),
    send(T, stop),
    free(T),
    findall(Q, retract(question(Q)), Questions).

press_in_confirm(Answer) :-
    get(@display?frames, find, @arg1?label == 'Confirm action', Fr),
    get(Fr, member, dialog, D),
    get(D, member, Answer, Button),
    get(D, member, message, Label),
    get(Label?selection, value, Question),
    assertz(question(Question)),
    send(Button, execute).
