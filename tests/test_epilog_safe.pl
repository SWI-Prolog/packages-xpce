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


:- module(test_epilog_safe, [test_epilog_safe/0]).

/** <module> Tests for checking code that is dropped on Epilog
*/

:- use_module(library(plunit)).

:- if(exists_source(library(epilog_safe))).
:- use_module(library(epilog_safe)).

test_epilog_safe :-
    run_tests([ epilog_safe
              ]).

:- begin_tests(epilog_safe).

:- dynamic epilog_victim:secret/1.
epilog_victim:private.

test(safe, Issues == []) :-
    code_issues(":- dynamic d/1.\n\c
                 :- assertz(d(1)).\n\c
                 :- initialization(assertz(d(2))).\n\c
                 p(X) :- d(X), lists:append(_, [X], [a]).\n", Issues).
test(shell, Issues = [_]) :-
    code_issues(":- shell(ls).\n", Issues).
% A qualified goal runs in another module than the code
test(other_module, Issues = [_]) :-
    code_issues(":- epilog_victim:assertz(secret(1)).\n", Issues).
test(other_module, Issues = [_]) :-
    code_issues(":- true, epilog_victim:retract(secret(_)).\n", Issues).
test(other_module, Issues = [_]) :-
    code_issues(":- initialization(epilog_victim:assertz(secret(1))).\n",
                Issues).
test(other_module, Issues = [_]) :-
    code_issues(":- epilog_victim:private.\n", Issues).
test(other_module, Issues = [_]) :-
    code_issues("p :- epilog_victim:assertz(secret(1)).\n", Issues).

:- end_tests(epilog_safe).

:- else.

test_epilog_safe.

:- endif.
