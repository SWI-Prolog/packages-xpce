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


:- module(pce_call_graph_legend,
          [ exported/0
          ]).
:- use_module(library(settings), [setting/4, setting/2]).

/** <module> Code shown as the legend of the call graph

The legend of the call graph (see library(swi/pce_call_graph)) is the
call graph of this file: each predicate is named after how the call
graph shows it.  The legend thus always agrees with the graph.
*/

:- multifile
    hook/0.
:- dynamic
    dynamic_fact/1.
:- table
    tabled/1.

:- setting(setting, nonneg, 1, "Setting (folder)").

exported :-
    left_recursive(_),
    mutual_a,
    tabled(_),
    asserts,
    reads,
    calls_inlined,
    uses_setting(_).

left_recursive(X) :- left_recursive(Y), utility, X is Y+1.
left_recursive(0).

mutual_a :- utility, mutual_b.
mutual_b :- mutual_a, !.
mutual_b.

tabled(X) :- tabled(Y), utility, X is Y+1.
tabled(0).

asserts :- utility, retractall(dynamic_fact(_)), assertz(dynamic_fact(1)).
reads :- utility, dynamic_fact(_).

goal_expansion(inlined, true).
inlined.
calls_inlined :- inlined.

uses_setting(X) :- setting(setting, X).

utility.

hook.

not_called.
