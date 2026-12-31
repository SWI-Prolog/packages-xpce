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

:- module(test_trace_threads, [test_trace_threads/0]).

/** <module> Test communication between the GUI tracer and its threads
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).
:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(gui_tracer)).

test_trace_threads :-
    ensure_guitracer,
    run_tests([ send_pce
              ]).

:- meta_predicate wait_until(0).

wait_until(Goal) :-
    get_time(Now),
    Deadline is Now+600,             % only to stop if it hangs
    wait_until(Goal, Deadline).

wait_until(Goal, _) :-
    call(Goal),
    !.
wait_until(Goal, Deadline) :-
    get_time(Now),
    Now < Deadline,
    pce_principal:pce_dispatch(-1, 0.02),
    wait_until(Goal, Deadline).

:- begin_tests(send_pce).

%   A failing goal must fail in the calling thread.  It used to wait for
%   ever.

test(result, [ Results == [true(1), false, ex(oops)] ]) :-
    thread_self(Me),
    thread_create(forall(member(G, [X=1, fail, throw(oops)]),
                         ( result(X, G, R),
                           thread_send_message(Me, send_pce(R))
                         )),
                  Id),
    call_cleanup(( length(Results, 3),
                   maplist(next_result, Results)
                 ),
                 ( catch(thread_signal(Id, abort), _, true),
                   thread_join(Id, _)
                 )).

result(X, G, R) :-
    (   catch(prolog_gui:send_pce(G), Ex, true)
    ->  (   var(Ex)
        ->  R = true(X)
        ;   R = ex(Ex)
        )
    ;   R = false
    ).

next_result(R) :-
    thread_self(Me),
    wait_until(thread_peek_message(Me, send_pce(_))),
    thread_get_message(Me, send_pce(R)).

:- end_tests(send_pce).
