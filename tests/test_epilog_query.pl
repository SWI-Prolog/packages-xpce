/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2027, SWI-Prolog Solutions b.v.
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

:- module(test_epilog_query, [test_epilog_query/0]).
:- encoding(utf8).

/** <module> Tests for rewriting the query of the Epilog commandline
*/

:- use_module(library(plunit)).
:- use_module(library(epilog_query)).

test_epilog_query :-
    run_tests([ epilog_query
              ]).

:- begin_tests(epilog_query).

w(Wrapper, Query, New) :-
    once(wrap_query(Wrapper, Query, New)).

test(count, Q == "aggregate_all(count, p(X), Count).") :-
    w(count, "p(X).", Q).
test(count_used, Q == "aggregate_all(count, p(Count,Count1), Count2).") :-
    w(count, "p(Count,Count1).", Q).
test(order_by, Q == "order_by([asc(X),asc(Y)], p(X,Y)).") :-
    w(order_by, "p(X,Y).", Q).
test(order_by_nothing, fail) :-
    w(order_by, "p(_X,_).", _).
test(distinct, Q == "distinct([X], p(X,_Y)).") :-
    w(distinct, "p(X,_Y).", Q).
test(distinct_nothing, Q == "distinct(p(_)).") :-
    w(distinct, "p(_).", Q).
test(toplevel_variable, Q == "distinct([Y], p($X,Y)).") :-
    w(distinct, "p($X,Y).", Q).
test(limit, Q == "limit(10, p(X)).") :-
    w(limit, "p(X).", Q).
test(time, Q == "time(p(X)).") :-
    w(time, "p(X).", Q).
test(profile, Q == "profile(p(X)).") :-
    w(profile, "p(X).", Q).
test(gtrace, Q == "gtrace, p(X).") :-
    w(gtrace, "p(X).", Q).
test(gtrace_disjunction, Q == "gtrace, (p;q).") :-
    w(gtrace, "p;q.", Q).
test(gtrace_conjunction, Q == "gtrace, p, q.") :-
    w(gtrace, "p, q.", Q).
test(disjunction, Q == "limit(10, (p;q)).") :-
    w(limit, "p;q.", Q).
test(gddebug, Q == "gddebug(p(X)).") :-
    w(gddebug, "p(X).", Q).
test(nested, Q == "limit(10, distinct([X], p(X))).") :-
    w(distinct, "p(X).", Q0),
    w(limit, Q0, Q).
test(conjunction, Q == "time((p(X), q(X))).") :-
    w(time, "p(X), q(X).", Q).
test(has_parentheses, Q == "time((p(X), q(X))).") :-
    w(time, "(p(X), q(X)).", Q).
test(operator, Q == "time(X = f(a,b)).") :-
    w(time, "X = f(a,b).", Q).
test(no_full_stop, Q == "time(p(X)).") :-
    w(time, " p(X) ", Q).
test(comment, Q == "time(p(X)).") :-
    w(time, "p(X) % hello", Q).
test(lines, Q == "time((p(X),\n   q('é😀', X))).") :-
    w(time, "p(X),\n   q('é😀', X).", Q).
test(incomplete, fail) :-
    w(time, "p(X", _).
test(empty, fail) :-
    w(time, "", _).
test(variable, fail) :-
    w(time, "X.", _).
test(two_queries, fail) :-
    w(time, "p. q.", _).

:- end_tests(epilog_query).
