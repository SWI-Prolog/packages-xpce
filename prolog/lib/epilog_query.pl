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

:- module(epilog_query,
          [ query_wrapper/3,            % ?Wrapper, -Label, -Group
            wrap_query/3                % ?Wrapper, +Query, -NewQuery
          ]).
:- use_module(library(lists), [member/2, memberchk/2]).
:- use_module(library(occurs), [sub_term/2]).

/** <module> Rewrite a query to change or examine its solutions

This library implements the __Solutions__ menu  of Epilog, which rewrites
the query the user is editing, e.g., from `p(X)` into `limit(10, p(X))`.
The query is handled as text, such that its layout and variable names are
preserved.
*/

%!  query_wrapper(?Wrapper, -Label, -Group) is nondet.
%
%   True when wrap_query/3 supports Wrapper.  Label is for use in a menu.
%   Wrappers that are related share the same Group.

query_wrapper(count,    'Aggregate (count all)', aggregate).
query_wrapper(order_by, 'Order by',              solutions).
query_wrapper(distinct, 'Distinct',              solutions).
query_wrapper(limit,    'Limit',                 solutions).
query_wrapper(time,     'Time',                  examine).
query_wrapper(profile,  'Profile',               examine).
query_wrapper(gtrace,   'Trace (execution)',     examine).
query_wrapper(gddebug,  'Debug (declarative)',   examine).

%!  wrap_query(?Wrapper, +Query:text, -NewQuery:string) is nondet.
%
%   NewQuery is Query, modified  according  to   Wrapper.  Query  may lack
%   the full stop; NewQuery always has one. Fails  if Query is not a valid
%   query or Wrapper does not apply to it.

wrap_query(Wrapper, Query, NewQuery) :-
    read_query(Query, Goal, Bindings, Text0),
    query_wrapper(Wrapper, _, _),
    wrapper(Wrapper, Goal, Bindings, Before, After),
    (   unambiguous(Wrapper, Text0, Goal)
    ->  Text = Text0
    ;   format(string(Text), '(~s)', [Text0])
    ),
    format(string(NewQuery), '~w~s~w.', [Before, Text, After]).

wrapper(count, _, Bindings, 'aggregate_all(count, ', After) :-
    free_name(Bindings, 'Count', Name),
    format(atom(After), ', ~w)', [Name]).
wrapper(order_by, Goal, Bindings, Before, ')') :-
    answer_variables(Goal, Bindings, Names),
    Names = [_|_],
    findall(Asc, (member(Name, Names), format(atom(Asc), 'asc(~w)', [Name])),
            Order),
    atomic_list_concat(Order, ',', Spec),
    format(atom(Before), 'order_by([~w], ', [Spec]).
wrapper(distinct, Goal, Bindings, Before, ')') :-
    answer_variables(Goal, Bindings, Names),
    (   Names == []
    ->  Before = 'distinct('
    ;   atomic_list_concat(Names, ',', Spec),
        format(atom(Before), 'distinct([~w], ', [Spec])
    ).
wrapper(limit,   _, _, 'limit(10, ', ')').
wrapper(time,    _, _, 'time(',      ')').
wrapper(profile, _, _, 'profile(',   ')').
wrapper(gtrace,  _, _, 'gtrace, ',   '').
wrapper(gddebug, _, _, 'gddebug(',   ')').

%!  read_query(+Query, -Goal, -Bindings, -Text:string) is semidet.
%
%   Goal is the term in Query and Text is its text without surrounding
%   layout, comments and the full stop.  The newline before the full stop
%   we add is for a Query that ends in a line comment.

read_query(Query, Goal, Bindings, Text) :-
    string_concat(Query, "\n.", Terminated),
    read_text(Terminated, Goal, Bindings, Pos, End),
    callable(Goal),
    Goal \== end_of_file,
    sub_string(Terminated, End, _, 0, Rest),
    split_string(Rest, "", " \t\r\n", [Left]),
    memberchk(Left, ["", "."]),         % no more than one query
    arg(1, Pos, From),
    arg(2, Pos, To),
    Len is To-From,
    sub_string(Terminated, From, Len, _, Text).

read_text(Text, Term, Bindings, Pos, End) :-
    setup_call_cleanup(
        open_string(Text, In),
        catch(( read_term(In, Term,
                          [ module(user),
                            variable_names(Bindings),
                            subterm_positions(Pos)
                          ]),
                character_count(In, End)
              ),
              error(syntax_error(_), _),
              fail),
        close(In)).

%!  unambiguous(+Wrapper, +Text, +Goal) is semidet.
%
%   True when Text needs no parentheses if it is used by Wrapper: as the
%   last goal of a conjunction or as an argument.  For the latter we also
%   demand the first as read/1 accepts e.g. `v(a:-b)`, which is not valid
%   according to the standard.

unambiguous(Wrapper, Text, Goal) :-
    format(string(Conj), 'v, ~s.', [Text]),
    read_text(Conj, (v,Last), _, _, _),
    Last =@= Goal,
    (   Wrapper == gtrace
    ->  true
    ;   format(string(Compound), 'v(~s).', [Text]),
        read_text(Compound, v(Arg), _, _, _),
        Arg =@= Goal
    ).

%!  answer_variables(+Goal, +Bindings, -Names) is det.
%
%   Names are the variables of the query the user is interested in.
%   These are not the variables that start with an underscore and not
%   those of `$Var`, which the toplevel replaces by an earlier result.

answer_variables(Goal, Bindings, Names) :-
    findall(Name,
            ( member(Name=Var, Bindings),
              \+ sub_atom(Name, 0, _, _, '_'),
              \+ toplevel_variable(Goal, Var)
            ), Names).

toplevel_variable(Goal, Var) :-
    sub_term(Sub, Goal),
    compound(Sub),
    Sub = $(Var0),
    Var0 == Var,
    !.

free_name(Bindings, Name, Name) :-
    \+ memberchk(Name=_, Bindings),
    !.
free_name(Bindings, Base, Name) :-
    between(1, infinite, I),
    atom_concat(Base, I, Name),
    \+ memberchk(Name=_, Bindings),
    !.
