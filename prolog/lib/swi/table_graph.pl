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


:- module(table_graph,
          [ table_graph_create/5,       % +Thread, +Goal, +Graph, +More, -Id
            table_graph_delete/1,       % +Id
            table_graph/4,              % ?Id, -Thread, -Goal, -Count
            is_table_graph/1,           % @Term
            table_graph_status/2,       % +Id, -Text
            table_graph_predicates/3,   % +Id, -Nodes, -Edges
            table_graph_patterns/4,     % +Id, +Preds, -Nodes, -Edges
            call_pattern/2,             % +Head, -Pattern
            edge_total/2,               % +Count, -Total
            edge_sum/2                  % +Counts, -Count
          ]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(apply), [maplist/3, foldl/4]).
:- autoload(library(lists), [member/2, sum_list/2]).
:- autoload(library(pairs), [group_pairs_by_key/2]).

/** <module> Dependencies of tables that are not incremental

This library keeps the result of table_dependencies/3 such that the viewer
for the incremental dependency graph (IDG) can show it. There, such a graph
is an alternative for the IDG of a thread. It is identified by an atom that
is not the name of a thread.

The counts are as those of the IDG with these differences:

  - Instead of the number of invalid nodes, nodes have the number of tables
    with undefined answers.
  - The count of an edge is negative(Count, Negative) if Negative of its
    Count dependencies are due to tnot/1 or not_exists/1.
*/

:- dynamic
    graph/6,                            % Id, Thread, Goal, Status, Nodes, Edges
    predicate_graph/3                   % Id, PNodes, PEdges
    as volatile.

%!  table_graph_create(+Thread, :Goal, +Graph, +More, -Id) is det.
%
%   Keep Graph, the dependencies for Goal as computed by table_dependencies/3
%   in Thread.  More is `true` if the graph is not complete.

table_graph_create(Thread, Goal, graph(Nodes0, Edges0), More, Id) :-
    flag('$table_graph', N, N+1),
    atom_concat('$tables_', N, Id),
    maplist(pattern_node, Nodes0, Nodes),
    compound_name_arguments(Array, nodes, Nodes), % identifiers are 1..N
    maplist(pattern_edge(Array), Edges0, Edges),
    aggregate_all(count, member(node(_,_,no_table), Nodes0), NoTable),
    length(Nodes, Count),
    copy_term(Goal, Goal1, _),
    predicate_graph(Nodes, Edges, PNodes, PEdges),
    assertz(graph(Id, Thread, Goal1, status(Count,NoTable,More),
                  Nodes, Edges)),
    assertz(predicate_graph(Id, PNodes, PEdges)).

pattern_node(node(_, M:Head, Kind), n(M:Name/Arity, Pattern, Undefined)) :-
    functor(Head, Name, Arity),
    call_pattern(Head, Pattern),
    (   Kind = table(_, Count),
        Count > 0
    ->  Undefined = 1
    ;   Undefined = 0
    ).

pattern_edge(Array, edge(F, T, Sign), e(From, To, Count)) :-
    arg(F, Array, n(FP, FPattern, _)),
    arg(T, Array, n(TP, TPattern, _)),
    From = FP-FPattern,
    To = TP-TPattern,
    (   Sign == negative
    ->  Count = negative(1, 1)
    ;   Count = 1
    ).

predicate_graph(Nodes, Edges, PNodes, PEdges) :-
    findall(PI-U, member(n(PI,_,U), Nodes), NPairs),
    node_counts(NPairs, PNodes),
    findall((F-T)-C, member(e(F-_,T-_,C), Edges), EPairs),
    edge_counts(EPairs, PEdges).

node_counts(Pairs, Nodes) :-
    keysort(Pairs, Sorted),
    group_pairs_by_key(Sorted, Groups),
    maplist(node_count, Groups, Nodes).

node_count(Key-List, node(Key, Count, Undefined)) :-
    length(List, Count),
    sum_list(List, Undefined).

edge_counts(Pairs, Edges) :-
    keysort(Pairs, Sorted),
    group_pairs_by_key(Sorted, Groups),
    maplist(edge_count, Groups, Edges).

edge_count((F-T)-Counts, edge(F, T, Count)) :-
    edge_sum(Counts, Count).

%!  table_graph_delete(+Id) is det.
%
%   Forget the graph Id.

table_graph_delete(Id) :-
    retractall(graph(Id, _, _, _, _, _)),
    retractall(predicate_graph(Id, _, _)).

%!  table_graph(?Id, -Thread, -Goal, -Count) is nondet.
%
%   True when Id is the graph for the tables of Goal in Thread. Count is the
%   number of nodes.

table_graph(Id, Thread, Goal, Count) :-
    graph(Id, Thread, Goal, status(Count,_,_), _, _).

%!  is_table_graph(@Term) is semidet.
%
%   True when Term is the identifier of a graph that may have been deleted.  A
%   thread can be reading a graph when the viewer is closed.  So, we must use
%   this to distinguish a graph from a thread. Reading a graph that is deleted
%   gives an empty graph.

is_table_graph(Id) :-
    atom(Id),
    sub_atom(Id, 0, _, _, '$tables_').

%!  table_graph_status(+Id, -Text) is semidet.
%
%   Text tells why the graph is not complete.

table_graph_status(Id, Text) :-
    graph(Id, _, _, status(_,NoTable,More), _, _),
    (   More == true
    ->  Text = "Too many tables: not all are shown"
    ;   NoTable > 0
    ->  format(string(Text),
               '~D goals have no complete table: dependencies unknown',
               [NoTable])
    ).

%!  table_graph_predicates(+Id, -Nodes, -Edges) is det.
%
%   Get the graph as '$idg_predicate_edges'/3.  Nodes is a list node(PI,
%   Count, Undefined) and Edges is a list edge(FromPI, ToPI, Count).

table_graph_predicates(Id, Nodes, Edges) :-
    predicate_graph(Id, Nodes, Edges),
    !.
table_graph_predicates(_, [], []).

%!  table_graph_patterns(+Id, +Preds, -Nodes, -Edges) is det.
%
%   Get the call patterns of the predicate indicators Preds.  Nodes is a list
%   node(pattern(PI,Pattern), Count, Undefined).  Edges is a list edge(From,
%   To, Count) for the edges from or to these nodes.  The other end is either
%   one of these patterns or pred(PI).

table_graph_patterns(Id, Preds, PNodes, PEdges) :-
    graph(Id, _, _, _, Nodes, Edges),
    !,
    findall(pattern(PI,P)-U,
            ( member(n(PI,P,U), Nodes),
              memberchk(PI, Preds)
            ), NPairs),
    node_counts(NPairs, PNodes),
    findall((FK-TK)-C,
            ( member(e(F,T,C), Edges),
              pattern_key(F, Preds, FK),
              pattern_key(T, Preds, TK),
              \+ ( FK = pred(_), TK = pred(_) )
            ), EPairs),
    edge_counts(EPairs, PEdges).
table_graph_patterns(_, _, [], []).

pattern_key(PI-Pattern, Preds, Key) :-
    (   memberchk(PI, Preds)
    ->  Key = pattern(PI, Pattern)
    ;   Key = pred(PI)
    ).

%!  call_pattern(+Head, -Pattern) is det.
%
%   Pattern has `+` for the arguments of Head that are bound and `-`
%   for those that are free.

call_pattern(Head, Pattern) :-
    compound(Head),
    !,
    compound_name_arguments(Head, Name, Args),
    maplist(arg_mode, Args, Modes),
    compound_name_arguments(Pattern, Name, Modes).
call_pattern(Head, Head).

arg_mode(Arg, Mode) :-
    (   var(Arg)
    ->  Mode = (-)
    ;   Mode = (+)
    ).

%!  edge_total(+Count, -Total) is det.
%!  edge_sum(+Counts, -Count) is det.
%
%   Handle the count of an edge, an integer or negative(Count, Negative).
%   Total is the number of dependencies and Count represents all of Counts.

edge_total(negative(Count, _), Total) =>
    Total = Count.
edge_total(Count, Total) =>
    Total = Count.

edge_sum(Counts, Count) :-
    foldl(add_edge_count, Counts, 0-0, Total-Negative),
    (   Negative > 0
    ->  Count = negative(Total, Negative)
    ;   Count = Total
    ).

add_edge_count(negative(C, N), C0-N0, Sum) =>
    C1 is C0+C,
    N1 is N0+N,
    Sum = C1-N1.
add_edge_count(C, C0-N0, Sum) =>
    C1 is C0+C,
    Sum = C1-N0.
