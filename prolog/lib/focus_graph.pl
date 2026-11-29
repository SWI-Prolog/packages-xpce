/*  Part of XPCE --- The SWI-Prolog GUI toolkit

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

:- module(focus_graph,
          [ focus_graph/5,              % :Relatives, +Focus, +Limits,
                                        % -Nodes, -Edges
            focus_relatives/5,          % :Relatives, +Dir, +Node, +Limits,
                                        % -Kept
            focus_hidden/6,             % :Relatives, +Dir, +Node, +Shown,
                                        % -Count, -Weight
            focus_show_all/4            % :Relatives, +ShowAll, +Nodes0,
                                        % -Nodes
          ]).
:- use_module(library(apply), [include/3, foldl/4]).
:- use_module(library(lists), [append/3, append/2, list_to_set/2, sum_list/2]).
:- use_module(library(pairs), [pairs_values/2]).

:- meta_predicate
    focus_graph(3, +, +, -, -),
    focus_relatives(3, +, +, +, -),
    focus_hidden(3, +, +, +, -, -),
    focus_show_all(3, +, +, -).

/** <module> Select the neighbourhood of a node in a large graph

A graph with many nodes cannot be shown as a whole.  This library
selects the part of a graph around a _focus_ node, as kcachegrind does
for a call graph: the focus node, the nodes it is related to upwards
(e.g., its callers) and downwards (e.g., its callees), and then further
levels while the graph stays readable.  Each relation has a _weight_
(e.g., the time spent in calls or the number of calls), which decides
which relatives are shown first.

The graph is given by a closure Relatives, called as

    call(Relatives, +Dir, +Node, -Related)

where Dir is `up` or `down` and Related is a list
relative(Weight, Other, Data) for each node Other that Node is related
to in direction Dir, other than Node itself.  Weight is a non-negative
number and Data is passed on to the edges of the selected graph.

The selection is controlled by a term

    limits(UpDepth, DownDepth, PruneAbove, MaxRelatives, MaxNodes)

All relatives of a node in a direction are kept if there are at most
PruneAbove of them.  Of more, only those with at least half their fair
share of the weight are kept, at most MaxRelatives, heaviest first.
The direct relatives of the focus are always shown as far as they are
kept.  From those, the graph grows UpDepth-1 levels up and DownDepth-1
levels down, each level heaviest first, while it has fewer than
MaxNodes nodes.

This library is used by the call graph of the profiler, the IDG viewer
and the static call graph viewer.
*/

%!  focus_graph(:Relatives, +Focus, +Limits, -Nodes, -Edges) is det.
%
%   Select the graph around Focus.  Nodes is the list of selected
%   nodes, Focus first, in the order they are selected.  Edges is a
%   list edge(From, To, Weight, Data) of the relations through which
%   the nodes are selected, as well as those found between selected
%   nodes while growing the graph.  Each From-To pair appears once.
%   Edges point downwards: From is related upwards to To.

focus_graph(Relatives, Focus, Limits, Nodes, Edges) :-
    Limits = limits(UpDepth, DownDepth, _, _, _),
    direct_edges(Relatives, up, Focus, Limits, UpEdges, Ups),
    direct_edges(Relatives, down, Focus, Limits, DownEdges, Downs),
    append([[Focus], Ups, Downs], Seen0),
    list_to_set(Seen0, Seen),
    append(UpEdges, DownEdges, Direct),
    MoreUp is UpDepth-1,
    MoreDown is DownDepth-1,
    grow(MoreUp-Ups, MoreDown-Downs, Relatives, Limits, Seen, Nodes,
         Direct, Edges0),
    unique_edges(Edges0, Edges).

direct_edges(Relatives, Dir, Node, Limits, Edges, Others) :-
    focus_relatives(Relatives, Dir, Node, Limits, Kept),
    findall(E-Other,
            ( member(relative(W, Other, Data), Kept),
              edge(Dir, Node, Other, W, Data, E)
            ), Pairs),
    findall(E, member(E-_, Pairs), Edges),
    pairs_values(Pairs, Others).

%!  focus_relatives(:Relatives, +Dir, +Node, +Limits, -Kept) is det.
%
%   Kept is the list relative(Weight, Other, Data) of the relatives of
%   Node in direction Dir that are kept according to the PruneAbove
%   and MaxRelatives values of Limits, heaviest first.

focus_relatives(Relatives, Dir, Node,
                limits(_, _, PruneAbove, MaxRelatives, _), Kept) :-
    call(Relatives, Dir, Node, Related0),
    exclude_self(Related0, Node, Related1),
    sort(1, @>=, Related1, Related),
    length(Related, N),
    (   N =< PruneAbove
    ->  Kept = Related
    ;   foldl(add_weight, Related, 0, Total),
        include(fair_share(N, Total), Related, Fair),
        max_prefix(Fair, MaxRelatives, Kept)
    ).

exclude_self([], _, []).
exclude_self([R|T0], Node, T) :-
    arg(2, R, Other),
    Other == Node,
    !,
    exclude_self(T0, Node, T).
exclude_self([R|T0], Node, [R|T]) :-
    exclude_self(T0, Node, T).

add_weight(relative(W, _, _), T0, T) :-
    T is T0+W.

fair_share(N, Total, relative(W, _, _)) :-
    W*2*N >= Total.

max_prefix(List, Max, Prefix) :-
    length(List, Len),
    Len > Max,
    !,
    length(Prefix, Max),
    append(Prefix, _, List).
max_prefix(List, _, List).

%   grow(+Up, +Down, :Relatives, +Limits, +Seen, -Nodes, +Edges0, -Edges)
%
%   Add a level of relatives above the nodes of the Depth-Frontier pair
%   Up and below those of Down.  The relations of a level are added
%   heaviest first.  A relation to a node that is already selected is
%   always added; one to a new node only while there is room for it.

grow(UpDepth-Ups, DownDepth-Downs, Relatives, Limits, Seen, Nodes,
     Edges0, Edges) :-
    candidates(up, UpDepth, Ups, Relatives, Limits, Above),
    candidates(down, DownDepth, Downs, Relatives, Limits, Below),
    append(Above, Below, Candidates0),
    (   Candidates0 == []
    ->  Nodes = Seen,
        Edges = Edges0
    ;   sort(1, @>=, Candidates0, Candidates),
        Limits = limits(_, _, _, _, MaxNodes),
        admit(Candidates, MaxNodes, Seen, Seen1, New, NewUps, NewDowns),
        append(Edges0, New, Edges1),
        UpDepth1 is UpDepth-1,
        DownDepth1 is DownDepth-1,
        grow(UpDepth1-NewUps, DownDepth1-NewDowns, Relatives, Limits,
             Seen1, Nodes, Edges1, Edges)
    ).

candidates(_, Depth, _, _, _, []) :-
    Depth =< 0,
    !.
candidates(Dir, _, Frontier, Relatives, Limits, Candidates) :-
    findall(W-c(Dir, Other, E),
            ( member(P, Frontier),
              focus_relatives(Relatives, Dir, P, Limits, Kept),
              member(relative(W, Other, Data), Kept),
              edge(Dir, P, Other, W, Data, E)
            ), Candidates).

admit([], _, Seen, Seen, [], [], []).
admit([_-c(Dir, Other, E)|T], Max, Seen0, Seen, Edges, Ups, Downs) :-
    (   memberchk(Other, Seen0)
    ->  Edges = [E|Edges1],
        admit(T, Max, Seen0, Seen, Edges1, Ups, Downs)
    ;   length(Seen0, N),
        N < Max
    ->  Edges = [E|Edges1],
        append(Seen0, [Other], Seen1),
        (   Dir == up
        ->  Ups = [Other|Ups1], Downs = Downs1
        ;   Downs = [Other|Downs1], Ups = Ups1
        ),
        admit(T, Max, Seen1, Seen, Edges1, Ups1, Downs1)
    ;   admit(T, Max, Seen0, Seen, Edges, Ups, Downs)
    ).

edge(up,   Node, Other, W, Data, edge(Other, Node, W, Data)).
edge(down, Node, Other, W, Data, edge(Node, Other, W, Data)).

unique_edges(Edges, Unique) :-
    unique_edges(Edges, [], Unique).

unique_edges([], _, []).
unique_edges([E|T0], Seen, T) :-
    E = edge(From, To, _, _),
    memberchk(From-To, Seen),
    !,
    unique_edges(T0, Seen, T).
unique_edges([E|T0], Seen, [E|T]) :-
    E = edge(From, To, _, _),
    unique_edges(T0, [From-To|Seen], T).

%!  focus_hidden(:Relatives, +Dir, +Node, +Shown, -Count, -Weight)
%!               is semidet.
%
%   Node has Count relatives in direction Dir that are not in Shown,
%   with a total weight Weight.  Fails if there are none.  This is
%   typically shown as a node "… Count more".

focus_hidden(Relatives, Dir, Node, Shown, Count, Weight) :-
    call(Relatives, Dir, Node, Related),
    findall(W,
            ( member(relative(W, Other, _), Related),
              Other \== Node,
              \+ memberchk(Other, Shown)
            ), Ws),
    Ws \== [],
    length(Ws, Count),
    sum_list(Ws, Weight).

%!  focus_show_all(:Relatives, +ShowAll, +Nodes0, -Nodes) is det.
%
%   Add all relatives of the nodes of the Dir-Node pairs in ShowAll that
%   are in Nodes0 to Nodes0.  A node added may itself be in ShowAll, so
%   this repeats until nothing is added.  New nodes are added at the
%   end.

focus_show_all(Relatives, ShowAll, Nodes0, Nodes) :-
    findall(Other,
            ( member(Dir-Node, ShowAll),
              memberchk(Node, Nodes0),
              call(Relatives, Dir, Node, Related),
              member(relative(_, Other, _), Related),
              Other \== Node,
              \+ memberchk(Other, Nodes0)
            ), New0),
    list_to_set(New0, New),
    (   New == []
    ->  Nodes = Nodes0
    ;   append(Nodes0, New, Nodes1),
        focus_show_all(Relatives, ShowAll, Nodes1, Nodes)
    ).
