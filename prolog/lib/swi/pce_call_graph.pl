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

:- module(pce_call_graph,
          [ call_graph_view/1,          % :Spec
            call_graph_view/2,          % :Spec, +Options
            call_graph_model/3,         % +Scope, +Options, -Model
            call_graph_term/5,          % +Model, +Show, +Limits, +Expanded,
                                        % -Graph
            predicate_tip/3,            % +Model, +PI, -Graphical
            tip_graphical/2             % +Content, -Graphical
          ]).
:- use_module(library(pce)).
:- use_module(library(xdot), []).
:- use_module(library(focus_graph),
              [focus_graph/5, focus_hidden/6, focus_show_all/4]).
:- use_module(library(graphviz_graph), [graphviz_graph_display/2]).
:- use_module(library(prolog_predicate), []).
:- autoload(library(prolog_call_cycles), [call_graph/2, call_graph_sccs/3]).
:- autoload(library(prolog_auto_table), [auto_table_analysis/3]).
:- autoload(library(assoc),
            [ list_to_assoc/2, get_assoc/3, empty_assoc/1, assoc_to_list/2,
              put_assoc/4, del_assoc/4, gen_assoc/3
            ]).
:- autoload(library(apply), [maplist/3, foldl/4, include/3]).
:- autoload(library(lists),
            [ member/2, append/3, append/2, nth1/3, list_to_set/2, reverse/2,
              sum_list/2, selectchk/3, max_member/2
            ]).
:- autoload(library(option), [option/2, option/3]).
:- autoload(library(pairs),
            [ group_pairs_by_key/2, pairs_keys/2, pairs_values/2,
              map_list_to_pairs/3
            ]).
:- autoload(library(apply), [exclude/3, partition/4]).
:- autoload(library(ugraphs), [del_vertices/3]).
:- autoload(library(ordsets),
            [list_to_ord_set/2, ord_subtract/3, ord_memberchk/2]).
:- autoload(library(lists), [clumped/2]).
:- autoload(library(error), [must_be/2]).
:- autoload(library(edit), [edit/1]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(prolog_colour), [syntax_colour/2]).
:- autoload(library(prolog_xref),
            [ xref_source/2, xref_current_source/1, xref_comment/4,
              xref_hook/1
            ]).

:- meta_predicate
    call_graph_view(:),
    call_graph_view(:, +).

:- multifile
    hide_predicate/1,                   % +PI
    data_clause/3,                      % +PI, +Head, -Node
    data_call/4,                        % +Module, +Goal, -Node, -Access
    data_node/2.                        % +Node, -Properties

/** <module> Show the static call graph

This library shows the static call graph of loaded code as computed by
library(prolog_call_cycles).  It has two views:

  - The graph around a predicate, as the call graph of the profiler
    (see library(focus_graph)): the predicate in the middle, its
    callers above and its callees below, weighted by the number of
    calls in the source.
  - The recursion of a file, module or goal: each strongly connected
    component (SCC) of the call graph is a cluster with the calls
    between its predicates.

In both views, predicates that are part of recursion are tinted,
tabled predicates are ellipses and predicates that auto_table/0 would
table are coloured.  Dynamic predicates have the outline colour that
PceEmacs uses for calls to them, and dashed edges in this colour show
which predicates assert (`+`), retract (`−`) or both (`±`) their
clauses.  Foreign predicates have the PceEmacs colour for calls to
foreign predicates.  Calls that take part in left recursion are red.
Calls that a cut can prune are marked with `!`: if a predicate in the
SCC is tabled, such a cut raises an error.  Clicking a predicate shows
the graph around it and dragging it moves it.  The popup allows editing
the predicate, showing its documentation and showing the recursion of
its file.
*/

%!  hide_predicate(+PI) is semidet.
%
%   Multifile hook.  If true, the predicate PI is not shown, unless it
%   is called from the code in scope.  This is intended for predicates
%   whose clauses are generated by declarations and only hold data for
%   a library, such as predicate_options:option_decl/3.
%
%!  data_clause(+PI, +Head, -Node) is semidet.
%
%   Multifile hook.  If PI has a clause for this hook, it is not shown
%   as a predicate, unless it is called from the code in scope.
%   Instead, each clause of PI in the files in scope whose head is Head
%   is shown as the data node Node, a ground term.  For example, the
%   clauses of settings:current_setting/6 that are created by the
%   declarations of library(settings) are shown as setting(Module:Name).
%
%!  data_call(+Module, +Goal, -Node, -Access) is semidet.
%
%   Multifile hook.  If true, the call to Goal in Module reads (Access
%   is `read`) or modifies (`update`) the data node Node.  The call is
%   shown as an edge to Node rather than as a call to the predicate.
%   For example, setting(Name, Value) reads setting(Module:Name).
%
%!  data_node(+Node, -Properties:list) is semidet.
%
%   Multifile hook that describes how the data node Node is shown.
%   Properties is a list of
%
%     - label(+Text)
%       Label of the node.
%     - kind(+Text)
%       What Node is, e.g., "Setting".  The tooltip of a predicate lists
%       the nodes it uses under Kind followed by an "s".
%     - summary(+Text)
%       First line of the tooltip.
%     - info(+Pairs)
%       Key-Value pairs of text for the table of the tooltip.
%     - source(+File:Line)
%       Where Node is declared, for "Edit declaration".
%     - color(+Colour), fillcolor(+Colour), shape(+Shape)
%       As for graphviz_graph_display/2.

hide_predicate(predicate_options:option_decl/3).
hide_predicate(M:foreign/3) :-          % library(qpforeign) declarations
    qp_foreign_module(M).
hide_predicate(M:foreign_resource/2) :-
    qp_foreign_module(M).

qp_foreign_module(M) :-
    atom(M),
    current_predicate(M:foreign_resource/2),
    \+ predicate_property(M:foreign_resource(_,_), imported_from(_)).

data_clause(settings:current_setting/6,
            current_setting(Name, Module, _Type, _Default, _Comment, _Src),
            setting(Module:Name)) :-
    atom(Name),
    atom(Module).

data_call(M, setting(Name, _), setting(Setting), read) :-
    setting_name(M, Name, Setting).
data_call(M, set_setting(Name, _), setting(Setting), update) :-
    setting_name(M, Name, Setting).
data_call(M, set_setting_default(Name, _), setting(Setting), update) :-
    setting_name(M, Name, Setting).
data_call(M, restore_setting(Name), setting(Setting), update) :-
    setting_name(M, Name, Setting).

setting_name(M, Name0, Module:Name) :-
    strip_module(M:Name0, Module, Name),
    atom(Module),
    atom(Name).

data_node(setting(Module:Name), Properties) :-
    format(string(Label), '~q', [Module:Name]),
    (   catch(settings:current_setting(Name, Module, Type, Default,
                                       Comment, Src), _, fail)
    ->  format(string(TypeText), '~q', [Type]),
        format(string(DefaultText), '~q', [Default]),
        Info = [ summary(Comment),
                 info(["Type"-TypeText, "Default"-DefaultText]),
                 source(Src)
               ]
    ;   Info = [ summary("Not declared by a loaded file") ]
    ),
    append([ label(Label), kind("Setting"), shape(folder),
             color('#a07800'), fillcolor('#fff2c0')
           ], Info, Properties).

%!  call_graph_view(:Spec) is det.
%!  call_graph_view(:Spec, +Options) is det.
%
%   Show the static call graph for Spec, which is one of
%
%     - A predicate indicator
%       Show the graph around this predicate.
%     - file(+File)
%       Show the recursion in File.
%     - module(+Module)
%       Show the recursion in Module.
%     - goal(:Goal)
%       Show the recursion in the predicates reachable from Goal.
%
%   Options:
%
%     - scope(+Scope)
%       Scope of the call graph as a list of options for
%       call_graph/2, e.g., `[module(user)]`.  For a predicate, the
%       default is the modules of class `user` and the module of the
%       predicate.
%     - auto_table(+Bool)
%       If `true` (default), show the predicates that auto_table/0
%       would table.

call_graph_view(Spec) :-
    call_graph_view(Spec, []).

call_graph_view(M:Spec, Options) :-
    view_spec(Spec, M, Show, Scope0),
    option(scope(Scope), Options, Scope0),
    call_graph_model(Scope, Options, Model),
    new(F, call_graph_viewer(Model)),
    send(F, show, Show),
    send(F, open).

view_spec(file(File), _, sccs, [files(Abs)]) :-
    !,
    absolute_file_name(File, Abs,
                       [ file_type(prolog), access(read) ]).
view_spec(structure(File), _, structure, [files(Abs)]) :-
    !,
    absolute_file_name(File, Abs,
                       [ file_type(prolog), access(read) ]).
view_spec(overview(File), _, overview, [files(Abs)]) :-
    !,
    absolute_file_name(File, Abs,
                       [ file_type(prolog), access(read) ]).
view_spec(module(Module), _, sccs, [module(Module)]) :-
    !.
view_spec(goal(Goal), M, sccs, [goal(M:Goal)]) :-
    !.
view_spec(Spec, M, focus(PI), [module(Modules)]) :-
    spec_pi(Spec, M, PI),
    PI = PM:_,
    findall(UM, module_property(UM, class(user)), UMs),
    list_to_set([PM|UMs], Modules).

spec_pi(Spec, M, DM:Name/Arity) :-
    strip_module(M:Spec, SM, Plain),
    (   Plain = Name//DCGArity
    ->  Arity is DCGArity+2
    ;   Plain = Name/Arity
    ),
    must_be(atom, Name),
    must_be(nonneg, Arity),
    functor(Head, Name, Arity),
    (   predicate_property(SM:Head, imported_from(DM))
    ->  true
    ;   DM = SM
    ).


                 /*******************************
                 *            MODEL             *
                 *******************************/

%!  call_graph_model(+Scope, +Options, -Model) is det.
%
%   Model holds the call graph of Scope, a list of options for
%   call_graph/2, as needed to show it.  It is a dict with the keys
%
%     - scope
%       The scope.
%     - home
%       The module of the scope, whose predicates are labelled without
%       their module.
%     - callers and callees
%       Assocs mapping a predicate to a list `Other-Count` of the
%       predicates that call it or that it calls, with the number of
%       calls in the source.
%     - calls
%       Assoc mapping `From-To` to calls(Count, Lines, Left, Pruned).
%     - sccs
%       List of the SCCs as returned by call_graph_sccs/3.
%     - scc_of
%       Assoc mapping a predicate in an SCC to the index of its SCC.
%     - selected
%       Assoc of the predicates that auto_table/0 would table.

call_graph_model(Scope, Options, Model) :-
    call_graph(Graph0, [external(true)|Scope]),
    data_nodes(Scope, DeclaredData),
    drop_private(Graph0, Graph1),
    data_calls(Graph1, Graph, DataCalls),
    findall(N, member(dc(_, N, _, _), DataCalls), CalledData),
    append(DeclaredData, CalledData, Data0),
    sort(Data0, Data),
    call_graph_sccs(Graph, SCCs, Scope),
    findall(SE, (member(S, SCCs), member(SE, S.edges)), SCCEdges),
    calls(Graph.edges, SCCEdges, Calls),
    relations(Calls, Callers, Callees),
    findall(PI-K,
            ( nth1(K, SCCs, SCC),
              member(PI, SCC.members)
            ), SCCPairs),
    list_to_assoc(SCCPairs, SCCOf),
    selected(Scope, Options, Selected),
    home_module(Scope, Home),
    external_calls(Graph.external, External, ExternalCalls),
    exported(Graph.vertices, Exported),
    dynamic_preds(Graph.vertices, Dynamic),
    foreign_preds(Graph.vertices, Foreign),
    db_updates(Graph.external, Dynamic, DB),
    inlined_preds(Scope, Graph.vertices, Inlined),
    Model = call_graph_model{scope:Scope, home:Home, callers:Callers,
                             callees:Callees, calls:Calls, sccs:SCCs,
                             scc_of:SCCOf, selected:Selected,
                             vertices:Graph.vertices, external:External,
                             external_calls:ExternalCalls,
                             exported:Exported, dynamic:Dynamic,
                             foreign:Foreign, db:DB, inlined:Inlined,
                             data:Data, data_calls:DataCalls}.

%   data_nodes(+Scope, -Nodes)
%
%   Nodes are the data nodes for the clauses in the files of Scope of
%   the predicates for which data_clause/3 is defined.  A clause in an
%   included file belongs to the file that includes it.

data_nodes(Scope, Nodes) :-
    scope_files(Scope, Files),
    findall(PI, ( clause(data_clause(PI, _, _), _),
                  ground(PI)
                ), PIs0),
    sort(PIs0, PIs),
    findall(Node,
            ( member(PI, PIs),
              PI = M:Name/Arity,
              functor(Head, Name, Arity),
              catch(clause(M:Head, _, Ref), _, fail),
              once(( (   clause_property(Ref, source(File))
                     ;   clause_property(Ref, file(File))
                     ),
                     memberchk(File, Files)
                   )),
              data_clause(PI, Head, Node)
            ), Nodes0),
    sort(Nodes0, Nodes).

data_predicate(PI) :-
    clause(data_clause(PI, _, _), _),
    !.

scope_files(Scope, Files) :-
    findall(File,
            (   member(files(Fs), Scope),
                (   is_list(Fs) -> member(File, Fs) ; File = Fs )
            ;   member(module(Ms), Scope),
                (   is_list(Ms) -> member(M, Ms) ; M = Ms ),
                module_property(M, file(File))
            ), Files).

%   data_calls(+Graph0, -Graph, -DataCalls)
%
%   DataCalls is a list dc(From, Node, Access, Lines) of the calls in
%   Graph0 to other modules that data_call/4 maps to a data node.
%   Graph is Graph0 without these calls.

data_calls(Graph0, Graph, DataCalls) :-
    partition(data_edge, Graph0.external, DataEdges, External),
    findall(dc(From, Node, Access)-Line,
            ( member(E, DataEdges),
              get_dict(goal, E, M:Goal),
              data_call(M, Goal, Node, Access),
              get_dict(from, E, From),
              edge_line(E, Line)
            ), Pairs0),
    keysort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    findall(dc(From, Node, Access, Lines),
            ( member(dc(From, Node, Access)-Lines0, Grouped),
              sort(Lines0, Lines)
            ), DataCalls),
    Graph = Graph0.put(external, External).

data_edge(Edge) :-
    get_dict(goal, Edge, M:Goal),
    callable(Goal),
    data_call(M, Goal, _, _),
    !.

%   dynamic_preds(+Vertices, -Dynamic)
%
%   Dynamic is an assoc holding the dynamic predicates of Vertices.

dynamic_preds(Vertices, Dynamic) :-
    findall(PI-true,
            ( member(PI, Vertices),
              PI = M:Name/Arity,
              functor(Head, Name, Arity),
              predicate_property(M:Head, dynamic)
            ), Pairs),
    list_to_assoc(Pairs, Dynamic).

%   foreign_preds(+Vertices, -Foreign)
%
%   Foreign is an assoc holding the foreign predicates of Vertices.

foreign_preds(Vertices, Foreign) :-
    findall(PI-true,
            ( member(PI, Vertices),
              PI = M:Name/Arity,
              functor(Head, Name, Arity),
              predicate_property(M:Head, foreign)
            ), Pairs),
    list_to_assoc(Pairs, Foreign).

%   inlined_preds(+Scope, +Vertices, -Inlined)
%
%   Inlined is an assoc holding the predicates of Vertices for which
%   goal_expansion/2 or goal_expansion/4 has a clause.  Calls to these
%   are typically replaced at compile time, so the call graph does not
%   show them.  The definition is then for running the code on a system
%   that does not expand.  The goal_expansion clauses that count are
%   those of the module of the predicate and those of `user` and
%   `system` in the files of Scope.  A module that does not define
%   goal_expansion/2,4 inherits it from `system`; that does not count
%   as a clause of the module.

inlined_preds(Scope, Vertices, Inlined) :-
    scope_files(Scope, Files),
    findall(PI-true,
            ( member(PI, Vertices),
              PI = M:Name/Arity,
              functor(Head, Name, Arity),
              expanded_by(M, Head, Files)
            ), Pairs0),
    sort(Pairs0, Pairs),
    list_to_assoc(Pairs, Inlined).

expanded_by(M, Head, Files) :-
    (   EM = M
    ;   EM = user
    ;   EM = system
    ),
    (   Expansion = goal_expansion(Head, _)
    ;   Expansion = goal_expansion(Head, _, _, _)
    ),
    predicate_property(EM:Expansion, implementation_module(IM)),
    IM == EM,                           % not inherited from system
    catch(clause(EM:Expansion, _, Ref), _, fail),
    (   EM == M
    ->  true
    ;   clause_property(Ref, file(File)),
        memberchk(File, Files)
    ),
    !.

%   qp_c_function(+PI, -Function) is semidet.
%
%   Function is the C function that implements the foreign predicate
%   PI according to the foreign/3 declarations of library(qpforeign).

qp_c_function(M:Name/Arity, Function) :-
    qp_foreign_module(M),
    current_predicate(M:foreign/3),
    functor(Head, Name, Arity),
    catch(M:foreign(Function, _, Head), _, fail),
    !.

%   db_updates(+External, +Dynamic, -Updates)
%
%   Updates is a list db(From, To, Kind, Lines): From asserts (Kind is
%   `assert`) or retracts (`retract`) clauses of the dynamic predicate
%   To at Lines.  These are found in the calls to assert/1, retract/1,
%   etc. that codewalk reports as calls to other modules.

db_updates(External, Dynamic, Updates) :-
    findall(db(From, To, Kind)-Line,
            ( member(E, External),
              get_dict(goal, E, Goal),
              db_goal(Goal, Kind, To),
              get_assoc(To, Dynamic, _),
              get_dict(from, E, From),
              edge_line(E, Line)
            ), Pairs0),
    keysort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    findall(db(From, To, Kind, Lines),
            ( member(db(From, To, Kind)-Lines0, Grouped),
              sort(Lines0, Lines)
            ), Updates).

db_goal(M:Goal, Kind, PI) :-
    compound(Goal),
    compound_name_arity(Goal, Name, Arity),
    db_predicate(Name/Arity, Kind),
    arg(1, Goal, Clause),
    clause_head(Clause, M, HM:Head),
    callable(Head),
    functor(Head, HName, HArity),
    (   predicate_property(HM:Head, imported_from(IM))
    ->  true
    ;   IM = HM
    ),
    PI = IM:HName/HArity.

db_predicate(assert/1,     assert).
db_predicate(asserta/1,    assert).
db_predicate(assertz/1,    assert).
db_predicate(asserta/2,    assert).
db_predicate(assertz/2,    assert).
db_predicate(assert/2,     assert).
db_predicate(retract/1,    retract).
db_predicate(retractall/1, retract).

clause_head(Clause, _, _) :-
    var(Clause),
    !,
    fail.
clause_head(Q:Clause, _, Head) :-
    !,
    atom(Q),
    clause_head(Clause, Q, Head).
clause_head((Head0:-_), M, Head) :-
    !,
    clause_head(Head0, M, Head).
clause_head(Head, M, M:Head).

%   dynamic_colour(-Colour)
%   foreign_colour(-Colour)
%
%   Colour is the colour PceEmacs uses for calls to dynamic or foreign
%   predicates as #RRGGBB.

dynamic_colour(Hex) :-
    goal_colour(dynamic(_), magenta, Hex).

foreign_colour(Hex) :-
    goal_colour(foreign(_), darkturquoise, Hex).

goal_colour(Class, Default, Hex) :-
    (   catch(syntax_colour(goal(Class, _), Attrs), _, fail),
        memberchk(colour(Name), Attrs)
    ->  true
    ;   Name = Default
    ),
    (   catch(get(colour(Name), hex, Hex0), _, fail)
    ->  Hex = Hex0
    ;   get(colour(Default), hex, Hex)
    ).

%   drop_private(+Graph0, -Graph)
%
%   Remove the predicates whose name starts with `$`, those for which
%   hide_predicate/1 is true and those shown as data nodes from Graph0,
%   unless they are called from the other predicates in scope.  The
%   first are typically generated by the compiler, e.g., `'$pldoc'/4`
%   or `'$mode'/2`.

drop_private(Graph0, Graph) :-
    partition(private_pi, Graph0.vertices, Private, Public),
    (   Private == []
    ->  Graph = Graph0
    ;   ugraph_reachable(Public, Graph0.ugraph, Reachable),
        exclude(reachable_pi(Reachable), Private, Drop),
        list_to_ord_set(Drop, DropSet),
        ord_subtract(Graph0.vertices, DropSet, Vertices),
        del_vertices(Graph0.ugraph, DropSet, UGraph),
        exclude(edge_touches(DropSet), Graph0.edges, Edges),
        exclude(edge_from(DropSet), Graph0.external, External),
        Graph = Graph0.put(_{vertices:Vertices, ugraph:UGraph,
                             edges:Edges, external:External})
    ).

private_pi(PI) :-
    PI = _:Name/_,
    (   sub_atom(Name, 0, _, _, $)
    ->  true
    ;   hide_predicate(PI)
    ->  true
    ;   data_predicate(PI)
    ).

reachable_pi(Reachable, PI) :-
    get_assoc(PI, Reachable, _).

edge_touches(Set, Edge) :-
    (   ord_memberchk(Edge.from, Set)
    ->  true
    ;   ord_memberchk(Edge.to, Set)
    ).

edge_from(Set, Edge) :-
    ord_memberchk(Edge.from, Set).

%   ugraph_reachable(+Starts, +UGraph, -Reachable)
%
%   Reachable is an assoc holding the vertices that can be reached
%   from Starts by following one or more edges.

ugraph_reachable(Starts, UGraph, Reachable) :-
    list_to_assoc(UGraph, Neighbours),
    empty_assoc(R0),
    foldl(reach_from(Neighbours), Starts, R0, Reachable).

reach_from(Neighbours, V, R0, R) :-
    get_assoc(V, Neighbours, Ns),
    reach_list(Ns, Neighbours, R0, R).

reach_list([], _, R, R).
reach_list([V|Vs], Neighbours, R0, R) :-
    (   get_assoc(V, R0, _)
    ->  R1 = R0
    ;   put_assoc(V, R0, true, R2),
        reach_from(Neighbours, V, R2, R1)
    ),
    reach_list(Vs, Neighbours, R1, R).

%   external_calls(+Edges, -External, -Calls)
%
%   External is a list (From-Module)-Count of the calls from predicates
%   in scope to predicates of Module outside it, except for the
%   predicates of the system.  Calls is a list (From-To)-Lines of these
%   calls.

external_calls(Edges, External, Calls) :-
    findall((From-To)-Line,
            ( member(E, Edges),
              get_dict(to, E, To),
              To = M:_,
              \+ module_property(M, class(system)),
              get_dict(from, E, From),
              edge_line(E, Line)
            ), Pairs0),
    findall(From-M, member((From-(M:_))-_, Pairs0), FM0),
    msort(FM0, FM),
    clumped(FM, External),
    keysort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Calls).

exported(Vertices, Exported) :-
    findall(PI-true,
            ( member(PI, Vertices),
              PI = M:Name/Arity,
              module_property(M, exports(Exports)),
              memberchk(Name/Arity, Exports)
            ), Pairs),
    list_to_assoc(Pairs, Exported).

%   The module whose predicates are shown without module qualification.

home_module([module(M)], M) :-
    atom(M),
    !.
home_module([files(F)], M) :-
    module_property(M, file(F)),
    !.
home_module(_, user).

calls(Edges, SCCEdges, Calls) :-
    findall(Key-c(Line, false, false),
            ( member(E, Edges),
              edge_key(E, Key),
              edge_line(E, Line)
            ), Plain),
    findall(Key-c(Line, Left, Pruned),
            ( member(E, SCCEdges),
              edge_key(E, Key),
              edge_line(E, Line),
              get_dict(left, E, Left),
              get_dict(pruned, E, Pruned)
            ), Annotated),
    findall(Key, member(Key-_, Plain), Keys0),
    sort(Keys0, Keys),
    findall(Key-calls(Count, Lines, Left, Pruned),
            ( member(Key, Keys),
              aggregate_calls(Key, Plain, Annotated, Count, Lines,
                              Left, Pruned)
            ), Pairs),
    list_to_assoc(Pairs, Calls).

aggregate_calls(Key, Plain, Annotated, Count, Lines, Left, Pruned) :-
    findall(L, member(Key-c(L,_,_), Plain), Ls),
    length(Ls, Count),
    sort(Ls, Lines),
    (   memberchk(Key-c(_, true, _), Annotated)
    ->  Left = true
    ;   Left = false
    ),
    (   memberchk(Key-c(_, _, true), Annotated)
    ->  Pruned = true
    ;   Pruned = false
    ).

edge_key(Edge, From-To) :-
    get_dict(from, Edge, From),
    get_dict(to, Edge, To).

edge_line(Edge, Line) :-
    (   get_dict(line_count, Edge.location, Line0)
    ->  Line = Line0
    ;   Line = (-)
    ).

relations(Calls, Callers, Callees) :-
    assoc_to_list(Calls, Pairs),
    findall(To-(From-Count), member((From-To)-calls(Count,_,_,_), Pairs),
            Up0),
    findall(From-(To-Count), member((From-To)-calls(Count,_,_,_), Pairs),
            Down0),
    grouped(Up0, Callers),
    grouped(Down0, Callees).

grouped(Pairs0, Assoc) :-
    keysort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    list_to_assoc(Grouped, Assoc).

selected(Scope, Options, Selected) :-
    option(auto_table(true), Options, true),
    analysis_spec(Scope, Spec),
    catch(auto_table_analysis(Spec, Analysis, []), _, fail),
    !,
    findall(PI-true, member(PI-_, Analysis.selected), Pairs),
    list_to_assoc(Pairs, Selected).
selected(_, _, Selected) :-
    empty_assoc(Selected).

analysis_spec([files(F)], file(F)) :- !.
analysis_spec([module(M)], module(M)) :- !.
analysis_spec([goal(G)], goal(G)).


                 /*******************************
                 *            GRAPH             *
                 *******************************/

%!  call_graph_term(+Model, +Show, +Limits, +Expanded, -Graph) is det.
%
%   Graph is the graph of Model for graphviz_graph_display/2.  Show is
%   focus(PI) for the graph around PI or `sccs` for the SCCs.  Limits
%   is the limits(...) term of focus_graph/5 and Expanded a list of
%   Dir-PI of which all relatives are shown.  The nodes of Graph are
%   named n0, n1, ...; for focus(PI), PI is n0.  Graph is
%   ids(Ids, graph(Options, Items, Edges)), where Ids maps each node
%   name to the predicate or to more(Dir, PI, Count) for a node that
%   stands for the hidden relatives of PI.  The tooltip of a predicate
%   node is tip(PI, Rows), the data for tip_content/4.  The viewer
%   makes it into a graphical when it is needed.

call_graph_term(Model, focus(Focus), Limits, Expanded,
                ids(Ids, graph(Options, Items, Edges))) :-
    !,
    Relatives = pce_call_graph:cg_relatives(Model),
    focus_graph(Relatives, Focus, Limits, Nodes0, FEdges),
    focus_show_all(Relatives, Expanded, Nodes0, Preds),
    reachable(up, FEdges, [Focus], Above),
    reachable(down, FEdges, [Focus], Below),
    findall(more(Dir, P, N),
            ( (   Dir = up, member(P, Above)
              ;   Dir = down, member(P, Below)
              ),
              focus_hidden(Relatives, Dir, P, Preds, N, _)
            ), Mores),
    append(Preds, Mores, Nodes),
    numbered_ids(Nodes, 0, Ids),
    graph_options(Options),
    findall(node(Id, Attrs),
            ( member(Id-N, Ids),
              node_attrs(Model, N, Focus, Attrs)
            ), Items),
    pred_edges(Model, Preds, Ids, PredEdges),
    findall(edge(From, To, Attrs),
            ( member(Id-more(Dir, P, Count), Ids),
              memberchk(PId-P, Ids),
              more_edge(Dir, PId, Id, From, To),
              format(string(Tip), '~D more', [Count]),
              Attrs = [style=dashed, color='#909090', tooltip=Tip]
            ), MoreEdges),
    empty_assoc(NoRep),
    db_edges(Model, NoRep, Ids, DBEdges),
    append([PredEdges, MoreEdges, DBEdges], Edges).
call_graph_term(Model, structure, _Limits, _Expanded,
                ids(Ids, graph(Options, Items, Edges))) :-
    !,
    Preds = Model.vertices,
    findall(M, member(_-M-_, Model.external), Ms0),
    sort(Ms0, Ms),
    findall(module(M), member(M, Ms), Mods),
    findall(data(D), member(D, Model.data), Data),
    append([Preds, Mods, Data], Nodes),
    numbered_ids(Nodes, 0, Ids),
    Options = [ graph([rankdir='LR', nodesep=0.2, ranksep=0.6]),
                node([ shape=box, style=filled, fontname='Helvetica',
                       fontsize=10, fontcolor=black, color='#606060',
                       penwidth=2
                     ]),
                edge([ fontname='Helvetica', fontsize=9, arrowsize=0.6,
                       color='#606060', fontcolor='#606060'
                     ])
              ],
    findall(cluster(CId, CAttrs, CNodes),
            ( nth1(K, Model.sccs, SCC),
              SCC.members = [_,_|_],
              format(atom(CId), 'cluster_~d', [K]),
              scc_attrs(SCC, CAttrs),
              findall(node(Id, Attrs),
                      ( member(PI, SCC.members),
                        memberchk(Id-PI, Ids),
                        structure_node_attrs(Model, PI, Attrs)
                      ), CNodes)
            ), Clusters),
    findall(node(Id, Attrs),
            ( member(Id-N, Ids),
              \+ mutually_recursive(Model, N),
              structure_node_attrs(Model, N, Attrs)
            ), Plain),
    append(Clusters, Plain, Items),
    pred_edges(Model, Preds, Ids, PredEdges),
    findall(edge(FromId, ModId, [label=Label, tooltip=Tip]),
            ( member((From-M)-Count, Model.external),
              memberchk(FromId-From, Ids),
              memberchk(ModId-module(M), Ids),
              format(string(Label), '~D', [Count]),
              pi_label(From, -, FromName),
              format(string(Tip), '~w calls ~D predicates of ~w',
                     [FromName, Count, M])
            ), ExtEdges),
    empty_assoc(NoRep),
    db_edges(Model, NoRep, Ids, DBEdges),
    data_edges(Model, NoRep, Ids, DataEdges),
    append([PredEdges, ExtEdges, DBEdges, DataEdges], Edges).
call_graph_term(Model, overview, _Limits, Expanded,
                ids(Ids, graph(Options, Items, Edges))) :-
    !,
    file_dominators(Model, IDom),
    children_assoc(IDom, Children),
    child_list(Children, '$root', Tops),
    visible(Tops, Children, Expanded, Visible0, []),
    sort(Visible0, Visible),
    findall(M, member(_-M-_, Model.external), Ms0),
    sort(Ms0, Ms),
    findall(module(M), member(M, Ms), Mods),
    findall(data(D), member(D, Model.data), Data),
    append([Visible, Mods, Data], Nodes),
    numbered_ids(Nodes, 0, Ids),
    representatives(Model, IDom, Visible, Rep),
    Options = [ graph([rankdir='LR', nodesep=0.2, ranksep=0.6]),
                node([ shape=box, style=filled, fontname='Helvetica',
                       fontsize=10, fontcolor=black, color='#606060',
                       penwidth=2
                     ]),
                edge([ fontname='Helvetica', fontsize=9, arrowsize=0.6,
                       color='#606060', fontcolor='#606060'
                     ])
              ],
    maplist(overview_item(Model, Children, Expanded, Rep, Ids), Tops, Items0),
    findall(node(Id, Attrs),
            ( member(Id-N, Ids),
              ( N = module(_) ; N = data(_) ),
              structure_node_attrs(Model, N, Attrs)
            ), ModItems),
    append(Items0, ModItems, Items),
    overview_edges(Model, Rep, Ids, CallEdges),
    db_edges(Model, Rep, Ids, DBEdges),
    data_edges(Model, Rep, Ids, DataEdges),
    append([CallEdges, DBEdges, DataEdges], Edges).
call_graph_term(Model, sccs, _Limits, _Expanded,
                ids(Ids, graph(Options, Clusters, Edges))) :-
    findall(PI, (member(SCC, Model.sccs), member(PI, SCC.members)), Preds),
    numbered_ids(Preds, 0, Ids),
    graph_options(Options),
    findall(cluster(CId, CAttrs, Nodes),
            ( nth1(K, Model.sccs, SCC),
              format(atom(CId), 'cluster_~d', [K]),
              scc_attrs(SCC, CAttrs),
              findall(node(Id, Attrs),
                      ( member(PI, SCC.members),
                        memberchk(Id-PI, Ids),
                        node_attrs(Model, PI, -, Attrs)
                      ), Nodes)
            ), Clusters),
    findall(Edge,
            ( member(SCC, Model.sccs),
              pred_edges(Model, SCC.members, Ids, SCCEdges),
              member(Edge, SCCEdges)
            ), Edges).

%   data_node_props(+Node, -Properties)
%
%   Properties of the data node Node from data_node/2, with a label if
%   the hook does not define one.

data_node_props(Node, Props) :-
    (   data_node(Node, Props0)
    ->  true
    ;   Props0 = []
    ),
    (   memberchk(label(_), Props0)
    ->  Props = Props0
    ;   format(string(Label), '~q', [Node]),
        Props = [label(Label)|Props0]
    ).

data_label(Node, Label) :-
    data_node_props(Node, Props),
    memberchk(label(Label), Props).

%   data_edges(+Model, +Rep, +Ids, -Edges)
%
%   Edges from the nodes that read or update a data node to the data
%   node.  Updates are dashed.

data_edges(Model, Rep, Ids, Edges) :-
    findall((FromId-ToId)-Access,
            ( member(dc(From, Node, Access, _), Model.data_calls),
              node_id(Rep, Ids, From, FromId),
              memberchk(ToId-data(Node), Ids)
            ), Pairs0),
    sort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    findall(edge(FromId, ToId, Attrs),
            ( member((FromId-ToId)-Accesses, Grouped),
              data_edge_attrs(Ids, FromId, ToId, Accesses, Attrs)
            ), Edges).

data_edge_attrs(Ids, FromId, ToId, Accesses, Attrs) :-
    memberchk(FromId-From, Ids),
    memberchk(ToId-data(Node), Ids),
    data_node_props(Node, Props),
    memberchk(label(NodeLabel), Props),
    (   memberchk(color(Colour), Props)
    ->  true
    ;   Colour = '#606060'
    ),
    pi_label(From, -, FromName),
    (   memberchk(update, Accesses)
    ->  (   memberchk(read, Accesses)
        ->  What = "reads and updates"
        ;   What = "updates"
        ),
        Style = [style=dashed]
    ;   What = "reads",
        Style = []
    ),
    format(string(Tip), '~w ~w ~w\n(right-click to show where)',
           [FromName, What, NodeLabel]),
    append([tooltip=Tip, color=Colour], Style, Attrs).

%   db_edges(+Model, +Rep, +Ids, -Edges)
%
%   Edges are the dashed edges from the nodes that assert or retract
%   clauses of a dynamic predicate to the node of the predicate.  Rep
%   maps a predicate to the node that represents it in the overview.

db_edges(Model, Rep, Ids, Edges) :-
    findall((FromId-ToId)-Kind,
            ( member(db(From, To, Kind, _), Model.db),
              node_id(Rep, Ids, From, FromId),
              node_id(Rep, Ids, To, ToId),
              FromId \== ToId
            ), Pairs0),
    sort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    (   Grouped == []
    ->  Edges = []
    ;   dynamic_colour(Colour),
        findall(edge(FromId, ToId, Attrs),
                ( member((FromId-ToId)-Kinds, Grouped),
                  db_edge_attrs(Ids, FromId, ToId, Kinds, Colour, Attrs)
                ), Edges)
    ).

node_id(Rep, Ids, PI, Id) :-
    (   get_assoc(PI, Rep, R)
    ->  true
    ;   R = PI
    ),
    memberchk(Id-R, Ids),
    !.

db_edge_attrs(Ids, FromId, ToId, Kinds, Colour, Attrs) :-
    memberchk(FromId-From, Ids),
    memberchk(ToId-To, Ids),
    pi_label(From, -, FromName),
    pi_label(To, -, ToName),
    (   Kinds == [assert]
    ->  Label = "+", What = "asserts clauses of"
    ;   Kinds == [retract]
    ->  Label = "\u2212", What = "retracts clauses of"
    ;   Label = "\u00b1", What = "asserts and retracts clauses of"
    ),
    format(string(Tip), '~w ~w ~w\n(right-click to show where)',
           [FromName, What, ToName]),
    Attrs = [ label=Label, tooltip=Tip, style=dashed, color=Colour,
              fontcolor=Colour
            ].

more_edge(up,   PId, Id, Id, PId).
more_edge(down, PId, Id, PId, Id).

graph_options([ graph([rankdir='TB', nodesep=0.25, ranksep=0.45]),
                node([ shape=box, style=filled, fontname='Helvetica',
                       fontsize=10, fontcolor=black, color='#606060',
                       penwidth=2
                     ]),
                edge([ fontname='Helvetica', fontsize=9, arrowsize=0.7,
                       color='#404040', fontcolor='#404040'
                     ])
              ]).

numbered_ids([], _, []).
numbered_ids([N|T0], I, [Id-N|T]) :-
    format(atom(Id), 'n~d', [I]),
    I1 is I+1,
    numbered_ids(T0, I1, T).

%   cg_relatives(+Model, +Dir, +PI, -Related)
%
%   The relatives of PI for focus_graph/5, weighted by the number of
%   calls in the source.

:- public cg_relatives/4.

cg_relatives(Model, Dir, PI, Related) :-
    dir_key(Dir, Key),
    (   get_assoc(PI, Model.Key, Others)
    ->  findall(relative(Count, Other, Count),
                member(Other-Count, Others),
                Related)
    ;   Related = []
    ).

dir_key(up, callers).
dir_key(down, callees).

reachable(Dir, Edges, Preds, Reached) :-
    reachable(Preds, Dir, Edges, Preds, Reached).

reachable([], _, _, Reached, Reached).
reachable([P|Queue], Dir, Edges, Seen, Reached) :-
    findall(Q, ( member(edge(F, T, _, _), Edges),
                 dir_ends(Dir, F, T, P, Q),
                 \+ memberchk(Q, Seen)
               ), New0),
    list_to_set(New0, New),
    append(Seen, New, Seen1),
    append(Queue, New, Queue1),
    reachable(Queue1, Dir, Edges, Seen1, Reached).

dir_ends(up,   F, T, T, F).
dir_ends(down, F, T, F, T).

%   pred_edges(+Model, +Preds, +Ids, -Edges)
%
%   The calls between the predicates of Preds, including calls of a
%   predicate to itself.

pred_edges(Model, Preds, Ids, Edges) :-
    findall(edge(FromId, ToId, Attrs),
            ( member(From, Preds),
              get_assoc(From, Model.callees, Callees),
              member(To-_, Callees),
              memberchk(To, Preds),
              memberchk(FromId-From, Ids),
              memberchk(ToId-To, Ids),
              get_assoc(From-To, Model.calls, Calls),
              edge_attrs(From, To, Calls, Attrs)
            ), Edges).


                 /*******************************
                 *          ATTRIBUTES          *
                 *******************************/

%!  file_dominators(+Model, -IDom) is det.
%
%   IDom is an assoc that maps each predicate of Model to its immediate
%   dominator in the call graph from the entry points, or `'$root'`.
%   The entry points are the exported predicates and the predicates
%   that are not called by other predicates in the file.  If
%   predicates are still unreachable, e.g., a recursive predicate that
%   is not called, the first of them is an entry point as well.  A
%   predicate dominated by another can only be reached through it: it
%   is part of how the other is implemented.

file_dominators(Model, IDom) :-
    Vertices = Model.vertices,
    findall(P,
            ( member(P, Vertices),
              (   get_assoc(P, Model.exported, _)
              ->  true
              ;   get_assoc(P, Model.dynamic, _)
              ->  true
              ;   \+ ( get_assoc(P, Model.callers, Cs),
                       member(C-_, Cs),
                       C \== P
                     )
              )
            ), Entries0),
    all_entries(Model, Vertices, Entries0, Entries),
    findall(P-Qs,
            ( member(P, Vertices),
              file_callees(Model, P, Qs)
            ), SuccPairs),
    list_to_assoc(['$root'-Entries|SuccPairs], Succ),
    postorder(Succ, '$root', PostOrder),
    numbered_order(PostOrder, 0, Numbers),
    list_to_assoc(Numbers, PO),
    reverse(PostOrder, [_|RPO]),
    predecessors(Succ, Preds),
    list_to_assoc(['$root'-'$root'], IDom0),
    dominator_fixpoint(RPO, Preds, PO, IDom0, IDom1),
    del_assoc('$root', IDom1, _, IDom).

file_callees(Model, P, Qs) :-
    (   get_assoc(P, Model.callees, Cs)
    ->  findall(Q, (member(Q-_, Cs), Q \== P), Qs)
    ;   Qs = []
    ).

all_entries(Model, Vertices, Entries0, Entries) :-
    reachable_from(Model, Entries0, Reached),
    (   member(P, Vertices),
        \+ get_assoc(P, Reached, _)
    ->  all_entries(Model, Vertices, [P|Entries0], Entries)
    ;   Entries = Entries0
    ).

reachable_from(Model, Starts, Reached) :-
    empty_assoc(R0),
    foldl(reach(Model), Starts, R0, Reached).

reach(Model, P, R0, R) :-
    (   get_assoc(P, R0, _)
    ->  R = R0
    ;   put_assoc(P, R0, true, R1),
        file_callees(Model, P, Qs),
        foldl(reach(Model), Qs, R1, R)
    ).

postorder(Succ, Root, PostOrder) :-
    empty_assoc(V0),
    postorder(Root, Succ, V0, _, PostOrder, []).

postorder(N, Succ, V0, V, L0, L) :-
    put_assoc(N, V0, true, V1),
    (   get_assoc(N, Succ, Ss)
    ->  true
    ;   Ss = []
    ),
    postorder_list(Ss, Succ, V1, V, L0, [N|L]).

postorder_list([], _, V, V, L, L).
postorder_list([S|Ss], Succ, V0, V, L0, L) :-
    (   get_assoc(S, V0, _)
    ->  postorder_list(Ss, Succ, V0, V, L0, L)
    ;   postorder(S, Succ, V0, V1, L0, L1),
        postorder_list(Ss, Succ, V1, V, L1, L)
    ).

numbered_order([], _, []).
numbered_order([N|T0], I, [N-I|T]) :-
    I1 is I+1,
    numbered_order(T0, I1, T).

predecessors(Succ, Preds) :-
    assoc_to_list(Succ, Pairs),
    findall(Q-P, (member(P-Qs, Pairs), member(Q, Qs)), QP0),
    keysort(QP0, QP),
    group_pairs_by_key(QP, Grouped),
    list_to_assoc(Grouped, Preds).

%   The iterative algorithm of Cooper, Harvey and Kennedy, "A Simple,
%   Fast Dominance Algorithm".

dominator_fixpoint(RPO, Preds, PO, IDom0, IDom) :-
    foldl(update_idom(Preds, PO), RPO, IDom0-false, IDom1-Changed),
    (   Changed == true
    ->  dominator_fixpoint(RPO, Preds, PO, IDom1, IDom)
    ;   IDom = IDom1
    ).

update_idom(Preds, PO, B, IDom0-C0, IDom-C) :-
    get_assoc(B, Preds, Ps),
    include(has_idom(IDom0), Ps, Processed),
    Processed = [First|Rest],
    foldl(intersect(IDom0, PO), Rest, First, New),
    (   get_assoc(B, IDom0, Old),
        Old == New
    ->  IDom = IDom0, C = C0
    ;   put_assoc(B, IDom0, New, IDom), C = true
    ).

has_idom(IDom, P) :-
    get_assoc(P, IDom, _).

intersect(IDom, PO, B1, B2, D) :-
    get_assoc(B1, PO, N1),
    get_assoc(B2, PO, N2),
    (   N1 =:= N2
    ->  D = B1
    ;   N1 < N2
    ->  get_assoc(B1, IDom, U1),
        intersect(IDom, PO, U1, B2, D)
    ;   get_assoc(B2, IDom, U2),
        intersect(IDom, PO, B1, U2, D)
    ).

children_assoc(IDom, Children) :-
    assoc_to_list(IDom, Pairs),
    findall(D-P, member(P-D, Pairs), DP0),
    keysort(DP0, DP),
    group_pairs_by_key(DP, Grouped),
    list_to_assoc(Grouped, Children).

child_list(Children, P, Cs) :-
    (   get_assoc(P, Children, Cs)
    ->  true
    ;   Cs = []
    ).

%   visible(+Groups, +Children, +Expanded, -Visible, ?Tail)
%
%   The visible groups: Groups and, for those that are expanded, their
%   children.

visible([], _, _, V, V).
visible([G|Gs], Children, Expanded, [G|V0], V) :-
    (   memberchk(G, Expanded)
    ->  child_list(Children, G, Cs),
        visible(Cs, Children, Expanded, V0, V1)
    ;   V0 = V1
    ),
    visible(Gs, Children, Expanded, V1, V).

%   representatives(+Model, +IDom, +Visible, -Rep)
%
%   Rep maps each predicate to the visible group it is part of.

representatives(Model, IDom, Visible, Rep) :-
    findall(P-R,
            ( member(P, Model.vertices),
              representative(P, IDom, Visible, R)
            ), RepPairs),
    list_to_assoc(RepPairs, Rep).

overview_representatives(Model, Expanded, Rep) :-
    file_dominators(Model, IDom),
    children_assoc(IDom, Children),
    child_list(Children, '$root', Tops),
    visible(Tops, Children, Expanded, Visible, []),
    representatives(Model, IDom, Visible, Rep).

%!  edge_calls(+Model, +Show, +Expanded, +From, +To, -Calls) is det.
%
%   Calls is a list call(Caller, Callee, Lines) of the calls the edge
%   from the node From to the node To stands for.  In the overview,
%   these are the calls between the predicates of the groups From and
%   To.  If To is module(M), these are the calls to predicates of M.

edge_calls(Model, Show, Expanded, From, To, Calls) :-
    (   Show == overview
    ->  overview_representatives(Model, Expanded, Rep)
    ;   empty_assoc(Rep)
    ),
    (   To = module(M)
    ->  findall(call(P, Q, Lines),
                ( member((P-Q)-Lines, Model.external_calls),
                  Q = M:_,
                  represented(Rep, P, From)
                ), Calls0)
    ;   findall(call(P, Q, Lines),
                ( member(P, Model.vertices),
                  represented(Rep, P, From),
                  get_assoc(P, Model.callees, Cs),
                  member(Q-_, Cs),
                  represented(Rep, Q, To),
                  get_assoc(P-Q, Model.calls, calls(_, Lines, _, _))
                ), Calls0)
    ),
    sort(Calls0, Calls).

%!  edge_paths(+Model, +Show, +Expanded, +From, +To, -Paths) is det.
%
%   Paths is a list path(Hops, Callee) for the calls the edge from From
%   to To stands for, where Hops is a list hop(Caller, Callee, Lines)
%   that leads from From through the predicates hidden in its group to
%   the predicate that makes the call.  The callee is To itself, unless
%   To is a module: a predicate called from outside a group cannot be
%   part of it.

edge_paths(Model, Show, Expanded, From, To, Paths) :-
    edge_calls(Model, Show, Expanded, From, To, Calls),
    (   Show == overview
    ->  overview_representatives(Model, Expanded, Rep)
    ;   empty_assoc(Rep)
    ),
    maplist(call_path(Model, Rep, From), Calls, Paths).

call_path(Model, Rep, From, call(P, Q, Lines), path(Hops, Q)) :-
    (   P == From
    ->  Path = [P]
    ;   group_path(Model, Rep, From, P, Path)
    ->  true
    ;   Path = [P]
    ),
    path_hops(Path, Model, Hops0),
    append(Hops0, [hop(P, Q, Lines)], Hops).

path_hops([_], _, []) :- !.
path_hops([A,B|T], Model, [hop(A, B, Lines)|Hops]) :-
    (   get_assoc(A-B, Model.calls, calls(_, Lines, _, _))
    ->  true
    ;   Lines = []
    ),
    path_hops([B|T], Model, Hops).

%   group_path(+Model, +Rep, +From, +To, -Path)
%
%   Path is a shortest call path From ... To through the predicates
%   of the group of From (breadth first).

group_path(Model, Rep, From, To, Path) :-
    list_to_assoc([From-true], Seen),
    group_path_([[From]], Model, Rep, From, To, Seen, RevPath),
    reverse(RevPath, Path).

group_path_([[X|Path]|Queue], Model, Rep, G, To, Seen0, RevPath) :-
    (   X == To
    ->  RevPath = [X|Path]
    ;   (   get_assoc(X, Model.callees, Cs)
        ->  true
        ;   Cs = []
        ),
        findall(Y, ( member(Y-_, Cs),
                     \+ get_assoc(Y, Seen0, _),
                     represented(Rep, Y, G)
                   ), Ys0),
        sort(Ys0, Ys),
        foldl(seen, Ys, Seen0, Seen),
        findall([Y,X|Path], member(Y, Ys), New),
        append(Queue, New, Queue1),
        group_path_(Queue1, Model, Rep, G, To, Seen, RevPath)
    ).

seen(X, A0, A) :-
    put_assoc(X, A0, true, A).

%!  expand_to_show(+Model, +Expanded0, +PIs, -Expanded) is det.
%
%   Expanded holds the groups to expand in the overview such that all
%   PIs are shown: those that dominate a hidden PI, up to a shown one.

expand_to_show(Model, Expanded0, PIs, Expanded) :-
    file_dominators(Model, IDom),
    foldl(expand_for(Model, IDom), PIs, Expanded0, Expanded).

expand_for(Model, IDom, PI, Expanded0, Expanded) :-
    overview_representatives(Model, Expanded0, Rep),
    (   get_assoc(PI, Rep, R),
        R \== PI,
        get_assoc(PI, IDom, D),
        D \== '$root'
    ->  (   memberchk(D, Expanded0)
        ->  Expanded1 = Expanded0
        ;   Expanded1 = [D|Expanded0]
        ),
        expand_for(Model, IDom, D, Expanded1, Expanded2),
        expand_for(Model, IDom, PI, Expanded2, Expanded)
    ;   Expanded = Expanded0
    ).

represented(Rep, P, Node) :-
    (   get_assoc(P, Rep, R)
    ->  R == Node
    ;   P == Node
    ).

representative(P, IDom, Visible, R) :-
    (   memberchk(P, Visible)
    ->  R = P
    ;   get_assoc(P, IDom, D),
        D \== '$root'
    ->  representative(D, IDom, Visible, R)
    ;   R = P
    ).

overview_item(Model, Children, Expanded, Rep, Ids, G, Item) :-
    memberchk(Id-G, Ids),
    findall(P, (gen_assoc(P, Rep, G), P \== G), Hidden),
    overview_node_attrs(Model, G, Hidden, Attrs),
    (   memberchk(G, Expanded)
    ->  child_list(Children, G, Cs),
        maplist(overview_item(Model, Children, Expanded, Rep, Ids), Cs,
                Items),
        format(atom(CId), 'cluster_~w', [Id]),
        pi_label(G, Model.home, Label),
        format(string(Tip), '~w and the predicates only it uses\n\c
                             Click the label or frame to hide them',
               [Label]),
        Item = cluster(CId, [label=Label, tooltip=Tip, separate=true,
                             color='#8090b0', style=rounded],
                       [node(Id, Attrs)|Items])
    ;   Item = node(Id, Attrs)
    ).

overview_node_attrs(Model, G, Hidden, Attrs) :-
    structure_node_attrs(Model, G, Attrs0),
    length(Hidden, N),
    (   N =:= 0
    ->  Attrs = Attrs0
    ;   memberchk(label=L0, Attrs0),
        format(string(Label), '~w\n+~D', [L0, N]),
        add_tip_row(group(Hidden), Attrs0, Attrs1),
        merge_attrs([label=Label], Attrs1, Attrs)
    ).

name_order(PI, Order-Name-PI) :-
    PI = _:Name/_,
    (   sub_atom(Name, 0, _, _, '_')
    ->  Order = 1
    ;   Order = 0
    ).

short_pi(Home, PI, Label) :-
    pi_label(PI, Home, Label).

overview_edges(Model, Rep, Ids, Edges) :-
    findall((R1-R2)-Count,
            ( member(From, Model.vertices),
              get_assoc(From, Model.callees, Cs),
              member(To-Count, Cs),
              get_assoc(From, Rep, R1),
              get_assoc(To, Rep, R2),
              (   R1 \== R2
              ;   From == To, R1 == From
              )
            ), Pairs0),
    findall((R-module(M))-Count,
            ( member((From-M)-Count, Model.external),
              get_assoc(From, Rep, R)
            ), ModPairs),
    append(Pairs0, ModPairs, Pairs1),
    keysort(Pairs1, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    findall(edge(F, T, Attrs),
            ( member((R1-R2)-Counts, Grouped),
              sum_list(Counts, N),
              memberchk(F-R1, Ids),
              memberchk(T-R2, Ids),
              overview_edge_tooltip(Model, R1, R2, N, Tip),
              (   N > 1
              ->  format(string(L), '~D', [N]),
                  Attrs = [label=L, tooltip=Tip]
              ;   Attrs = [tooltip=Tip]
              )
            ), Edges).

overview_edge_tooltip(Model, From, To, N, Tip) :-
    node_name(Model, From, FromName),
    node_name(Model, To, ToName),
    (   N =:= 1
    ->  Calls = "1 call"
    ;   format(string(Calls), '~D calls', [N])
    ),
    format(string(Tip), '~w \u2192 ~w\n~w (right-click to show them)',
           [FromName, ToName, Calls]).

node_name(_, module(M), M) :- !.
node_name(Model, PI, Name) :-
    pi_label(PI, Model.home, Name).

%!  hide_utilities(+MinFanIn, +Ids, +Included, +Extracted, +Graph0,
%!                  -Graph) is det.
%
%   A node that is called from at least MinFanIn other nodes and calls
%   at most one other node is a _utility_.  A node that calls more is
%   part of the structure, however many callers it has.  Calls to utilities make a graph hard to read: they are
%   left out and the utilities are put together in a cluster.  Their
%   label tells from how many nodes they are called and the tooltip of
%   a caller tells which utilities it uses.  Utilities whose node in
%   Ids (a list Id-Node) is in Included stay in the graph.  Nodes in
%   Extracted are utilities anyway.  MinFanIn is `inf` to extract
%   these only.

hide_utilities(MinFanIn, Ids, Included, Extracted,
               graph(Options, Items0, Edges0),
               graph(Options, Items, Edges)) :-
    findall(To-From,
            ( member(edge(From, To, _), Edges0),
              From \== To
            ), Pairs0),
    sort(Pairs0, Pairs),
    pairs_keys(Pairs, Tos),
    clumped_keys(Tos, FanIns),
    findall(Id-N,
            ( member(Id-N, FanIns),
              N >= MinFanIn,
              \+ ( memberchk(Id-Node0, Ids), % not a module or data
                   Node0 \= _:_/_
                 ),
              aggregate_all(count, member(_-Id, Pairs), OutDegree),
              OutDegree =< 1,
              \+ ( memberchk(Id-Node, Ids),
                   memberchk(Node, Included)
                 )
            ), Auto),
    findall(Id-N,
            ( member(Id-Node, Ids),
              memberchk(Node, Extracted),
              \+ memberchk(Id-_, Auto),
              aggregate_all(count, member(Id-_, Pairs), N)
            ), Manual),
    append(Auto, Manual, Utilities),
    (   Utilities == []
    ->  Items = Items0,
        Edges = Edges0
    ;   exclude(utility_edge(Utilities), Edges0, Edges),
        findall(From-To,
                ( member(edge(From, To, _), Edges0),
                  memberchk(To-_, Utilities),
                  From \== To
                ), Uses0),
        sort(Uses0, Uses),
        remove_items(Items0, Ids, Utilities, Uses, Items1, UtilItems0),
        maplist(utility_label(Utilities), UtilItems0, UtilItems),
        append(Items1,
               [ cluster(cluster_utilities,
                         [ label="Utilities",
                           color='#a0a0a0', style=rounded
                         ],
                         UtilItems)
               ], Items)
    ).

clumped_keys(Keys, Counts) :-
    msort(Keys, Sorted),
    clumped(Sorted, Counts).

utility_edge(Utilities, edge(From, To, _)) :-
    From \== To,
    memberchk(To-_, Utilities).

%   remove_items(+Items0, +Ids, +Utilities, +Uses, -Items, -UtilityItems)
%
%   Take the utility nodes out of Items0, also out of clusters, and
%   tell their callers which utilities they use.

remove_items([], _, _, _, [], []).
remove_items([node(Id, Attrs)|T0], Ids, Utils, Uses, Items, UItems) :-
    !,
    (   memberchk(Id-_, Utils)
    ->  UItems = [node(Id, Attrs)|UItems1],
        Items = Items1
    ;   uses_row(Id, Ids, Attrs, Utils, Uses, Attrs1),
        Items = [node(Id, Attrs1)|Items1],
        UItems = UItems1
    ),
    remove_items(T0, Ids, Utils, Uses, Items1, UItems1).
remove_items([cluster(CId, CAttrs, Sub0)|T0], Ids, Utils, Uses,
             Items, UItems) :-
    remove_items(Sub0, Ids, Utils, Uses, Sub, SubUtils),
    append(SubUtils, UItems1, UItems),
    (   Sub == []
    ->  Items = Items1
    ;   Items = [cluster(CId, CAttrs, Sub)|Items1]
    ),
    remove_items(T0, Ids, Utils, Uses, Items1, UItems1).

uses_row(Id, Ids, Attrs0, Utils, Uses, Attrs) :-
    findall(PI,
            ( member(Id-U, Uses),
              memberchk(U-_, Utils),
              memberchk(U-PI, Ids)
            ), PIs),
    (   PIs == []
    ->  Attrs = Attrs0
    ;   add_tip_row(uses(PIs), Attrs0, Attrs)
    ).

utility_label(Utils, node(Id, Attrs0), node(Id, Attrs)) :-
    memberchk(Id-N, Utils),
    (   memberchk(label=L0, Attrs0)
    ->  true
    ;   L0 = Id
    ),
    format(string(L), '~w\n(~D callers)', [L0, N]),
    merge_attrs([label=L], Attrs0, Attrs).

%!  structure_node_attrs(+Model, +Node, -Attrs) is det.
%
%   Attributes of a node in the structure of a file.  Exported
%   predicates have a blue frame.  Predicates that are not exported and
%   not called from the file are grey.  Other modules are tabs.

structure_node_attrs(_Model, module(M), Attrs) :-
    !,
    Attrs = [ label=M, tooltip=markup("Other module used by the file"),
              shape=tab,
              fillcolor='#dde8f8', color='#6080b0'
            ].
structure_node_attrs(_Model, data(Node), Attrs) :-
    !,
    data_node_props(Node, Props),
    memberchk(label(Label), Props),
    findall(K=V,
            ( member(P, Props),
              P =.. [K, V],
              memberchk(K, [color, fillcolor, shape])
            ), Style),
    append([label=Label, tooltip=data_tip(Node)], Style, Attrs).
structure_node_attrs(Model, PI, Attrs) :-
    node_attrs(Model.put(selected, t), PI, -, Attrs0),
    (   get_assoc(PI, Model.exported, _)
    ->  Extra = [color='#2050c0'],
        Status = exported
    ;   hook(Model, PI)
    ->  Extra = [fillcolor='#dcf0dc', color='#40a040'],
        Status = hook
    ;   \+ get_assoc(PI, Model.callers, _),
        get_assoc(PI, Model.inlined, _)
    ->  Extra = [style='filled,dashed'],
        Status = inlined
    ;   \+ get_assoc(PI, Model.callers, _)
    ->  Extra = [fillcolor='#e8e8e8', fontcolor='#808080',
                 style='filled,dashed'],
        Status = uncalled
    ;   Extra = [],
        Status = (-)
    ),
    (   (   get_assoc(PI, Model.dynamic, _)
        ;   get_assoc(PI, Model.foreign, _)
        )
    ->  exclude(colour_attr, Extra, Extra1)
    ;   Extra1 = Extra
    ),
    merge_attrs(Extra1, Attrs0, Attrs1),
    (   Status == (-)
    ->  Attrs = Attrs1
    ;   add_tip_row(status(Status), Attrs1, Attrs)
    ).

colour_attr(color=_).
colour_attr(penwidth=_).

%!  add_tip_row(+Row, +Attrs0, -Attrs) is det.
%
%   Add Row to the tooltip of a predicate node, which is tip(PI, Rows):
%   the data from which the window makes the tooltip when it is needed.
%   See tip_content/4.

add_tip_row(Row, Attrs0, Attrs) :-
    (   selectchk(tooltip=tip(PI, Rows0), Attrs0, Rest)
    ->  append(Rows0, [Row], Rows),
        Attrs = [tooltip=tip(PI, Rows)|Rest]
    ;   Attrs = Attrs0
    ).

%   markup_escape(+Text, -Markup) is det.

markup_escape(Text, Markup) :-
    split_string(Text, "&", "", P1), atomic_list_concat(P1, '&amp;', T1),
    split_string(T1, "<", "", P2),   atomic_list_concat(P2, '&lt;', T2),
    split_string(T2, ">", "", P3),   atomic_list_concat(P3, '&gt;', Markup).

%   hook(+Model, +PI) is semidet.
%
%   True if PI is a hook: it is multifile, public, a predicate of
%   another module, defined in the file to be called from elsewhere,
%   or a hook known to xref_hook/1, such as attr_unify_hook/2 or
%   goal_expansion/2.  Code declares its own hooks using the multifile
%   prolog:hook/1.

hook(Model, M:Name/Arity) :-
    (   M \== Model.home
    ->  true
    ;   functor(H, Name, Arity),
        (   predicate_property(M:H, multifile)
        ;   predicate_property(M:H, public)
        ;   xref_hook(H)
        ;   xref_hook(M:H)
        )
    ),
    !.

mutually_recursive(Model, PI) :-
    get_assoc(PI, Model.scc_of, K),
    nth1(K, Model.sccs, SCC),
    SCC.members = [_,_|_].

merge_attrs(New, Old, Attrs) :-
    findall(K=V, (member(K=V, Old), \+ memberchk(K=_, New)), Kept),
    append(New, Kept, Attrs).

%!  node_attrs(+Model, +Node, +Focus, -Attrs) is det.

node_attrs(_Model, more(Dir, P, N), _Focus, Attrs) :-
    !,
    format(string(Label), '… ~D more', [N]),
    dir_text(Dir, N, What),
    pi_label(P, -, Name),
    markup_escape(Name, NameMarkup),
    format(string(Tooltip), '~D more ~w of <tt>~w</tt>\n\c
                             <small><i>(click node to show them)</i></small>',
           [N, What, NameMarkup]),
    Attrs = [ label=Label, tooltip=markup(Tooltip), style='dashed,rounded',
              color='#909090', fontcolor='#909090'
            ].
node_attrs(Model, PI, Focus, Attrs) :-
    focus_module(Focus, Model, Home),
    pi_label(PI, Home, Label),
    findall(Row, tip_row(Model, PI, Row), Rows),
    (   get_assoc(PI, Model.selected, _)
    ->  Fill = '#ffc060'
    ;   get_assoc(PI, Model.scc_of, _)
    ->  Fill = '#ffe8c8'
    ;   Fill = '#f4f4f4'
    ),
    (   tabled(PI)
    ->  Shape = [shape=ellipse]
    ;   Shape = []
    ),
    (   PI == Focus
    ->  Extra = [penwidth=3, color='#202020', fontname='Helvetica-Bold']
    ;   Extra = []
    ),
    (   get_assoc(PI, Model.dynamic, _)
    ->  dynamic_colour(DynColour),
        Dyn = [color=DynColour]
    ;   get_assoc(PI, Model.foreign, _)
    ->  foreign_colour(ForeignColour),
        Dyn = [color=ForeignColour]
    ;   Dyn = []
    ),
    merge_attrs(Extra, Dyn, Extra1),
    append([[label=Label, fillcolor=Fill, tooltip=tip(PI, Rows)],
            Shape, Extra1], Attrs).

focus_module(M:_, _, M) :- !.
focus_module(_, Model, Model.home).

pi_label(M:Name/Arity, Home, Label) :-
    (   M == Home
    ->  format(string(Label), '~q', [Name/Arity])
    ;   format(string(Label), '~q', [M:Name/Arity])
    ).

%   pred_summary(+PI, -Summary) is semidet.
%
%   Summary is the first sentence of the PlDoc comment of PI.  This is
%   in the PlDoc database if the comments were collected while loading
%   and else in the data of the cross-referencer, which reads the file
%   if it has not done so.

pred_summary(M:Name/Arity, Summary) :-
    (   doc_summary(M:Name/Arity, Summary0)
    ->  true
    ;   Arity >= 2,
        DArity is Arity-2,
        doc_summary(M:Name//DArity, Summary0)
    ->  true
    ;   functor(Head, Name, Arity),
        predicate_property(M:Head, file(File)),
        xref_summary(File, M, Head, Summary0)
    ),
    Summary0 \== "",
    !,
    Summary = Summary0.

doc_summary(PI, Summary) :-
    current_predicate(doc_process:doc_comment/4),
    catch(doc_process:doc_comment(PI, _, Summary, _), _, fail),
    !.

xref_summary(File, M, Head, Summary) :-
    (   xref_current_source(File)
    ->  true
    ;   catch(xref_source(File, [silent(true)]), _, fail)
    ),
    (   xref_comment(File, Head, Summary, _)
    ->  true
    ;   xref_comment(File, M:Head, Summary, _)
    ),
    !.

%   tip_row(+Model, +PI, -Row) is nondet.
%
%   Rows of the tooltip of PI that hold in every view: recursion and
%   tabling.

tip_row(Model, PI, recursion(Others)) :-
    get_assoc(PI, Model.scc_of, K),
    nth1(K, Model.sccs, SCC),
    length(SCC.members, N),
    Others is N-1.
tip_row(_, PI, tabled) :-
    tabled(PI).
tip_row(Model, PI, dynamic) :-
    get_assoc(PI, Model.dynamic, _).
tip_row(Model, PI, foreign(Function)) :-
    get_assoc(PI, Model.foreign, _),
    (   qp_c_function(PI, Function)
    ->  true
    ;   Function = (-)
    ).
tip_row(Model, PI, auto_table) :-
    get_assoc(PI, Model.selected, _).

%!  tip_content(+Model, +PI, +Rows, -Content) is det.
%
%   Content is the tooltip of the node of PI as tip(Title, Summary,
%   Pairs, Note).  Title is the name of PI, Summary the first sentence
%   of its PlDoc comment or "", Pairs a list Key-Value of strings, where
%   Value may have multiple lines, and Note a remark at the bottom or
%   "".  Rows are the facts about the node in the current view (see
%   add_tip_row/3).

tip_content(Model, PI, Rows, tip(Title, Summary, Pairs, Note)) :-
    pi_label(PI, Model.home, Title),
    (   pred_summary(PI, Summary0)
    ->  Summary = Summary0
    ;   Summary = ""
    ),
    findall(K-V, tip_pair(Model, PI, Rows, K, V), Pairs),
    (   memberchk(group(_), Rows)
    ->  Note = "Click the node to show the predicates of the group"
    ;   Note = ""
    ).

tip_pair(_, _, Rows, "Status", Text) :-
    findall(T, ( memberchk(dynamic, Rows), T = "Dynamic"
               ; memberchk(foreign(F), Rows), foreign_text(F, T)
               ; memberchk(status(Status), Rows), status_text(Status, T)
               ), Ts),
    Ts \== [],
    atomic_list_concat(Ts, '\n', Text0),
    atom_string(Text0, Text).
tip_pair(_, _, Rows, "Recursion", Text) :-
    memberchk(recursion(Others), Rows),
    (   Others =:= 0
    ->  Text = "Recursive"
    ;   Others =:= 1
    ->  Text = "Mutually recursive with 1 other predicate"
    ;   format(string(Text), 'Mutually recursive with ~D other predicates',
               [Others])
    ).
tip_pair(_, _, Rows, "Tabling", Text) :-
    (   memberchk(tabled, Rows)
    ->  Text = "Tabled"
    ;   memberchk(auto_table, Rows)
    ->  Text = "auto_table/0 would table it"
    ).
tip_pair(Model, PI, _, "Called by", Text) :-
    get_assoc(PI, Model.callers, Callers),
    findall(C, (member(C-_, Callers), C \== PI), PIs),
    PIs \== [],
    name_list(Model.home, PIs, Text).
tip_pair(Model, PI, Rows, "Calls", Text) :-
    get_assoc(PI, Model.callees, Callees),
    (   memberchk(uses(Utils), Rows)
    ->  true
    ;   Utils = []
    ),
    findall(C, ( member(C-_, Callees),
                 C \== PI,
                 \+ memberchk(C, Utils)
               ), PIs),
    PIs \== [],
    name_list(Model.home, PIs, Text).
tip_pair(Model, PI, _, Key, Text) :-
    db_key(Kind, Dir, Key),
    findall(Other, db_other(Model, Dir, PI, Kind, Other), Others0),
    sort(Others0, Others),
    Others \== [],
    name_list(Model.home, Others, Text).
tip_pair(Model, PI, _, Key, Text) :-
    findall(Kind-Label,
            ( member(dc(PI, Node, _, _), Model.data_calls),
              data_node_props(Node, Props),
              memberchk(label(Label), Props),
              (   memberchk(kind(Kind0), Props)
              ->  format(string(Kind), '~ws', [Kind0])
              ;   Kind = "Data"
              )
            ), Pairs0),
    sort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Grouped),
    member(Key-Labels, Grouped),
    atomic_list_concat(Labels, ', ', Text0),
    atom_string(Text0, Text).
tip_pair(Model, _, Rows, "Utilities", Text) :-
    memberchk(uses(PIs), Rows),
    name_list(Model.home, PIs, Text).
tip_pair(Model, _, Rows, "Group", Text) :-
    memberchk(group(PIs), Rows),
    length(PIs, N),
    (   N =:= 1
    ->  What = "predicate is"
    ;   What = "predicates are"
    ),
    name_list(Model.home, PIs, Names),
    format(string(Text), '~D ~w only used through this one:\n~w',
           [N, What, Names]).

db_key(assert,  in,  "Asserted by").
db_key(retract, in,  "Retracted by").
db_key(assert,  out, "Asserts").
db_key(retract, out, "Retracts").

db_other(Model, in, PI, Kind, From) :-
    member(db(From, PI, Kind, _), Model.db).
db_other(Model, out, PI, Kind, To) :-
    member(db(PI, To, Kind, _), Model.db).

foreign_text(-, "Foreign") :- !.
foreign_text(F, T) :-
    format(string(T), 'Foreign: C function ~w()', [F]).

status_text(exported, "Exported").
status_text(hook,     "Hook: called from outside the file").
status_text(uncalled, "Not called from the file").
status_text(inlined,
            "Calls are replaced by goal_expansion/2 when compiled").

%   name_list(+Home, +PIs, -Text) is det.
%
%   Text lists the names of PIs, sorted, at most 15, in lines of at
%   most 50 characters.  Names that start with `_`, typically of
%   generated predicates, come last.

name_list(Home, PIs, Text) :-
    map_list_to_pairs(name_order, PIs, Keyed0),
    keysort(Keyed0, Keyed),
    pairs_values(Keyed, Sorted0),
    list_to_set(Sorted0, Sorted),
    maplist(short_pi(Home), Sorted, Names),
    length(Names, N),
    Max = 15,
    (   N > Max
    ->  length(Show, Max),
        append(Show, _, Names),
        More is N-Max,
        format(string(Tail), '\u2026 and ~D more', [More]),
        append(Show, [Tail], Parts)
    ;   Parts = Names
    ),
    fill_lines(Parts, 50, Lines),
    atomic_list_concat(Lines, '\n', Text0),
    atom_string(Text0, Text).

fill_lines([], _, []).
fill_lines([H|T], Width, [Line|Lines]) :-
    string_length(H, L0),
    fill_line(T, Width, L0, Taken, Rest),
    atomic_list_concat([H|Taken], ', ', Line0),
    (   Rest == []
    ->  Line = Line0
    ;   atom_concat(Line0, ',', Line)
    ),
    fill_lines(Rest, Width, Lines).

fill_line([H|T], Width, L0, [H|Taken], Rest) :-
    string_length(H, L),
    L1 is L0+2+L,
    L1 =< Width,
    !,
    fill_line(T, Width, L1, Taken, Rest).
fill_line(Rest, _, _, [], Rest).

%!  tip_graphical(+Content, -Graphical) is det.
%
%   Graphical shows the tooltip Content, a term tip(Title, Summary,
%   Pairs, Note) (see tip_content/4): the title in bold, the summary, a
%   line and the Key-Value pairs of text as a table.
%   The summary is wrapped to the width of the table, but at least to
%   360 pixels.

tip_graphical(tip(Title, Summary, Pairs, Note), D) :-
    new(D, device),
    maplist(tip_texts, Pairs, Keys, Values),
    foldl(max_width, Keys, 0, KW),
    foldl(max_width, Values, 0, VW),
    VX is KW+12,
    (   Pairs == []
    ->  Width = 360
    ;   Width is max(360, VX+VW)
    ),
    send(D, display, new(T, text(Title, left, bold)), point(0, 0)),
    get(T, bottom_side, Y0),
    (   Summary == ""
    ->  Y1 = Y0
    ;   new(S, text(Summary, left, normal)),
        send(S, margin, Width, wrap),
        SY is Y0+4,
        send(D, display, S, point(0, SY)),
        get(S, bottom_side, Y1)
    ),
    (   Pairs == []
    ->  Y2 = Y1
    ;   LY is Y1+5,
        send(D, display, new(Line, line(0, 0, Width, 0)), point(0, LY)),
        send(Line, colour, ui_separator),
        Y is LY+5,
        foldl(tip_table_row(D, VX), Keys, Values, Y, Y2)
    ),
    (   Note == ""
    ->  true
    ;   new(N, text(Note, left, italic)),
        send(N, colour, ui_inactive),
        NY is Y2+5,
        send(D, display, N, point(0, NY))
    ).

tip_texts(Key-Value, K, V) :-
    new(K, text(Key, left, normal)),
    send(K, colour, ui_inactive),
    new(V, text(Value, left, normal)).

max_width(T, W0, W) :-
    get(T, width, TW),
    W is max(W0, TW).

tip_table_row(D, VX, KeyText, ValueText, Y0, Y) :-
    Y1 is Y0+2,
    send(D, display, KeyText, point(0, Y1)),
    send(D, display, ValueText, point(VX, Y1)),
    get(ValueText, bottom_side, VB),
    get(KeyText, bottom_side, KB),
    Y is max(VB, KB).

%   lazy_tips(+Window, +Graph0, -Graph)
%
%   Make the tooltips tip(PI, Rows) of the nodes of Graph0 when they are
%   needed, by make_tip/5.

lazy_tips(W, graph(Options, Items0, Edges), graph(Options, Items, Edges)) :-
    maplist(lazy_tip(W), Items0, Items).

lazy_tip(W, node(Id, Attrs0), node(Id, Attrs)) :-
    !,
    (   selectchk(tooltip=tip(PI, Rows), Attrs0, Rest)
    ->  Attrs = [tooltip=graphical(pce_call_graph:make_tip(W, PI, Rows))
                |Rest]
    ;   selectchk(tooltip=data_tip(Node), Attrs0, Rest)
    ->  Attrs = [tooltip=graphical(pce_call_graph:make_data_tip(W, Node))
                |Rest]
    ;   Attrs = Attrs0
    ).
lazy_tip(W, cluster(Id, Attrs, Items0), cluster(Id, Attrs, Items)) :-
    maplist(lazy_tip(W), Items0, Items).

:- public make_tip/4, make_data_tip/3.

make_data_tip(W, Node, Tip) :-
    get(W, model, Model),
    data_tip_content(Model, Node, Content),
    tip_graphical(Content, Tip).

%   data_tip_content(+Model, +Node, -Content)
%
%   Tooltip of the data node Node as for tip_content/4.

data_tip_content(Model, Node, tip(Title, Summary, Pairs, "")) :-
    data_node_props(Node, Props),
    memberchk(label(Label), Props),
    (   memberchk(kind(Kind), Props)
    ->  format(string(Title), '~w ~w', [Kind, Label])
    ;   Title = Label
    ),
    (   memberchk(summary(Summary0), Props)
    ->  text_to_string(Summary0, Summary)
    ;   Summary = ""
    ),
    (   memberchk(info(Info), Props)
    ->  true
    ;   Info = []
    ),
    findall(Key-Text,
            ( member(Access-Key, [read-"Read by", update-"Updated by"]),
              findall(From, member(dc(From, Node, Access, _),
                                   Model.data_calls), Froms0),
              sort(Froms0, Froms),
              Froms \== [],
              name_list(Model.home, Froms, Text)
            ), Uses),
    append(Info, Uses, Pairs).


%!  predicate_tip(+Model, +PI, -Tip) is semidet.
%
%   Tip is the tooltip of the predicate PI as shown in the call graph
%   of Model: a graphical that holds the PlDoc summary of PI and a
%   table with its status, callers and callees.  Fails if PI is not a
%   predicate of Model.

predicate_tip(Model, PI, Tip) :-
    memberchk(PI, Model.vertices),
    structure_node_attrs(Model, PI, Attrs),
    memberchk(tooltip=tip(PI, Rows), Attrs),
    tip_content(Model, PI, Rows, Content),
    tip_graphical(Content, Tip).

make_tip(W, PI, Rows, Tip) :-
    get(W, model, Model),
    tip_content(Model, PI, Rows, Content),
    tip_graphical(Content, Tip).

tabled(M:Name/Arity) :-
    functor(H, Name, Arity),
    predicate_property(M:H, tabled),
    !.

dir_text(up,   1, caller) :- !.
dir_text(up,   _, callers).
dir_text(down, 1, callee) :- !.
dir_text(down, _, callees).

%!  edge_attrs(+From, +To, +Calls, -Attrs) is det.

edge_attrs(From, To, calls(Count, Lines, Left, Pruned), Attrs) :-
    (   Count > 1
    ->  format(string(L0), '~D×', [Count])
    ;   L0 = ""
    ),
    (   Pruned == true
    ->  string_concat(L0, " !", Label)
    ;   Label = L0
    ),
    pi_label(From, -, FromName),
    pi_label(To, -, ToName),
    exclude_unknown(Lines, Known),
    (   Known == []
    ->  LinesText = ""
    ;   atomic_list_concat(Known, ', ', LinesText0),
        format(string(LinesText), ' at line ~w', [LinesText0])
    ),
    (   Count =:= 1
    ->  Calls = "1 call"
    ;   format(string(Calls), '~D calls', [Count])
    ),
    format(string(Tip0), '~w → ~w\n~w~w',
           [FromName, ToName, Calls, LinesText]),
    (   Left == true
    ->  string_concat(Tip0, "\nLeft recursion", Tip1),
        Colour = [color='#d00000', fontcolor='#d00000', penwidth=2]
    ;   Tip1 = Tip0,
        Colour = []
    ),
    (   Pruned == true
    ->  string_concat(Tip1, "\nCan be pruned by a cut", Tip)
    ;   Tip = Tip1
    ),
    (   Label == ""
    ->  LabelAttrs = []
    ;   LabelAttrs = [label=Label]
    ),
    append([LabelAttrs, [tooltip=Tip], Colour], Attrs).

exclude_unknown([], []).
exclude_unknown([-|T0], T) :- !, exclude_unknown(T0, T).
exclude_unknown([H|T0], [H|T]) :- exclude_unknown(T0, T).

scc_attrs(SCC, Attrs) :-
    length(SCC.members, N),
    (   N =:= 1
    ->  Label = "recursive"
    ;   format(string(Label), '~D mutually recursive', [N])
    ),
    Attrs = [label=Label, color='#c08040', style=rounded].


                 /*******************************
                 *             GUI              *
                 *******************************/

:- pce_begin_class(call_graph_viewer, frame,
                   "Show the static call graph").

variable(model, prolog, get, "Model of the call graph").

initialise(F, Model:prolog) :->
    "Create a viewer for Model"::
    send_super(F, initialise, 'Call graph'),
    send(F, slot, model, Model),
    send(F, append, new(W, call_graph_window)),
    send(W, model, Model).

show(F, Show:prolog) :->
    "Show focus(PI) or the SCCs"::
    get(F, member, call_graph_window, W),
    send(W, show, Show),
    show_label(Show, Label),
    send(F, label, Label).

show_label(focus(PI), Label) :-
    !,
    format(string(Label), 'Call graph of ~q', [PI]).
show_label(sccs, "Recursion").
show_label(structure, "Full call graph").
show_label(overview, "Call graph summary").

:- pce_end_class(call_graph_viewer).


:- pce_begin_class(call_graph_window, xdot_window,
                   "Static call graph around a predicate or its SCCs").

variable(model,    prolog,       get,  "Model of the call graph").
variable(shown,    prolog, get, "focus(PI) or sccs").
variable(expanded, prolog, get, "Dir-PI shown with all relatives").
variable(ids,      prolog, get, "Id-Node pairs of the graph").
variable(show_modules, bool := @on, get,
         "Show the other modules used by a file").
variable(hide_utilities, bool := @on, get,
         "Do not draw the calls to utilities").
variable(included_utilities, prolog, get,
         "Utilities that are nevertheless shown in the graph").
variable(extracted_utilities, prolog, get,
         "Nodes the user extracted as a utility").
variable(utilities, prolog, get, "Ids of the extracted utility nodes").
variable(extractable, prolog, get,
         "Ids of the nodes that may be extracted as a utility").
variable(history, prolog, get,
         "Views to go back to, the most recent first").
variable(future, prolog, get,
         "Views to go forward to after ->back, the next first").
variable(marked, prolog, get,
         "Predicate that has a star behind it or `none'").
variable(restoring, prolog, none,
         "View that ->show restores, or `none'").

class_variable(utility_fan_in, '2..', 5,
               "Nodes called from this many nodes are utilities").

class_variable(caller_depth,  '1..', 2,  "Levels of callers shown").
class_variable(callee_depth,  '1..', 2,  "Levels of callees shown").
class_variable(prune_above,   '1..', 6,
               "Callers or callees that are all shown").
class_variable(max_relatives, '1..', 12, "Most callers or callees shown").
class_variable(max_nodes,     '1..', 30,
               "Nodes beyond which no further levels are added").
class_variable(natural_zoom,  num,   1.5,
               "Zoom of a graph that fits at this scale").
class_variable(renderer, {xdot,graphicals}, graphicals,
               "Draw the graph as graphviz does or with own graphicals").

initialise(W) :->
    send_super(W, initialise, @default, call_graph, size(600,450)),
    send(W, slot, marked, none),
    send(W, slot, shown, -),
    send(W, slot, expanded, []),
    send(W, slot, ids, []),
    send(W, slot, included_utilities, []),
    send(W, slot, utilities, []),
    send(W, slot, extracted_utilities, []),
    send(W, slot, extractable, []),
    send(W, slot, history, []),
    send(W, slot, future, []),
    send(W, slot, restoring, none),
    send(W, recogniser, @call_graph_window_keys),
    get(W, xdot, X),
    (   send(X, instance_of, graphviz_figure)
    ->  send(X, movable_nodes, @on),    % dragging moves a predicate
        send(X, stable_layout, @on)     % expanding a group keeps the rest
    ;   true
    ),
    send(X, node_clicked, message(W, clicked, @arg1)),
    get(W, tools, Tools),
    send(W, toolbar, Tools),
    new(P, popup),
    send_list(P, append,
              [ menu_item(focus, message(W, focus_node, @arg1),
                          'Show callers and callees',
                          condition := message(W, is_pred, @arg1)),
                menu_item(edit, message(W, edit, @arg1),
                          condition := message(W, can_edit, @arg1)),
                menu_item(info, message(W, info, @arg1),
                          'Predicate properties',
                          condition := message(W, is_pred, @arg1)),
                menu_item(recursion_of_file,
                          message(W, recursion_of_file, @arg1),
                          condition := and(message(W, is_pred, @arg1),
                                           message(@prolog, focus_view, W))),
                menu_item(edit_declaration,
                          message(W, edit_declaration, @arg1),
                          condition := message(W, has_declaration, @arg1)),
                menu_item(show_in_graph,
                          message(W, include_utility, @arg1),
                          condition := message(W, is_utility, @arg1)),
                menu_item(extract,
                          message(W, extract_utility, @arg1),
                          'Extract as utility',
                          condition := message(W, can_extract, @arg1))
              ]),
    send(X, node_popup, P),
    send(X, edge_popup, new(EP, popup(calls, message(W, edit_call, @arg1)))),
    send(EP, update_message, message(W, fill_edge_popup, @receiver, @arg1)),
    send(W, popup, new(BP, popup)),
    get(W, export_popup, Export),
    send(BP, update_message, message(W, update_background_popup, BP)),
    send_list(BP, append,
              [ menu_item(back, message(W, back), 'Back',
                          condition := message(W, can_go_back)),
                menu_item(forward, message(W, forward), 'Forward',
                          condition := message(W, can_go_forward)),
                menu_item(fit, message(W, fit), 'Fit in window'),
                menu_item(legend, message(W, show_legend),
                          'Legend and help',
                          end_group := @on),
                menu_item(edit_file, message(W, edit_file), 'Edit',
                          condition := message(W, has_file),
                          end_group := @on),
                menu_item(modules,
                          message(W, show_modules, W?show_modules?negate),
                          condition := message(@prolog, structure_view, W)),
                menu_item(utilities,
                          message(W, hide_utilities, W?hide_utilities?negate),
                          condition := message(@prolog, structure_view, W),
                          end_group := @on),
                menu_item(structure, message(W, view, structure),
                          'Full call graph',
                          condition := W?shown \== structure),
                menu_item(overview, message(W, view, overview),
                          'Call graph summary',
                          condition := W?shown \== overview),
                menu_item(sccs, message(W, view, sccs),
                          'Recursion',
                          condition := W?shown \== sccs,
                          end_group := @on),
                Export
              ]).

%   The toolbar goes back and forward, switches between the summary,
%   the full graph and the recursion, shows or hides the other modules
%   and the utilities, zooms, exports and opens the legend.

tools(W, Tools:prolog) :<-
    "Tools for the toolbar"::
    get(W, view_tools, ViewTools),
    Structure = message(W, is_structure_view),
    append([ [ tool(back, 'tool/graph-back.svg', message(W, back),
                    'Back (Alt+\u2190)',
                    [active(message(W, can_go_back))]),
               tool(forward, 'tool/graph-forward.svg', message(W, forward),
                    'Forward (Alt+\u2192)',
                    [active(message(W, can_go_forward))]),
               separator,
               tool(overview, 'tool/graph-summary.svg',
                    message(W, view, overview), 'Call graph summary',
                    [selected(W?shown == overview)]),
               tool(structure, 'tool/graph-full.svg',
                    message(W, view, structure), 'Full call graph',
                    [selected(W?shown == structure)]),
               tool(sccs, 'tool/graph-recursion.svg',
                    message(W, view, sccs), 'Recursion',
                    [selected(W?shown == sccs)]),
               separator,
               tool(modules, 'tool/graph-modules.svg',
                    message(W, show_modules, W?show_modules?negate),
                    'Show the other modules',
                    [active(Structure), selected(W?show_modules == @on)]),
               tool(utilities, 'tool/graph-utilities.svg',
                    message(W, hide_utilities, W?hide_utilities?negate),
                    'Take the utilities out of the graph',
                    [active(Structure), selected(W?hide_utilities == @on)]),
               separator
             ],
             ViewTools,
             [ tool(legend, 'tool/graph-legend.svg',
                    message(W, show_legend), 'Legend and help')
             ]
           ], Tools).

is_structure_view(W) :->
    "True if showing the full graph or its summary"::
    structure_view(W).

show_legend(_W) :->
    "Show what the shapes and colours mean"::
    show_legend.

view(W, Show:prolog) :->
    "Show another view, in the viewer if I am in one"::
    (   get(W, frame, F),
        send(F, instance_of, call_graph_viewer)
    ->  send(F, show, Show)             % also sets the label
    ;   send(W, show, Show)
    ).

update_background_popup(W, P:popup) :->
    "Label the items that toggle modules and utilities"::
    get(P, member, modules, MI),
    get(P, member, utilities, UI),
    (   get(W, show_modules, @on)
    ->  send(MI, label, 'Hide modules')
    ;   send(MI, label, 'Show modules')
    ),
    (   get(W, hide_utilities, @on)
    ->  send(UI, label, 'Include utilities')
    ;   send(UI, label, 'Extract utilities')
    ).

%   A new model starts a new history: the views of the old one cannot
%   be shown.

model(W, Model:prolog) :->
    "Set the model"::
    send(W, slot, model, Model),
    send(W, slot, history, []),
    send(W, slot, future, []),
    send(W, slot, marked, none),
    send(W, slot, shown, -).

%   The mark remains if the user changes the view.  In the overview, the
%   groups that hide the marked predicate are initially expanded.

mark(W, PI:prolog) :->
    "Put a star behind PI in the next view; fail if it is not in the model"::
    get(W, model, Model),
    memberchk(PI, Model.vertices),
    send(W, slot, marked, PI).

%   ->show remembers the view it replaces, so ->back can return to it
%   as the user left it: with the groups they expanded, the utilities
%   they included or extracted and the zoom and scroll position.
%   Showing what is shown changes nothing, so it is not remembered: a
%   second click on a predicate does not take a second ->back.

show(W, Show:prolog) :->
    "Show focus(PI) or sccs"::
    get(W, slot, restoring, Restore),
    (   Restore == none,
        get(W, shown, Show)
    ->  true
    ;   Restore == none
    ->  push_view(W),
        send(W, slot, future, []),
        send(W, slot, shown, Show),
        (   Show == overview            % other modules are clutter here
        ->  get(W, model, Model),
            initial_expansion(Model, Expanded0),
            get(W, marked, Marked),
            (   Marked == none
            ->  Expanded = Expanded0
            ;   expand_to_show(Model, Expanded0, [Marked], Expanded)
            ),
            send(W, slot, show_modules, @off)
        ;   Expanded = [],
            send(W, slot, show_modules, @on)
        ),
        send(W, slot, expanded, Expanded),
        send(W, render)
    ;   send(W, slot, restoring, none),
        restore_view(W, Restore)
    ).

back(W) :->
    "Show the view before the current one again"::
    get(W, history, [View|Rest]),
    send(W, slot, history, Rest),
    (   current_view(W, Current)
    ->  get(W, future, Future),
        send(W, slot, future, [Current|Future])
    ;   true
    ),
    go_to_view(W, View).

can_go_back(W) :->
    "True if there is a view to go ->back to"::
    get(W, history, [_|_]).

can_go_forward(W) :->
    "True if there is a view to go ->forward to"::
    get(W, future, [_|_]).

forward(W) :->
    "Show the view left by ->back again"::
    get(W, future, [View|Rest]),
    send(W, slot, future, Rest),
    push_view(W),
    go_to_view(W, View).

go_to_view(W, View) :-
    send(W, slot, restoring, View),
    View = view(Show, _, _, _, _, _, _),
    send(W, view, Show).

push_view(W) :-
    (   current_view(W, View)
    ->  get(W, history, History),
        send(W, slot, history, [View|History])
    ;   true
    ).

current_view(W, view(Shown, Expanded, Modules, Hide, Included, Extracted,
                     TT)) :-
    get(W, shown, Shown),
    Shown \== (-),
    get(W, expanded, Expanded),
    get(W, show_modules, Modules),
    get(W, hide_utilities, Hide),
    get(W, included_utilities, Included),
    get(W, extracted_utilities, Extracted),
    get(W, view_state, TT).

restore_view(W, view(Show, Expanded, Modules, Hide, Included, Extracted,
                     TT)) :-
    send(W, slot, shown, Show),
    send(W, slot, expanded, Expanded),
    send(W, slot, show_modules, Modules),
    send(W, slot, hide_utilities, Hide),
    send(W, slot, included_utilities, Included),
    send(W, slot, extracted_utilities, Extracted),
    send(W, render, TT).

hide_utilities(W, Hide:bool) :->
    "Extract the utilities from the graph or include them all"::
    send(W, slot, hide_utilities, Hide),
    send(W, slot, included_utilities, []),
    send(W, slot, extracted_utilities, []),
    send(W, render).

include_utility(W, Node:xdot_node) :->
    "Show the utility Node in the graph"::
    get(W, node, Node, PI),
    get(W, extracted_utilities, Extracted0),
    (   selectchk(PI, Extracted0, Extracted)
    ->  send(W, slot, extracted_utilities, Extracted)
    ;   get(W, included_utilities, Included),
        send(W, slot, included_utilities, [PI|Included])
    ),
    send(W, render).

extract_utility(W, Node:xdot_node) :->
    "Show Node apart, as a utility"::
    get(W, node, Node, PI),
    get(W, included_utilities, Included0),
    (   selectchk(PI, Included0, Included)
    ->  send(W, slot, included_utilities, Included)
    ;   get(W, extracted_utilities, Extracted),
        send(W, slot, extracted_utilities, [PI|Extracted])
    ),
    send(W, render).

is_utility(W, Node:xdot_node) :->
    "True if Node is extracted as a utility"::
    get(Node, name, Id),
    get(W, utilities, Ids),
    memberchk(Id, Ids).

can_extract(W, Node:xdot_node) :->
    "True if Node is in the graph and calls at most one other node"::
    get(Node, name, Id),
    get(W, extractable, Ids),
    memberchk(Id, Ids).

show_modules(W, Show:bool) :->
    "Show or hide the other modules a file uses"::
    send(W, slot, show_modules, Show),
    send(W, render).

%   Moving from one view to the next, the nodes move from where they
%   were, so the user can follow them; see `xdot_window ->transition'.
%   View is a view state that is restored rather than fitting the graph
%   or keeping the node the user clicked in place.

render(W, View:[prolog]) :->
    "Lay out and display the graph"::
    get(W, model, Model0),
    (   get(W, show_modules, @off)
    ->  Model = Model0.put(external, [])
    ;   Model = Model0
    ),
    get(W, shown, Show),
    get(W, expanded, Expanded),
    get(W, class_variable_value, caller_depth, Up),
    get(W, class_variable_value, callee_depth, Down),
    get(W, class_variable_value, prune_above, PruneAbove),
    get(W, class_variable_value, max_relatives, MaxRelatives),
    get(W, class_variable_value, max_nodes, MaxNodes),
    call_graph_term(Model, Show,
                    limits(Up, Down, PruneAbove, MaxRelatives, MaxNodes),
                    Expanded, ids(Ids, Graph0)),
    get(W, extracted_utilities, Extracted),
    (   memberchk(Show, [structure, overview]),
        (   get(W, hide_utilities, @on)
        ->  get(W, class_variable_value, utility_fan_in, MinFanIn)
        ;   Extracted \== []
        ->  MinFanIn = inf
        )
    ->  get(W, included_utilities, Included),
        hide_utilities(MinFanIn, Ids, Included, Extracted, Graph0, Graph)
    ;   Graph = Graph0
    ),
    Graph = graph(_, Items, Edges),
    (   memberchk(cluster(cluster_utilities, _, UItems), Items)
    ->  findall(UId, member(node(UId, _), UItems), UIds)
    ;   UIds = []
    ),
    send(W, slot, utilities, UIds),
    (   memberchk(Show, [structure, overview])
    ->  findall(XId,
                ( member(XId-XNode, Ids),
                  XNode = _:_/_,
                  \+ memberchk(XId, UIds),
                  aggregate_all(count,
                                ( member(edge(XId, To, _), Edges),
                                  To \== XId
                                ), Out),
                  Out =< 1
                ), Extractable)
    ;   Extractable = []
    ),
    send(W, slot, extractable, Extractable),
    send(W, slot, ids, Ids),
    get(W, xdot, X),
    lazy_tips(W, Graph, Graph1),
    graphviz_graph_display(X, Graph1),
    (   Show = focus(_)
    ->  ignore(send(X, star, n0))
    ;   get(W, marked, Marked),
        memberchk(MarkedId-Marked, Ids)
    ->  ignore(send(X, star, MarkedId))
    ;   true
    ),
    send(W, transition, View).

%   The cluster of an expanded group in the summary is named after the
%   node of its predicate and shows group(PI).

node(W, Node:xdot_node, N:prolog) :<-
    "Node of the model shown by Node"::
    get(Node, name, Id),
    get(W, ids, Ids),
    (   memberchk(Id-N, Ids)
    ->  true
    ;   get(W, shown, overview),
        atom_concat(cluster_, GId, Id),
        memberchk(GId-G, Ids)
    ->  N = group(G)
    ).

is_pred(W, Node:xdot_node) :->
    "True if Node shows a predicate"::
    get(W, node, Node, N),
    N = _:_/_.

has_declaration(W, Node:xdot_node) :->
    "True if Node is a data node with a known declaration"::
    get(W, node, Node, data(D)),
    data_node_props(D, Props),
    memberchk(source(_:_), Props).

edit_declaration(W, Node:xdot_node) :->
    "Edit the declaration of the data node Node"::
    get(W, node, Node, data(D)),
    data_node_props(D, Props),
    memberchk(source(File:Line), Props),
    edit(file(File, line(Line))).

%   In the summary, clicking a group shows its predicates in a cluster
%   and clicking the label or frame of the cluster hides them again.
%   The predicate of the group is then in the cluster as well, and
%   clicking it shows the graph around it as for any other predicate.

clicked(W, Node:xdot_node) :->
    "Show the graph around the predicate or the hidden relatives"::
    (   get(W, node, Node, N)
    ->  (   N = more(Dir, P, _)
        ->  get(W, expanded, Expanded),
            send(W, slot, expanded, [Dir-P|Expanded]),
            send(W, render)
        ;   N = group(G)
        ->  get(W, expanded, Expanded),
            (   selectchk(G, Expanded, Rest)
            ->  send(W, slot, expanded, Rest),
                send(W, render)
            ;   true
            )
        ;   get(W, shown, overview),
            get(W, expanded, Expanded),
            \+ memberchk(N, Expanded),
            group_size(W, N, Size),
            Size > 0
        ->  send(W, slot, expanded, [N|Expanded]),
            send(W, render)
        ;   N = _:_/_
        ->  send(W, show_focus, N)
        ;   true
        )
    ;   true
    ).

focus_node(W, Node:xdot_node) :->
    "Show the graph around the predicate of Node"::
    get(W, node, Node, PI),
    send(W, show_focus, PI).

show_focus(W, PI:prolog) :->
    "Show the graph around PI"::
    (   get(W, frame, F),
        send(F, instance_of, call_graph_viewer)
    ->  send(F, show, focus(PI))        % also sets the label
    ;   send(W, show, focus(PI))
    ).

focus_view(W) :-
    get(W, shown, focus(_)).

structure_view(W) :-
    get(W, shown, Show),
    memberchk(Show, [structure, overview]).

%!  initial_expansion(+Model, -Expanded) is det.
%
%   The groups of the overview that are expanded at first: the largest
%   group is expanded as long as at most 25 nodes are then visible, and
%   always while no more than 3 nodes are visible.

initial_expansion(Model, Expanded) :-
    file_dominators(Model, IDom),
    children_assoc(IDom, Children),
    child_list(Children, '$root', Tops),
    expand_largest(Children, Tops, [], Expanded).

expand_largest(Children, Tops, Expanded0, Expanded) :-
    visible(Tops, Children, Expanded0, Visible, []),
    findall(Size-G,
            ( member(G, Visible),
              \+ memberchk(G, Expanded0),
              child_list(Children, G, [_|_]),
              aggregate_all(count, dominated(Children, G, _), Size)
            ), Candidates),
    (   max_member(_-G, Candidates),
        child_list(Children, G, Cs),
        length(Visible, NV),
        length(Cs, NC),
        (   NV =< 3
        ->  true
        ;   NV + NC =< 25
        )
    ->  expand_largest(Children, Tops, [G|Expanded0], Expanded)
    ;   Expanded = Expanded0
    ).

fill_edge_popup(W, Popup:popup, Edge:xdot_edge) :->
    "Fill the popup of Edge with the calls it stands for"::
    get(Edge, tail, TailId),
    get(Edge, head, HeadId),
    get(W, ids, Ids),
    memberchk(TailId-From, Ids),
    memberchk(HeadId-To, Ids),
    get(W, model, Model),
    get(W, shown, Show),
    get(W, expanded, Expanded),
    edge_paths(Model, Show, Expanded, From, To, Paths),
    send(Popup, clear),
    (   Paths = [Path]
    ->  append_path_items(Popup, Model, To, Path)
    ;   forall(member(Path, Paths),
               ( path_label(Model, Path, Label),
                 send(Popup, append, new(MI, menu_item(@nil, @default, Label))),
                 send(MI, popup, new(Sub, popup)),
                 append_path_items(Sub, Model, To, Path)
               ))
    ),
    (   Show == overview
    ->  overview_representatives(Model, Expanded, Rep)
    ;   empty_assoc(Rep)
    ),
    append_db_items(Popup, Model, Rep, From, To),
    append_data_items(Popup, Model, Rep, From, To).

%   append_db_items(+Popup, +Model, +Rep, +From, +To)
%
%   Items to edit the asserts and retracts of the node From on the
%   dynamic predicate To.

append_db_items(Popup, Model, Rep, From, To) :-
    findall(db(P, Q, Kind, Lines),
            ( member(db(P, Q, Kind, Lines), Model.db),
              represented(Rep, P, From),
              represented(Rep, Q, To)
            ), Updates),
    (   Updates == []
    ->  true
    ;   (   get(Popup?members, size, 0)
        ->  true
        ;   send(Popup, append, gap)
        ),
        forall(member(Update, Updates),
               append_db_item(Popup, Model, Update))
    ).

append_db_item(Popup, Model, db(P, Q, Kind, Lines)) :-
    node_name(Model, P, PL),
    node_name(Model, Q, QL),
    db_kind_label(Kind, What),
    (   pi_file(P, File)
    ->  forall(( member(Line, Lines), integer(Line) ),
               ( format(string(L), '~w ~w in ~w at line ~d',
                        [What, QL, PL, Line]),
                 send(Popup, append,
                      menu_item(prolog(call(File, Line)), @default, L))
               ))
    ;   true
    ).

%   append_data_items(+Popup, +Model, +Rep, +From, +To)
%
%   Items to edit the reads and updates of the data node To by From.

append_data_items(Popup, Model, Rep, From, data(Node)) :-
    !,
    findall(dc(P, Node, Access, Lines),
            ( member(dc(P, Node, Access, Lines), Model.data_calls),
              represented(Rep, P, From)
            ), Uses),
    data_label(Node, NodeLabel),
    forall(member(dc(P, _, Access, Lines), Uses),
           ( node_name(Model, P, PL),
             access_label(Access, What),
             (   pi_file(P, File)
             ->  forall(( member(Line, Lines), integer(Line) ),
                        ( format(string(L), '~w ~w in ~w at line ~d',
                                 [What, NodeLabel, PL, Line]),
                          send(Popup, append,
                               menu_item(prolog(call(File, Line)),
                                         @default, L))
                        ))
             ;   true
             )
           )).
append_data_items(_, _, _, _, _).

access_label(read,   'Read').
access_label(update, 'Update').

db_kind_label(assert,  'Assert').
db_kind_label(retract, 'Retract').

%   path_label(+Model, +Path, -Label)
%
%   Label is `s/6 → subj/7 → np/11`, followed by the number of calls
%   the edge counts for this path if there is more than one.

path_label(Model, path(Hops, Q), Label) :-
    findall(P, member(hop(P, _, _), Hops), Ps),
    append(Ps, [Q], PIs),
    maplist(node_name(Model), PIs, Names),
    atomic_list_concat(Names, ' \u2192 ', Label0),
    last(Hops, hop(_, _, Lines)),
    length(Lines, N),
    (   N > 1
    ->  format(string(Label), '~w (~D calls)', [Label0, N])
    ;   Label = Label0
    ).

%   append_path_items(+Popup, +Model, +To, +Path)
%
%   Items to edit the calls along Path and the definitions of the
%   predicates hidden on it, and to show these in the graph.  The
%   callee only has a definition item if it is not a node itself, i.e.,
%   if To is a module.

append_path_items(Popup, Model, To, path(Hops, Q)) :-
    append_hops_items(Hops, Popup, Model),
    (   To = module(_)
    ->  send(Popup, append, gap),
        append_definition_item(Popup, Model, Q)
    ;   Hops = [_,_|_]
    ->  findall(B, ( member(hop(_, B, _), Hops), B \== Q ), Hidden),
        send(Popup, append, gap),
        send(Popup, append,
             menu_item(prolog(show(Hidden)), @default, 'Show in graph'))
    ;   true
    ).

%   The calls of each hop, with the definition of the predicate hidden
%   between two hops.

append_hops_items([Hop], Popup, Model) :-
    !,
    append_hop_items(Popup, Model, Hop).
append_hops_items([Hop|Hops], Popup, Model) :-
    append_hop_items(Popup, Model, Hop),
    Hop = hop(_, B, _),
    append_definition_item(Popup, Model, B),
    append_hops_items(Hops, Popup, Model).

append_hop_items(Popup, Model, hop(P, Q, Lines)) :-
    node_name(Model, P, PL),
    node_name(Model, Q, QL),
    (   pi_file(P, File)
    ->  forall(( member(Line, Lines), integer(Line) ),
               ( format(string(L), 'Call ~w \u2192 ~w at line ~d',
                        [PL, QL, Line]),
                 send(Popup, append,
                      menu_item(prolog(call(File, Line)), @default, L))
               ))
    ;   true
    ).

append_definition_item(Popup, Model, PI) :-
    node_name(Model, PI, Name),
    format(string(DL), 'Definition of ~w', [Name]),
    send(Popup, append, menu_item(prolog(definition(PI)), @default, DL)).

pi_file(M:Name/Arity, File) :-
    functor(H, Name, Arity),
    predicate_property(M:H, file(File)).

edit_call(W, What:prolog) :->
    "Edit a call or a definition, or show predicates, from an edge popup"::
    (   What = call(File, Line)
    ->  edit(file(File, line(Line)))
    ;   What = definition(PI)
    ->  new(PP, prolog_predicate(PI)),
        send(PP, edit)
    ;   What = show(PIs)
    ->  send(W, show_predicates, PIs)
    ).

show_predicates(W, PIs:prolog) :->
    "Expand the groups of the overview such that PIs are shown"::
    (   get(W, shown, overview)
    ->  get(W, model, Model),
        get(W, expanded, Expanded0),
        expand_to_show(Model, Expanded0, PIs, Expanded),
        send(W, slot, expanded, Expanded),
        send(W, render)
    ;   true
    ).

%   group_size(+Window, +PI, -Size)
%
%   Number of predicates dominated by PI in the overview.

group_size(W, PI, Size) :-
    get(W, model, Model),
    file_dominators(Model, IDom),
    children_assoc(IDom, Children),
    findall(D, dominated(Children, PI, D), Ds),
    length(Ds, Size).

dominated(Children, P, D) :-
    child_list(Children, P, Cs),
    member(C, Cs),
    (   D = C
    ;   dominated(Children, C, D)
    ).

edit(W, Node:xdot_node) :->
    "Edit the predicate or the module file of Node"::
    get(W, node, Node, N),
    (   N = module(M)
    ->  module_property(M, file(File)),
        edit(file(File))
    ;   new(PP, prolog_predicate(N)),
        send(PP, edit)
    ).

can_edit(W, Node:xdot_node) :->
    "True if Node is a predicate or a module with a file"::
    get(W, node, Node, N),
    (   N = _:_/_
    ->  true
    ;   N = module(M),
        module_property(M, file(_))
    ).

has_file(W) :->
    "True if the graph shows the predicates of one or more files"::
    get(W, files, [_|_]).

files(W, Files:prolog) :<-
    "Files whose predicates are shown: of the focus or of the scope"::
    (   get(W, shown, focus(PI))
    ->  pi_file(PI, File),
        Files = [File]
    ;   get(W, model, Model),
        is_dict(Model),
        scope_files(Model.scope, Files0),
        sort(Files0, Files)
    ).

edit_file(W) :->
    "Edit the files whose predicates are shown"::
    get(W, files, Files),
    forall(member(File, Files), edit(file(File))).

info(W, Node:xdot_node) :->
    "Show the documentation of the predicate of Node"::
    get(W, node, Node, PI),
    new(PP, prolog_predicate(PI)),
    send(PP, info).

recursion_of_file(W, Node:xdot_node) :->
    "Show the recursion of the file that defines the predicate of Node"::
    get(W, node, Node, M:Name/Arity),
    functor(H, Name, Arity),
    (   source_file(M:H, File)          % the loaded file if H is in an
    ->  call_graph_view(file(File))     % included file
    ;   send(W, report, warning, 'Predicate has no file')
    ).

:- pce_end_class(call_graph_window).


                 /*******************************
                 *            LEGEND            *
                 *******************************/

%   The legend is the call graph of library(swi/pce_call_graph_legend),
%   whose predicates are named after how the graph shows them, so it
%   cannot disagree with the graph.  Below it is a table of what the
%   mouse and the keys do.

:- public show_legend/0.

show_legend :-
    (   get(@display?frames, find,
            message(@arg1, instance_of, call_graph_legend), F)
    ->  send(F, expose)
    ;   new(F, call_graph_legend),
        send(F, open)
    ).

:- pce_begin_class(call_graph_legend, frame,
                   "Legend of the call graph and how to use it").

initialise(F) :->
    "Show the legend and help"::
    send_super(F, initialise, 'Call graph legend and help'),
    send(F, append, new(W, call_graph_window)),
    absolute_file_name(library(swi/pce_call_graph_legend), File,
                       [ file_type(prolog), access(read) ]),
    load_files(File, [if(not_loaded), silent(true)]),
    call_graph_model([files(File)], [], Model),
    send(W, model, Model),
    send(W, show, structure),
    send(new(H, picture), below, W),
    help_pairs(Pairs),
    tip_graphical(tip("Using the call graph",
                      "Hover over a node or edge above to see what \c
                       it shows.", Pairs, ""), Help),
    search_pairs(SearchPairs),
    tip_graphical(tip("Finding predicates", "", SearchPairs, ""), Search),
    toolbar_help(W, Toolbar),
    send(H, display, Help, point(10, 10)),
    get(Help, right_side, HR),
    get(Help, bottom_side, HB),
    SY is HB+16,
    send(H, display, Search, point(10, SY)),
    get(Search, bottom_side, SB),
    TX is HR+30,
    send(H, display, Toolbar, point(TX, 10)),
    get(Toolbar, right_side, TR),
    get(Toolbar, bottom_side, TB),
    PW is TR+10,
    PH is max(SB, TB)+10,
    send(H, size, size(PW, PH)).

%   toolbar_help(+Window, -Graphical)
%
%   A table of the icons on the toolbar of Window with what they do,
%   made from the toolbar itself.

toolbar_help(W, D) :-
    new(D, device),
    send(D, display, new(T, text("Toolbar (top right)", left, bold)),
         point(0, 0)),
    get(T, bottom_side, Y0),
    LY is Y0+5,
    send(D, display, new(Line, line(0, 0, 260, 0)), point(0, LY)),
    send(Line, colour, ui_separator),
    get(W?toolbar, tools, Chain),
    chain_list(Chain, Tools),
    Y1 is LY+6,
    foldl(tool_help_row(D), Tools, Y1, _).

tool_help_row(D, Tool, Y0, Y) :-
    get(Tool, member, bitmap, BM),
    get(BM, image, Image),
    send(D, display, new(B, bitmap(Image)), point(0, Y0)),
    get(Tool, help, Help),
    new(Text, text(Help, left, normal)),
    get(B, height, BH),
    get(Text, height, TH),
    TY is Y0 + (BH-TH)/2,
    TX is BH+10,
    send(D, display, Text, point(TX, TY)),
    Y is Y0 + max(BH, TH) + 4.

:- pce_end_class(call_graph_legend).

search_pairs([ "Ctrl+F or /"       - "Open the search field (or the \c
                                     magnifier on the toolbar)",
               "Type"              - "Every word typed must occur in the \c
                                     name.  The matches get an\n\c
                                     orange halo, the rest is dimmed and \c
                                     the view zooms in on them",
               "Tab, \u2193"        - "Next match",
               "Shift+Tab, \u2191"  - "Previous match",
               "Enter"             - "Stop searching and keep the view; \c
                                     the marks fade away",
               "Escape"            - "Stop searching and go back to the \c
                                     view from before"
             ]).

help_pairs([ "Click a predicate"   - "Show the graph around it; what you \c
                                      clicked keeps its place\n\c
                                      and an orange halo shows it",
             "Click a group (+N)"  - "Show the predicates only it uses",
             "Click a group frame" - "Hide the predicates of the group",
             "Click \u2026 more"   - "Show all callers or callees",
             "Drag"                - "Move the graph or a predicate",
             "Wheel or pinch"      - "Zoom",
             "Home"                - "Fit the graph in the window",
             "Backspace, Alt-\u2190" - "Back to the previous view",
             "Alt-\u2192"          - "Forward again after going back",
             "Right-click"         - "Menu of a node, call count or the \c
                                      background",
             "Utilities"           - "Leaves called from many places; \c
                                      their calls are left out.\n\c
                                      The background menu includes them."
           ]).

:- pce_global(@call_graph_window_keys, make_call_graph_window_keys).

make_call_graph_window_keys(KB) :-
    new(KB, key_binding(call_graph_window)),
    send_list(KB,
              [ function('\\e<cursor_left>', message(@receiver, back)),
                function('\\e<cursor_right>', message(@receiver, forward)),
                function('BS', message(@receiver, back))
              ]),
    send(KB, apply_user_bindings).
