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

:- module(test_profiler, [test_profiler/0]).
:- encoding(utf8).

/** <module> Test the profiler GUI

Tests library(swi/pce_profile) on profile data made up here rather than
collected, so the numbers are known.

Run with:

    swipl -g test_profiler -t halt packages/xpce/tests/test_profiler.pl
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- if(current_prolog_flag(threads, true)).
:- use_module(library(swi/pce_profile)).
:- endif.
:- use_module(library(pce_class_variable_editor), []).

test_profiler :-
    run_tests([ profiler
              ]).

%!  profile(-Data) is det.
%
%   A profile of 100 ticks in the shape of profile_data/1.

profile(profile{summary:summary{samples:100, ticks:100, accounting:0,
                                time:0.5, nodes:10, sample_period:5000,
                                ports:true},
                nodes:[ node{predicate:user:p/1,
                             ticks_self:10, ticks_siblings:90,
                             call:5, redo:0, exit:5,
                             callers:[node(user:q/1,0,10,80,5,0,5),
                                      node(user:q/1,1,10,70,3,0,3),
                                      node('<recursive>',0,0,0,3,0,3),
                                      node('<recursive>',1,0,0,4,0,4)],
                             callees:[node(user:q/1,0,10,80,5,0,5),
                                      node(user:r/1,0,5,0,2,0,2)]},
                        node{predicate:user:q/1,
                             ticks_self:10, ticks_siblings:80,
                             call:5, redo:2, exit:4,
                             callers:[node(user:p/1,0,10,80,5,0,5)],
                             callees:[node(user:p/1,0,10,80,5,0,5)]},
                        node{predicate:user:r/1,
                             ticks_self:5, ticks_siblings:0,
                             call:2, redo:0, exit:2,
                             callers:[node(user:p/1,0,5,0,2,0,2),
                                      node('<recursive>',0,0,0,6,0,6)],
                             callees:[]}
                      ]}).

%!  profiler(-Profiler) is det.
%!  profiler(+Ports, -Profiler) is det.
%
%   A profiler holding profile/1, as recorded with the ports option
%   Ports.  It is loaded without `prof_frame->load_profile', which
%   reports on the window it is in.

profiler(F) :-
    profiler(true, F).

profiler(Ports, F) :-
    profile(Data0),
    profiler(Ports, Data0, F).

profiler(Ports, Data0, F) :-
    Data = Data0.put(summary/ports, Ports),
    Summary = Data.summary,
    new(F, prof_frame),
    send(F, slot, samples, Summary.samples),
    send(F, slot, ticks, Summary.ticks),
    send(F, slot, accounting_ticks, Summary.accounting),
    send(F, slot, time, Summary.time),
    send(F, slot, nodes, Summary.nodes),
    send(F, slot, ports, Summary.ports),
    send(F, slot, clock, Summary.get(clock, cpu)),
    send(F, slot, exact, Summary.get(exact, false)),
    send(F, slot, allocated, Summary.get(allocated, 0)),
    send(F, slot, discarded, Summary.get(discarded, 0)),
    send(F, slot, gc_reclaimed, Summary.get(gc_reclaimed, 0)),
    send(F, slot, gc_count, Summary.get(gc_count, 0)),
    get(F, window, prof_browser, B),
    send(B, load_profile, Data.nodes).

%!  mem_profile(-Data) is det.
%
%   A profile with global stack memory: p/0 calls q/0 and r/0, which
%   allocate 800 and 200 bytes.  p/0 discards 400 bytes by
%   backtracking.

mem_profile(
    profile{summary:summary{samples:10, ticks:10, accounting:0,
                            time:0.05, nodes:4, sample_period:5000,
                            ports:true,
                            allocated:1000, discarded:400,
                            gc_reclaimed:2000, gc_count:3},
            nodes:[ node{predicate:user:p/0,
                         ticks_self:0, ticks_siblings:10,
                         alloc_self:0, alloc_siblings:1000,
                         discarded_self:400, discarded_siblings:0,
                         call:1, redo:0, exit:1,
                         callers:[node('<spontaneous>',0,0,10,1,0,1,
                                       mem(0,1000,400,0))],
                         callees:[node(user:q/0,0,8,0,1,0,1,mem(800,0,0,0)),
                                  node(user:r/0,0,2,0,1,0,1,mem(200,0,0,0))]},
                    node{predicate:user:q/0,
                         ticks_self:8, ticks_siblings:0,
                         alloc_self:800, alloc_siblings:0,
                         discarded_self:0, discarded_siblings:0,
                         call:1, redo:0, exit:1,
                         callers:[node(user:p/0,0,8,0,1,0,1,mem(800,0,0,0))],
                         callees:[]},
                    node{predicate:user:r/0,
                         ticks_self:2, ticks_siblings:0,
                         alloc_self:200, alloc_siblings:0,
                         discarded_self:0, discarded_siblings:0,
                         call:1, redo:0, exit:1,
                         callers:[node(user:p/0,0,2,0,1,0,1,mem(200,0,0,0))],
                         callees:[]}
                  ]}).

mem_profiler(F) :-
    mem_profile(Data),
    profiler(true, Data, F).

%!  call_graph(+Profiler, +Pred, -Edges) is det.
%
%   The edges of the call graph around Pred with the default limits.

call_graph(F, Pred, Edges) :-
    get(F, node_data, Pred, Data),
    pce_profile:call_graph(F, Data, limits(2, 2, 6, 12, 30), Edges).

%!  tooltip(+Profiler, +Pred, -Lines) is det.
%
%   The lines of the tooltip of the node of Pred in the call graph.

tooltip(F, Pred, Lines) :-
    pce_profile:node_attrs(F, Pred, Pred, 100, Attrs),
    memberchk(tooltip=Tooltip, Attrs),
    split_string(Tooltip, "\n", "", Lines).

browser_labels(F, Labels) :-
    get(F, window, prof_browser, B),
    get(B?members, map, @arg1?label?value, Chain),
    chain_list(Chain, Labels).

:- begin_tests(profiler, [condition(current_prolog_flag(threads, true))]).

%   The status line describes how the profile was collected.  Exact
%   profiles do not sample and exclude the profiler's overhead.

test(summary_sampled,
     Text == '100 samples of CPU time in 0.50 sec; 3 predicates; \c
              10 nodes in call-graph; distortion 0%') :-
    profiler(F),
    get(F, statistics_summary, Str),
    get(Str, value, Text).
test(summary_exact,
     Text == 'Exact wall time: 0.400 sec in predicates; 3 predicates; \c
              10 nodes in call-graph; \c
              profiler overhead 0.100 sec (excluded)') :-
    profile(Data0),
    Data = Data0.put(summary, Data0.summary.put(#{clock:wall, exact:true,
                                                  ticks:500 000 000,
                                                  accounting:100 000 000})),
    profiler(true, Data, F),
    get(F, statistics_summary, Str),
    get(Str, value, Text).

%   The recursive calls are the sum over the cycles p/1 is part of.

test(recursive_calls, Calls == 7) :-
    profiler(F),
    call_graph(F, user:p/1, Edges),
    memberchk(edge(user:p/1, user:p/1, _, Calls), Edges),
    free(F).

%   The tooltip of a node shows how the calls ended, if the profile
%   recorded the ports.

test(tooltip_ports,
     Ports == "Call: 5, redo: 2, exit: 4, fail: 3") :-
    profiler(F),
    tooltip(F, user:q/1, [_, _, Ports]),
    free(F).
test(tooltip_no_ports, Ports == "Call: 5") :-
    profiler(false, F),
    tooltip(F, user:q/1, [_, _, Ports]),
    free(F).

%   The recursion of a callee shows, although its own callers are not
%   walked.

test(recursive_callee, Calls == 6) :-
    profiler(F),
    call_graph(F, user:p/1, Edges),
    memberchk(edge(user:r/1, user:r/1, _, Calls), Edges),
    free(F).

%   The calls in all cycles are counted, but the time is that of the
%   outermost cycle, as it includes that of the cycles further in.  An
%   edge shows the calls only.

test(cycle_edge, [Ticks-Calls == 90-8, Label == "8×"]) :-
    profiler(F),
    call_graph(F, user:p/1, Edges),
    Edge = edge(user:q/1, user:p/1, Ticks, Calls),
    memberchk(Edge, Edges),
    pce_profile:edge_attrs(F, Edge, 100, 5, Attrs),
    memberchk(label=Label, Attrs),
    free(F).

%   The tooltip of an edge tells the calls and the time, which the
%   label leaves out.  A recursive call has no time of its own.

test(edge_tooltip, Tooltip == "q/1 → p/1\nCalls: 8, time: 90.0%") :-
    profiler(F),
    call_graph(F, user:p/1, Edges),
    Edge = edge(user:q/1, user:p/1, _, _),
    memberchk(Edge, Edges),
    pce_profile:edge_attrs(F, Edge, 100, 5, Attrs),
    memberchk(tooltip=Tooltip, Attrs),
    free(F).
test(recursive_edge_tooltip, Tooltip == "p/1 calls itself\nCalls: 7") :-
    profiler(F),
    call_graph(F, user:p/1, Edges),
    Edge = edge(user:p/1, user:p/1, _, _),
    memberchk(Edge, Edges),
    pce_profile:edge_attrs(F, Edge, 100, 5, Attrs),
    memberchk(tooltip=Tooltip, Attrs),
    free(F).

%   Changing a limit of the call graph in the class variable editor
%   draws the graph again.  If it is not shown, it is only marked to be
%   drawn when it is.

test(limit_changed, Stale == @on) :-
    profiler(F),
    get(F, window, prof_tabs, Tabs),
    send(Tabs, on_top, details),
    get(F, window, prof_graph, G),
    get(F, node_data, user:p/1, Data),
    send(G, slot, node, Data),
    send(G, slot, stale, @off),
    get(class(prof_graph), class_variable, max_nodes, CV),
    get(CV, value, Old),
    New is Old+1,
    setup_call_cleanup(
        pce_class_variable_editor:apply_class_variable(
                                      max_nodes, Old, New, class(prof_graph)),
        get(G, stale, Stale),
        send(CV, value, Old)),
    free(F).

%   The call tree below p/1.  Ticks are 5 ms.  p/1 and q/1 call each
%   other, so they are shown once each, q/1 below p/1 through which the
%   recursion is entered.  The time below the recursive call of q/1 is
%   not counted again.  p/1 owns 10 ticks itself and 5 in r/1, q/1 owns
%   10 ticks.  These are scaled up to the 100 ticks of p/1.

test(call_tree, [ Tree == node('p/1', 0.2,
                               [ node('q/1', 0.2, []),
                                 node('r/1', 0.1, [])
                               ]),
                  Total =:= 0.5
                ]) :-
    profiler(F),
    get(F, window, prof_tree, T),
    get(F, node_data, user:p/1, Data),
    send(T, render, Data),
    get(T, root, Root),
    get(Root, total, Total),
    tree_term(Root, Tree),
    free(F).

%   The tree shows times as `Show values as' says: as a percentage of
%   the time of the profile or in seconds.

test(tree_time_view, Texts == ['50.0%', '250.0 ms']) :-
    profiler(F),
    get(F, window, prof_tree, T),
    get(F, node_data, user:p/1, Data),
    send(T, render, Data),
    get(T?chart, format_value, 0.25, Percentage),
    send(F, time_view, seconds),
    get(T?chart, format_value, 0.25, Seconds),
    Texts = [Percentage, Seconds],
    free(F).

%   Seconds are scaled to a unit that shows short times: an exact
%   profile is often over in milliseconds.

test(seconds, Texts == ['50.0 ms', '2.50 s']) :-
    profiler(F),
    send(F, time_view, seconds),
    get(F, render_time, 10, T1),        % of 100 ticks in 0.5 sec
    send(F, slot, time, 25),
    get(F, render_time, 10, T2),
    Texts = [T1, T2],
    free(F).

%   ev/1 and od/1 call each other; each level of the recursion is a
%   cycle of its own in the profile.  The calls of ev/1 to od/1 are
%   nested: the outer one includes the inner one.  Its calls to work/0
%   at the two levels are distinct.  The tree and the graph have one
%   node for each.  All time is spent in work/0: 40 ticks called by the
%   outer ev/1 and 20 by each deeper level.

recursion_profile(
    profile{summary:summary{samples:100, ticks:100, accounting:0,
                            time:0.5, nodes:10, sample_period:5000,
                            ports:true},
            nodes:[ node{predicate:user:ev/1,
                         ticks_self:0, ticks_siblings:100,
                         call:2, redo:0, exit:2,
                         callers:[node(user:od/1,1,0,40,1,0,1)],
                         callees:[node(user:work/0,0,40,0,1,0,1),
                                  node(user:od/1,0,0,60,1,0,1),
                                  node(user:work/0,1,20,0,1,0,1),
                                  node(user:od/1,1,0,20,1,0,1)]},
                    node{predicate:user:od/1,
                         ticks_self:0, ticks_siblings:60,
                         call:2, redo:0, exit:2,
                         callers:[node(user:ev/1,0,0,60,1,0,1),
                                  node(user:ev/1,1,0,20,1,0,1)],
                         callees:[node(user:ev/1,1,0,40,1,0,1),
                                  node(user:work/0,0,20,0,1,0,1),
                                  node(user:work/0,1,20,0,1,0,1)]},
                    node{predicate:user:work/0,
                         ticks_self:100, ticks_siblings:0,
                         call:4, redo:0, exit:4,
                         callers:[node(user:ev/1,0,40,0,1,0,1),
                                  node(user:ev/1,1,20,0,1,0,1),
                                  node(user:od/1,0,20,0,1,0,1),
                                  node(user:od/1,1,20,0,1,0,1)],
                         callees:[]}
                  ]}).

test(tree_merges_cycles,
     [ Children == [ node('work/0', 0.3, []),
                     node('od/1', 0.0, [ node('work/0', 0.2, [])
                                       ])
                   ],
       Total =:= 0.5
     ]) :-
    recursion_profile(Data),
    profiler(true, Data, F),
    get(F, window, prof_tree, T),
    get(F, node_data, user:ev/1, EvData),
    send(T, render, EvData),
    get(T, root, Root),
    get(Root, total, Total),
    tree_term(Root, node(_, _, Children0)),
    msort(Children0, Sorted),
    reverse(Sorted, Children),
    free(F).
test(graph_merges_cycles, [ Work-Od == 60-60 ]) :-
    recursion_profile(Data),
    profiler(true, Data, F),
    call_graph(F, user:ev/1, Edges),
    memberchk(edge(user:ev/1, user:work/0, Work, _), Edges),
    memberchk(edge(user:ev/1, user:od/1, Od, _), Edges),
    free(F).
test(components, [ Same-Other == true-false ]) :-
    recursion_profile(Data),
    profiler(true, Data, F),
    get(F, components, Cs),
    truth(pce_profile:same_component(user:ev/1, user:od/1, Cs), Same),
    truth(pce_profile:same_component(user:ev/1, user:work/0, Cs), Other),
    free(F).

%   m/0, called by z/0, spends nearly all its time in a/0 and a tick
%   in each of seven other callees.  The graph prunes those, but shows them as one node.
%   The tree shows them apart, unless asked to group the small ones.

fan_profile(
    profile{summary:summary{samples:100, ticks:100, accounting:0,
                            time:0.5, nodes:10, sample_period:5000,
                            ports:true},
            nodes:[ node{predicate:user:m/0,
                         ticks_self:1, ticks_siblings:99,
                         call:1, redo:0, exit:1,
                         callers:[node(user:z/0,0,1,99,1,0,1)],
                         callees:Callees},
                    node{predicate:user:z/0,
                         ticks_self:0, ticks_siblings:100,
                         call:3, redo:0, exit:3,
                         callers:[node('<recursive>',0,0,0,2,0,2)],
                         callees:[node(user:m/0,0,1,99,1,0,1)]},
                    node{predicate:user:a/0,
                         ticks_self:92, ticks_siblings:0,
                         call:1, redo:0, exit:1,
                         callers:[node(user:m/0,0,92,0,1,0,1)],
                         callees:[]}
                  ]}) :-
    findall(node(user:Name/0,0,1,0,1,0,1),
            ( between(1, 7, I),
              atom_concat(c, I, Name)
            ), Small),
    Callees = [node(user:a/0,0,92,0,1,0,1)|Small].

test(graph_hidden_callees,
     [ Hidden-Tooltip ==
       [edge(user:m/0, more(callees, user:m/0, 7), 7, 7)]-
       "m/0 → 7 more callees\nCalls: 7, time: 7.0%"
     ]) :-
    fan_profile(Profile),
    profiler(true, Profile, F),
    get(F, node_data, user:m/0, Data),
    pce_profile:call_graph(F, Data, limits(2, 2, 6, 12, 30), Edges),
    pce_profile:hidden_edges(F, Data, Edges, Hidden),
    Hidden = [Edge],
    pce_profile:edge_attrs(F, Edge, 100, 5, Attrs),
    memberchk(tooltip=Tooltip, Attrs),
    free(F).
%   The callees of m/0 are hidden as well if the graph is around z/0,
%   which calls itself.  That call must not stop the walk to m/0.

test(graph_hidden_below_recursion,
     Hidden == [edge(user:m/0, more(callees, user:m/0, 7), 7, 7)]) :-
    fan_profile(Profile),
    profiler(true, Profile, F),
    get(F, node_data, user:z/0, Data),
    pce_profile:call_graph(F, Data, limits(2, 2, 6, 12, 30), Edges),
    pce_profile:hidden_edges(F, Data, Edges, Hidden),
    free(F).
%   Clicking the "… 7 more" node of m/0 adds its callees to the graph.
%   They are kept while the graph is around m/0 and forgotten once
%   another predicate becomes the current one.

test(graph_expand_hidden, [Added-Hidden == 7-[]]) :-
    fan_profile(Profile),
    profiler(true, Profile, F),
    get(F, node_data, user:m/0, Data),
    pce_profile:call_graph(F, Data, limits(2, 2, 6, 12, 30), Edges0),
    pce_profile:expand_hidden(F, Data, [callees-(user:m/0)],
                              Edges0, Edges),
    findall(C, ( member(edge(user:m/0, user:C/0, _, _), Edges),
                 sub_atom(C, 0, _, _, c)
               ), Cs),
    length(Cs, Added),
    pce_profile:hidden_edges(F, Data, Edges, Hidden),
    free(F).
test(graph_expand_until_moved, [Same-Moved == [callees-(user:m/0)]-[]]) :-
    fan_profile(Profile),
    profiler(true, Profile, F),
    get(F, window, prof_graph, G),
    get(F, node_data, user:m/0, M),
    get(F, node_data, user:z/0, Z),
    send(G, node, M),
    send(G, expand, callees, user:m/0),
    send(G, node, M),
    get(G, expanded, Same),
    send(G, node, Z),
    get(G, expanded, Moved),
    free(F).
test(tree_small_apart, Labels == 8) :-
    fan_profile(Profile),
    profiler(true, Profile, F),
    fan_tree(F, @off, node(_, _, Children)),
    length(Children, Labels),
    free(F).
test(tree_groups_small,
     Children == [ node('a/0', 0.46, []),
                   node('\u2026 7 more', 0.035, [])
                 ]) :-
    fan_profile(Profile),
    profiler(true, Profile, F),
    fan_tree(F, @on, node(_, _, Children)),
    free(F).

%   The tree of m/0 with min_share set to 5%, so the callees of a tick
%   are small.

fan_tree(F, Group, Tree) :-
    get(class(prof_tree), class_variable, group_small, GCV),
    get(class(prof_tree), class_variable, min_share, MCV),
    get(GCV, value, Group0),
    get(MCV, value, Min0),
    setup_call_cleanup(
        ( send(GCV, value, Group),
          send(MCV, value, 0.05)
        ),
        ( get(F, window, prof_tree, T),
          get(F, node_data, user:m/0, Data),
          send(T, render, Data),
          get(T, root, Root),
          tree_term(Root, Tree)
        ),
        ( send(GCV, value, Group0),
          send(MCV, value, Min0)
        )).

%   Clicking a node of the call tree, also one with children, makes its
%   predicate the current node of the profiler, which all tabs show.

test(tree_click, [Current-Graph == (user:od/1)-(user:od/1)]) :-
    recursion_profile(Profile),
    profiler(true, Profile, F),
    get(F, window, prof_tree, T),
    get(F, node_data, user:ev/1, Data),
    send(F, details, Data),
    send(T, render, Data),
    get(T, root, Root),
    get(Root?children, find, @arg1?label == 'od/1', Q),
    send(Q, has_children),
    send(T?chart, clicked, Q),
    get(T, node, TData),
    Current = TData.predicate,
    get(F, window, prof_graph, G),
    get(G, node, GData),
    Graph = GData.predicate,
    free(F).

%   The popup of the tree edits the predicate it was opened on.

test(tree_popup_edit, [CanEdit-Recursive == true-false]) :-
    profiler(F),
    get(F, window, prof_tree, T),
    get(F, node_data, user:p/1, Data),
    send(T, render, Data),
    get(T, root, Root),
    send(T, slot, popup_node, Root),
    truth(send(T, can_edit), CanEdit),
    new(R, hierarchy_node('<recursive>', 1, '<recursive>')),
    send(T, slot, popup_node, R),
    truth(send(T, can_edit), Recursive),
    free(F).

%   As the boxes of the call graph, the call tree leaves out the module,
%   which its balloon shows.

test(tree_labels, [Label-Title == 'append/3'-'lists:append/3']) :-
    pce_profile:tree_labels(lists:append/3, Label0, Title0),
    maplist(text_atom, [Label0, Title0], [Label, Title]).

text_atom(Text, Atom) :-
    (   atom(Text)
    ->  Atom = Text
    ;   get(Text, value, Atom)
    ).

truth(G, true) :- call(G), !.
truth(_, false).

%   XPCE methods are profiled as nodes of their own.  profile_data/1
%   used to return the predicates only, so the profiler could show a
%   method as a callee, but not what it calls itself.  profiler/2 of
%   this file hides the built-in one.

test(methods_have_nodes, Calls == 5) :-
    get(@pce?class, send_method, has_send_method, M),
    profile_sends,
    profile_data(Data),
    member(Node, Data.nodes),
    Node.predicate == M,
    !,
    Calls = Node.call.

test(the_text_report_names_methods,
     true(sub_string(Report, _, _, _, "object ->has_send_method"))) :-
    profile_sends,
    with_output_to(string(Report),
                   prolog_profile:show_text_profile([top(1000)])).

profile_sends :-
    reset_profiler,
    setup_call_cleanup(
        system:profiler(_, cputime),
        forall(between(1, 5, _), send(@pce, has_send_method, free)),
        system:profiler(_, false)).

%   Methods are shown by their print name.

test(methods_by_print_name, Keys == ['p/1', Hvf, Ka]) :-
    method_profiler(F, M, K),
    get(M, print_name, Hvf0), get(Hvf0, value, Hvf),
    get(K, print_name, Ka0), get(Ka0, value, Ka),
    get(F, window, prof_browser, B),
    get(B?members, map, @arg1?key, Chain),
    chain_list(Chain, Keys),
    free(F).

%   Edit uses edit/1, which finds the C source of a method.  Neither it
%   nor the Documentation item needs the manual tools of manpce/0, which
%   open their window.

test(a_method_can_be_edited_without_manpce, Manual == false) :-
    get(@display_manager?class, send_method, has_visible_frames, M),
    new(T, prof_node_text(M, child)),
    send(T, has_source),
    ignore(send(T, has_help)),
    truth(object(@manual), Manual),
    free(T).

%   This needs the C source of the method, which requires addr2line(1)
%   or atos(1) and debug information, which is not available in every
%   build, notably not on Windows.

test(edit_finds_the_method_not_its_class,
     [ condition(has_visible_frames_c_source),
       nondet, Files == [File]
     ]) :-
    get(@display_manager?class, send_method, has_visible_frames, M),
    findall(F, ( prolog_edit:locate(M, Loc), get_dict(file, Loc, F) ),
            Files0),
    sort(Files0, Files),
    Files = [File],
    file_base_name(File, 'displaymgr.c').

has_visible_frames_c_source :-
    get(@display_manager?class, send_method, has_visible_frames, M),
    get(M, slot, function, Address),
    Address \== 0,
    '$addr2line'(Address, Source),
    '$addr2line_location'(Source, _File, _Line).

%   Switching to memory sorts on the corresponding memory key and shows
%   the share of the allocated global stack.

test(measure_memory,
     [ SortBy == alloc,
       Labels == ['p/0\t100.0%', 'q/0\t80.0%', 'r/0\t20.0%']
     ]) :-
    mem_profiler(F),
    send(F, measure, memory),
    get(F, window, prof_browser, B),
    get(B, sort_by, SortBy),
    browser_labels(F, Labels),
    free(F).

%   Sorting on a memory key switches to memory.  Absolute values are
%   bytes.

test(sort_by_memory,
     [ Measure == memory,
       Labels == ['p/0\t400 bytes', 'q/0\t0 bytes', 'r/0\t0 bytes']
     ]) :-
    mem_profiler(F),
    send(F, time_view, seconds),
    send(F, sort_by, discarded_self),
    get(F, measure, Measure),
    browser_labels(F, Labels),
    free(F).

%   The profile menu splits sorting into a cumulative and a flat
%   popup and ticks the current setting of each choice.

test(profile_menu,
     [ Cumulative-CSel == [ticks,alloc]-[],
       Flat-FSel == [ticks_self,alloc_self,discarded_self,call,redo]-[alloc_self],
       Measure == memory,
       View == percentage
     ]) :-
    mem_profiler(F),
    send(F, sort_by, alloc_self),
    new(MD, tool_dialog(F)),
    send(F, fill_menu_bar, MD),
    get(MD, popup, profile, @on, P),
    sub_menu(P, sort_cumulative, Cumulative, CSel),
    sub_menu(P, sort_flat, Flat, FSel),
    sub_menu(P, measure, _, Measure),
    sub_menu(P, show_values_as, _, View),
    free(MD),
    free(F).

%   Choosing an item of a sort popup sorts on its key.

test(profile_menu_sorts, SortBy == call) :-
    mem_profiler(F),
    new(MD, tool_dialog(F)),
    send(F, fill_menu_bar, MD),
    get(MD, popup, profile, @on, P),
    get(P, member, sort_flat, Item),
    get(Item, popup, Sub),
    get(Sub, member, call, Calls),
    send(Sub, slot, selected_item, Calls),
    send(Sub, execute),
    get(F, window, prof_browser, B),
    get(B, sort_by, SortBy),
    free(MD),
    free(F).

sub_menu(Popup, Name, Values, Current) :-
    get(Popup, member, Name, Item),
    get(Item, popup, Sub),
    send(Sub, update),
    get(Sub?members, map, @arg1?value, Chain),
    chain_list(Chain, Values),
    get(Sub, selection, Sel),
    (   send(Sel, instance_of, chain)
    ->  chain_list(Sel, Current)
    ;   Current = Sel
    ).

%   Switching back to time sorts on the corresponding time key.

test(measure_time, SortBy == ticks_self) :-
    mem_profiler(F),
    send(F, sort_by, alloc_self),
    send(F, measure, time),
    get(F, window, prof_browser, B),
    get(B, sort_by, SortBy),
    free(F).

%   The edges of the call graph and the tooltips follow the measure.

test(graph_memory,
     [ Bytes == 800,
       Lines == ["p/0", "Allocated: 100.0%, self 0.0%",
                 "Discarded: 400 bytes", "Call: 1, redo: 0, exit: 1, fail: 0"],
       Tooltip == "p/0 → q/0\nCalls: 1, allocated: 80.0%"
     ]) :-
    mem_profiler(F),
    send(F, measure, memory),
    call_graph(F, user:p/0, Edges),
    Edge = edge(user:p/0, user:q/0, Bytes, _),
    memberchk(Edge, Edges),
    tooltip(F, user:p/0, Lines),
    pce_profile:edge_attrs(F, Edge, 1000, 5, Attrs),
    memberchk(tooltip=Tooltip, Attrs),
    free(F).

%   The call tree shows the bytes allocated below the current node.

test(tree_memory,
     [ Tree == node('p/0', 0.0, [ node('q/0', 800.0, []),
                                  node('r/0', 200.0, [])
                                ]),
       Unit == bytes
     ]) :-
    mem_profiler(F),
    send(F, measure, memory),
    send(F, time_view, seconds),
    get(F, window, prof_tree, T),
    get(F, node_data, user:p/0, Data),
    send(T, render, Data),
    get(T, root, Root),
    tree_term(Root, Tree),
    get(T?chart, unit, Unit),
    free(F).

%   The details have a column for the discarded memory.  Its header row
%   sums the callers.

test(details_memory,
     [ Columns == 8,
       Row == ['0 bytes', '1.0 kB', '400 bytes', 1, 0, 1, 0]
     ]) :-
    mem_profiler(F),
    send(F, measure, memory),
    send(F, time_view, seconds),
    get(F, window, prof_details, W),
    get(F, node_data, user:p/0, Data),
    send(W, node, Data),
    get(W, columns, Columns),
    detail_row(W, 4, Row),
    free(F).

%   The details list the relatives by the number of calls and redos,
%   not by their time.

test(relatives_by_calls, Preds == [few, many]) :-
    pce_profile:sort_relatives([ node(many, 0, 0, 0, 5, 1, 5),
                                 node(few,  0, 0, 100, 2, 0, 2)
                               ], Sorted),
    maplist(arg(1), Sorted, Preds).

%   The status line describes the memory and the garbage collections
%   if the memory is shown.

test(summary_memory,
     Text == 'Global stack: allocated 1.0 kB, discarded 400 bytes, \c
              reclaimed by GC 2.0 kB in 3 collections') :-
    mem_profiler(F),
    send(F, measure, memory),
    get(F, statistics_summary, Str),
    get(Str, value, Text),
    free(F).

%   The call graph has the toolbar of all graph viewers.

test(graph_toolbar, Names == [find, zoom_out, zoom_in, fit, export]) :-
    profiler(F),
    get(F, window, prof_graph, G),
    get(G?toolbar?tools, map, @arg1?name, Chain),
    chain_list(Chain, Names),
    free(F).

:- end_tests(profiler).

%   detail_row(+Details, +RowIndex, -Values)
%
%   The values of the numeric cells of a row of the details: all but
%   the predicate.

detail_row(W, Index, Values) :-
    get(W, tabular, T),
    get(T, table, Table),
    get(Table, row, Index, Row),
    get(Row, size, Size),
    Last is Size-1,
    numlist(1, Last, Is),
    maplist(cell_value(Row), Is, Values).

cell_value(Row, I, Value) :-
    get(Row, cell, I, Cell),
    get(Cell, image, Image),
    (   get(Image, string, Str)
    ->  get(Str, value, V),
        (   atom_number(V, Value)
        ->  true
        ;   Value = V
        )
    ;   Value = Image
    ).

%!  method_profiler(-Profiler, -Method, -Callee) is det.
%
%   A profiler holding a profile in which a predicate calls Method,
%   which calls Callee, both XPCE methods.

method_profiler(F, M, K) :-
    get(@display_manager?class, send_method, has_visible_frames, M),
    get(@pce, convert, frame, class, Frame),
    get(Frame, get_method, keep_alive, K),
    Data = profile{summary:summary{samples:100, ticks:100, accounting:0,
                                   time:0.5, nodes:3, sample_period:5000,
                                   ports:true},
                   nodes:[ node{predicate:user:p/1,
                                ticks_self:10, ticks_siblings:90,
                                call:1, redo:0, exit:1,
                                callers:[],
                                callees:[node(M,0,10,80,5,0,5)]},
                           node{predicate:M,
                                ticks_self:10, ticks_siblings:80,
                                call:5, redo:0, exit:5,
                                callers:[node(user:p/1,0,10,80,5,0,5)],
                                callees:[node(K,0,80,0,5,0,5)]},
                           node{predicate:K,
                                ticks_self:80, ticks_siblings:0,
                                call:5, redo:0, exit:5,
                                callers:[node(M,0,80,0,5,0,5)],
                                callees:[]}
                         ]},
    profiler(true, Data, F).

tree_term(Node, node(Label, Value, Children)) :-
    get(Node?label, value, Label),
    get(Node, value, Value0),
    Value is round(Value0*1000)/1000.0,
    (   get(Node, children, Chain),
        Chain \== @nil
    ->  chain_list(Chain, Nodes),
        maplist(tree_term, Nodes, Children)
    ;   Children = []
    ).
