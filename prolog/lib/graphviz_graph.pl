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

:- module(graphviz_graph,
          [ graphviz_graph_dot/2,       % +Graph, -Dot
            graphviz_graph_display/2    % +Figure, +Graph
          ]).
:- use_module(library(pce)).
:- use_module(library(xdot), []).
:- use_module(library(option), [option/2, option/3, merge_options/3]).
:- use_module(library(lists), [append/3]).
:- use_module(library(apply), [exclude/3]).
:- use_module(library(dcg/basics), [atom//1, number//1]).

/** <module> Show a graph described by graphviz attributes

A graph is described as a term graph(Options, Items, Edges), where the
nodes, clusters and edges have graphviz attributes.  The graph can be
turned into a graph in the dot language using graphviz_graph_dot/2, or
displayed using graphviz_graph_display/2, either by loading that dot
graph into an `xdot` figure or as XPCE graphicals in a
`graphviz_figure`, where graphviz only places the nodes and routes the
edges.  Options is a list of

  - graph(+Attributes)
    Attributes of the graph, such as `rankdir=LR`.
  - node(+Attributes)
    Default attributes of the nodes.
  - edge(+Attributes)
    Default attributes of the edges.

Items is a list of node(Id, Attributes) and cluster(Id, Attributes,
Items), where Id is an atom that is a valid graphviz identifier and
the name of the node or cluster in the figure.  Edges is a list
edge(From, To, Attributes).  Attributes is a list Name=Value.  Drawn as
graphicals, the attributes below are respected; the others are passed
to graphviz:

  - Nodes: `label`, `tooltip`, `shape` (`box` or `ellipse`), `style`
    (a comma-separated list of `filled`, `rounded`, `dashed` and
    `bold`), `color`, `fillcolor`, `fontcolor`, `penwidth`, `fontname`
    (bold if it contains `Bold`) and `pos=point(X,Y)`, which keeps the
    node at that place with the engines that allow for it (see
    graphviz_layout/3).
  - Edges: `label`, `tooltip`, `color`, `fontcolor`, `penwidth` and
    `style` (`dashed`).
  - Clusters: `label`, `tooltip`, `color`, `penwidth` and `style`
    (`rounded`).  If `separate=true` and the graph is made of
    graphicals, the members of the cluster are laid out apart, after
    which the cluster is a box in the graph.  Showing a node as a
    cluster with its relatives then leaves the rest of the graph mostly
    as it was.

A `tooltip` is a text, markup(Markup) or graphical(Closure).  Markup
is Pango markup as for class markup.  Graphviz gets the text without
the markup.  If the tooltip is graphical(Closure), where Closure is
module-qualified, call(Closure, Tooltip) makes the tooltip when the pointer first rests on the
graphical.  Tooltip is a string or a graphical, which allows for a
structured tooltip.  Graphviz does not get such a tooltip.
*/

%!  graphviz_graph_dot(+Graph, -Dot:string) is det.
%
%   Dot is Graph in the graphviz dot language.

graphviz_graph_dot(Graph, Dot) :-
    phrase(dot_graph(Graph), Codes),
    string_codes(Dot, Codes).

dot_graph(graph(Options, Items, Edges)) -->
    { option(graph(GAttrs), Options, []),
      option(node(NAttrs), Options, []),
      option(edge(EAttrs), Options, [])
    },
    "digraph g {\n",
    dot_defaults(graph, GAttrs),
    dot_defaults(node, NAttrs),
    dot_defaults(edge, EAttrs),
    dot_items(Items),
    dot_edges(Edges),
    "}\n".

dot_defaults(_, []) --> !.
dot_defaults(What, Attrs) -->
    "  ", atom(What), " [", dot_attrs(Attrs), "];\n".

dot_items([]) --> [].
dot_items([H|T]) --> dot_item(H), dot_items(T).

dot_item(node(Id, Attrs0)) -->
    { exclude(is_pos, Attrs0, Attrs) },  % only for graphicals
    "  ", dot_id(Id), " [", dot_attrs(Attrs), "];\n".
dot_item(cluster(Id, Attrs, Items)) -->
    "  subgraph ", dot_id(Id), " {\n",
    dot_cluster_attrs(Attrs),
    dot_items(Items),
    "  }\n".

is_pos(pos=_).

dot_cluster_attrs([]) --> [].
dot_cluster_attrs([separate=_|T]) -->   % only for graphicals
    !,
    dot_cluster_attrs(T).
dot_cluster_attrs([Name=Value|T]) -->
    "    ", atom(Name), "=", dot_value(Value), ";\n",
    dot_cluster_attrs(T).

dot_edges([]) --> [].
dot_edges([edge(From, To, Attrs)|T]) -->
    "  ", dot_id(From), " -> ", dot_id(To), " [", dot_attrs(Attrs), "];\n",
    dot_edges(T).

dot_id(Id) -->
    dot_string(Id).

dot_attrs(Attrs) -->
    { exclude(graphical_attr, Attrs, DotAttrs) },
    dot_attr_list(DotAttrs).

graphical_attr(tooltip=graphical(_)).

dot_attr_list([]) --> [].
dot_attr_list([Name=Value|T]) -->
    atom(Name), "=", dot_value(Value),
    (   { T == [] }
    ->  []
    ;   " ",
        dot_attr_list(T)
    ).

dot_value(Value) -->
    { number(Value) },
    !,
    number(Value).
dot_value(markup(Markup)) -->
    !,
    { markup_text(Markup, Text) },
    dot_string(Text).
dot_value(Value) -->
    dot_string(Value).

dot_string(Text) -->
    { text_to_string(Text, String),
      string_codes(String, Codes)
    },
    "\"", dot_chars(Codes), "\"".

dot_chars([]) --> [].
dot_chars([H|T]) -->
    dot_char(H),
    dot_chars(T).

dot_char(0'")  --> !, "\\\"".
dot_char(0'\\) --> !, "\\\\".
dot_char(0'\n) --> !, "\\n".
dot_char(C)    --> [C].


%!  graphviz_graph_display(+Figure, +Graph) is det.
%
%   Display Graph in Figure, an instance of `xdot`.  If Figure is a
%   `graphviz_figure`, the nodes, edges and clusters are made as XPCE
%   graphicals that graphviz places.  Otherwise Graph is loaded as a
%   dot graph, which graphviz draws.

graphviz_graph_display(Figure, Graph) :-
    (   send(Figure, instance_of, graphviz_figure)
    ->  graph_graphicals(Figure, Graph)
    ;   graphviz_graph_dot(Graph, Dot),
        send(Figure, load, Dot)
    ).

graph_graphicals(F, graph(Options, Items, Edges)) :-
    option(graph(GAttrs), Options, []),
    option(node(NDefs), Options, []),
    option(edge(EDefs), Options, []),
    send(F, clear, destroy),
    forall(member(Item, Items),
           item_graphicals(F, @nil, NDefs, Item)),
    forall(member(edge(From, To, Attrs0), Edges),
           ( merge_options(Attrs0, EDefs, Attrs),
             edge_graphical(From, To, Attrs, Edge),
             send(F, display, Edge)
           )),
    send(F, lay_out, GAttrs).

item_graphicals(F, Cluster, NDefs, node(Id, Attrs0)) :-
    merge_options(Attrs0, NDefs, Attrs),
    node_graphical(Id, Attrs, Node),
    send(Node, cluster, Cluster),
    send(F, display, Node).
item_graphicals(F, Cluster, NDefs, cluster(Id, Attrs, Items)) :-
    cluster_graphical(Id, Attrs, C),
    send(C, cluster, Cluster),
    send(F, display, C),
    forall(member(Item, Items),
           item_graphicals(F, C, NDefs, Item)).

%   A node is its label in an outline with the margins graphviz gives
%   a node: 8 points to the sides and 4 above and below.

node_graphical(Id, Attrs, Node) :-
    new(Node, graphviz_node(Id)),
    (   option(pos(Pos), Attrs)         % keep the node here
    ->  send(Node, graphviz_attributes, [pos=Pos])
    ;   true
    ),
    option(label(Label), Attrs, Id),
    option(fontcolor(FontColour), Attrs, black),
    option(color(PenColour), Attrs, black),
    option(penwidth(Pen), Attrs, 1),
    option(style(Style), Attrs, ''),
    option(shape(Shape0), Attrs, box),
    outline_shape(Shape0, Shape),
    (   option(fontname(Face), Attrs),
        sub_atom(Face, _, _, _, 'Bold')
    ->  Font = bold
    ;   Font = normal
    ),
    new(T, text(Label, center, Font)),
    send(T, colour, FontColour),
    send(Node, outline, Shape, T),
    get(Node, outline, B),
    send(B, pen, Pen),
    send(B, colour, PenColour),
    (   style(Style, rounded),
        send(B, has_send_method, radius)
    ->  send(B, radius, 6)
    ;   true
    ),
    (   style(Style, dashed)
    ->  send(B, texture, dashed)
    ;   true
    ),
    (   style(Style, bold)
    ->  send(B, pen, max(Pen, 2))
    ;   true
    ),
    (   style(Style, filled),
        option(fillcolor(Fill), Attrs)
    ->  send(B, fill, Fill)
    ;   true
    ),
    graphical_tooltip(Node, Attrs).

outline_shape(ellipse, ellipse) :- !.
outline_shape(oval,    ellipse) :- !.
outline_shape(tab,     tab) :- !.
outline_shape(folder,  folder) :- !.
outline_shape(_,       box).

style(Style, Element) :-
    atomic_list_concat(Elements, ',', Style),
    memberchk(Element, Elements).

edge_graphical(FromId, ToId, Attrs, Edge) :-
    option(color(Colour), Attrs, black),
    option(fontcolor(FontColour), Attrs, Colour),
    option(penwidth(Pen), Attrs, 1),
    option(arrowsize(ArrowSize), Attrs, 1),
    (   option(label(Label), Attrs)
    ->  new(T, text(Label, center, small)),
        send(T, colour, FontColour)
    ;   T = @default
    ),
    new(Edge, graphviz_edge(FromId, ToId, T,
                            [arrowsize=ArrowSize, penwidth=Pen])),
    send(Edge, line_width, Pen),
    send(Edge, line_colour, Colour),
    (   option(style(Style), Attrs),
        style(Style, dashed)
    ->  send(Edge, line_texture, dashed)
    ;   true
    ),
    graphical_tooltip(Edge, Attrs).

cluster_graphical(Id, Attrs, C) :-
    (   option(label(Label), Attrs)
    ->  new(T, text(Label, center, normal)),
        (   option(fontcolor(FC), Attrs)
        ->  send(T, colour, FC)
        ;   true
        )
    ;   T = @nil
    ),
    new(C, graphviz_cluster(Id, T)),
    (   option(separate(true), Attrs)
    ->  send(C, separate, @on)
    ;   true
    ),
    (   option(color(Colour), Attrs)
    ->  send(C, frame_colour, Colour)
    ;   true
    ),
    (   option(penwidth(Pen), Attrs)
    ->  send(C, frame_width, Pen)
    ;   true
    ),
    (   option(style(Style), Attrs),
        style(Style, rounded)
    ->  send(C, frame_radius, 6)
    ;   true
    ),
    graphical_tooltip(C, Attrs).

graphical_tooltip(Gr, Attrs) :-
    (   option(tooltip(Tip), Attrs)
    ->  (   Tip = graphical(Closure)
        ->  send(Gr, tooltip_goal, Closure)
        ;   Tip = markup(Markup)
        ->  send(Gr, help_message, tag, markup('%s', markup(Markup)))
        ;   send(Gr, help_message, tag, string('%s', Tip))
        )
    ;   true
    ).

%   markup_text(+Markup, -Text) is det.
%
%   Text is Markup without the tags and with the entities replaced.

markup_text(Markup, Text) :-
    get(markup('%s', markup(Markup)), text, Str),
    get(Str, value, Text).
