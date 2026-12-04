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

:- module(xdot,
          [ xdot_view/1,        % +DotFile
            xdot_view/2         % +DotFile, +Options
          ]).
:- use_module(library(pce)).
:- use_module(library(pan_zoom)).
:- use_module(library(overlay_toolbar), []).
:- use_module(library(graphviz_layout)).
:- use_module(library(option)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(pce_util)).
:- use_module(library(debug)).
:- use_module(library(help_message)).
:- use_module(library(pairs),
              [map_list_to_pairs/3, pairs_values/2, pairs_keys_values/3]).

/** <module> Render graphviz xdot output in XPCE

Two classes:

  * class `xdot` (subclass of `figure`) — renders a graphviz-layout
    graph as XPCE graphicals inside a figure with `@pan_zoom_recogniser`
    already attached.  Use standalone or embed in your own picture.
  * class `xdot_window` (subclass of `picture`) — a ready-made pan/zoom
    viewer that hosts an `xdot`.

Typical usage:

    ```
    ?- new(F, xdot('mygraph.dot')).             % embeddable figure
    ?- send(F, load, 'other.dot').              % reload

    ?- new(W, xdot_window('mygraph.dot')),      % ready-made viewer
       send(W, open).
    ?- xdot_view('mygraph.dot').                % one-shot convenience
    ```

The input is passed through ``dot -Tjson`` (or another graphviz engine).
The JSON contains the  same  shape/text   ops  as  text  ``-Txdot``, but
pre-tokenised — each op is a dict with an `op` field and typed geometry.
Cubic B-splines decompose into  chains   of  `bezier_curve`  graphicals.
graphviz maths coords are flipped against the  graph bounding box so the
picture reads normally on screen.
*/


                 /*******************************
                 *          CONVENIENCE         *
                 *******************************/

%!  xdot_view(+DotFile) is det.
%!  xdot_view(+DotFile, +Options) is det.
%
%   Convenience wrapper: open an `xdot_window` on DotFile.  Options:
%
%     - engine(+Engine)
%       graphviz layout program; default `dot`
%     - title(+Title)
%       window title; default is DotFile's base name
%     - size(+size(W,H))
%       initial window size; default 800x600

xdot_view(File) :-
    xdot_view(File, []).

xdot_view(File, Options) :-
    file_base_name(File, Base),
    option(title(Title),   Options, Base),
    option(size(Size),     Options, size(800,600)),
    option(engine(Engine), Options, dot),
    new(W, xdot_window(@default, Title, Size)),
    send(W?xdot, engine, Engine),
    send(W?xdot, load, File),
    send(W, fit),
    send(W, open).


                 /*******************************
                 *          CLASS XDOT          *
                 *******************************/

:- pce_begin_class(xdot, figure,
                   "graphviz xdot output rendered as an XPCE figure").

variable(engine, name := dot, both,
         "Graphviz layout program (`dot', `neato', `fdp', ...)").
variable(source, 'file|string'*,       get,
         "Current source; @nil if nothing has been loaded").
variable(node_popup,   popup*, both,
         "Default right-click menu for xdot_node children").
variable(edge_popup,   popup*, both,
         "Default right-click menu for xdot_edge children").
variable(node_clicked, code*,  both,
         "Left-click handler for xdot_node; @arg1 = the clicked node").
variable(edge_clicked, code*,  both,
         "Left-click handler for xdot_edge; @arg1 = the clicked edge").
variable(problem,      string*, get,
         "Why the last ->load could not draw the graph; @nil if it did").

class_variable(edge_label_alpha, '0..255', 160,
               "Opacity of the background behind edge labels, \c
                such that lines and arrows do not hide them: \c
                0 is none, 255 hides the edges behind a label").

initialise(F, Source:[file]*) :->
    "Create an xdot figure; if Source is provided, load it"::
    send_super(F, initialise),
    (   send(Source, instance_of, file)
    ->  send(F, load, Source)
    ;   true
    ).

%       If graphviz cannot lay out the graph, typically because it is
%       not installed, I show why instead of the graph and remember it in
%       <-problem: an empty figure leaves the user guessing.

load(F, Source:'file|string') :->
    "Clear F and render a file or string as graphviz xdot"::
    send(F, clear, destroy),
    send(F, transform, @nil),           % reset any prior pan/zoom
    get(F, engine, Engine),
    catch(dot_to_json(Source, Engine, JSON), E, true),
    (   var(E)
    ->  send(F, slot, problem, @nil),
        render_json(F, JSON)
    ;   show_problem(F, Engine, E)
    ),
    send(F, slot, source, Source).

show_problem(F, Engine, E) :-
    print_message(warning, E),
    problem_text(E, Engine, Problem),
    send(F, slot, problem, Problem),
    send(F, display, text(Problem, left)).

%       A node may stand out by a star behind it, as the current node
%       of a call graph in kcachegrind.  Its spikes reach out from an
%       ellipse through the corners of the box.

star(F, Name:name) :->
    "Put a star behind the node named Name; fail if there is none"::
    get(F, member, Name, Node),
    send(F, unstar),
    get(Node, area, area(NX, NY, NW, NH)),
    CX is NX + NW/2,
    CY is NY + NH/2,
    IRX is NW/2*sqrt(2) + 2,
    IRY is NH/2*sqrt(2) + 2,
    Spike = 12,
    Points = 14,
    new(Star, path),
    send(Star, closed, @on),
    Last is 2*Points-1,
    forall(between(0, Last, I),
           ( A is I*pi/Points - pi/2,
             (   I mod 2 =:= 0
             ->  RX = IRX+Spike, RY = IRY+Spike
             ;   RX = IRX, RY = IRY
             ),
             PX is round(CX + RX*cos(A)),
             PY is round(CY + RY*sin(A)),
             send(Star, append, point(PX, PY))
           )),
    send(Star, pen, 0),
    send(Star, fill, colour(@default, 128, 128, 128, 80)),
    send(Star, name, star),
    send(F, display, Star),
    send(Star, hide, Node).             % in front of the graph's background

unstar(F) :->
    "Remove the star put by ->star, if any"::
    (   get(F, member, star, Star)
    ->  free(Star)
    ;   true
    ).

:- pce_end_class(xdot).

%!  render_json(+Figure, +JSON) is det.
%
%   Internal — render a parsed graphviz  JSON dict into Figure. Reusable
%   if a caller already has JSON from another route.
%
%   Graph-level shapes go straight into Figure.  Each graphviz object
%   (node/cluster) becomes an `xdot_node` sub-figure named after its
%   graphviz id; each edge becomes an `xdot_edge` sub-figure named
%   after its `id` attribute or, absent that, `Tail-Head`.  This
%   grouping lets callers find and act on individual graph parts
%   without walking a flat pile of graphicals.

render_json(F, JSON) :-
    graph_bb(JSON, bb(_,_,_,Ymax)),
    graph_draws(JSON, Graph),
    render_object(Graph, F, Ymax),                      % graph-level draws
    Objects = JSON.get(objects, []),
    forall(( member(Obj, Objects),
             has_draw_attrs(Obj)
           ),
           ( new(N, xdot_node(Obj, Ymax)),
             send(F, display, N)
           )),
    gvid_index(Objects, Index),
    edge_label_background(F, JSON, LabelBG),
    forall(member(Edge, JSON.get(edges, [])),
           ( edge_endpoints(Edge, Index, Tail, Head),
             new(E, xdot_edge(Edge, Tail, Head, Ymax)),
             send(E, label_background, LabelBG),
             send(F, display, E)
           )).

%!  edge_label_background(+Figure, +JSON, -Colour) is det.
%
%   The background for edge labels: that of the graph if it has one,
%   else that of the window showing the figure, made translucent by
%   the class variable `edge_label_alpha`, or @nil if that is 0.
%   Graphviz places a label beside the centre line of an edge,
%   regardless of the width of the line and its arrows.

edge_label_background(F, JSON, Colour) :-
    get(F, class_variable_value, edge_label_alpha, Alpha),
    (   Alpha =:= 0
    ->  Colour = @nil
    ;   label_background(F, JSON, BG),
        get(BG, red, R),
        get(BG, green, G),
        get(BG, blue, B),
        new(Colour, colour(@default, R, G, B, Alpha))
    ).

label_background(_, JSON, Colour) :-
    get_dict(bgcolor, JSON, BG),
    \+ atom_string(transparent, BG),
    fill_colour(#{color:BG}, Colour0),
    Colour0 \== none,
    !,
    get(@pce, convert, Colour0, colour, Colour).
label_background(F, _, Colour) :-
    get(F, window, W),
    get(W, background, Colour),
    send(Colour, instance_of, colour),
    !.
label_background(_, _, Colour) :-
    get(@pce, convert, white, colour, Colour).

%!  graph_draws(+JSON, -Graph) is det.
%
%   The draw operations of the graph itself.  Graphviz paints the
%   background of the graph white, also if no `bgcolor` is specified.
%   Unless the graph asks for a background colour, we leave the
%   background to the window, such that the graph follows the theme.

graph_draws(JSON, Graph) :-
    (   get_dict(bgcolor, JSON, BG),
        \+ atom_string(transparent, BG)
    ->  Graph = JSON
    ;   del_dict('_draw_', JSON, _, Graph)
    ->  true
    ;   Graph = JSON
    ).

%!  has_draw_attrs(+Obj) is semidet.
%
%   True when Obj carries at least one of the six graphviz draw
%   attributes.  Filters out `{ rank=same; ... }` and other implicit
%   subgraphs graphviz emits with auto-generated `%N` names — they
%   are layout hints without any visual content.

has_draw_attrs(Obj) :-
    xdot_attrs(Attrs),
    member(Key, Attrs),
    get_dict(Key, Obj, _),
    !.

gvid_index(Objects, Pairs) :-
    findall(Gv-Name,
            ( member(O, Objects),
              Gv = O.'_gvid',
              atom_string(Name, O.name)
            ),
            Pairs).

edge_endpoints(Edge, Index, Tail, Head) :-
    memberchk(Edge.tail-Tail, Index),
    memberchk(Edge.head-Head, Index).


                 /*******************************
                 *       CLASS XDOT_GROUP       *
                 *******************************/

:- pce_begin_class(xdot_group, figure,
                   "Common base for xdot_node and xdot_edge").

variable(url, name*, get,
         "Graphviz URL attribute, if set on the source object").
variable(tooltip_goal, prolog, send,
         "Goal that makes the tooltip when it is first needed").

%   The tooltip is made from ->tooltip_goal when the pointer first rests
%   on the group: call(Goal, Tooltip) yields a string or a graphical
%   (see library(help_message)).  It is then kept as the tooltip.

help_message(G, What:{tag,summary}, Ev:[event],
             Msg:'string|graphical') :<-
    "Tooltip, made by <-tooltip_goal on first use"::
    (   What == tag,
        get(G, slot, tooltip_goal, Goal),
        Goal \== @nil,                  % never set
        Goal \== none                   % used
    ->  send(G, slot, tooltip_goal, none),
        catch(call(Goal, Msg0), E, (print_message(error, E), fail)),
        send(G, help_message, tag, Msg0),
        Msg = Msg0
    ;   get_super(G, help_message, What, Ev, Msg)
    ).

in_event_area(G, X:int, Y:int) :->
    "Succeed only if X,Y lands on the actual shape of some member"::
    get(G, position, point(GX, GY)),
    LX is X - GX,
    LY is Y - GY,
    get(G?graphicals, find,
        message(@arg1, in_event_area, LX, LY),
        Hit),
    get(G, name, Name),
    debug(xdot, 'Event on ~p(~p) (in ~p)', [G, Name, Hit]).

event(G, Event:event) :->
    "Process an event"::
    send_super(G, event, Event).

highlight(G, C:colour*) :->
    "Recolour the group's shape members to make it stand out."::
    (   send(C, instance_of, colour)
    ->  send(G?graphicals, for_all,
             message(@prolog, highlight_apply, @arg1, C))
    ;   send(G?graphicals, for_all,
             message(@prolog, highlight_restore, @arg1))
    ).

%!  highlight_apply(+Member, +Colour) is det.
%!  highlight_restore(+Member) is det.
%
%   Save the original `colour` / `fill` of Member in attributes on
%   first apply, then overwrite them.  Restore reads and clears
%   those attributes.

highlight_apply(M, _) :-
    send(M, instance_of, bitmap),
    !.
highlight_apply(M, C) :-
    save_slot_once(M, colour, highlight_saved_colour),
    send(M, colour, C),
    (   send(M, has_get_method, fill),
        get(M, fill, Fill),
        send(Fill, instance_of, colour)
    ->  save_slot_once(M, fill, highlight_saved_fill),
        get(C, fade, 0.3, FadedC),
        send(M, fill, FadedC)
    ;   true
    ).

highlight_restore(M) :-
    restore_slot(M, colour, highlight_saved_colour),
    restore_slot(M, fill,   highlight_saved_fill).

save_slot_once(M, _, Attr) :-
    get(M, attribute, Attr, _),
    !.
save_slot_once(M, Slot, Attr) :-
    get(M, Slot, V),
    send(M, attribute, Attr, V).

restore_slot(M, Slot, Attr) :-
    get(M, attribute, Attr, V),
    !,
    send(M, Slot, V),
    send(M, delete_attribute, Attr).
restore_slot(_, _, _).

%!  set_tooltip(+Graphical, +Obj) is det.
%
%   If Obj has a `tooltip` attribute (from graphviz), wire it up as
%   the graphical's `->help_message(tag, ...)` — library(help_message)
%   pops it up as a balloon after the mouse rests on the group.
%   Skip empty tooltip strings.  Graphviz passes the escapes of its
%   escString type through, so a line break arrives as `\n`.

set_tooltip(G, Obj) :-
    get_dict(tooltip, Obj, TooltipStr),
    TooltipStr \== "",
    !,
    unescape_string(TooltipStr, Text),
    send(G, help_message, tag, string('%s', Text)).
set_tooltip(_, _).

%!  unescape_string(+EscString, -Text) is det.
%
%   Translate the line breaks of a graphviz escString:  `\n`, `\l`
%   and `\r` end a centred, left- or right-aligned line, which is all
%   the same to a tooltip.  `\\` is a backslash.  Other escapes, such
%   as `\N` for the node name, are left alone.

unescape_string(Esc, Text) :-
    string_codes(Esc, Codes0),
    phrase(unescape(Codes), Codes0),
    string_codes(Text, Codes).

unescape([0'\n|T]) -->
    "\\", [C],
    { memberchk(C, `nlr`) },
    !,
    unescape(T).
unescape([0'\\|T]) -->
    "\\\\",
    !,
    unescape(T).
unescape([C|T]) -->
    [C],
    !,
    unescape(T).
unescape([]) -->
    [].

%!  set_url(+Graphical, +Obj) is det.
%
%   If Obj has a `URL` (or its `href` alias) attribute from graphviz,
%   store it in the group's `url` slot.  Click handlers wired via
%   <-node_clicked or <-edge_clicked can then read it with
%   `get(Group, url, URL)`.

set_url(G, Obj) :-
    (   (   get_dict('URL', Obj, URL)
        ;   get_dict(href, Obj, URL)
        ),
        URL \== ""
    ->  send(G, slot, url, URL)
    ;   true
    ).

%   <-search_text is what ->search matches: the text on the group.

search_text(G, Text:string) :<-
    "The text of the group, for ->search"::
    get(G?graphicals, find_all, message(@arg1, instance_of, text), Ch),
    chain_list(Ch, Texts),
    findall(S, ( member(T, Texts), get(T?string, value, S) ), Strings),
    atomic_list_concat(Strings, ' ', Atom),
    atom_string(Atom, Text).

:- pce_end_class(xdot_group).

                 /*******************************
                 *        CLASS XDOT_NODE       *
                 *******************************/

:- pce_begin_class(xdot_node(name), xdot_group,
                   "Group of xpce graphicals for one graphviz node").

initialise(N, Obj:prolog, Ymax:num) :->
    "Render the node's graphicals; name self after the graphviz id"::
    send_super(N, initialise),
    atom_string(NodeName, Obj.name),
    send(N, name, NodeName),
    render_object(Obj, N, Ymax),
    set_tooltip(N, Obj),
    set_url(N, Obj),
    send(N, recogniser, @xdot_node_recogniser).

popup(N, P:'popup*') :<-
    "Own popup slot if set, else container xdot's <-node_popup"::
    (   get(N, slot, popup, P0), P0 \== @nil
    ->  P = P0
    ;   get(N, device, D),
        send(D, instance_of, xdot),
        get(D, node_popup, P)
    ->  true
    ;   P = @nil
    ).

dispatch_click(N) :->
    "Forward this node to the container xdot's <-node_clicked, if set"::
    (   get(N, device, D),
        send(D, instance_of, xdot),
        get(D, node_clicked, M), M \== @nil
    ->  send(M, forward, N)
    ;   true
    ).

:- pce_global(@xdot_node_recogniser,
              new(handler_group(
                      popup_gesture(@receiver?popup),
                      click_gesture(left, '', single,
                                    message(@receiver, dispatch_click))))).

event(G, Event:event) :->
    "Highlight connected edges on hover"::
    (   send(Event, is_a, area_enter)
    ->  debug(area, 'Enter ~p', [G]),
        send(G, highlight_connections, red)
    ;   send(Event, is_a, area_exit)
    ->  send(G, highlight_connections, @nil)
    ;   send_super(G, event, Event)
    ).

highlight_connections(G, With:colour*) :->
    "Highlight the node and its connections"::
     send(G, highlight, With),
     send(G?edges, for_all,
          message(@arg1, highlight, With)).


edges(N, Edges:chain) :<-
    "Find edges to either side"::
    get(N, name, Name),
    get(N?device?graphicals, find_all,
        and(message(@arg1, instance_of, xdot_edge),
            or(@arg1?tail == Name,
               @arg1?head == Name)),
        Edges).

:- pce_end_class(xdot_node).


                 /*******************************
                 *        CLASS XDOT_EDGE       *
                 *******************************/

:- pce_begin_class(xdot_edge(name), xdot_group,
                   "Group of xpce graphicals for one graphviz edge").

variable(tail, name, get, "Tail node name").
variable(head, name, get, "Head node name").
variable(label_hovered, bool := @off, get,
         "The pointer is on my label").

initialise(E, Edge:prolog, Tail:name, Head:name, Ymax:num) :->
    "Render the edge's graphicals; name self after the edge id or Tail-Head"::
    send_super(E, initialise),
    send(E, slot, tail, Tail),
    send(E, slot, head, Head),
    edge_name(Edge, Tail, Head, EName),
    send(E, name, EName),
    render_object(Edge, E, Ymax),
    set_tooltip(E, Edge),
    set_url(E, Edge),
    send(E, recogniser, @xdot_edge_recogniser).

label_background(E, Colour:colour*) :->
    "Paint my labels on Colour, or nothing if @nil"::
    (   Colour == @nil
    ->  true
    ;   send(E?graphicals, for_all,
             if(message(@arg1, instance_of, text),
                message(E, opaque_label, @arg1, Colour)))
    ).

%   The background is a rounded box just behind the label, a little
%   larger than the text.

opaque_label(E, T:text, Colour:colour) :->
    "Clear a rounded area of Colour behind label T"::
    get(T, area, area(_, _, W, H)),
    BW is W + 6,
    BH is H + 2,
    R is min(6, truncate(BH/2)),
    new(B, box(BW, BH)),
    send(B, radius, R),
    send(B, pen, 0),
    send(B, fill, Colour),
    send(E, display, B),
    send(B, center, T?center),
    send(B, hide, T).

%   While the pointer is on the label of the edge, the edge and the two
%   nodes it connects are highlighted as a node is when the pointer is
%   on it (see xdot_node->event).  Moving from the line to the label
%   does not enter my area, so this also follows the pointer moving
%   inside it.

event(E, Ev:event) :->
    "Highlight me and my nodes while the pointer is on my label"::
    (   send(Ev, is_a, area_exit)
    ->  send(E, hover_label, @off)
    ;   (   send(Ev, is_a, area_enter)
        ;   send(Ev, is_a, loc_move)
        )
    ->  (   on_label(E, Ev)
        ->  send(E, hover_label, @on)
        ;   send(E, hover_label, @off)
        )
    ;   true
    ),
    send_super(E, event, Ev).

hover_label(E, On:bool) :->
    "Highlight me and my nodes if On, else restore"::
    (   get(E, label_hovered, On)
    ->  true
    ;   send(E, slot, label_hovered, On),
        (   On == @on
        ->  Colour = red
        ;   Colour = @nil
        ),
        send(E, highlight, Colour),
        forall(( member(End, [tail, head]),
                 get(E, End, Name),
                 get(E, device, D),
                 get(D, member, Name, Node)
               ),
               send(Node, highlight, Colour))
    ).

%   on_label(+Edge, +Event) is semidet.
%
%   True if Event is on a label of Edge, with a margin of 3 pixels.

on_label(E, Ev) :-
    get(Ev, position, E, point(X, Y)),
    label_graphical(E, L),
    get(L, area, area(LX, LY, LW, LH)),
    M = 3,
    X >= LX-M, X =< LX+LW+M,
    Y >= LY-M, Y =< LY+LH+M,
    !.

label_graphical(E, L) :-
    get(E?graphicals, find_all, message(@arg1, instance_of, text), Ch),
    chain_list(Ch, Texts),
    member(L, Texts).
label_graphical(E, L) :-
    send(E, has_get_method, label),
    get(E, label, L),
    L \== @nil,
    \+ send(L, instance_of, text).

popup(E, P:'popup*') :<-
    "Own popup slot if set, else container xdot's <-edge_popup"::
    (   get(E, slot, popup, P0), P0 \== @nil
    ->  P = P0
    ;   get(E, device, D),
        send(D, instance_of, xdot),
        get(D, edge_popup, P)
    ->  true
    ;   P = @nil
    ).

dispatch_click(E) :->
    "Forward this edge to the container xdot's <-edge_clicked, if set"::
    (   get(E, device, D),
        send(D, instance_of, xdot),
        get(D, edge_clicked, M), M \== @nil
    ->  send(M, forward, E)
    ;   true
    ).

:- pce_global(@xdot_edge_recogniser,
              new(handler_group(
                      popup_gesture(@receiver?popup),
                      click_gesture(left, '', single,
                                    message(@receiver, dispatch_click))))).

edge_name(Edge, _, _, Name) :-
    get_dict(id, Edge, IdStr),
    !,
    atom_string(Name, IdStr).
edge_name(_, Tail, Head, Name) :-
    atomic_list_concat([Tail, Head], -, Name).

:- pce_end_class(xdot_edge).


                 /*******************************
                 *      GRAPHICALS AS NODES     *
                 *******************************/

/* A graph whose nodes are XPCE graphicals that the application makes,
laid out by graphviz.  Graphviz only gets the size of the nodes and the
edge labels: see library(graphviz_layout).  The nodes and edges are
subclasses of xdot_node and xdot_edge, so they have the same popups,
click handlers and highlighting.

    new(F, graphviz_figure),
    send(F, display, new(A, graphviz_node(a))),
    send(A, display, text(hello)),
    ...
    send(F, display, graphviz_edge(a, b, text('2x'))),
    send(F, lay_out, [rankdir='LR']).

If ->movable_nodes is @on, the user can move the nodes by dragging
them.  Graphviz then routes the edges again, keeping the nodes where
they are (->reroute).
*/

:- pce_begin_class(graphviz_figure, xdot,
                   "Graph of XPCE graphicals laid out by graphviz").

variable(movable_nodes, bool := @off, both,
         "The user can move the nodes by dragging them").
variable(node_moved, code*, both,
         "Message called with the node after the user moved it").
variable(graph_attributes, prolog, get,
         "Graph attributes of the last ->lay_out").
variable(stable_layout, bool := @off, both,
         "Lay out such that the graph changes little when it changes \c
          a little").
variable(previous_layout, prolog, both,
         "Where the nodes were before ->clear, for xdot_window \c
          ->transition").

lay_out(F, GraphAttrs:prolog) :->
    "Place my graphviz_node and route my graphviz_edge members"::
    send(F, slot, graph_attributes, GraphAttrs),
    send(F, transform, @nil),
    get(F, engine, Engine),
    lay_out(F, GraphAttrs, Engine, false).

reroute(F) :->
    "Route the edges again, keeping the nodes where they are"::
    get(F, graph_attributes, GraphAttrs),
    reroute(F, GraphAttrs).

%   reroute(+Figure, +GraphAttrs)
%
%   Route the edges with the nodes where they are.  Without `splines`,
%   nop2 draws straight lines, through the nodes in their way.

reroute(F, GraphAttrs0) :-
    routing_attrs(GraphAttrs0, GraphAttrs),
    lay_out(F, GraphAttrs, nop2, true).

straight_edges(F, Node:graphviz_node) :->
    "Draw the edges of Node as straight lines while it is moved"::
    get(Node, edges, Edges),
    send(Edges, for_all, message(F, straight_edge, @arg1)).

straight_edge(F, E:graphviz_edge) :->
    "Draw E as a straight line between the centres of its nodes"::
    get(E, tail, TailName),
    get(E, head, HeadName),
    get(F, member, TailName, Tail),
    get(F, member, HeadName, Head),
    get(Tail?area, center, point(X0, Y0)),
    get(Head?area, center, point(X1, Y1)),
    XM is (X0+X1)/2, YM is (Y0+Y1)/2,
    C1X is X0+(X1-X0)/3, C1Y is Y0+(Y1-Y0)/3,
    C2X is X0+2*(X1-X0)/3, C2Y is Y0+2*(Y1-Y0)/3,
    send(E, route, route([point(X0,Y0), point(C1X,C1Y), point(C2X,C2Y),
                          point(X1,Y1)],
                         none, none, point(XM,YM))).

%   lay_out(+Figure, +GraphAttrs, +Engine, +Fixed)
%
%   Lay out the graph using Engine.  If Fixed is `true`, the nodes keep
%   their places and only the edges are routed.

lay_out(F, GraphAttrs, Engine, false) :-
    get(F, graphicals, Chain),
    chain_list(Chain, Grs),
    (   get(F, stable_layout, @on)
    ->  true
    ;   member(C, Grs),
        send(C, instance_of, graphviz_cluster),
        get(C, separate, @on)
    ->  true
    ),
    !,
    include(is_part, Grs, Parts0),
    stable_order(Parts0, Parts),
    include(instance_of(graphviz_edge), Grs, Edges),
    catch(separate_places(@nil, GraphAttrs, Engine, Parts, Edges,
                          _Size, Places, Routes),
          E, true),
    (   var(E)
    ->  send(F, slot, problem, @nil),
        forall(member(node(Node, point(X, Y)), Places),
               send(Node, center, point(X, Y))),
        frame_clusters(Grs),
        edge_label_background(F, _{}, LabelBG),
        forall(member(Edge-Route, Routes),
               route_edge(LabelBG, Edge, edge(_, _, Route))),
        exclude(routed(Routes), Edges, Crossing),
        route_crossing(GraphAttrs, Parts, LabelBG, Crossing)
    ;   send(F, clear, destroy),
        show_problem(F, Engine, E)
    ).
lay_out(F, GraphAttrs, Engine, Fixed) :-
    get(F, graphicals, Chain),
    chain_list(Chain, Grs),
    include(instance_of(graphviz_cluster), Grs, Clusters),
    include(instance_of(graphviz_edge), Grs, Edges),
    include(is_part, Grs, Parts0),
    stable_order(Parts0, Parts),
    layout_items(@nil, Fixed, Parts, GItems),
    maplist(layout_edge, Edges, GEdges),
    (   Fixed == true
    ->  routing_backend(Backend)
    ;   Backend = auto
    ),
    catch(graphviz_layout(graph(GraphAttrs, GItems, GEdges), Layout,
                          [engine(Engine), backend(Backend)]),
          E, true),
    (   var(E)
    ->  send(F, slot, problem, @nil),
        Layout = layout(_, Places, Routes),
        forall(member(node(Node, Center), Places),
               send(Node, center, Center)),
        findall(C, member(cluster(C, _, _), Places), Outer2Inner),
        forall(member(cluster(C, Area, LabelAt), Places),
               send(C, frame, Area, LabelAt)),
        reverse(Outer2Inner, Inner2Outer),
        forall(member(C, Inner2Outer),  % outer clusters at the back
               send(C, hide)),
        (   Fixed == true               % graphviz does not frame them
        ->  forall(member(C, Clusters), send(C, frame_members))
        ;   true
        ),
        edge_label_background(F, _{}, LabelBG),
        maplist(route_edge(LabelBG), Edges, Routes)
    ;   Fixed == true                   % keep the graph as it is
    ->  print_message(warning, E)
    ;   send(F, clear, destroy),
        show_problem(F, Engine, E)
    ).

instance_of(Class, Obj) :-
    send(Obj, instance_of, Class).

%   stable_order(+Parts0, -Parts)
%
%   Order the nodes and clusters by their <-layout_key.  dot finds its
%   first order of the nodes in a rank in the order they are given, so
%   the same graph is laid out the same, whatever the order of the
%   graphicals in the figure.

stable_order(Parts0, Parts) :-
    map_list_to_pairs(part_key, Parts0, Keyed),
    keysort(Keyed, Sorted),
    pairs_values(Sorted, Parts).

part_key(Part, Key) :-
    get(Part, layout_key, Key).

is_part(Gr) :-
    (   send(Gr, instance_of, graphviz_node)
    ->  true
    ;   send(Gr, instance_of, graphviz_cluster)
    ).

%   routing_attrs(+GraphAttrs0, -GraphAttrs)
%
%   Attributes to route the edges with the nodes where they are.
%   Without `splines`, nop2 draws straight lines, through the nodes in
%   their way.  It does so as well if two nodes are closer than `esep`,
%   which dot does when it packs nodes in a rank.

routing_attrs(GraphAttrs0, GraphAttrs) :-
    (   is_list(GraphAttrs0)
    ->  GraphAttrs1 = GraphAttrs0
    ;   GraphAttrs1 = []
    ),
    add_default(splines=true, GraphAttrs1, GraphAttrs2),
    add_default(esep='+1', GraphAttrs2, GraphAttrs).

add_default(Name=Value, Attrs0, Attrs) :-
    (   memberchk(Name=_, Attrs0)
    ->  Attrs = Attrs0
    ;   Attrs = [Name=Value|Attrs0]
    ).

%   routing_backend(-Backend)
%
%   Routing the edges around nodes that stay where they are sometimes
%   trips an assertion in graphviz, which ends the process.  We prefer
%   that process to be neato rather than Prolog.

routing_backend(Backend) :-
    (   absolute_file_name(path(neato), _,
                           [access(execute), file_errors(fail)])
    ->  Backend = process
    ;   Backend = auto
    ).

routed(Routes, Edge) :-
    memberchk(Edge-_, Routes).

%   frame_clusters(+Graphicals)
%
%   Frame the clusters around their members and put the outer ones
%   behind the inner ones.

frame_clusters(Grs) :-
    include(instance_of(graphviz_cluster), Grs, Clusters),
    forall(( member(C, Clusters), get(C, cluster, @nil) ),
           send(C, frame_members)),
    map_list_to_pairs(cluster_depth, Clusters, Keyed),
    keysort(Keyed, Sorted),
    reverse(Sorted, InnerFirst),
    forall(member(_-C, InnerFirst), send(C, hide)).

cluster_depth(C, Depth) :-
    get(C, cluster, Outer),
    (   Outer == @nil
    ->  Depth = 0
    ;   cluster_depth(Outer, D0),
        Depth is D0+1
    ).

%   route_crossing(+GraphAttrs, +Parts, +LabelBG, +Edges)
%
%   Route Edges, which go into or out of a cluster that was laid out
%   apart, with all nodes where they are.  The other edges keep the
%   routes of the layout of their level.

route_crossing(_, _, _, []) :- !.
route_crossing(GraphAttrs0, Parts, LabelBG, Edges) :-
    routing_attrs(GraphAttrs0, GraphAttrs),
    layout_items(@nil, true, Parts, GItems),
    maplist(layout_edge, Edges, GEdges),
    routing_backend(Backend),
    catch(graphviz_layout(graph(GraphAttrs, GItems, GEdges),
                          layout(_, _, Routes),
                          [engine(nop2), backend(Backend)]),
          E, true),
    (   var(E)
    ->  maplist(route_edge(LabelBG), Edges, Routes)
    ;   print_message(warning, E),
        forall(member(Edge, Edges),
               ( get(Edge, device, F), send(F, straight_edge, Edge) ))
    ).

%   separate_places(+Container, +GraphAttrs, +Engine, +Parts, +Edges,
%                   -Size, -Places, -Routes)
%
%   Lay out the members of Container (@nil: the graph) apart from the
%   rest.  A member cluster that is `separate` is laid out first, after
%   which it is a box in this layout.  Expanding a node of a graph into
%   such a cluster then only makes the node bigger: the graph around it
%   keeps its shape, where a layout of the whole graph is often quite
%   different.  Places is a list node(Node, point(X,Y)) of the nodes in
%   Container with their centre, relative to the top left of this
%   layout, which is Size.  Routes is a list Edge-Route of the edges
%   that join two nodes of the same layout, routed by it.  The edges
%   into or out of a cluster laid out apart are routed later, with all
%   nodes in place.

separate_places(Container, GraphAttrs, Engine, Parts, Edges, Size,
                Places, Routes) :-
    separate_items(Container, Parts, GraphAttrs, Engine, Items, Subs),
    findall(Key-edge(T, H, Attrs),
            ( member(E, Edges),
              edge_ends(E, Tail, Head),
              level_rep(Container, Tail, T),
              level_rep(Container, Head, H),
              (   T == Tail, H == Head
              ->  Key = E                   % routed here
              ;   T \== H,
                  Key = (-)                 % routed later
              ),
              layout_edge(E, edge(_, _, Attrs))
            ), KeyedEdges0),
    one_edge_per_pair(KeyedEdges0, KeyedEdges),
    pairs_keys_values(KeyedEdges, Keys, GEdges),
    graphviz_layout(graph(GraphAttrs, Items, GEdges), Layout,
                    [engine(Engine)]),
    Layout = layout(Size, LPlaces, LRoutes),
    findall(P,
            ( member(node(Gr, point(X, Y)), LPlaces),
              (   memberchk(sub(Gr, W, H, LH, Inner, _), Subs)
              ->  sub_offset(X, Y, W, H, LH, OX, OY),
                  member(node(N, point(IX, IY)), Inner),
                  PX is OX+IX, PY is OY+IY,
                  P = node(N, point(PX, PY))
              ;   P = node(Gr, point(X, Y))
              )
            ), Places),
    findall(E-Route,
            ( nth1(I, Keys, E),
              E \== (-),
              nth1(I, LRoutes, edge(_, _, Route))
            ), MyRoutes),
    findall(E-Route,
            ( member(node(Gr, point(X, Y)), LPlaces),
              memberchk(sub(Gr, W, H, LH, _, InnerRoutes), Subs),
              sub_offset(X, Y, W, H, LH, OX, OY),
              member(E-Route0, InnerRoutes),
              translate_route(OX, OY, Route0, Route)
            ), SubRoutes),
    append(MyRoutes, SubRoutes, Routes).

%   sub_offset(+X, +Y, +W, +H, +LabelHeight, -OX, -OY)
%
%   Where the layout of a cluster laid out apart starts, if its box of
%   W x H is centred at X,Y.

sub_offset(X, Y, W, H, LH, OX, OY) :-
    OX is X - W/2 + 8,
    OY is Y - H/2 + 8 + LH.

translate_route(DX, DY, route(Ps0, S0, E0, L0), route(Ps, S, E, L)) :-
    maplist(translate_point(DX, DY), Ps0, Ps),
    maplist(translate_point(DX, DY), [S0, E0, L0], [S, E, L]).

translate_point(_, _, none, none) :- !.
translate_point(DX, DY, point(X0, Y0), point(X, Y)) :-
    X is X0+DX,
    Y is Y0+DY.

%   one_edge_per_pair(+KeyedEdges0, -KeyedEdges)
%
%   The edges from the members of a separate cluster to the same node
%   are one edge here, as they were when the cluster was a node.  More
%   edges would weigh more and change the layout.  An edge that is left
%   out here is routed later, as the edges into a separate cluster.

one_edge_per_pair(Edges0, Edges) :-
    one_per_pair(Edges0, [], Edges).

one_per_pair([], _, []).
one_per_pair([K-E|T], Seen, Edges) :-
    E = edge(From, To, _),
    (   memberchk(From-To, Seen)
    ->  one_per_pair(T, Seen, Edges)
    ;   Edges = [K-E|Edges1],
        one_per_pair(T, [From-To|Seen], Edges1)
    ).

%   separate_items(+Container, +Parts, +GraphAttrs, +Engine, -Items, -Subs)
%
%   Items are the layout items for the members of Container.  Subs is a
%   list sub(Cluster, Width, Height, LabelHeight, Places, Routes) of the
%   members
%   that are laid out apart and are a box of Width x Height here.

separate_items(Container, Parts, GraphAttrs, Engine, Items, Subs) :-
    include(in_cluster(Container), Parts, Mine),
    foldl(separate_item(Parts, GraphAttrs, Engine), Mine, Items, [], Subs).

separate_item(Parts, GraphAttrs, Engine, C, Item, Subs0, Subs) :-
    send(C, instance_of, graphviz_cluster),
    !,
    (   get(C, separate, @on)
    ->  get(C?device, graphicals, Chain),
        chain_list(Chain, Grs),
        include(instance_of(graphviz_edge), Grs, Edges),
        separate_places(C, GraphAttrs, Engine, Parts, Edges,
                        size(IW, IH), Inner, InnerRoutes),
        (   get(C, label, Label),
            Label \== @nil
        ->  get(Label, height, LH0),
            get(Label, width, LW),
            LH is LH0+4
        ;   LH = 0, LW = 0
        ),
        W is max(IW, LW) + 16,
        H is IH + 16 + LH,
        Item = node(C, size(W, H), []),
        Subs = [sub(C, W, H, LH, Inner, InnerRoutes)|Subs0]
    ;   get(C, graphviz_attributes, Attrs0),
        (   get(C, label, Label),
            Label \== @nil
        ->  get(Label, size, size(LW, LH)),
            Attrs = [label=size(LW,LH)|Attrs0]
        ;   Attrs = Attrs0
        ),
        separate_items(C, Parts, GraphAttrs, Engine, SubItems, SubSubs),
        append(SubSubs, Subs0, Subs),
        Item = cluster(C, Attrs, SubItems)
    ).
separate_item(_, _, _, N, node(N, size(W,H), Attrs), Subs, Subs) :-
    get(N, size, size(W,H)),
    get(N, graphviz_attributes, Attrs).

edge_ends(E, Tail, Head) :-
    get(E, device, Fig),
    get(E, tail, TailName),
    get(E, head, HeadName),
    get(Fig, member, TailName, Tail),
    get(Fig, member, HeadName, Head).

%   level_rep(+Container, +Node, -Rep)
%
%   Rep is the member of Container that holds Node: Node itself or the
%   outermost separate cluster below Container that holds it.  Fails if
%   Node is not in Container.

level_rep(Container, Node, Rep) :-
    get(Node, cluster, C),
    (   C == Container
    ->  Rep = Node
    ;   C == @nil
    ->  fail
    ;   level_rep(Container, C, Rep0),
        (   Rep0 == C
        ->  (   get(C, separate, @on)
            ->  Rep = C
            ;   Rep = Node
            )
        ;   Rep = Rep0
        )
    ).

%   layout_items(+Cluster, +Parts, -Items)
%
%   Items are the nodes and clusters of graphviz_layout/3 for the parts
%   in Cluster (@nil: at the top).  The objects themselves are the
%   identifiers of the nodes and clusters.

layout_items(Cluster, Fixed, Parts, Items) :-
    include(in_cluster(Cluster), Parts, Mine),
    maplist(layout_item(Fixed, Parts), Mine, Items).

in_cluster(Cluster, Part) :-
    get(Part, cluster, Cluster).

layout_item(Fixed, Parts, C, cluster(C, Attrs, Items)) :-
    send(C, instance_of, graphviz_cluster),
    !,
    get(C, graphviz_attributes, Attrs0),
    (   get(C, label, Label),
        Label \== @nil
    ->  get(Label, size, size(LW, LH)),
        Attrs = [label=size(LW,LH)|Attrs0]
    ;   Attrs = Attrs0
    ),
    layout_items(C, Fixed, Parts, Items).
layout_item(Fixed, _, N, node(N, size(W,H), Attrs)) :-
    get(N, size, size(W,H)),
    get(N, graphviz_attributes, Attrs0),
    (   Fixed == true
    ->  get(N?area, center, point(X, Y)),
        Attrs = [pos=point(X,Y)|Attrs0]
    ;   Attrs = Attrs0
    ).

layout_edge(E, edge(Tail, Head, Attrs)) :-
    get(E, device, Fig),
    get(E, tail, TailName),
    get(E, head, HeadName),
    get(Fig, member, TailName, Tail),
    get(Fig, member, HeadName, Head),
    get(E, graphviz_attributes, Attrs0),
    (   get(E, label, Label),
        Label \== @nil
    ->  get(Label, size, size(LW, LH)),
        LW2 is LW+4,                    % room for the label background
        Attrs = [label=size(LW2,LH)|Attrs0]
    ;   Attrs = Attrs0
    ).

route_edge(LabelBG, E, edge(_, _, Route)) :-
    send(E, route, Route),
    send(E, label_background, LabelBG).

%   Clearing the graph to show a new one remembers where its nodes are
%   on the screen, so xdot_window ->transition can move them from there
%   to where the new layout puts them.

clear(F, How:[{destroy,free,erase}]) :->
    "Remember where the nodes are and remove all graphicals"::
    ignore(send(F, remember_layout)),
    send_super(F, clear, How).

remember_layout(F) :->
    "Remember the nodes and where they are on the screen"::
    get(F, window, W),
    (   send(W, has_send_method, finish_transition)
    ->  send(W, finish_transition)
    ;   true
    ),
    figure_nodes(F, Nodes),
    findall(Key-point(VX, VY),
            ( member(Key-Node, Nodes),
              get(Node, center, point(X, Y)),
              figure_to_view(F, X, Y, VX, VY)
            ), Places),
    Places \== [],
    figure_things(F, Things0),
    maplist(thing_place(F), Things0, Things),
    (   send(W, has_send_method, is_fitted),
        send(W, is_fitted)
    ->  Fitted = true
    ;   Fitted = false
    ),
    figure_scale(F, Scale),
    (   clicked_key(F, Clicked)
    ->  true
    ;   Clicked = (-)
    ),
    send(F, previous_layout,
         layout(Places, Things, Fitted, Scale, Clicked)).

%   clicked_key(+Figure, -Key)
%
%   The graph changes because the user clicked a node or cluster of
%   Figure, whose key is Key.

clicked_key(F, Key) :-
    send(@event, instance_of, event),
    get(@event, receiver, Gr),
    (   send(Gr, instance_of, graphviz_node)
    ;   send(Gr, instance_of, graphviz_cluster)
    ),
    get(Gr, device, F),
    get(Gr, layout_key, Key).

:- pce_end_class(graphviz_figure).

%!  figure_nodes(+Figure, -Nodes) is det.
%
%   Nodes is a list Key-Node of the graphviz_node members of Figure
%   whose key is unique.

figure_nodes(F, Nodes) :-
    get(F, graphicals, Chain),
    chain_list(Chain, Grs),
    findall(Key-Node,
            ( member(Node, Grs),
              send(Node, instance_of, graphviz_node),
              get(Node, layout_key, Key)
            ), Pairs0),
    msort(Pairs0, Pairs),
    clumped_keys(Pairs, Nodes).

clumped_keys([], []).
clumped_keys([K-V|T0], Unique) :-
    (   T0 = [K-_|_]
    ->  exclude(key_is(K), T0, T),
        clumped_keys(T, Unique)
    ;   Unique = [K-V|Unique1],
        clumped_keys(T0, Unique1)
    ).

key_is(K, K-_).

%!  figure_things(+Figure, -Things) is det.
%
%   Things is a list Key-Graphical of what Figure shows: its nodes and
%   its clusters, where a cluster replaces the node with the same key.

figure_things(F, Things) :-
    figure_nodes(F, Nodes),
    get(F, graphicals, Chain),
    chain_list(Chain, Grs),
    findall(Key-C,
            ( member(C, Grs),
              send(C, instance_of, graphviz_cluster),
              get(C, layout_key, Key)
            ), Clusters0),
    msort(Clusters0, Clusters1),
    clumped_keys(Clusters1, Clusters),
    findall(K-N, ( member(K-N, Nodes), \+ memberchk(K-_, Clusters) ),
            NodeThings),
    append(Clusters, NodeThings, Things).

thing_place(F, Key-Gr, Key-point(VX, VY)) :-
    get(Gr?area, center, point(X, Y)),
    figure_to_view(F, X, Y, VX, VY).

%!  figure_to_view(+Figure, +X, +Y, -VX, -VY) is det.
%!  view_to_figure(+Figure, +VX, +VY, -X, -Y) is det.
%
%   Translate between the coordinates of the graphicals in Figure and
%   those of the window it is in: the offset of Figure after its
%   <-transform.

figure_to_view(F, X, Y, VX, VY) :-
    get(F, offset, point(OX, OY)),
    transform_terms(F, A, B, C, D, TX, TY),
    VX is OX + A*X + C*Y + TX,
    VY is OY + B*X + D*Y + TY.

view_to_figure(F, VX, VY, X, Y) :-
    get(F, offset, point(OX, OY)),
    transform_terms(F, A, B, C, D, TX, TY),
    PX is VX - OX - TX,
    PY is VY - OY - TY,
    Det is A*D - B*C,
    X is ( D*PX - C*PY)/Det,
    Y is (-B*PX + A*PY)/Det.

transform_terms(F, A, B, C, D, TX, TY) :-
    get(F, transform, T),
    (   T == @nil
    ->  A = 1, B = 0, C = 0, D = 1, TX = 0, TY = 0
    ;   get(T, xx, A), get(T, xy, B),
        get(T, yx, C), get(T, yy, D),
        get(T, tx, TX), get(T, ty, TY)
    ).

figure_scale(F, Scale) :-
    transform_terms(F, A, B, C, D, _, _),
    Scale is sqrt(abs(A*D - B*C)).


:- pce_begin_class(graphviz_node(name), xdot_node,
                   "Node of a graphviz_figure: the graphicals in it").

variable(graphviz_attributes, prolog, both,
         "Extra graphviz node attributes, e.g., [shape=ellipse]").
variable(cluster, graphviz_cluster*, both, "Cluster I am in").
variable(layout_key, any*, send,
         "What I show, to find me again in a new layout").

initialise(N, Name:name, Attrs:graphviz_attributes=[prolog]) :->
    "Create an empty node; display graphicals in it"::
    send_class(N, figure, initialise),
    send(N, name, Name),
    default(Attrs, [], TheAttrs),
    send(N, graphviz_attributes, TheAttrs),
    send(N, recogniser, @xdot_node_recogniser).

%   An outline around Content with the margins graphviz gives a node:
%   8 points to the sides and 4 above and below.  An ellipse is larger
%   such that it holds the box of Content, and it tells graphviz its
%   shape, so edges end at the ellipse.  The tab and folder shapes have
%   a tab of 5 points on top, as those of graphviz.

outline(N, Shape:{box,ellipse,tab,folder}, Content:graphical,
        MinSize:[size]) :->
    "Display Content in an outline of Shape, named outline"::
    get(Content, size, size(CW, CH)),
    W0 is CW+16,
    H0 is CH+8,
    (   MinSize = size(MW, MH)
    ->  true
    ;   MW = 0, MH = 0
    ),
    outline_graphical(Shape, W0, H0, MW, MH, Gr, CX, CY),
    send(Gr, name, outline),
    send(N, display, Gr),
    send(N, display, Content),
    send(Content, center, point(CX, CY)),
    (   Shape == ellipse
    ->  get(N, graphviz_attributes, Attrs),
        send(N, graphviz_attributes, [shape=ellipse|Attrs])
    ;   true
    ).

outline_graphical(box, W0, H0, MW, MH, Gr, CX, CY) :-
    W is max(W0, MW), H is max(H0, MH),
    new(Gr, box(W, H)),
    CX is W/2, CY is H/2.
outline_graphical(ellipse, W0, H0, MW, MH, Gr, CX, CY) :-
    W is max(round(W0*1.3), MW),
    H is max(round(H0*1.3), MH),
    new(Gr, ellipse(W, H)),
    CX is W/2, CY is H/2.
outline_graphical(tab, W0, H0, MW, MH, Gr, CX, CY) :-
    T = 5,
    W is max(W0, MW), H1 is max(H0, MH-T), H is H1+T,
    outline_polygon([0-0, 16-0, 16-T, W-T, W-H, 0-H], Gr),
    CX is W/2, CY is T+H1/2.
outline_graphical(folder, W0, H0, MW, MH, Gr, CX, CY) :-
    T = 5,
    W is max(W0, MW), H1 is max(H0, MH-T), H is H1+T,
    X1 is W-22, X2 is W-18, X3 is W-8, X4 is W-4,
    outline_polygon([0-T, X1-T, X2-0, X3-0, X4-T, W-T, W-H, 0-H], Gr),
    CX is W/2, CY is T+H1/2.

outline_polygon(Points, Path) :-
    new(Path, path),
    send(Path, closed, @on),
    forall(member(X-Y, Points),
           send(Path, append, point(X, Y))).

outline(N, Gr:graphical) :<-
    "The outline made by ->outline"::
    get(N, member, outline, Gr).

%   In a figure with ->movable_nodes, dragging a node moves it.  A
%   click without dragging remains a click.

event(N, Ev:event) :->
    "Move me if my figure allows for it"::
    (   get(N, device, F),
        send(F, instance_of, graphviz_figure),
        get(F, movable_nodes, @on),
        send(@graphviz_node_move_recogniser, event, Ev)
    ->  true
    ;   send_super(N, event, Ev)
    ).

%   The node that shows the same thing in a new layout of the graph has
%   the same key.  The name of a node is no good: it is typically its
%   number in the graph.  Without an explicit key, it is the first line
%   of the label, which names what the node shows.

layout_key(N, Key:any) :<-
    "Identity of the node across layouts"::
    (   get(N, slot, layout_key, Key0),
        Key0 \== @nil
    ->  Key = Key0
    ;   get(N?graphicals, find, message(@arg1, instance_of, text), T)
    ->  get(T, string, Str),
        get(Str, value, Text),
        split_string(Text, "\n", "", [First|_]),
        atom_string(Key, First)
    ;   get(N, name, Key)
    ).

:- pce_end_class(graphviz_node).

:- pce_global(@graphviz_node_move_recogniser,
              new(graphviz_move_gesture)).


%   Dragging a graphviz_node.  The node only moves if the pointer moves
%   further than `drag_distance`; otherwise releasing the button is a
%   click.  While dragging, the edges of the node are straight lines.
%   After the node was moved, graphviz routes the edges again.

:- pce_begin_class(graphviz_move_gesture, gesture,
                   "Move a graphviz_node or click it").

variable(origin, point*,      get, "Centre of the node when pressed").
variable(start,  point*,      get, "Pointer when pressed").
variable(moved,  bool := @off, get, "The node was moved").

class_variable(drag_distance, int, 4,
               "Pixels to move before the node moves").

initialise(G) :->
    send_super(G, initialise, left, ''),
    send(G, slot, moved, @off).

initiate(G, Ev:event) :->
    "Remember where the node and the pointer are"::
    get(Ev, receiver, N),
    get(Ev, position, N?device, P),
    send(G, slot, start, P),
    get(N?area, center, C),
    send(G, slot, origin, C),
    send(G, slot, moved, @off).

drag(G, Ev:event) :->
    "Move the node once the pointer moved far enough"::
    get(Ev, receiver, N),
    get(N, device, F),
    get(Ev, position, F, point(X, Y)),
    get(G, start, point(SX, SY)),
    DX is X-SX,
    DY is Y-SY,
    (   get(G, moved, @off),
        get(G, class_variable_value, drag_distance, Min),
        abs(DX) =< Min,
        abs(DY) =< Min
    ->  true
    ;   send(G, slot, moved, @on),
        get(G, origin, point(OX, OY)),
        send(N, center, point(OX+DX, OY+DY)),
        send(F, straight_edges, N)
    ).

terminate(G, Ev:event) :->
    "Route the edges after a move, else click"::
    get(Ev, receiver, N),
    get(N, device, F),
    (   get(G, moved, @on)
    ->  send(G, slot, moved, @off),
        send(F, reroute),
        (   get(F, node_moved, Msg),
            Msg \== @nil
        ->  send(Msg, forward, N)
        ;   true
        )
    ;   send(N, dispatch_click)
    ).

:- pce_end_class(graphviz_move_gesture).


%   A cluster is drawn by graphviz_figure ->lay_out as a frame with its
%   label.  It is an xdot_node, as a cluster rendered from xdot, so it
%   has the same popup and click handler.

:- pce_begin_class(graphviz_cluster(name), xdot_node,
                   "Cluster of a graphviz_figure: a frame around nodes").

variable(label,               graphical*,     get,  "Label of the cluster").
variable(graphviz_attributes, prolog,         both,
         "Extra graphviz cluster attributes, e.g., [margin=8]").
variable(cluster,             graphviz_cluster*, both,
         "Cluster I am in").
variable(frame_colour,        [colour],       both, "Colour of the frame").
variable(frame_width,         num := 1,       both, "Width of the frame").
variable(frame_radius,        int := 0,       both,
         "Radius of the corners of the frame").
variable(separate,            bool := @off,   both,
         "Lay out my members apart, then me as a box").

initialise(C, Name:name, Label:label=[graphical]*,
           Attrs:graphviz_attributes=[prolog]) :->
    "Create a cluster; nodes and clusters join by their ->cluster"::
    send_class(C, figure, initialise),
    send(C, name, Name),
    default(Label, @nil, TheLabel),
    send(C, slot, label, TheLabel),
    default(Attrs, [], TheAttrs),
    send(C, graphviz_attributes, TheAttrs),
    send(C, recogniser, @xdot_node_recogniser).

frame(C, Area:area, LabelAt:prolog) :->
    "Draw the frame on Area and the label centred at LabelAt"::
    get(C, label, Label),
    get(C?graphicals, copy, Old),
    send(Old, for_all, if(@arg1 \== Label, message(@arg1, destroy))),
    free(Old),
    get(Area, size, size(W, H)),
    new(B, box(W, H)),
    get(C, frame_radius, R),
    send(B, radius, R),
    send(B, name, frame),
    get(C, frame_width, FW),
    send(B, pen, FW),
    get(C, frame_colour, FC),
    (   FC == @default
    ->  true
    ;   send(B, colour, FC)
    ),
    send(C, display, B, Area?position),
    (   Label \== @nil,
        LabelAt = point(LX, LY)
    ->  send(C, display, Label),
        send(Label, center, point(LX, LY))
    ;   true
    ).

%   After the nodes moved, graphviz does not tell where the clusters
%   are.  A cluster is then framed around its members, with the margin
%   graphviz uses and room for the label above them.

frame_members(C) :->
    "Frame the nodes and clusters in me"::
    get(C, device, F),
    get(F?graphicals, find_all,
        and(or(message(@arg1, instance_of, graphviz_node),
               message(@arg1, instance_of, graphviz_cluster)),
            @arg1?cluster == C),
        Chain),
    chain_list(Chain, Members),
    forall(( member(M, Members),
             send(M, instance_of, graphviz_cluster)
           ),
           send(M, frame_members)),
    (   Members \== []
    ->  foldl(union_area, Members, none, bb(X0, Y0, X1, Y1)),
        Margin = 8,
        get(C, label, Label),
        (   Label == @nil
        ->  LH = 0
        ;   get(Label, height, LH0),
            LH is LH0+4
        ),
        X is X0-Margin,
        Y is Y0-Margin-LH,
        W is X1-X0+2*Margin,
        H is Y1-Y0+2*Margin+LH,
        LX is X+W/2,
        LY is Y+Margin/2+LH/2,
        send(C, frame, area(X, Y, W, H), point(LX, LY))
    ;   true
    ).

union_area(Gr, BB0, BB) :-
    get(Gr, area, area(X, Y, W, H)),
    X1 is X+W,
    Y1 is Y+H,
    (   BB0 = bb(AX0, AY0, AX1, AY1)
    ->  BX0 is min(AX0, X), BY0 is min(AY0, Y),
        BX1 is max(AX1, X1), BY1 is max(AY1, Y1),
        BB = bb(BX0, BY0, BX1, BY1)
    ;   BB = bb(X, Y, X1, Y1)
    ).

%   As a cluster drawn from xdot, I can be clicked on my label and on
%   my frame, not inside it: there are the nodes and the edges.

in_event_area(C, X:int, Y:int) :->
    "Succeed if X,Y is on my label or frame"::
    get(C, position, point(CX, CY)),
    LX is X - CX,
    LY is Y - CY,
    (   get(C, label, Label),
        Label \== @nil,
        send(Label, in_event_area, LX, LY)
    ->  true
    ;   get(C, member, frame, B),
        get(B, area, area(BX, BY, BW, BH)),
        Margin = 4,
        LX >= BX-Margin, LX =< BX+BW+Margin,
        LY >= BY-Margin, LY =< BY+BH+Margin,
        (   LX =< BX+Margin ; LX >= BX+BW-Margin
        ;   LY =< BY+Margin ; LY >= BY+BH-Margin
        )
    ).

%   A cluster stands for what the first line of its label names, as a
%   node does.  When a node is expanded into a cluster with the same
%   label, as a group in the summary of the call graph, the cluster is
%   where the node was.

layout_key(C, Key:any) :<-
    "Identity of the cluster across layouts"::
    (   get(C, label, T),
        send(T, instance_of, text)
    ->  get(T?string, value, Text),
        split_string(Text, "\n", "", [First|_]),
        atom_string(Key, First)
    ;   get(C, name, Key)
    ).

:- pce_end_class(graphviz_cluster).


:- pce_begin_class(graphviz_edge(name), xdot_edge,
                   "Edge of a graphviz_figure, routed by graphviz").

variable(label,               graphical*,     get,  "Label of the edge").
variable(graphviz_attributes, prolog,         both,
         "Extra graphviz edge attributes, e.g., [arrowsize=0.7]").
variable(line_width,          num := 1,       both, "Width of the line").
variable(line_colour,         [colour],       both, "Colour of the line").
variable(line_texture,        texture_name := none, both,
         "Texture of the line").

initialise(E, Tail:name, Head:name, Label:label=[graphical]*,
           Attrs:graphviz_attributes=[prolog]) :->
    "Create an edge from Tail to Head, named Tail-Head"::
    send_class(E, figure, initialise),
    send(E, slot, tail, Tail),
    send(E, slot, head, Head),
    atomic_list_concat([Tail, Head], -, Name),
    send(E, name, Name),
    default(Label, @nil, TheLabel),
    send(E, slot, label, TheLabel),
    default(Attrs, [], TheAttrs),
    send(E, graphviz_attributes, TheAttrs),
    send(E, recogniser, @xdot_edge_recogniser).

%   Route is what graphviz_layout/3 says: a B-spline, the tips of the
%   arrows at either end and the centre of the label.

route(E, Route:prolog) :->
    "Draw the edge along a route of graphviz_layout/3"::
    get(E, label, Label),
    get(E?graphicals, copy, Old),
    send(Old, for_all, if(@arg1 \== Label, message(@arg1, destroy))),
    free(Old),
    Route = route(Points, Start, End, LabelAt),
    (   Points = [P0|Rest]
    ->  route_beziers(Rest, P0, E)
    ;   true
    ),
    (   Start == none
    ->  true
    ;   Points = [First|_],
        arrow_head(E, First, Start)
    ),
    (   End == none
    ->  true
    ;   last(Points, Last),
        arrow_head(E, Last, End)
    ),
    (   Label \== @nil,
        LabelAt \== none
    ->  send(E, display, Label),
        send(Label, center, LabelAt)
    ;   true
    ).

route_beziers([C1,C2,P|T], P0, E) :-
    !,
    send(E, display, new(B, bezier_curve(P0, P, C1, C2))),
    send(E, paint_line, B),
    route_beziers(T, P, E).
route_beziers(_, _, _).

paint_line(E, Gr:graphical) :->
    "Give Gr my line width, colour and texture"::
    get(E, line_width, W),
    get(E, line_colour, C),
    get(E, line_texture, T),
    send(Gr, pen, W),
    send(Gr, texture, T),
    (   C == @default
    ->  true
    ;   send(Gr, colour, C)
    ).

%   An arrow from From to its tip at To.  Graphviz ends the line where
%   the arrow starts, so its length is the distance between the two.

arrow_head(E, point(X0,Y0), point(X1,Y1)) :-
    Length is sqrt((X1-X0)**2 + (Y1-Y0)**2),
    get(E, line_width, W),
    Wing is max(Length*0.7, W*2),
    new(A, arrow(Length, Wing, closed)),
    send(A, pen, 1),
    get(E, line_colour, C),
    (   C == @default
    ->  true
    ;   send(A, colour, C)              % fills with its colour
    ),
    send(A, points, X1, Y1, X0, Y0),    % tip, reference
    send(E, display, A).

:- pce_end_class(graphviz_edge).


                 /*******************************
                 *       CLASS XDOT_WINDOW      *
                 *******************************/

:- pce_begin_class(xdot_window, picture,
                   "Pan/zoom viewer for graphviz xdot output").

variable(natural_zoom, num, both,
         "Preferred zoom for ->fit if the graph fits at this scale").
variable(fitted, prolog, none, "Transform left by ->fit, or `none'").
variable(animation, prolog, none, "State of a running ->transition").
variable(animation_timer, timer*, none, "Timer driving ->transition").
variable(halo, prolog, none, "State of the fading ->highlight").
variable(halo_timer, timer*, none, "Timer fading the ->highlight").
variable(search, prolog, none,
         "State of ->find: none or search(Item, View, Matches, Current)").
variable(fade, prolog, none,
         "State of the fading search marks: none or fade(I, Steps)").
variable(fade_timer, timer*, none, "Timer fading the search marks").

class_variable(transition_time, '0.0..', 0.3,
               "Seconds nodes move to their new place; 0: no animation").
class_variable(highlight_time, '0.0..', 1.5,
               "Seconds the halo around a clicked node fades").
class_variable(search_dim_opacity, '0.0..1.0', 0.45,
               "Opacity of what does not match a search").
class_variable(search_fade_time, '0.0..', 0.8,
               "Seconds the search marks fade after Enter").

class_variable(natural_zoom, num, 1.0,
               "Default preferred zoom for ->fit").

initialise(W, Source:[file]*, Label:[name], Size:[size]) :->
    "Create the viewer; if Source is given, load it and fit"::
    default(Label, 'xdot',          TheLabel),
    default(Size,  size(800,600),   TheSize),
    send_super(W, initialise, TheLabel, TheSize),
    send(W, slot, fitted, none),
    send(W, slot, animation, none),
    send(W, slot, animation_timer, @nil),
    send(W, slot, halo, none),
    send(W, slot, halo_timer, @nil),
    send(W, slot, search, none),
    send(W, slot, fade, none),
    send(W, slot, fade_timer, @nil),
    get(W, figure_class, Class),
    Figure =.. [Class, Source],
    new(F, Figure),
    send(F, name, xdot),
    send(F, recogniser, @pan_zoom_recogniser),
    send(W, display, F),
    send(W, recogniser, @xdot_window_keys),
    (   send(Source, instance_of, file)
    ->  send(W, fit)
    ;   true
    ).

%   Home fits the graph in the window again after the user zoomed or
%   moved it.

:- pce_global(@xdot_window_keys, make_xdot_window_keys).

make_xdot_window_keys(KB) :-
    new(KB, key_binding(xdot_window)),
    send(KB, function, '<cursor_home>', message(@receiver, fit)),
    send(KB, function, '\\C-f', message(@receiver, find)),
    send(KB, function, '/', message(@receiver, find)),
    send(KB, apply_user_bindings).

%   A subclass that declares the class variable `renderer` as
%   {xdot,graphicals} makes its graph from graphicals if it says
%   `graphicals`: it then shows a graphviz_figure.

figure_class(W, Class:name) :<-
    "Class of the figure I show: xdot or graphviz_figure"::
    (   get(W, class, MyClass),
        get(MyClass, class_variable, renderer, _),
        get(W, class_variable_value, renderer, graphicals)
    ->  Class = graphviz_figure
    ;   Class = xdot
    ).

xdot(W, F:xdot) :<-
    "Get the displayed xdot"::
    get(W, member, xdot, F).

load(W, Source:file) :->
    "Load Source into the embedded xdot and refit"::
    get(W, xdot, F),
    send(F, load, Source),
    send(W, fit).

fit(W) :->
    "Reset zoom to <-natural_zoom if the graph fits, else scale down \c
     to fit the visible area with a margin; center"::
    get(W, xdot, F),
    send(F, transform, @nil),
    (   get(F, problem, @nil)
    ->  send(W, scale_to_fit, F)
    ;   true                            % the explanation is read as is
    ),
    send(F, center, W?visible?center),
    get(F, transform, T),
    transform_state(T, State),
    send(W, slot, fitted, State).

%   A new size fits the graph again, unless the user moved or zoomed it
%   since it was fitted: the scrollbars that come and go as they drag it
%   past my edges change my size as well, and fitting then undoes what
%   they just did.

resize(W) :->
    "Fit the graph to the new size if the user did not move it"::
    send_super(W, resize),
    (   get(W, toolbar, TB)
    ->  send(TB, place)
    ;   true
    ),
    send(W, place_search),
    (   get(W, slot, fitted, State),
        State \== none,
        get(W?xdot, transform, T),
        transform_state(T, Now),
        Now == State
    ->  send(W, fit)
    ;   true
    ).

transform_state(@nil, identity) :- !.
transform_state(T, State) :-
    get(T, xx, XX), get(T, xy, XY),
    get(T, yx, YX), get(T, yy, YY),
    get(T, tx, TX), get(T, ty, TY),
    (   XX =:= 1, XY =:= 0, YX =:= 0, YY =:= 1, TX =:= 0, TY =:= 0
    ->  State = identity                % a click makes one; see pan_zoom
    ;   State = t(XX,XY,YX,YY,TX,TY)
    ).

scale_to_fit(W, F:xdot) :->
    "Scale F to fit the visible area or to <-natural_zoom"::
    get(F, area, area(_,_,GW,GH)),
    get(W, visible, area(_,_,VW,VH)),
    get(W, natural_zoom, Natural),
    Margin = 20,
    (   GW > 0, GH > 0
    ->  Sx is float(VW - 2*Margin) / GW,
        Sy is float(VH - 2*Margin) / GH,
        S is min(Natural, min(Sx, Sy))
    ;   S = Natural                     % an empty graph
    ),
    (   S =\= 1
    ->  new(T, transform(0.0, S)),
        send(F, transform, T)
    ;   true
    ).

:- pce_group(toolbar).

%   A toolbar floats in the upper-right corner, made of the tools that
%   ->toolbar is given.  <-view_tools are the tools every graph has:
%   zoom, fit and export.  A viewer adds its own, for example to go
%   back or to switch between views.  See library(overlay_toolbar).

toolbar(W, Tools:prolog) :->
    "Show a toolbar of Tools, tool(Name,Icon,Message,Help[,Options])"::
    (   get(W, toolbar, Old)
    ->  send(Old, destroy)
    ;   true
    ),
    new(TB, overlay_toolbar),
    forall(member(Tool, Tools), append_tool(TB, Tool)),
    send(W, display_fixed, TB),
    send(TB, place),
    send(TB, update).

toolbar(W, TB:overlay_toolbar) :<-
    "The toolbar, if there is one"::
    get(W?fixed_graphicals, find,
        message(@arg1, instance_of, overlay_toolbar), TB).

update_toolbar(W) :->
    "Show whether the tools are active and selected"::
    (   get(W, toolbar, TB)
    ->  send(TB, update)
    ;   true
    ).

view_tools(W, Tools:prolog) :<-
    "Tools to zoom, fit and export the graph"::
    Out is 1/1.25,
    get(W, export_popup, Export),
    Tools = [ tool(find, 'tool/graph-find.svg', message(W, toggle_find),
                   'Find nodes (Ctrl+F or /)',
                   [selected(message(W, is_finding))]),
              separator,
              tool(zoom_out, 'tool/graph-zoom-out.svg',
                   message(W, zoom, Out), 'Zoom out'),
              tool(zoom_in, 'tool/graph-zoom-in.svg',
                   message(W, zoom, 1.25), 'Zoom in'),
              tool(fit, 'tool/graph-fit.svg', message(W, fit),
                   'Fit in window (Home)'),
              tool(export, 'tool/graph-export.svg', Export,
                   'Export as PDF or SVG')
            ].

append_tool(TB, separator) :-
    !,
    send(TB, append, separator).
append_tool(TB, tool(Name, Icon, Message, Help)) :-
    !,
    append_tool(TB, tool(Name, Icon, Message, Help, [])).
append_tool(TB, tool(Name, Icon, Message, Help, Options)) :-
    (   memberchk(active(Active), Options) -> true ; Active = @nil ),
    (   memberchk(selected(Sel), Options) -> true ; Sel = @nil ),
    send(TB, append,
         overlay_tool(Name, Icon, Message, Help, Active, Sel)).

zoom(W, Factor:num) :->
    "Zoom by Factor around the centre of the window"::
    get(W, xdot, F),
    get(W, visible, area(X, Y, VW, VH)),
    CX is X + VW/2, CY is Y + VH/2,
    zoom_figure(F, CX, CY, Factor).

:- pce_group(search).

%   ->find opens a search field next to the toolbar.  As the user types,
%   the nodes whose text holds every word of the pattern are marked,
%   the rest of the graph is dimmed and the matches are zoomed in on.
%   Tab or cursor down centres the next match, Shift-Tab or cursor up
%   the previous one, zooming in if the text is too small to read.
%   Enter ends the search where it is: the field closes and the marks
%   and the dimming fade away, as Return ends an incremental search in
%   PceEmacs.  Escape cancels it: the view returns to what it was
%   before the search.  The marks stay while the field is open, also
%   when the graph changes.

find(W) :->
    "Open the search field, or select its text if it is open"::
    send(W, finish_fade),
    (   get(W, slot, search, search(Item, _, _, _))
    ->  send(Item, select_all)
    ;   new(Item, graph_search_item(W)),
        get(W, view_state, View),
        send(W, slot, search, search(Item, View, [], 0)),
        send(W, display_fixed, Item),
        send(W, place_search),
        send(W, keyboard_focus, Item?text_item),
        send(W, update_toolbar)
    ).

toggle_find(W) :->
    "Open the search field or close it, keeping the view"::
    (   send(W, is_finding)
    ->  send(W, accept_search)
    ;   send(W, find)
    ).

is_finding(W) :->
    "True if the search field is open"::
    get(W, slot, search, search(_, _, _, _)).

place_search(W) :->
    "Put the search field left of the toolbar"::
    (   get(W, slot, search, search(Item, _, _, _))
    ->  get(Item, width, IW),
        (   get(W, toolbar, TB)
        ->  get(TB, x, Right),
            get(TB, y, Y)
        ;   get(W, visible, area(_, _, VW, _)),
            Right = VW, Y = 4
        ),
        X is max(4, Right - IW - 6),
        send(Item, set, X, Y)
    ;   true
    ).

search(W, Pattern:name, Zoom:[bool]) :->
    "Mark the nodes that match Pattern and zoom in on them"::
    get(W, slot, search, search(Item, View, _, _)),
    get(W, xdot, F),
    unmark_search(F),
    (   Pattern == ''
    ->  Matches = [],
        (   Zoom == @off
        ->  true
        ;   send(W, view_state, View)
        )
    ;   search_matches(F, Pattern, Matches),
        (   Matches == []
        ->  true
        ;   mark_search(F, Matches),
            (   Zoom == @off
            ->  true
            ;   zoom_to(W, Matches)
            )
        )
    ),
    send(W, slot, search, search(Item, View, Matches, 0)),
    length(Matches, Count),
    send(Item, count, Pattern, Count).

search_next(W, Dir:{next,previous}) :->
    "Centre the next or previous match"::
    get(W, slot, search, search(Item, View, Matches, I0)),
    length(Matches, N),
    N > 0,
    (   Dir == next
    ->  I is I0 mod N + 1
    ;   I is (I0 - 2 + N) mod N + 1
    ),
    nth1(I, Matches, Gr),
    send(W, slot, search, search(Item, View, Matches, I)),
    get(W, xdot, F),
    mark_current(F, Gr),
    readable_zoom(W, F),
    get(Gr?area, center, point(CX, CY)),
    center_point(W, F, CX, CY),
    send(Item, current, I, N).

end_search(W, Restore:[bool]) :->
    "Close the search field; Restore: go back to the view before it"::
    (   get(W, slot, search, search(Item, View, _, _))
    ->  send(W, slot, search, none),
        unmark_search(W?xdot),
        (   Restore == @on
        ->  send(W, view_state, View)
        ;   true
        ),
        send(W, keyboard_focus, @nil),
        send(Item, destroy),
        send(W, update_toolbar)
    ;   true
    ).

accept_search(W) :->
    "End the search here: close the field and fade the marks"::
    (   get(W, slot, search, search(Item, _, _, _))
    ->  send(W, slot, search, none),
        send(W, keyboard_focus, @nil),
        send(Item, destroy),
        send(W, update_toolbar),
        get(W, class_variable_value, search_fade_time, Time),
        (   Time > 0
        ->  Steps is max(2, round(Time/0.05)),
            Interval is Time/Steps,
            send(W, slot, fade, fade(0, Steps)),
            (   get(W, slot, fade_timer, Timer),
                Timer \== @nil
            ->  send(Timer, interval, Interval)
            ;   new(Timer, timer(Interval, message(W, fade_step))),
                send(W, slot, fade_timer, Timer)
            ),
            send(Timer, start, once)
        ;   unmark_search(W?xdot)
        )
    ;   true
    ).

fade_step(W) :->
    "Fade the search marks and the dimming one step"::
    (   get(W, slot, fade, fade(I0, Steps))
    ->  I is I0+1,
        (   I >= Steps
        ->  send(W, finish_fade)
        ;   send(W, slot, fade, fade(I, Steps)),
            get(W, class_variable_value, search_dim_opacity, Dim),
            F is I/Steps,
            Opacity is Dim + (1-Dim)*F,
            MarkOpacity is 1-F,
            get(W, xdot, Fig),
            send(Fig?graphicals, for_all,
                 if(@arg1?name == search_mark,
                    message(@arg1, opacity, MarkOpacity),
                    if(and(message(@arg1, instance_of, xdot_group),
                           @arg1?opacity < 1),
                       message(@arg1, opacity, Opacity)))),
            get(W, slot, fade_timer, Timer),
            send(Timer, start, once)
        )
    ;   true
    ).

finish_fade(W) :->
    "Remove the fading search marks at once"::
    (   get(W, slot, fade, fade(_, _))
    ->  send(W, slot, fade, none),
        (   get(W, slot, fade_timer, Timer),
            Timer \== @nil
        ->  send(Timer, stop)
        ;   true
        ),
        unmark_search(W?xdot)
    ;   true
    ).

%   search_matches(+Figure, +Pattern, -Matches)
%
%   Matches are the nodes and clusters of Figure whose <-search_text
%   holds every word of Pattern, ignoring case, in the order of the
%   graph from left to right and top to bottom.

search_matches(F, Pattern, Matches) :-
    downcase_atom(Pattern, Low),
    split_string(Low, " \t", " \t", Words0),
    exclude(==(""), Words0, Words),
    get(F, graphicals, Chain),
    chain_list(Chain, Grs),
    findall((Y-X)-Gr,
            ( member(Gr, Grs),
              send(Gr, instance_of, xdot_node),
              get(Gr, displayed, @on),
              get(Gr, search_text, Text),
              string_lower(Text, LowText),
              forall(member(Word, Words),
                     sub_string(LowText, _, _, _, Word)),
              get(Gr?area, center, point(X, Y))
            ), Keyed),
    keysort(Keyed, Sorted),
    pairs_values(Sorted, Matches).

%   The marks are rounded boxes behind the matches, named search_mark.
%   Everything else in the graph is drawn faint.

mark_search(F, Matches) :-
    get(F, window, W),
    get(W, class_variable_value, search_dim_opacity, Dim),
    get(F, graphicals, Chain),
    chain_list(Chain, Grs),
    forall(( member(Gr, Grs),
             send(Gr, instance_of, xdot_group),
             \+ memberchk(Gr, Matches),
             \+ ( send(Gr, instance_of, graphviz_cluster),
                  member(M, Matches),
                  get(M, cluster, Gr)
                )
           ),
           send(Gr, opacity, Dim)),
    forall(member(Gr, Matches),
           (   get(Gr, area, area(X, Y, GW, GH)),
               Pad = 5,
               new(B, box(GW+2*Pad, GH+2*Pad)),
               send(B, radius, 8),
               send(B, name, search_mark),
               mark_style(B, other),
               send(F, display, B, point(X-Pad, Y-Pad)),
               send(B, hide, Gr),
               send(B, attribute, mark_for, Gr)
           )).

mark_style(B, current) :-
    send(B, pen, 3),
    send(B, colour, colour(@default, 230, 90, 0)),
    send(B, fill, colour(@default, 255, 140, 0, 110)).
mark_style(B, other) :-
    send(B, pen, 2),
    send(B, colour, colour(@default, 255, 140, 0)),
    send(B, fill, colour(@default, 255, 140, 0, 50)).

mark_current(F, Current) :-
    get(F?graphicals, find_all, @arg1?name == search_mark, Ch),
    chain_list(Ch, Marks),
    forall(member(B, Marks),
           (   get(B, attribute, mark_for, Current)
           ->  mark_style(B, current)
           ;   mark_style(B, other)
           )).

unmark_search(F) :-
    get(F?graphicals, find_all, @arg1?name == search_mark, Ch),
    send(Ch, for_all, message(@arg1, destroy)),
    send(F?graphicals, for_all,
         if(message(@arg1, instance_of, xdot_group),
            message(@arg1, opacity, 1.0))).

%   zoom_to(+Window, +Graphicals)
%
%   Zoom such that Graphicals fill the window, but not beyond the
%   <-natural_zoom, and centre them.

zoom_to(W, Grs) :-
    new(U, area(0, 0, 0, 0)),
    forall(member(Gr, Grs), send(U, union, Gr?area)),
    object(U, area(_, _, BW, BH)),
    get(U, center, point(CX, CY)),
    free(U),
    get(W, visible, area(_, _, VW, VH)),
    get(W, natural_zoom, Natural),
    Margin = 40,
    S is min(Natural, min((VW-2*Margin)/max(1,BW), (VH-2*Margin)/max(1,BH))),
    get(W, xdot, F),
    send(F, transform, @nil),
    send(F, transform, transform(0.0, S)),
    send(W, slot, fitted, none),
    center_point(W, F, CX, CY).

%   readable_zoom(+Window, +Figure)
%
%   Zoom in to 1, or the <-natural_zoom if that is less, if the zoom is
%   less than 0.8.

readable_zoom(W, F) :-
    get(F, transform, T),
    (   T == @nil
    ->  Zoom = 1
    ;   get(T, xx, XX), get(T, xy, XY),
        Zoom is sqrt(XX*XX+XY*XY)
    ),
    (   Zoom >= 0.8
    ->  true
    ;   get(W, natural_zoom, Natural),
        S is min(1, Natural),
        send(F, transform, @nil),
        (   S =\= 1
        ->  send(F, transform, transform(0.0, S))
        ;   true
        ),
        send(W, slot, fitted, none)
    ).

center_point(W, F, CX, CY) :-
    figure_to_view(F, CX, CY, VX, VY),
    get(W, visible, area(X, Y, VW, VH)),
    DX is round(X + VW/2 - VX),
    DY is round(Y + VH/2 - VY),
    send(F, relative_move, point(DX, DY)).

:- pce_group(export).

export_popup(W, P:popup) :<-
    "New popup \"Export as\" with the formats as items"::
    new(P, popup(export_as, message(W, export_as, @arg1))),
    forall(export_format(Format, Label),
           send(P, append, menu_item(Format, @default, Label))).

export_as(W, Format:{pdf,svg}) :->
    "Ask for a file and save the graph to it as Format"::
    export_format(Format, Label),
    get(@finder, file, save, tuple(Label, Format), @default, File0),
    export_file_name(File0, Format, File),
    send(W, export, File, Format).

export(W, FileName:name, Format:[{pdf,svg}]) :->
    "Save the graph as Format, by default from the extension"::
    (   Format == @default
    ->  file_name_extension(_, Ext0, FileName),
        downcase_atom(Ext0, Ext),
        (   export_format(Ext, _)
        ->  TheFormat = Ext
        ;   TheFormat = pdf
        )
    ;   TheFormat = Format
    ),
    send(W, TheFormat, file(FileName)),
    send(W, report, status, 'Saved graph to %s', FileName).

export_format(pdf, 'PDF').
export_format(svg, 'SVG').

%   export_file_name(+File0, +Format, -File)
%
%   File is File0 with the extension of Format added, unless it has it.

export_file_name(File0, Format, File) :-
    file_name_extension(_, Ext0, File0),
    downcase_atom(Ext0, Ext),
    (   Ext == Format
    ->  File = File0
    ;   file_name_extension(File0, Format, File)
    ).

:- pce_group(transition).

%   A graph that is shown again after the user clicked something, such
%   as a call graph around another predicate, must not leave them
%   wondering where they are.  ->transition replaces ->fit for that:
%
%     - If the old graph was fitted, the new one is fitted as well.
%       Otherwise the zoom is kept and the graph is placed such that the
%       node the user clicked (the node nearest to the pointer) stays
%       where it was.
%     - The nodes that are in both graphs then move from where they
%       were to their new place in <-transition_time.  The other nodes,
%       the edges and the clusters appear when they are there.
%
%   The graphviz_figure remembered where its nodes were when it was
%   cleared (see `graphviz_figure ->remember_layout').  View is a view
%   state from <-view_state that is restored instead, e.g., to go back
%   to an earlier view.

transition(W, View:[prolog]) :->
    "Show a new graph, moving the nodes from where they were"::
    get(W, xdot, F),
    (   send(F, instance_of, graphviz_figure),
        get(F, previous_layout, Previous),
        send(F, previous_layout, none),
        Previous = layout(Old, OldThings, Fitted, Scale, Clicked),
        get(F, problem, @nil),
        figure_nodes(F, New),
        common_nodes(Old, New, Common),
        Common \== []
    ->  figure_things(F, NewThings),
        (   View \== @default
        ->  send(W, view_state, View),
            Anchor = none
        ;   Fitted == true
        ->  send(W, fit),
            anchor(W, Clicked, OldThings, NewThings, Anchor),
            keep_anchor(F, Anchor),
            keep_in_view(W, F)
        ;   send(F, transform, @nil),
            (   Scale =\= 1
            ->  send(F, transform, transform(0.0, Scale))
            ;   true
            ),
            anchor(W, Clicked, OldThings, NewThings, Anchor),
            keep_anchor(F, Anchor),
            send(W, slot, fitted, none)
        ),
        (   Anchor = Gr-_,              % a halo shows what was clicked
            memberchk(Clicked-Gr, NewThings)
        ->  Highlight = Anchor
        ;   Highlight = none
        ),
        send(W, animate, Common, Highlight)
    ;   (   send(F, instance_of, graphviz_figure)
        ->  send(F, previous_layout, none)
        ;   true
        ),
        (   View \== @default
        ->  send(W, view_state, View)
        ;   send(W, fit)
        )
    ),
    (   get(W, slot, search, search(Item, _, _, _))
    ->  get(Item, pattern, Pattern),
        send(W, search, Pattern, @off)
    ;   true
    ),
    send(W, update_toolbar).

%   common_nodes(+Old, +New, -Common)
%
%   Common is a list Node-OldPlace of the nodes of the new graph that
%   were in the old one.

common_nodes(Old, New, Common) :-
    findall(Node-Place,
            ( member(Key-Node, New),
              memberchk(Key-Place, Old)
            ), Common).

%   anchor(+Window, +Clicked, +OldThings, +NewThings, -Anchor)
%
%   Anchor is Graphical-OldPlace for what stays where it was: what the
%   user clicked if it is still there, or else what was nearest to the
%   pointer.  Anchor is `none` if nothing is in both graphs.

anchor(_W, Clicked, OldThings, NewThings, Gr-Place) :-
    Clicked \== (-),
    memberchk(Clicked-Gr, NewThings),
    memberchk(Clicked-Place, OldThings),
    !.
anchor(W, _, OldThings, NewThings, Anchor) :-
    findall(Gr-Place,
            ( member(Key-Gr, NewThings),
              memberchk(Key-Place, OldThings)
            ), Common),
    Common \== [],
    !,
    focus_point(W, point(FX, FY)),
    map_list_to_pairs(focus_distance(FX, FY), Common, Pairs),
    keysort(Pairs, [_-Anchor|_]).
anchor(_, _, _, _, none).

keep_anchor(_, none) :- !.
keep_anchor(F, Gr-point(OX, OY)) :-
    get(Gr?area, center, point(X, Y)),
    figure_to_view(F, X, Y, VX, VY),
    DX is round(OX-VX),
    DY is round(OY-VY),
    send(F, relative_move, point(DX, DY)).

%   keep_in_view(+Window, +Figure)
%
%   Move Figure as little as possible such that it is inside the
%   visible area of Window, or covers it where it is larger.

keep_in_view(W, F) :-
    get(F, area, area(FX, FY, FW, FH)),
    get(W, visible, area(VX, VY, VW, VH)),
    Margin = 10,
    in_view(FX, FW, VX, VW, Margin, DX),
    in_view(FY, FH, VY, VH, Margin, DY),
    (   DX =:= 0, DY =:= 0
    ->  true
    ;   send(F, relative_move, point(DX, DY))
    ).

in_view(F, FS, V, VS, M, D) :-
    (   FS =< VS - 2*M                  % fits: keep it inside
    ->  Lo = V + M - F,                 % move at least this far
        Hi = V + VS - M - (F + FS)      % and at most this far
    ;   Lo = V + VS - (F + FS),         % larger: leave no gap
        Hi = V - F
    ),
    D is round(max(Lo, min(Hi, 0))).

%   The point of the window the user looks at: where they clicked, or
%   else the centre.

focus_point(W, point(X, Y)) :-
    (   catch(( send(@event, instance_of, event),
                get(@event, window, EW),
                EW == W,
                get(@event, position, W, point(X, Y))
              ), _, fail)
    ->  true
    ;   get(W?visible, center, point(X, Y))
    ).

anchor(Common, point(FX, FY), Anchor) :-
    map_list_to_pairs(focus_distance(FX, FY), Common, Pairs),
    keysort(Pairs, [_-Anchor|_]).

focus_distance(FX, FY, _-point(X, Y), D) :-
    D is (X-FX)**2 + (Y-FY)**2.

view_state(W, State:prolog) :<-
    "Zoom and position of the graph, for ->view_state"::
    get(W, xdot, F),
    get(F, offset, point(OX, OY)),
    transform_terms(F, A, B, C, D, TX, TY),
    State = view(OX, OY, A, B, C, D, TX, TY).

view_state(W, State:prolog) :->
    "Restore the zoom and position from <-view_state"::
    State = view(OX, OY, A, B, C, D, TX, TY),
    get(W, xdot, F),
    get(F, offset, point(X0, Y0)),
    DX is OX-X0, DY is OY-Y0,
    send(F, relative_move, point(DX, DY)),
    (   A =:= 1, B =:= 0, C =:= 0, D =:= 1, TX =:= 0, TY =:= 0
    ->  send(F, transform, @nil)
    ;   new(T, transform),
        send(T, set, A, B, C, D, TX, TY),
        send(F, transform, T)
    ),
    send(W, slot, fitted, none).

is_fitted(W) :->
    "True if the graph is as ->fit left it"::
    get(W, slot, fitted, State),
    State \== none,
    get(W?xdot, transform, T),
    transform_state(T, Now),
    Now == State.

%   ->animate moves the nodes from their old place on the screen to
%   their place in the new layout.  Everything else is hidden while
%   they move.  As the graph is drawn on a timer, ->finish_transition
%   puts it in its final state at once; this happens before the graph
%   changes again.

animate(W, Common:prolog, Highlight:[prolog]) :->
    "Move the nodes of Common to their place, then ->highlight"::
    default(Highlight, none, Highlight1),
    get(W, class_variable_value, transition_time, Time),
    get(W, xdot, F),
    (   Time > 0
    ->  findall(m(Node, SX, SY, EX, EY),
                ( member(Node-point(OX, OY), Common),
                  view_to_figure(F, OX, OY, SX, SY),
                  get(Node, center, point(EX, EY))
                ), Moves),
        findall(Node, member(Node-_, Common), Moving),
        get(F, graphicals, Chain),
        chain_list(Chain, Grs),
        findall(Gr,
                ( member(Gr, Grs),
                  \+ memberchk(Gr, Moving),
                  get(Gr, displayed, @on)
                ), Hidden),
        forall(member(Gr, Hidden), send(Gr, displayed, @off)),
        forall(member(m(Node, SX, SY, _, _), Moves),
               send(Node, center, point(SX, SY))),
        Steps is max(2, round(Time/0.02)),
        Interval is Time/Steps,
        send(W, slot, animation,
             animation(0, Steps, Moves, Hidden, Highlight1)),
        (   get(W, slot, animation_timer, Timer),
            Timer \== @nil
        ->  send(Timer, interval, Interval)
        ;   new(Timer, timer(Interval, message(W, animation_step))),
            send(W, slot, animation_timer, Timer)
        ),
        send(Timer, start, once)
    ;   send(W, highlight, Highlight1)
    ).

%   The timer runs once per step and is started again by the step: a
%   repeating timer would queue events while dispatching is slow, which
%   delays other events, such as those of in_pce_thread/1.

animation_step(W) :->
    "Move the nodes one step"::
    (   get(W, slot, animation, animation(I0, Steps, Moves, Hidden, HL))
    ->  I is I0+1,
        (   I >= Steps
        ->  send(W, finish_transition)
        ;   F is I/Steps,
            E is F*F*(3-2*F),           % ease in and out
            forall(member(m(Node, SX, SY, EX, EY), Moves),
                   ( X is SX + (EX-SX)*E,
                     Y is SY + (EY-SY)*E,
                     send(Node, center, point(X, Y))
                   )),
            send(W, slot, animation,
                 animation(I, Steps, Moves, Hidden, HL)),
            get(W, slot, animation_timer, Timer),
            send(Timer, start, once)
        )
    ;   send(W, finish_transition)
    ).

finish_transition(W) :->
    "Put the graph in the state ->transition moves it to"::
    (   get(W, slot, animation_timer, Timer),
        Timer \== @nil
    ->  send(Timer, stop)
    ;   true
    ),
    (   get(W, slot, animation, animation(_, _, Moves, Hidden, HL))
    ->  send(W, slot, animation, none),
        forall(member(m(Node, _, _, EX, EY), Moves),
               ( object(Node)
               ->  send(Node, center, point(EX, EY))
               ;   true
               )),
        forall(member(Gr, Hidden),
               ( object(Gr)
               ->  send(Gr, displayed, @on)
               ;   true
               )),
        send(W, highlight, HL)
    ;   true
    ).

%   ->highlight draws a halo around what the user clicked when the
%   graph has settled, which fades away in <-highlight_time.

highlight(W, Anchor:prolog) :->
    "Put a fading halo around the graphical of Anchor"::
    send(W, remove_highlight),
    get(W, class_variable_value, highlight_time, Time),
    (   Anchor = Gr-_,
        Time > 0,
        object(Gr),
        get(Gr, device, F),
        F \== @nil
    ->  get(Gr, area, area(X, Y, GW, GH)),
        Pad = 6,
        new(B, box(GW+2*Pad, GH+2*Pad)),
        send(B, radius, 10),
        send(B, name, highlight),
        send(F, display, B, point(X-Pad, Y-Pad)),
        send(B, hide, Gr),
        Steps is max(2, round(Time/0.05)),
        Interval is Time/Steps,
        send(W, slot, halo, halo(B, 0, Steps)),
        (   get(W, slot, halo_timer, Timer),
            Timer \== @nil
        ->  send(Timer, interval, Interval)
        ;   new(Timer, timer(Interval, message(W, halo_step))),
            send(W, slot, halo_timer, Timer)
        ),
        send(W, halo_step)
    ;   true
    ).

halo_step(W) :->
    "Fade the halo one step"::
    (   get(W, slot, halo, halo(B, I, Steps)),
        object(B)
    ->  (   I >= Steps
        ->  send(W, remove_highlight)
        ;   Alpha is round(255*(1-(I/Steps)**2)),
            send(B, colour, colour(@default, 255, 140, 0, Alpha)),
            send(B, pen, 3),
            FillAlpha is Alpha//4,
            send(B, fill, colour(@default, 255, 140, 0, FillAlpha)),
            I1 is I+1,
            send(W, slot, halo, halo(B, I1, Steps)),
            get(W, slot, halo_timer, Timer),
            send(Timer, start, once)
        )
    ;   send(W, slot, halo, none)
    ).

remove_highlight(W) :->
    "Remove the halo, if any"::
    (   get(W, slot, halo_timer, Timer),
        Timer \== @nil
    ->  send(Timer, stop)
    ;   true
    ),
    (   get(W, slot, halo, halo(B, _, _)),
        object(B)
    ->  send(B, destroy)
    ;   true
    ),
    send(W, slot, halo, none).

unlink(W) :->
    "Stop a running transition"::
    forall(member(Slot, [animation_timer, halo_timer, fade_timer]),
           (   get(W, slot, Slot, Timer),
               Timer \== @nil
           ->  send(Timer, stop),
               send(W, slot, Slot, @nil),
               free(Timer)
           ;   true
           )),
    send_super(W, unlink).

:- pce_end_class(xdot_window).


%   The search field of an xdot_window: a text item that searches as the
%   user types, with the number of matches beside it.

:- pce_begin_class(graph_search_item, device,
                   "Search field of an xdot_window").

variable(graph, xdot_window, get, "Window I search").

initialise(D, W:xdot_window) :->
    "Create the field for W"::
    send_super(D, initialise),
    send(D, slot, graph, W),
    send(D, display, new(B, box), point(0, 0)),
    send(B, name, plate),
    send(B, radius, 7),
    get(@pce, convert, ui_window_background, colour, BG),
    get(@pce, convert, ui_separator, colour, Line),
    send(B, fill, colour(@default, BG?red, BG?green, BG?blue, 235)),
    send(B, colour, Line),
    new(TI, graph_search_text_item),
    send(TI, show_label, @off),
    send(TI, length, 18),
    send(TI, placeholder, "Find nodes"),
    send(D, display, TI, point(4, 2)),
    send(D, display, new(C, text('')), point(0, 0)),
    send(C, name, count),
    send(C, colour, ui_placeholder),
    send(D, arrange).

text_item(D, TI:text_item) :<-
    "The text item"::
    get(D, member, graph_search_text_item, TI).

pattern(D, Pattern:name) :<-
    "What the user typed"::
    get(D?text_item?displayed_value, value, Pattern).

select_all(D) :->
    "Select the text, so typing replaces it"::
    get(D, text_item, TI),
    send(D?graph, keyboard_focus, TI),
    send(TI?value_text, selection, 0, TI?value_text?string?size).

arrange(D) :->
    "Put the count after the field and the plate behind them"::
    get(D, text_item, TI),
    get(D, member, count, C),
    get(TI, area, area(X, Y, W, H)),
    get(C, height, CH),
    send(C, set, X+W+4, Y+(H-CH)/2),
    get(C, width, CW),
    (   CW > 0 -> Right is X+W+4+CW+6 ; Right is X+W+4 ),
    get(D, member, plate, B),
    send(B, set, 0, 0, Right, H+4).

count(D, Pattern:name, Count:int) :->
    "Show how many nodes match"::
    get(D, member, count, C),
    get(D, text_item, TI),
    (   Pattern == ''
    ->  send(C, string, ''),
        send(TI?value_text, colour, @default)
    ;   Count == 0
    ->  send(C, string, 'none'),
        send(TI?value_text, colour, red)
    ;   send(C, string, string('%d', Count)),
        send(TI?value_text, colour, @default)
    ),
    send(D, arrange),
    send(D?graph, place_search).

current(D, I:int, N:int) :->
    "Show which match is centred"::
    get(D, member, count, C),
    send(C, string, string('%d/%d', I, N)),
    send(D, arrange),
    send(D?graph, place_search).

:- pce_end_class(graph_search_item).


:- pce_begin_class(graph_search_text_item, text_item,
                   "Text item that searches on every key").

typed(TI, Id:'event|event_id') :->
    "Search as the user types; Tab steps, Enter accepts, Escape cancels"::
    get(TI?device, graph, W),
    (   send(Id, instance_of, event)
    ->  get(Id, id, Key),
        (   send(Id, has_modifier, s)
        ->  Shift = true
        ;   Shift = false
        )
    ;   Key = Id,
        Shift = false
    ),
    (   memberchk(Key, [27, 'ESC'])
    ->  send(W, end_search, @on)
    ;   memberchk(Key, [13, 10, 'RET'])
    ->  send(W, accept_search)
    ;   memberchk(Key, [9, 'TAB']),
        Shift == true
    ->  ignore(send(W, search_next, previous))
    ;   memberchk(Key, [9, 'TAB', cursor_down])
    ->  ignore(send(W, search_next, next))
    ;   Key == cursor_up
    ->  ignore(send(W, search_next, previous))
    ;   send_super(TI, typed, Id),
        get(TI?displayed_value, value, Pattern),
        send(W, search, Pattern)
    ).

:- pce_end_class(graph_search_text_item).


                 /*******************************
                 *      GRAPHVIZ INVOCATION     *
                 *******************************/

%!  dot_to_json(+Source, +Engine, -JSON) is det.
%
%   Lay out Source, a file or string object, using the graphviz program
%   Engine.  See graphviz_json/4 for the errors.

dot_to_json(Source, Engine, JSON) :-
    dot_input(Source, Input),
    graphviz_json(Engine, json, Input, JSON).

dot_input(Source, file(Path)) :-
    send(Source, instance_of, file),
    !,
    get(Source, name, Path).            % xpce file object → path atom
dot_input(String, text(Data)) :-
    object(String, string(Data)).

%!  problem_text(+Error, +Engine, -Text) is det.
%
%   Text explains why Engine could not draw the graph.

problem_text(error(existence_error(source_sink, path(Engine)), _), Engine,
             Text) :-
    !,
    format(string(Text),
           'Cannot draw the graph: the graphviz program "~w"\n\c
            is not installed or not in $PATH.\n\n\c
            Graphviz is available from https://graphviz.org/download/\n\c
            and from most package managers.', [Engine]).
problem_text(Error, _Engine, Text) :-
    phrase('$messages':translate_message(Error), Lines),
    with_output_to(string(Message),
                   print_message_lines(current_output, '', Lines)),
    split_string(Message, "", " \n", [Text0]),
    format(string(Text), 'Cannot draw the graph:\n\n~s', [Text0]).

graph_bb(JSON, bb(Xmin, Ymin, Xmax, Ymax)) :-
    get_dict(bb, JSON, BBString),
    !,
    split_string(BBString, ",", "", Parts),
    maplist(number_string, [Xmin, Ymin, Xmax, Ymax], Parts).
graph_bb(_, bb(0,0,0,0)).


                 /*******************************
                 *           RENDERING          *
                 *******************************/

%!  render_object(+Object, +Figure, +Ymax) is det.
%
%   Render every draw-attribute of an object.  The xdot spec says
%   graphics state (fill/pen/font/style) is fresh for each attribute
%   value — so each attribute gets its own fold.

render_object(Obj, Fig, Ymax) :-
    xdot_attrs(Attrs),
    forall(( member(Key, Attrs),
             get_dict(Key, Obj, Ops)
           ),
           render_ops(Ops, Fig, Ymax)).

%   Labels come last, such that arrows do not hide them.

xdot_attrs(['_draw_', '_hdraw_', '_tdraw_',
            '_ldraw_', '_hldraw_', '_tldraw_']).

render_ops(Ops, Fig, Ymax) :-
    initial_state(S0),
    render_ops_(Ops, Fig, Ymax, S0, _).

render_ops_([], _, _, S, S).
render_ops_([Op|T], Fig, Ymax, S0, S) :-
    render_op(Op, Fig, Ymax, S0, S1),
    render_ops_(T, Fig, Ymax, S1, S).

%!  initial_state(-State) is det.
%
%   Fresh graphics state.  `Flags` carries the current xdot text-flags
%   bitmask (bit 1 = bold, 2 = italic, 4 = underline, ...); it is set
%   by the `t` op and consumed at the next `T` op.

initial_state(gs(black, black, font(sans,normal,14), solid, 1, 0)).


                 /*******************************
                 *          INDIVIDUAL OPS      *
                 *******************************/

render_op(Op, _Fig, Ymax, S0, S) :-
    get_dict(op, Op, "C"), !,
    fill_paint(Op, Ymax, C),
    S0 = gs(_, Pen, F, St, W, Fl),
    S = gs(C, Pen, F, St, W, Fl).
render_op(Op, _Fig, _Ymax, S0, S) :-
    get_dict(op, Op, "c"), !,
    fill_colour(Op, C),
    S0 = gs(Fill, _, F, St, W, Fl),
    S = gs(Fill, C, F, St, W, Fl).
render_op(Op, _Fig, _Ymax, S0, S) :-
    get_dict(op, Op, "F"), !,
    font_from_op(Op, S0, F),
    S0 = gs(Fill, Pen, _, St, W, Fl),
    S = gs(Fill, Pen, F, St, W, Fl).
render_op(Op, _Fig, _Ymax, S0, S) :-
    get_dict(op, Op, "S"), !,
    style_from_op(Op, S0, S).
render_op(Op, _Fig, _Ymax, S0, S) :-
    get_dict(op, Op, "t"), !,
    font_flags(Op, S0, S).
render_op(Op, Fig, Ymax, S, S) :-
    get_dict(op, Op, OpName),
    shape_op(OpName, Filled),
    !,
    shape(OpName, Op, Fig, Ymax, Filled, S).
render_op(Op, Fig, Ymax, S, S) :-
    get_dict(op, Op, "T"), !,
    text_op(Op, Fig, Ymax, S).
render_op(Op, Fig, Ymax, S, S) :-
    get_dict(op, Op, "I"), !,
    image_op(Op, Fig, Ymax).
render_op(_, _, _, S, S).           % unknown op — ignore


                 /*******************************
                 *              STATE           *
                 *******************************/

fill_colour(Op, none) :-
    get_dict(color, Op, "none"), !.
fill_colour(Op, Colour) :-
    get_dict(color, Op, Str),
    hsv_colour(Str, Colour), !.
fill_colour(Op, Atom) :-
    get_dict(color, Op, Str),
    atom_string(Atom, Str).

%!  fill_paint(+Op, +Ymax, -Fill) is det.
%
%   Same as fill_colour/2 but also recognises graphviz gradient
%   fills.  A `C` op with `grad` = "linear" or "radial" carries
%   `p0`, `p1`, and a `stops` list; we construct an XPCE gradient
%   object with Y-flipped coordinates so it lives in the same
%   coord system as the shape it fills.

fill_paint(Op, Ymax, G) :-
    get_dict(grad, Op, GradKind),
    GradKind \== "none",
    !,
    gradient_object(GradKind, Op, Ymax, G).
fill_paint(Op, _, Fill) :-
    fill_colour(Op, Fill).

gradient_object("linear", Op, Ymax, G) :-
    get_dict(p0, Op, [X0, Y0]),
    get_dict(p1, Op, [X1, Y1]),
    Y0f is Ymax - Y0,
    Y1f is Ymax - Y1,
    stops_chain(Op, Stops),
    new(G, gradient(linear, point(X0, Y0f), point(X1, Y1f),
                    @default, @default, Stops)).
gradient_object("radial", Op, Ymax, G) :-
    get_dict(p0, Op, [X0, Y0, R0]),
    get_dict(p1, Op, [X1, Y1, R1]),
    Y0f is Ymax - Y0,
    Y1f is Ymax - Y1,
    stops_chain(Op, Stops),
    new(G, gradient(radial, point(X0, Y0f), point(X1, Y1f),
                    R0, R1, Stops)).

stops_chain(Op, Chain) :-
    get_dict(stops, Op, StopDicts),
    new(Chain, chain),
    forall(member(Stop, StopDicts),
           ( stop_tuple(Stop, T),
             send(Chain, append, T)
           )).

stop_tuple(Stop, T) :-
    get_dict(frac, Stop, Frac),
    get_dict(color, Stop, ColorStr),
    atom_string(ColorAtom, ColorStr),
    get(@pce, convert, ColorAtom, colour, C),
    new(T, tuple(Frac, C)).

%!  hsv_colour(+Str, -Colour) is semidet.
%
%   graphviz emits HSV colours as `"H S V"` or `"H,S,V"` with each
%   component in 0.0..1.0.  Construct an XPCE colour with model=hsv;
%   XPCE expects hue in 0..360, saturation and value in 0..255.

hsv_colour(Str, Colour) :-
    split_string(Str, ", ", "", [HS,SS,VS]),
    number_string(H, HS),
    number_string(S, SS),
    number_string(V, VS),
    H >= 0, H =< 1,
    S >= 0, S =< 1,
    V >= 0, V =< 1,
    HD is H*360, SD is S*255, VD is V*255,
    new(Colour, colour(@default, HD, SD, VD, @default, hsv)).

%!  font_from_op(+Op, +State0, -Font) is det.
%
%   graphviz font sizes are in points (72 pt/inch).  XPCE renders through
%   Pango at a fixed 96 DPI (see packages/xpce/src/sdl/sdlfont.c), so an
%   N-point font renders as roughly N*96/72 pixels.  On top of that,
%   users can set the `font.scale` class variable in their preferences
%   to enlarge/shrink all fonts.  The rest of the xdot output is in
%   points and we treat 1 pt = 1 px, so we divide by both factors here.

font_from_op(Op, gs(_,_,_,_,_,_), font(Family, Style, Size)) :-
    get_dict(face, Op, Face),
    get_dict(size, Op, Size0),
    font_scale(Scale),
    Size is max(1, Size0 * 72 / (96 * Scale)),
    font_family(Face, Family),
    Style = normal.

font_scale(Scale) :-
    (   get(class(font), class_variable, scale, X),
        get(X, value, Scale)
    ->  true
    ;   Scale = 1.0
    ).

font_family(Face, Family) :-
    string_lower(Face, Lower),
    (   sub_string(Lower, _, _, _, "mono")    -> Family = mono
    ;   sub_string(Lower, _, _, _, "courier") -> Family = mono
    ;   sub_string(Lower, _, _, _, "times")   -> Family = serif
    ;   sub_string(Lower, _, _, _, "serif")   -> Family = serif
    ;   Family = sans
    ).

style_from_op(Op, gs(Fill,Pen,F,_,W0,Fl), gs(Fill,Pen,F,Style,W,Fl)) :-
    get_dict(style, Op, Str),
    ( style_texture(Str, Style) -> W = W0
    ; setlinewidth(Str, W)      -> Style = solid
    ; Style = solid, W = W0
    ).

style_texture("dashed", dashed).
style_texture("dotted", dotted).
style_texture("solid",  solid).
style_texture("bold",   solid).
style_texture("invis",  invis).

setlinewidth(Str, W) :-
    string_concat("setlinewidth(", Rest, Str),
    string_concat(N, ")", Rest),
    number_string(W0, N),
    W is max(1, W0).

%!  font_flags(+Op, +S0, -S) is det.
%
%   xdot `t` op sets the text-flags bitmask (field `fontchar`) for the
%   next `T` op.  Bits: 1 bold, 2 italic, 4 underline, 8 superscript,
%   16 subscript, 32 strike-through, 64 overline.  XPCE supports
%   bold/italic/underline directly; the remainder are silently ignored.

font_flags(Op, gs(Fill,Pen,F,St,W,_), gs(Fill,Pen,F,St,W,Flags)) :-
    get_dict(fontchar, Op, Flags).


                 /*******************************
                 *              SHAPES          *
                 *******************************/

shape_op("E", filled).
shape_op("e", stroked).
shape_op("P", filled).
shape_op("p", stroked).
shape_op("L", stroked).
shape_op("B", stroked).
shape_op("b", filled).

shape(_, _, _, _, _, gs(_, _, _, invis, _, _)) => true.
shape("E", Dict, Fig, Ymax, Kind, S) => ellipse_op(Dict, Fig, Ymax, Kind, S).
shape("e", Dict, Fig, Ymax, Kind, S) => ellipse_op(Dict, Fig, Ymax, Kind, S).
shape("P", Dict, Fig, Ymax, Kind, S) => polygon_op(Dict, Fig, Ymax, closed, Kind, S).
shape("p", Dict, Fig, Ymax, Kind, S) => polygon_op(Dict, Fig, Ymax, closed, Kind, S).
shape("L", Dict, Fig, Ymax, Kind, S) => polygon_op(Dict, Fig, Ymax, open, Kind, S).
shape("B", Dict, Fig, Ymax, _, S)    => bspline_op(Dict, Fig, Ymax, stroked, S).
shape("b", Dict, Fig, Ymax, _, S)    => bspline_op(Dict, Fig, Ymax, stroked, S).

ellipse_op(Dict, Fig, Ymax, Kind, S) :-
    get_dict(rect, Dict, [Cx, Cy, Rx, Ry]),
    W is 2*Rx,
    H is 2*Ry,
    X is Cx - Rx,
    Y is Ymax - Cy - Ry,
    new(E, ellipse(W, H)),
    apply_paint(E, Kind, S),
    send(Fig, display, E, point(X, Y)).

polygon_op(Dict, Fig, Ymax, Close, Kind, S) :-
    get_dict(points, Dict, Pts),
    new(P, path),
    (   Close == closed
    ->  send(P, closed, @on)
    ;   true
    ),
    forall(member([X,Y0], Pts),
           ( Y is Ymax - Y0,
             send(P, append, point(X, Y))
           )),
    apply_paint(P, Kind, S),
    send(Fig, display, P).

%!  bspline_op(+Dict, +Fig, +Ymax, +Kind, +State) is det.
%
%   xdot B-spline: control polygon with n = 3k+1 points.
%   moveto(p0); for each triple (p1,p2,p3), cubic curve_to(p1,p2,p3).

bspline_op(Dict, Fig, Ymax, Kind, S) :-
    get_dict(points, Dict, Pts),
    maplist(flip_point(Ymax), Pts, XpcePts),
    XpcePts = [P0|Rest],
    bspline_beziers(Rest, P0, Fig, Kind, S).

flip_point(Ymax, [X,Y0], point(X,Y)) :-
    Y is Ymax - Y0.

bspline_beziers([C1,C2,E|T], Start, Fig, Kind, S) :-
    !,
    new(B, bezier_curve(Start, E, C1, C2)),
    apply_paint(B, Kind, S),
    send(Fig, display, B),
    bspline_beziers(T, E, Fig, Kind, S).
bspline_beziers([], _, _, _, _).


                 /*******************************
                 *              TEXT            *
                 *******************************/

%!  text_op(+Op, +Fig, +Ymax, +State) is det.
%
%   xdot gives the baseline point `pt`, an alignment, and dot's own
%   estimate of the rendered `width`.  We compare xpce's actual
%   `<-width` against dot's width:
%
%     * within 3 pixels — leave the text at its native font size.
%     * otherwise — swap in a proportionally smaller font, so
%       xpce's rendered width matches dot's.  A non-uniform CTM
%       transform doesn't work: pango-cairo computes glyph advances
%       at native metrics but scales the outlines through the CTM,
%       giving thin glyphs at native spacing.  A uniform font-size
%       shrink is the least-glitchy way to make the label fit dot's
%       box.

text_op(Op, Fig, Ymax, gs(_Fill, Pen, Font, _, _, Flags)) :-
    get_dict(pt, Op, [Xd, Yd]),
    get_dict(text, Op, Str),
    get_dict(align, Op, Align),
    get_dict(width, Op, DotW),
    text_font(Font, Flags, TFont0),
    new(T, text(Str, left, TFont0)),
    get(T, width, XpceW),
    fit_font(TFont0, Font, Flags, XpceW, DotW, TFont),
    (   TFont \== TFont0
    ->  send(T, font, TFont)
    ;   true
    ),
    (   Pen \== none
    ->  send(T, colour, Pen)
    ;   true
    ),
    (   Flags /\ 4 =\= 0
    ->  send(T, underline, @on)
    ;   true
    ),
    send(Fig, display, T),
    get(T, width, TW),
    text_center_at(Align, TW, TFont, Xd, Yd, Ymax, Cx, Cy),
    send(T, center, point(Cx, Cy)).

%!  fit_font(+TFont0, +BaseFont, +Flags, +XpceW, +DotW, -TFont) is det.
%
%   If xpce's rendered width differs from dot's designated width by
%   more than 3 pixels, return a font whose size has been scaled by
%   DotW/XpceW so the text renders to (approximately) DotW.  Otherwise
%   return TFont0 unchanged.

fit_font(TFont0, _, _, XpceW, DotW, TFont0) :-
    abs(XpceW - DotW) < 3, !.
fit_font(_, font(Family,_,Size0), Flags, XpceW, DotW, TFont) :-
    NewSize is Size0 * DotW / XpceW,
    text_font(font(Family, normal, NewSize), Flags, TFont).

text_center_at(Align, TW, Font, Xd, Yd, Ymax, Cx, Cy) :-
    get(Font, ascent, Ascent),
    get(Font, height, FH),
    align_x_offset(Align, TW, DX),
    Cx is Xd + DX,
    Cy is Ymax - Yd - Ascent + FH/2.

%!  text_font(+Font, +Flags, -TextFont) is det.
%
%   Return a font reflecting the bold/italic bits in Flags.  XPCE fonts
%   take `style` and `weight` separately, so bold+italic → style=italic
%   + weight=bold via the 4-arg font constructor.

text_font(font(Family, _, Size), Flags, TFont) :-
    text_style_weight(Flags, Style, Weight),
    new(TFont, font(Family, Style, Size, Weight)).

text_style_weight(Flags, italic, bold)   :- Flags /\ 3 =:= 3, !.
text_style_weight(Flags, italic, normal) :- Flags /\ 2 =\= 0, !.
text_style_weight(Flags, bold,   bold)   :- Flags /\ 1 =\= 0, !.
text_style_weight(_,     normal, normal).

align_x_offset("l", TW, DX) :- DX is  TW/2.
align_x_offset("c", _,  0).
align_x_offset("r", TW, DX) :- DX is -TW/2.


                 /*******************************
                 *             IMAGE            *
                 *******************************/

image_op(Op, Fig, Ymax) :-
    get_dict(pt, Op, [X, Yd]),
    get_dict(size, Op, [W, H]),
    get_dict(name, Op, Name),
    Y is Ymax - Yd - H,
    atom_string(Atom, Name),
    catch(
        ( new(BM, bitmap(image(Atom))),
          send(BM, size, size(W, H)),
          send(Fig, display, BM, point(X, Y))
        ),
        _,
        true).                       % missing images: quietly skip


                 /*******************************
                 *              PAINT           *
                 *******************************/

%!  apply_paint(+Graphical, +Kind, +State) is det.
%
%   Kind is `filled` (uppercase xdot op  —   fill  *and* stroke with the
%   current pen) or `stroked` (lowercase —   stroke only). In both cases
%   the stroke uses the current pen colour,  width and texture; a `none`
%   colour is skipped.

apply_paint(G, filled, gs(Fill, Pen, _, Style, Width, _)) :-
    apply_fill(G, Fill),
    apply_stroke(G, Pen, Style, Width).
apply_paint(G, stroked, gs(_, Pen, _, Style, Width, _)) :-
    apply_stroke(G, Pen, Style, Width).

apply_fill(_, none) :- !.
apply_fill(G, Fill) :- send(G, fill, Fill).

apply_stroke(G, none, _, _) :-
    !,
    send(G, pen, 0).
apply_stroke(G, Pen, Style, Width) :-
    send(G, colour, Pen),
    send(G, pen, Width),
    texture(Style, Tex),
    (   Tex \== @default
    ->  send(G, texture, Tex)
    ;   true
    ).

texture(dashed, dashed).
texture(dotted, dotted).
texture(solid,  @default).
texture(invis,  @default).
