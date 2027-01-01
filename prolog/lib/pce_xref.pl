/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        wielemak@science.uva.nl
    WWW:           http://www.swi-prolog.org/packages/xpce/
    Copyright (c)  2006-2022, University of Amsterdam
                              SWI-Prolog Solutions b.v.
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

:- module(pce_xref_gui,
          [ gxref/0,
            xref_file_imports/2,        % +File, -Imports
            xref_file_exports/2         % +File, -Exports
          ]).
:- use_module(pce).
:- use_module(pane_frame).
:- use_module(tabbed_window).
:- use_module(toolbar).
:- use_module(pce_util).
:- use_module(library(pce_theme), [theme_colours/1]).

:- theme_colours([ xref_node_background   = grey80,
                   xref_node_foreground   = black,
                   xref_predicate         = dark_green,
                   xref_autoload          = navy_blue,
                   xref_global            = navy_blue,
                   xref_undefined         = red,
                   xref_not_called        = red,
                   xref_header_foreground = black,
                   xref_header_background = khaki1
                 ]).
:- autoload(library(swi_ide), [prolog_ide/1]).
:- use_module(pce_toc).
:- use_module(pce_arm).
:- use_module(dragdrop).
:- use_module(pce_prolog_xref).
:- use_module(library(prolog_xref)).
:- use_module(find_file).
:- use_module(xdot, []).
:- use_module(graphviz_graph, [graphviz_graph_display/2]).
:- use_module(swi/pce_call_graph,
              [call_graph_model/3, predicate_tip/3, tip_graphical/2]).
:- autoload(library(apply),
            [foldl/4, foldl/5, maplist/3, maplist/4, exclude/3]).
:- autoload(library(pairs), [group_pairs_by_key/2]).
:- autoload(library(varnumbers), [varnumbers/2]).
:- pce_global(@finder, new(finder)).
:- autoload(library(readutil), [read_file_to_string/3]).
:- use_module(tabular).
:- use_module(pce_filter_item, []).
:- use_module(prolog_predicate, []).        % class prolog_predicate
:- use_module(library(lists)).
:- use_module(library(autowin)).
:- use_module(library(broadcast)).
:- use_module(library(prolog_source)).
:- require([ auto_call/1,
	     edit/1,
	     exists_file/1,
	     (\=)/2,
	     call_cleanup/2,
	     file_base_name/2,
	     file_directory_name/2,
	     portray_clause/2,
	     term_to_atom/2,
	     time_file/2,
	     absolute_file_name/3,
	     atomic_list_concat/3,
	     file_name_extension/3,
	     format_time/3,
	     maplist/3,
	     strip_module/3,
	     xref_called/4,
             head_name_arity/3
	   ]).

:- multifile
    gxref_called/2.

gxref_version('1.0').


setting_menu([ warn_autoload,
               warn_not_called,
               hide_system_files,
               hide_config_files
             ]).

%   setting(+Name, ?Value) is semidet.
%
%   Value (`true` or `false`) is the value of the class variable Name of
%   class xref_tool.

setting(Name, Value) :-
    get(class(xref_tool), class_variable, Name, CV),
    get(CV, value, PceVal),
    pce_to_prolog_bool(PceVal, Value).

/** <module> Cross-referencer front-end

XPCE based font-end of the Prolog cross-referencer.  Tasks:

        * Cross-reference currently loaded program              OK
        * Generate module-dependency graph                      OK
        * Information on
                - Syntax and other encountered errors
                - Export/Import relation between modules        OK
                - Undefined predicates                          OK
                - Unused predicates                             OK
        * Summary information
                - Syntax and other encountered errors
                - Exports never used (not for libs!)
                - Undefined predicates
                - Unused predicates
        * Export module import and export header
                - Using require/1
                - Using use_module/1
                - Using use_module/2                            OK
                - Export header for non-module files            OK

@bug    Tool produces an error if a file that has been xref'ed is
        deleted.  Paulo Moura.
@see    library(prolog_xref) holds the actual data-collection.
*/

%!  gxref
%
%   Start graphical cross-referencer on loaded program.  The GUI
%   is started in the XPCE thread.

gxref :-
    prolog_ide(xref).


/* The cross-referencer as a pane.

It used to be a frame of its own, holding the filter, two tabbed windows
-- the browsers on the left and the workspaces on the right -- a menu bar
and a reporter.  It is a `tool_pane' now -- see library(pane_frame) -- so
it drops into a tab of any window of the IDE, and its menu goes on the
bar of whatever window it ends up in.
*/

:- pce_begin_class(xref_tool, tool_pane,
                   "GUI for the Prolog cross-referencer").

class_variable(pane_icon, name*, 'ide/tools/xref.svg',
               "Image shown on my tab").

class_variable(warn_autoload,      bool, @off,
               "Warn about predicates that are autoloaded or global").
class_variable(warn_not_called,    bool, @on,
               "Warn about predicates that are not called").
class_variable(hide_system_files,  bool, @on,
               "Hide the files of the system libraries").
class_variable(hide_config_files,  bool, @on,
               "Hide the user's configuration files").

initialise(F) :->
    send_super(F, initialise, xref),
    send(F, append_window, new(FilterDialog, xref_filter_dialog)),
    send(F, append_window, new(BrowserTabs, xref_browser_tabs),
         FilterDialog, below),
    send(F, append_window, new(WSTabs, xref_workspace_tabs), BrowserTabs,
         right),
    send(BrowserTabs, name, browsers),
    send(BrowserTabs, hor_shrink, 10),
    send(BrowserTabs, hor_stretch, 10),
    send(WSTabs, name, workspaces),
    send_list([BrowserTabs, WSTabs], label_popup, F?tab_popup),
    send_list(BrowserTabs,
              [ append(new(xref_file_tree), files),
                append(new(xref_predicate_browser), predicates)
              ]),
    send_list(WSTabs,
              [ append(new(xref_depgraph), dependencies)
              ]).

tab_popup(_F, P:popup) :<-
    "Popup for tab labels"::
    new(P, popup),
    send_list(P, append,
              [ menu_item(close, message(@arg1, destroy)),
                menu_item(detach, message(@arg1, untab))
              ]).

                 /*******************************
                 *             PANE             *
                 *******************************/

pane_label(_F, Label:name) :<-
    "What my tab is called"::
    Label = 'Cross-referencer'.

menu_bar_key(_F, Key:name) :<-
    "Every cross-referencer asks for the same menu bar"::
    Key = xref.

%       One popup of my own rather than items on the menus of the window:
%       refreshing and what to analyse are about the tool, not about the
%       window it happens to be in.

fill_menu_bar(F, MD:tool_dialog) :->
    "Put my menu on the bar of the window I am in"::
    get(MD, popup, xref, @on, Popup),
    send(Popup, append, menu_item(refresh, message(F, update))),
    send(Popup, append,
         new(Settings, popup(settings,
                             message(F, setting, @arg1, @arg2)))),
    send(Settings, show_current, @on),
    send(Settings, multiple_selection, @on),
    send(Settings, update_message,
         message(F, update_setting_menu, @receiver)),
    send(Popup, append, menu_item(about, message(F, about))).

about(F) :->
    gxref_version(Version),
    send(@display, inform, F, "Cross-referencer",
         'SWI-Prolog cross-referencer version %s\n\c
         By Jan Wielemaker', Version).

:- pce_group(parts).

workspace(F, Which:name, Create:[bool], Expose:bool, WS:window) :<-
    "Find named workspace"::
    tabbed(F, workspaces, Tabs),
    (   get(Tabs, member, Which, WS)
    ->  true
    ;   Create == @on
    ->  workspace_term(Which, New),
        new(WS, New),
        send(WS, name, Which),
        send(Tabs, append, WS),
        send(WS, update)
    ),
    (   Expose == @on
    ->  send(Tabs, on_top, WS?name)
    ;   true
    ).

workspace_term(dependencies, xref_depgraph).
workspace_term(structure,    xref_structure).
workspace_term(file_details, prolog_file_info).
workspace_term(header,    xref_view).

%   workspace_icon(?Which, ?File)
%
%   The icon of the tab of a workspace.

workspace_icon(dependencies, 'ide/xref/dependencies.svg').
workspace_icon(structure,    'ide/xref/call_graph.svg').
workspace_icon(file_details, 'ide/xref/file_details.svg').
workspace_icon(header,       'ide/xref/header.svg').

browser(F, Which:name, Browser:browser) :<-
    "Find named browser"::
    tabbed(F, browsers, Tabs),
    get(Tabs, member, Which, Browser).

update(F) :->
    "Update all windows"::
    (   current_prolog_flag(threads, true)
    ->  thread_create(xref_all(F), _, [detached(true)])
    ;   xref_all(F)
    ).

update_browsers(F) :->
    "Update the browsers"::
    tabbed(F, browsers, Tabs),
    send(Tabs?members, for_some,
         message(@arg1, update)),
    tabbed(F, workspaces, WSs),
    send(WSs?members, for_some,
         message(@arg1, update)).

xref_all(F) :-
    forall(dep_source(File),
           xref_file(F, File)),
    object(F),
    !,
    in_pce_thread(send(F, update_browsers)).
xref_all(_).                                          % Cancelled

xref_file(F, File:name) :->
    "Method version to update the xref data for File"::
    xref_file(F, File).

xref_file(F, File) :-
    object(F),                                        % Verify the window is not closed.
    (   xref_done(File, Time),
        catch(time_file(File, Modified), _, fail),
        Modified == Time
    ->  true
    ;   in_pce_thread(send(F, report, progress, 'XREF %s', File)),
        xref_source(File, [silent(true)]),
        in_pce_thread(send(F, report, done))
    ).

:- pce_group(actions).


drop_workspace(F, Obj:object) :->
    "Handle a file or directory dropped on the workspaces"::
    (   send(Obj, instance_of, xref_directory_text)
    ->  get(F, workspace, dependencies, @on, @on, G),
        send(G, drop, Obj, G?visible?center)
    ;   send(Obj, instance_of, xref_file_text)
    ->  get(Obj, path, File),
        send(F, file_details, File)
    ).

add_module_headers(F, Files:chain) :->
    "Add a module header to the files of Files that are not modules"::
    chain_list(Files, List0),
    forall(member(File, List0), xref_file(F, File)),
    exclude(is_module_file, List0, List),
    length(List, N),
    (   N =:= 0
    ->  send(F, report, warning, 'No non-module files')
    ;   (   List = [One]
        ->  format(string(Question), 'Add a module header to ~w?', [One])
        ;   format(string(Question),
                   'Add a module header to ~D non-module files?', [N])
        ),
        send(@display, confirm, F, Question)
    ->  maplist(module_header_text, List, Headers),
        maplist(add_header_to_file, List, Headers),
        forall(member(File, List), xref_file(F, File)),
        send(F, update_browsers),
        send(F, report, status,
             'Added module header to %d files; reload them to make them \c
              modules', N)
    ;   true
    ).

file_structure(F, File:name, View:[{structure,overview,sccs}],
               Mark:[prolog]) :->
    "Show the call graph of File and mark a predicate"::
    get(F, workspace, structure, @on, @on, Window),
    send(Window, file, File, View, Mark).

predicate_graph(F, File:name, PI:prolog) :->
    "Show the callers and callees of PI in the call graph of File"::
    get(F, workspace, structure, @on, @on, Window),
    send(Window, file, File, structure),
    send(Window, show_focus, PI).

file_details(F, File:name) :->
    "Show the details of File"::
    get(F, workspace, file_details, @on, @on, Window),
    send(Window, file, File),
    broadcast(xref_refresh_file(File)).

file_header(F, File:name) :->
    "Create import/export header"::
    get(F, workspace, header, @on, @on, View),
    send(View, file_header, File).

:- pce_group(settings).

update_setting_menu(_F, Popup:popup) :->
    "Show the settings with the values they have now"::
    send(Popup, clear),
    setting_menu(Entries),
    (   member(Name, Entries),
        setting(Name, Value),
        send(Popup, append, new(MI, menu_item(Name))),
        (   Value == true
        ->  send(MI, selected, @on)
        ;   true
        ),
        fail ; true
    ).

setting(F, S:name, PceVal:bool) :->
    "Update setting and redo analysis"::
    send(class(xref_tool), class_variable_value, S, PceVal),
    send(F, update).

pce_to_prolog_bool(@on, true).
pce_to_prolog_bool(@off, false).

:- pce_end_class(xref_tool).

:- multifile
    pce_preferences:preferences/2.

%   The preferences a user may want to change for the cross-referencer.
%   See library(pce_preferences) and the class variable editor.

pce_preferences:preferences(xref_tool,
    [ xref_tool            - [ warn_autoload, warn_not_called,
                               hide_system_files, hide_config_files
                             ],
      xref_predicate_text  - [ colour, colour_autoload, colour_global,
                               colour_undefined, colour_not_called
                             ],
      xref_depgraph        - [ engine, node_background, node_colour ],
      prolog_file_info     - [ header_colour, header_background ]
    ]).

%!  tabbed(+Tool, +Which, -Tabs) is semidet.
%
%   The tabbed window of Tool with that name.  Not `tool_pane <-window',
%   which asks by class.  Nor <-member, which on a tabbed_window -- and
%   the tool is one -- answers the window of a named tab.

tabbed(F, Which, Tabs) :-
    get(F, members, Windows),
    get(Windows, find, and(message(@arg1, instance_of, tabbed_window),
                           @arg1?name == Which), Tabs).


%   The workspaces can be closed and are created again when needed (see
%   xref_tool <-workspace).  Dropping a file or directory on a workspace
%   that does not take it itself shows the details of the file or the
%   dependencies of the files in the directory.

:- pce_begin_class(xref_workspace_tabs, tabbed_window,
                   "Workspaces of the cross-referencer").

new_tab(_W, Window:window, Label:[name], Tab:tab) :<-
    "Create a tab that can be closed"::
    new(Tab, window_tab(Window, Label)),
    send(Tab, closable, @on),
    (   get(Window, name, Which),
        workspace_icon(Which, File)
    ->  send(Tab, icon, image(File))
    ;   true
    ).

drop(W, Obj:object) :->
    "Show a file's details or a directory's dependencies"::
    xref_tool(W, Tool),
    send(Tool, drop_workspace, Obj).

preview_drop(W, Obj:object*) :->
    "Tell what a drop does"::
    (   Obj == @nil
    ->  send(W, report, status, '')
    ;   send(Obj, instance_of, xref_file_text)
    ->  send(W, report, status, 'Show details of %s', Obj?path)
    ;   send(Obj, instance_of, xref_directory_text)
    ->  send(W, report, status, 'Show dependencies of %s', Obj?path)
    ;   true
    ).

:- pce_end_class(xref_workspace_tabs).

%!  xref_tool(+Object, -Tool) is semidet.
%
%   The cross-referencer a graphical of it belongs to.  It used to be
%   <-frame; the frame is a window of the IDE now, so the tool is the
%   pane the graphical is in rather than the window around it.

xref_tool(Obj, Tool) :-
    get(Obj, container, xref_tool, Tool).


                 /*******************************
                 *            WORKSPACE         *
                 *******************************/

:- pce_begin_class(xref_depgraph, xdot_window,
                   "Workspace showing the dependencies between files").

/* The dependency view shows files and the predicates they import from
each other.  It is a graph laid out by graphviz (see library(xdot) and
library(graphviz_graph)): the nodes are the files, labelled by their
base name, and an edge from one file to another tells how many
predicates the second imports from the first.  Clicking the edge shows
these predicates.  The graph is drawn again each time a file is added
or removed.

The user can move the files.  Graphviz then routes the edges again.
From then on, the graph is in "manual" mode: the files keep their
places when files are added or removed, and the files that are added
are placed around them using neato.  Choosing a layout engine or
"Layout again" lays out the whole graph again.
*/

variable(files,  prolog, get, "Files shown, in the order added").
variable(ids,    prolog, get, "Id-File pairs of the nodes").
variable(engine, name,   get, "Graphviz layout engine").
variable(places, prolog, get, "File-point(X,Y) of moved graphs, else []").

class_variable(renderer, {xdot,graphicals}, graphicals,
               "Draw the graph as graphviz does or with own graphicals").
class_variable(engine, {dot,neato,fdp,sfdp,circo,twopi}, dot,
               "Graphviz engine that lays out the graph").
class_variable(node_background, colour, xref_node_background,
               "Background of a file").
class_variable(node_colour,     colour, xref_node_foreground,
               "Colour of the name of a file").

engines([dot, neato, fdp, sfdp, circo, twopi]).

initialise(W) :->
    send_super(W, initialise, @default, dependencies),
    send(W, name, dependencies),        % the workspace name, see ->on_top
    send(W, slot, files, []),
    send(W, slot, ids, []),
    send(W, slot, places, []),
    get(W, class_variable_value, engine, Engine),
    send(W, slot, engine, Engine),
    get(W, xdot, X),
    send(X, movable_nodes, @on),
    send(X, node_moved, message(W, node_moved, @arg1)),
    send(X, node_clicked, message(W, details, @arg1)),
    send(X, edge_popup, new(EP, popup(called_by))),
    send(EP, update_message, message(W, fill_edge_popup, @receiver, @arg1)),
    send(X, node_popup, new(NP, popup)),
    send_list(NP, append,
              [ menu_item(edit, message(W, edit, @arg1)),
                menu_item(details, message(W, details, @arg1)),
                menu_item(show_file_call_graph_summary,
                          message(W, call_graph_summary, @arg1)),
                gap,
                menu_item(show_exports,
                          message(W, show_import_exports, @arg1, export)),
                menu_item(show_imports,
                          message(W, show_import_exports, @arg1, import)),
                gap,
                menu_item(hide, message(W, hide, @arg1))
              ]),
    send(W, popup, new(P, popup)),
    get(W, export_popup, Export),
    engines(Engines),
    new(Layout, popup(layout, message(W, engine, @arg1))),
    send(Layout, show_current, @on),
    send(Layout, update_message,
         message(Layout, selection, W?engine)),
    forall(member(E, Engines), send(Layout, append, menu_item(E))),
    send_list(P, append,
              [ Layout,
                menu_item(layout_again, message(W, layout_again)),
                gap,
                menu_item(view_whole_project, message(W, show_project)),
                gap,
                menu_item(clear, message(W, clear_graph)),
                gap,
                Export
              ]).

update(W) :->
    "Show the graph, or how to fill it if it is empty"::
    send(W, render).

render(W) :->
    "Lay out and display the graph"::
    get(W, files, Files),
    get(W, xdot, X),
    (   get(W, member, intro_text, Intro)
    ->  send(Intro, destroy)
    ;   true
    ),
    (   Files == []
    ->  send(X, clear, destroy),
        send(W, slot, ids, []),
        send(W, display,
             new(T, text('Drag files or directories to the dependency \c
                          view\nor use the background menu to show the \c
                          whole project')),
             point(10,10)),
        send(T, name, intro_text),
        send(T, colour, grey50)
    ;   numbered_files(Files, 0, Ids),
        send(W, slot, ids, Ids),
        get(W, places, Places),
        layout_engine(W, Files, Places, Engine),
        send(X, engine, Engine),
        depgraph_term(W, Engine, Ids, Graph),
        graphviz_graph_display(X, Graph),
        (   Places == []
        ->  true
        ;   send(W, record_places)      % also those of the new files
        ),
        send(W, fit)
    ).

%   layout_engine(+Window, +Files, +Places, -Engine)
%
%   The engine to lay out Files.  If the user moved files, all files
%   with a place keep it: if all have one, graphviz only routes the
%   edges, else neato places the others around them.

layout_engine(W, _, [], Engine) :-
    !,
    get(W, engine, Engine).
layout_engine(_, Files, Places, Engine) :-
    (   forall(member(F, Files), memberchk(F-_, Places))
    ->  Engine = nop2
    ;   Engine = neato
    ).

numbered_files([], _, []).
numbered_files([F|T0], I, [Id-F|T]) :-
    format(atom(Id), 'f~d', [I]),
    I1 is I+1,
    numbered_files(T0, I1, T).

depgraph_term(W, Engine, Ids, graph(Options, Nodes, Edges)) :-
    get(W, places, Places),
    get(W, class_variable_value, node_background, BG),
    get(W, class_variable_value, node_colour, FG),
    get(BG, hex, Fill),
    get(FG, hex, Text),
    (   Engine == dot
    ->  GAttrs = [rankdir='LR', nodesep=0.25, ranksep=0.8]
    ;   Places \== []                  % removing overlap moves fixed nodes
    ->  GAttrs = [splines=true]
    ;   GAttrs = [overlap=false, splines=true]
    ),
    Options = [ graph(GAttrs),
                node([ shape=box, style='filled,rounded',
                       fillcolor=Fill, fontcolor=Text, color=Text,
                       fontname='Helvetica-Bold'
                     ]),
                edge([ color='#4060a0', fontcolor='#4060a0',
                       arrowsize=0.7
                     ])
              ],
    findall(node(Id, [label=Base, tooltip=Tip|Pos]),
            ( member(Id-File, Ids),
              file_base_name(File, Base),
              file_tooltip(File, Tip),
              (   memberchk(File-Point, Places)
              ->  Pos = [pos=Point]
              ;   Pos = []
              )
            ), Nodes),
    findall(edge(EId, IId, [label=Label, tooltip=ETip]),
            ( member(EId-Exporter, Ids),
              member(IId-Importer, Ids),
              export_link(Exporter, Importer, Callables),
              length(Callables, N),
              format(string(Label), '~D', [N]),
              file_base_name(Exporter, EBase),
              file_base_name(Importer, IBase),
              format(string(ETip),
                     '~w uses ~D predicates of ~w\n(right-click to show them)',
                     [IBase, N, EBase])
            ), Edges).

%   The tooltip of a file: its full path and its name relative to a
%   path alias, such as library(lists).

file_tooltip(File, Tip) :-
    (   file_name_on_path(File, Spec),
        Spec \== File
    ->  format(string(Tip), '~w\n~q', [File, Spec])
    ;   format(string(Tip), '~w', [File])
    ).

node_file(W, Node:xdot_node, File:name) :<-
    "File shown by Node"::
    get(Node, name, Id),
    get(W, ids, Ids),
    memberchk(Id-File, Ids).

engine(W, Engine:name) :->
    "Lay out using another graphviz engine"::
    send(W, slot, engine, Engine),
    send(W, layout_again).

layout_again(W) :->
    "Forget where the user moved files and lay out the graph again"::
    send(W, slot, places, []),
    send(W, render).

node_moved(W, _Node:graphviz_node) :->
    "The user moved a file: keep all files where they are"::
    send(W, record_places).

record_places(W) :->
    "Remember where all files are"::
    get(W, ids, Ids),
    get(W, xdot, X),
    findall(File-point(CX, CY),
            ( member(Id-File, Ids),
              get(X, member, Id, Node),
              get(Node?area, center, point(CX, CY))
            ), Places),
    send(W, slot, places, Places).

:- pce_group(content).

show_project(W) :->
    "Show all files of the project"::
    findall(S, dep_source(S), Sources),
    send(W, slot, files, Sources),
    send(W, slot, places, []),
    send(W, render).

clear_graph(W) :->
    "Remove all files"::
    send(W, slot, files, []),
    send(W, slot, places, []),
    send(W, render).

add_files(W, Files:prolog, Create:[bool|{always}]) :->
    "Add Files and draw the graph again"::
    default(Create, @on, C),
    get(W, files, Old),
    foldl(add_file(C), Files, Old, New),
    (   New == Old
    ->  send(W, report, status, 'No files added')
    ;   send(W, slot, files, New),
        length(Old, N0),
        length(New, N),
        Added is N-N0,
        send(W, report, status, '%d files added', Added),
        send(W, render)
    ).

add_file(Create, File, Files0, Files) :-
    (   memberchk(File, Files0)
    ->  Files = Files0
    ;   (   Create == @on
        ->  dep_source(File)
        ;   Create == always
        )
    ->  append(Files0, [File], Files)
    ;   Files = Files0
    ).

append(W, File:name, Create:[bool|{always}]) :->
    "Add File.  If Create == always also if a system file"::
    send(W, add_files, [File], Create).

hide(W, Node:xdot_node) :->
    "Remove the file of Node"::
    get(W, node_file, Node, File),
    get(W, files, Files0),
    delete(Files0, File, Files),
    send(W, slot, files, Files),
    send(W, render).

show_import_exports(W, Node:xdot_node, Which:{import,export}) :->
    "Add the files that import from or export to the file of Node"::
    get(W, node_file, Node, File),
    (   Which == export
    ->  findall(I, export_link(File, I, _), Files)
    ;   findall(E, export_link(E, File, _), Files)
    ),
    send(W, add_files, Files).

:- pce_group(actions).

edit(W, Node:xdot_node) :->
    "Edit the file of Node"::
    get(W, node_file, Node, File),
    auto_call(edit(file(File))).

call_graph_summary(W, Node:xdot_node) :->
    "Show the call graph summary of the file of Node"::
    get(W, node_file, Node, File),
    xref_tool(W, Tool),
    send(Tool, file_structure, File, overview).

details(W, Node:xdot_node) :->
    "Show the details of the file of Node"::
    get(W, node_file, Node, File),
    xref_tool(W, Tool),
    send(Tool, file_details, File).

fill_edge_popup(W, Popup:popup, Edge:xdot_edge) :->
    "Fill the popup of Edge with the predicates it stands for"::
    get(Edge, tail, TailId),
    get(Edge, head, HeadId),
    get(W, ids, Ids),
    memberchk(TailId-Exporter, Ids),
    memberchk(HeadId-Importer, Ids),
    export_link(Exporter, Importer, Callables),
    send(Popup, clear),
    fill_callables_popup(Popup, Exporter, Importer, Callables).

:- pce_group(dragdrop).

drop(G, Obj:object, _Pos:point) :->
    "Drop a file or the files of a directory on the graph"::
    (   send(Obj, instance_of, xref_file_text)
    ->  get(Obj, path, File),
        send(G, add_files, [File], always)
    ;   send(Obj, instance_of, xref_directory_text)
    ->  get(Obj, files, Files),
        chain_list(Files, List),
        send(G, add_files, List, always)
    ).

preview_drop(G, Obj:object*, _Pos:point) :->
    "Show preview of drop"::
    (   Obj == @nil
    ->  send(G, report, status, '')
    ;   send(Obj, instance_of, xref_file_text)
    ->  get(Obj, path, File),
        get(Obj, string, Label),
        get(G, files, Files),
        (   memberchk(File, Files)
        ->  send(G, report, status, '%s: already in graph', Label)
        ;   send(G, report, status, 'Add %s to graph', Label)
        )
    ;   send(Obj, instance_of, xref_directory_text)
    ->  get(Obj, path, Path),
        send(G, report, status, 'Add files from directory %s', Path)
    ).

:- pce_end_class(xref_depgraph).


/* The structure workspace shows the predicates of a file and the calls
between them, using library(swi/pce_call_graph).  A file with many
predicates is shown as an overview: a predicate that can only be
reached through another is part of its group.
*/

:- pce_begin_class(xref_structure, call_graph_window,
                   "Workspace showing the internal structure of a file").

variable(file, name*, get, "File shown").

class_variable(overview_above, int, 40,
               "Files with more predicates are shown as an overview").

initialise(W) :->
    send_super(W, initialise),
    send(W, slot, file, @nil).

%   This is also called if the analysis that is started when the tool is
%   opened completes.  The user may be using this window by then.

update(W) :->
    "Show the structure of the file again, keeping the view"::
    (   get(W, file, File),
        File \== @nil
    ->  get(W, shown, Shown),
        get(W, marked, Marked),
        send(W, load_call_graph, File),
        ignore(send(W, mark, Marked)),
        (   can_show(Shown, W)
        ->  send(W, show, Shown)
        ;   send(W, show_default)
        )
    ;   true
    ).

can_show(focus(PI), W) =>
    get(W, model, Model),
    memberchk(PI, Model.vertices).
can_show(Shown, _) =>
    Shown \== (-).

file(W, File:name, View:[{structure,overview,sccs}], Mark:[prolog]) :->
    "Show the call graph of File; by default the summary of a big file"::
    send(W, load_call_graph, File),
    (   Mark == @default
    ->  Marked = true
    ;   send(W, mark, Mark)
    ->  Marked = true
    ;   Marked = false
    ),
    (   View == @default
    ->  send(W, show_default)
    ;   send(W, show, View)
    ),
    file_base_name(File, Base),
    (   Marked == true
    ->  get(W, model, Model),
        length(Model.vertices, N),
        send(W, report, status, '%s: %d predicates', Base, N)
    ;   format(string(Label), '~q', [Mark]),
        send(W, report, warning, '%s is not in the call graph of %s',
             Label, Base)
    ).

load_call_graph(W, File:name) :->
    "Get the call graph of File"::
    send(W, slot, file, File),
    call_graph_model([files(File)], [auto_table(false)], Model),
    send(W, model, Model).

show_default(W) :->
    "Show the summary of a big file and the full graph otherwise"::
    get(W, model, Model),
    length(Model.vertices, N),
    get(W, class_variable_value, overview_above, Max),
    (   N > Max
    ->  send(W, show, overview)
    ;   send(W, show, structure)
    ).

show(W, Show:prolog) :->
    "Show a view and tell the file and view on my tab"::
    send_super(W, show, Show),
    (   get(W, file, File),
        File \== @nil,
        get(W, container, window_tab, Tab)
    ->  file_base_name(File, Base),
        view_text(Show, Text),
        format(atom(Label), '~w: ~w', [Base, Text]),
        send(Tab, label, Label)
    ;   true
    ).

view_text(structure, 'call graph') :- !.
view_text(overview,  summary) :- !.
view_text(sccs,      recursion) :- !.
view_text(focus(_:PI), Text) :- !,
    format(atom(Text), '~q', [PI]).
view_text(_, 'call graph').

drop(W, Obj:object) :->
    "Show the structure of a dropped file"::
    send(Obj, instance_of, xref_file_text),
    get(Obj, path, File),
    send(W, file, File).

:- pce_end_class(xref_structure).

%!  callables_popup(+ExportFile, +ImportFile, +Callables, -Popup) is det.
%!  fill_callables_popup(+Popup, +ExportFile, +ImportFile, +Callables) is det.
%
%   Popup shows the predicates Callables that ImportFile imports from
%   ExportFile.  Each has a sub menu to edit its definition or the
%   predicates in ImportFile that call it.

callables_popup(ExportFile, ImportFile, Callables, P) :-
    new(P, popup(called_by)),
    fill_callables_popup(P, ExportFile, ImportFile, Callables).

fill_callables_popup(P, ExportFile, ImportFile, Callables) :-
    send(P, message,
         message(@prolog, edit_io_callable, ExportFile, ImportFile, @arg1)),
    sort_callables(Callables, Sorted),
    forall(member(C, Sorted),
           append_io_callable(P, ImportFile, ExportFile, C)).

%!  append_io_callable(+Popup, +ImportFile, +ExportFile, +Callable)

append_io_callable(P, ImportFile, ExportFile, Callable) :-
    callable_to_label(Callable, Label),
    send(P, append, new(MI, menu_item(@nil, @default, Label))),
    send(MI, popup, new(P2, popup)),
    send(P2, append,
         menu_item(prolog('<definition>'(Callable)),
                   @default, definition?label_name)),
    send(P2, append, gap),
    qualify_from_file(Callable, ExportFile, QCall),
    findall(By, used_in(ImportFile, QCall, By), ByList0),
    sort_callables(ByList0, ByList),
    forall(member(C, ByList),
           ( callable_to_label(C, CLabel),
             send(P2, append, menu_item(prolog(C), @default, CLabel)))).

:- public edit_io_callable/3.

edit_io_callable(ExportFile, ImportFile, Callable) :-
    (   Callable = '<definition>'(Def)
    ->  edit_callable(Def, ExportFile)
    ;   edit_callable(Callable, ImportFile)
    ).



%!  export_link(+ExportingFile, -ImportingFile, -Callables) is det.
%!  export_link(-ExportingFile, +ImportingFile, -Callables) is det.
%
%   Callables are exported from ExportingFile to ImportingFile.

export_link(ExportFile, ImportingFile, Callables) :-
    setof(Callable,
          export_link_1(ExportFile, ImportingFile, Callable),
          Callables0),
    sort_callables(Callables0, Callables).


export_link_1(ExportFile, ImportFile, Callable) :-       % module export
    nonvar(ExportFile),
    xref_module(ExportFile, Module),
    !,
    (   xref_exported(ExportFile, Callable),
        xref_defined(ImportFile, Callable, imported(ExportFile)),
        xref_called(ImportFile, Callable)
    ;   defined(ExportFile, Callable),
        single_qualify(Module:Callable, QCall),
        xref_called(ImportFile, QCall)
    ),
    ImportFile \== ExportFile,
    atom(ImportFile).
export_link_1(ExportFile, ImportFile, Callable) :-      % Non-module export
    nonvar(ExportFile),
    !,
    defined(ExportFile, Callable),
    xref_called(ImportFile, Callable),
    atom(ImportFile),
    ExportFile \== ImportFile.
export_link_1(ExportFile, ImportFile, Callable) :-      % module import
    nonvar(ImportFile),
    xref_module(ImportFile, Module),
    !,
    xref_called(ImportFile, Callable),
    (   xref_defined(ImportFile, Callable, imported(ExportFile))
    ;   single_qualify(Module:Callable, QCall),
        QCall = M:G,
        (   defined(ExportFile, G),
            xref_module(ExportFile, M)
        ;   defined(ExportFile, QCall)
        )
    ),
    ImportFile \== ExportFile,
    atom(ExportFile).
export_link_1(ExportFile, ImportFile, Callable) :-      % Non-module import
    xref_called(ImportFile, Callable),
    \+ (  xref_defined(ImportFile, Callable, How),
          How \= imported(_)
       ),
                                    % see also undefined/2
    (   xref_defined(ImportFile, Callable, imported(ExportFile))
    ;   defined(ExportFile, Callable),
        \+ xref_module(ExportFile, _)
    ;   Callable = _:_,
        defined(ExportFile, Callable)
    ;   Callable = M:G,
        defined(ExportFile, G),
        xref_module(ExportFile, M)
    ).


                 /*******************************
                 *             FILTER           *
                 *******************************/

:- pce_begin_class(xref_filter_dialog, dialog,
                   "Show filter options").

class_variable(border, size, size(0,0)).

variable(tree_outdated, bool := @off, both,
         "The filter changed while the predicates were on top").

initialise(D) :->
    send_super(D, initialise),
    send(D, hor_stretch, 100),
    send(D, hor_shrink, 100),
    send(D, name, filter_dialog),
    send(D, append,
         filter_item(filter_on_filename,
                     message(D, filter_file_name, @arg1))).

%   The grip of the pane may be in my top right corner (see `tool_pane
%   ->place_grip'), so the filter, which stretches to my right edge,
%   stops short of it.

resize(D) :->
    get(D, visible, area(_, _, W0, H)),
    (   get(D?fixed_graphicals, find,
            and(message(@arg1, instance_of, split_handle),
                @arg1?displayed == @on), Grip)
    ->  get(Grip?area, width, GW),
        W is W0 - GW - 4
    ;   W = W0
    ),
    send(D, layout, size(W, H)).

filter_file_name(D, Filter:regex*) :->
    "Only show files or predicates whose name matches Filter"::
    xref_tool(D, Tool),
    get(Tool, browser, predicates, PL),
    send(PL, filter_predicates, Filter),
    (   predicates_on_top(Tool)
    ->  send(D, tree_outdated, @on)
    ;   get(Tool, browser, files, Tree),
        send(D, tree_outdated, @off),
        send(Tree, filter_file_name, Filter)
    ).

%   The file tree is filtered only while it is on top, as filtering it
%   collapses it.  Bringing it back on top applies a filter that changed
%   in the meantime.

browser_on_top(D, Browser:window) :->
    "Label the filter after the browser on top"::
    get(D, member, filter_on_filename, Item),
    (   send(Browser, instance_of, xref_predicate_browser)
    ->  send(Item, label, 'Filter on predicate:')
    ;   send(Item, label, 'Filter on filename:'),
        (   get(D, tree_outdated, @on)
        ->  send(Item, apply_filter)
        ;   true
        )
    ).

predicates_on_top(Tool) :-
    tabbed(Tool, browsers, Tabs),
    get(Tabs, current, PL),
    send(PL, instance_of, xref_predicate_browser).

:- pce_end_class(xref_filter_dialog).

:- pce_begin_class(xref_browser_tabs, tabbed_window,
                   "Browsers of the cross-referencer").

%   Clicking a label puts its tab on top through ->current, but only
%   while I am displayed.  ->on_top does so without ->current.

current(W, Window:window) :->
    "Put Window on top and adjust the filter to it"::
    send_super(W, current, Window),
    send(W, filter_on_top).

on_top(W, Top:'name|window') :->
    "Put a tab on top and adjust the filter to it"::
    send_super(W, on_top, Top),
    send(W, filter_on_top).

filter_on_top(W) :->
    "Tell the filter which browser is on top"::
    (   xref_tool(W, Tool),
        get(Tool?members, find, @arg1?name == filter_dialog, D),
        get(W, current, Window)
    ->  send(D, browser_on_top, Window)
    ;   true
    ).

:- pce_end_class(xref_browser_tabs).



                 /*******************************
                 *           FILE TREE          *
                 *******************************/

:- pce_begin_class(xref_file_tree, toc_window,
                   "Show loaded files as a tree").
:- use_class_template(arm).

initialise(Tree) :->
    send_super(Tree, initialise),
    send(Tree, clear),
    listen(Tree, xref_refresh_file(File),
           send(Tree, refresh_file, File)).

unlink(Tree) :->
    unlisten(Tree),
    send_super(Tree, unlink).

refresh_file(Tree, File:name) :->
    "Update given file"::
    (   get(Tree, node, File, Node)
    ->  send(Node, set_flags)
    ;   true
    ).

collapse_node(_, _:any) :->
    true.

expand_node(_, _:any) :->
    true.

update(FL) :->
    get(FL, expanded_ids, Chain),
    send(FL, clear),
    send(FL, report, progress, 'Building source tree ...'),
    send(FL, append_all_sourcefiles),
    send(FL, expand_ids, Chain),
    send(FL, report, progress, 'Flagging files ...'),
    send(FL, set_flags),
    send(FL, report, done).

append_all_sourcefiles(FL) :->
    "Append all files loaded into Prolog"::
    forall(dep_source(File),
           send(FL, append, File)),
    send(FL, sort).

clear(Tree) :->
    "Remove all nodes, recreate the toplevel"::
    send_super(Tree, clear),
    send(Tree, root, new(Root, toc_folder(project, project))),
    forall(top_node(Name, Class),
           (   New =.. [Class, Name, Name],
               send(Tree, son, project, New))),
    send(Root, for_all, message(@arg1, collapsed, @off)).

append(Tree, File:name) :->
    "Add Prolog source file"::
    send(Tree, append_node, new(prolog_file_node(File))).

append_node(Tree, Node:toc_node) :->
    "Append a given node to the tree"::
    get(Node, parent_id, ParentId),
    (   get(Tree, node, ParentId, Parent)
    ->  true
    ;   send(Tree, append_node,
             new(Parent, prolog_directory_node(ParentId)))
    ),
    send(Parent, son, Node).

sort(Tree) :->
    forall(top_node(Name, _),
           (   get(Tree, node, Name, Node),
               send(Node, sort_sons, ?(@arg1, compare, @arg2)),
               send(Node?sons, for_all, message(@arg1, sort))
           )).

select_node(Tree, File:name) :->
    "User selected a node"::
    (   exists_file(File),
        xref_tool(Tree, Tool)
    ->  send(Tool, file_details, File)
    ;   true
    ).

set_flags(Tree) :->
    "Set alert-flags on all nodes"::
    forall(top_node(Name, _),
           (   get(Tree, node, Name, Node),
               (   send(Node, instance_of, prolog_directory_node)
               ->  send(Node, set_flags)
               ;   send(Node?sons, for_all, message(@arg1, set_flags))
               )
           )).

top_node('.',           prolog_directory_node).
top_node('alias',       toc_folder).
top_node('/',           prolog_directory_node).


:- pce_group(filter).

filter_file_name(Tree, Regex:regex*) :->
    "Only show files that match Regex"::
    (   Regex == @nil
    ->  send(Tree, filter_files, @nil)
    ;   send(Tree, filter_files,
             message(Regex, search, @arg1?base_name))
    ).

filter_files(Tree, Filter:code*) :->
    "Highlight files that match Filter"::
    send(Tree, collapse_all),
    send(Tree, selection, @nil),
    (   Filter == @nil
    ->  send(Tree, expand_id, '.'),
        send(Tree, expand_id, project)
    ;   new(Count, number(0)),
        get(Tree?tree, root, Root),
        send(Root, for_all,
             if(and(message(@arg1, instance_of, prolog_file_node),
                    message(Filter, forward, @arg1)),
                and(message(Tree, show_node_path, @arg1),
                    message(Count, plus, 1)))),
        send(Tree, report, status, 'Filter on file name: %d hits', Count)
    ),
    send(Tree, scroll_to, point(0,0)).

show_node_path(Tree, Node:node) :->
    "Select Node and make sure all parents are expanded"::
    send(Node, selected, @on),
    send(Tree, expand_parents, Node).

expand_parents(Tree, Node:node) :->
    (   get(Node, collapsed, @nil)
    ->  true
    ;   send(Node, collapsed, @off)
    ),
    send(Node?parents, for_all, message(Tree, expand_parents, @arg1)).

collapse_all(Tree) :->
    "Collapse all nodes"::
    get(Tree?tree, root, Root),
    send(Root, for_all,
         if(@arg1?collapsed == @off,
            message(@arg1, collapsed, @on))).

:- pce_end_class(xref_file_tree).


:- pce_begin_class(prolog_directory_node, toc_folder,
                   "Represent a directory").

variable(flags, name*, get, "Warning status").

initialise(DN, Dir:name, Label:[name]) :->
    "Create a directory node"::
    (   Label \== @default
    ->  Name = Label
    ;   file_alias_path(Alias, Dir)
    ->  tag_alias(Dir, Alias, Name)
    ;   file_base_name(Dir, Name)
    ),
    send_super(DN, initialise, xref_directory_text(Dir, Name), Dir).

parent_id(FN, ParentId:name) :<-
    "Get id for the parent"::
    get(FN, identifier, Path),
    (   file_alias_path(_, Path)
    ->  ParentId = alias
    ;   file_directory_name(Path, ParentId)
    ).

sort(DN) :->
    "Sort my sons"::
    send(DN, sort_sons, ?(@arg1, compare, @arg2)),
    send(DN?sons, for_all, message(@arg1, sort)).

compare(DN, Node:toc_node, Diff:{smaller,equal,larger}) :<-
    "Compare for sorting children"::
    (   send(Node, instance_of, prolog_file_node)
    ->  Diff = smaller
    ;   get(DN, label, L1),
        get(Node, label, L2),
        get(L1, compare, L2, Diff)
    ).

set_flags(DN) :->
    "Set alert images"::
    send(DN?sons, for_all, message(@arg1, set_flags)),
    (   get(DN?sons, find, @arg1?flags \== ok, _Node)
    ->  send(DN, collapsed_image, @xref_alert_closedir),
        send(DN, expanded_image, @xref_alert_opendir),
        send(DN, slot, flags, alert)
    ;   send(DN, collapsed_image, @xref_ok_closedir),
        send(DN, expanded_image, @xref_ok_opendir),
        send(DN, slot, flags, ok)
    ).

%!  tag_alias(+Dir, +Alias, -Label)
%
%   Tag the Alias with the basename of the directory when not unique.

tag_alias(Dir, Alias, Label) :-
    alias_is_ambiguous(Dir, Alias),
    !,
    (   split_string(Dir, "/", "/", Segments),
        reverse(Segments, RevSegments),
        append(RevTagSegments, _, RevSegments),
        last(RevTagSegments, Last),
        \+ common_name(Last)
    ->  reverse(RevTagSegments, TagSegments),
        atomics_to_string(TagSegments, "/", Tag)
    ;   Tag = Dir
    ),
    format(atom(Label), '~w<...~w>', [Alias, Tag]).
tag_alias(_, Alias, Alias).

common_name("lib").
common_name("prolog").

alias_is_ambiguous(Dir, Alias) :-
    DirTerm =.. [Alias, '.'],
    absolute_file_name(DirTerm, Dir2,
                       [ access(read),
                         file_type(directory),
                         solutions(all),
                         file_errors(fail)
                       ]),
    Dir2 \== Dir,
    source_file(File),
    sub_atom(File, 0, _, _, Dir2),
    !.

:- pce_end_class(prolog_directory_node).


:- pce_begin_class(prolog_file_node, toc_file,
                   "Represent a file").

variable(flags,         name*, get, "Warning status").
variable(base_name,     name,  get, "Base-name of file").

initialise(FN, File:name) :->
    "Create from a file"::
    absolute_file_name(File, Path),
    send_super(FN, initialise, new(T, xref_file_text(Path)), Path),
    file_base_name(File, Base),
    send(FN, slot, base_name, Base),
    send(T, default_action, details).

basename(FN, BaseName:name) :<-
    "Get basename of the file for sorting"::
    get(FN, identifier, File),
    file_base_name(File, BaseName).

parent_id(FN, ParentId:name) :<-
    "Get id for the parent"::
    get(FN, identifier, Path),
    file_directory_name(Path, Dir),
    (   file_alias_path('.', Dir)
    ->  ParentId = '.'
    ;   ParentId = Dir
    ).

sort(_) :->
    true.

compare(FN, Node:toc_node, Diff:{smaller,equal,larger}) :<-
    "Compare for sorting children"::
    (   send(Node, instance_of, prolog_directory_node)
    ->  Diff = larger
    ;   get(FN, basename, L1),
        get(Node, basename, L2),
        get(L1, compare, L2, Diff)
    ).

set_flags(FN) :->
    "Set alert images"::
    get(FN, identifier, File),
    (   file_warnings(File, _)
    ->  send(FN, image, @xref_alert_file),
        send(FN, slot, flags, alert)
    ;   send(FN, image, @xref_ok_file),
        send(FN, slot, flags, ok)
    ).

:- pce_global(@xref_ok_file,
              make_xref_image([ 'document.svg',
                                'sign_ok.svg'
                              ])).
:- pce_global(@xref_alert_file,
              make_xref_image([ 'document.svg',
                                'sign_alert.svg'
                              ])).

:- pce_global(@xref_ok_opendir,
              make_xref_image([ 'opendir.svg',
                                'sign_ok.svg'
                              ])).
:- pce_global(@xref_alert_opendir,
              make_xref_image([ 'opendir.svg',
                                'sign_alert.svg'
                              ])).

:- pce_global(@xref_ok_closedir,
              make_xref_image([ 'closedir.svg',
                                'sign_ok.svg'
                              ])).
:- pce_global(@xref_alert_closedir,
              make_xref_image([ 'closedir.svg',
                                'sign_alert.svg'
                              ])).

make_xref_image(Images, Image) :-
    get(@pce, convert, normal, font, Font),
    get(Font, height, H),
    ImgW is round(H*0.8),
    new(Image, image(@nil, ImgW, ImgW, pixmap)),
    forall(member(I2, Images),
           send(Image, draw_in, bitmap(image(I2, ImgW, ImgW)))).

:- pce_end_class(prolog_file_node).




                 /*******************************
                 *           FILE INFO          *
                 *******************************/


:- pce_begin_class(prolog_file_info, window,
                   "Show information on File").
:- use_class_template(arm).

variable(tabular,     tabular, get, "Displayed table").
variable(prolog_file, name*,   get, "Displayed Prolog file").

class_variable(header_colour,     colour, xref_header_foreground,
               "Predicate header colour").
class_variable(header_background, colour, xref_header_background,
               "Predicate header background").

initialise(W, File:[name]*) :->
    send_super(W, initialise),
    send(W, pen, 0),
    send(W, scrollbars, vertical),
    send(W, display, new(T, tabular)),
    send(T, rules, all),
    send(T, cell_spacing, -1),
    send(W, slot, tabular, T),
    (   atom(File)
    ->  send(W, prolog_file, File)
    ;   true
    ).

resize(W) :->
    send_super(W, resize),
    get(W?visible, width, Width),
    send(W?tabular, table_width, Width-3).


file(V, File0:name*) :->
    "Set vizualized file"::
    (   File0 == @nil
    ->  File = File0
    ;   absolute_file_name(File0, File)
    ),
    (   get(V, prolog_file, File)
    ->  true
    ;   send(V, slot, prolog_file, File),
        send(V, update)
    ).


clear(W) :->
    send(W?tabular, clear).


update(V) :->
    "Show information on the current file"::
    send(V, clear),
    send(V, scroll_to, point(0,0)),
    (   get(V, prolog_file, File),
        File \== @nil
    ->  (   xref_tool(V, Tool)          % make sure data is up-to-date
        ->  send(Tool, xref_file, File)
        ;   true
        ),
        send(V, show_info)
    ;   true
    ).


module(W, Module:name) :<-
    "Module associated with this file"::
    get(W, prolog_file, File),
    (   xref_module(File, Module)
    ->  true
    ;   Module = user               % TBD: does not need to be true!
    ).

:- pce_group(info).

show_info(W) :->
    get(W, class_variable_value, header_colour, HC),
    get(W, class_variable_value, header_background, HBG),
    BG = (background := HBG),
    FG = (colour := HC),
    get(W, tabular, T),
    get(W, prolog_file, File),
    new(FT, xref_file_text(File)),
    send(FT, font, huge),
    send(T, append, FT, halign := center, colspan := 2, BG, FG),
    send(T, next_row),
    send(W, show_module),
    send(W, show_modified),
    send(W, show_undefined),
    send(W, show_not_called),
    send(W, show_exports),
    send(W, show_imports),
    true.

show_module(W) :->
    "Show basic module info"::
    get(W, prolog_file, File),
    get(W, tabular, T),
    (   xref_module(File, Module)
    ->  send(T, append, 'Module:', bold, right),
        send(T, append, Module),
        send(T, next_row)
    ;   true
    ).

show_modified(W) :->
    get(W, prolog_file, File),
    get(W, tabular, T),
    time_file(File, Stamp),
    format_time(string(Modified), '%+', Stamp),
    send(T, append, 'Modified:', bold, right),
    send(T, append, Modified),
    send(T, next_row).

show_exports(W) :->
    get(W, prolog_file, File),
    (   xref_module(File, Module),
        findall(E, xref_exported(File, E), Exports),
        Exports \== []
    ->  send(W, show_export_header, export, imported_by),
        sort_callables(Exports, Sorted),
        forall(member(Callable, Sorted),
               send(W, show_module_export, File, Module, Callable))
    ;   true
    ),
    (   findall(C-Fs,
                ( setof(F, export_link_1(File, F, C), Fs),
                  \+ xref_exported(File, C)),
                Pairs0),
        Pairs0 \== []
    ->  send(W, show_export_header, defined, used_by),
        keysort(Pairs0, Pairs),     % TBD
        forall(member(Callable-ImportFiles, Pairs),
               send(W, show_file_export, Callable, ImportFiles))
    ;   true
    ).

show_export_header(W, Left:name, Right:name) :->
    get(W, class_variable_value, header_colour, HC),
    get(W, class_variable_value, header_background, HBG),
    BG = (background := HBG),
    FG = (colour := HC),
    get(W, tabular, T),
    send(T, append, Left?label_name, bold, center, BG, FG),
    send(T, append, Right?label_name, bold, center, BG, FG),
    send(T, next_row).

show_module_export(W, File:name, Module:name, Callable:prolog) :->
    get(W, prolog_file, File),
    get(W, tabular, T),
    send(T, append, xref_predicate_text(Module:Callable, @default, File)),
    findall(In, exported_to(File, Callable, In), InL),
    send(T, append, new(XL, xref_graphical_list)),
    (   InL == []
    ->  true
    ;   sort_files(InL, Sorted),
        forall(member(F, Sorted),
               send(XL, append, xref_imported_by(F, Callable)))
    ),
    send(T, next_row).

show_file_export(W, Callable:prolog, ImportFiles:prolog) :->
    get(W, prolog_file, File),
    get(W, tabular, T),
    send(T, append, xref_predicate_text(Callable, @default, File)),
    send(T, append, new(XL, xref_graphical_list)),
    sort_files(ImportFiles, Sorted),
    qualify_from_file(Callable, File, QCall),
    forall(member(F, Sorted),
           send(XL, append, xref_imported_by(F, QCall))),
    send(T, next_row).

qualify_from_file(Callable, _, Callable) :-
    Callable = _:_,
    !.
qualify_from_file(Callable, File, M:Callable) :-
    xref_module(File, M),
    !.
qualify_from_file(Callable, _, Callable).


%!  exported_to(+ExportFile, +Callable, -ImportFile)
%
%   ImportFile imports Callable from ExportFile.  The second clause
%   deals with auto-import.
%
%   TBD: Make sure the autoload library is loaded before we begin.

exported_to(ExportFile, Callable, ImportFile) :-
    xref_defined(ImportFile, Callable, imported(ExportFile)),
    atom(ImportFile).               % avoid XPCE buffers.
exported_to(ExportFile, Callable, ImportFile) :-
    '$autoload':library_index(Callable, _, ExportFileNoExt),
    file_name_extension(ExportFileNoExt, _, ExportFile),
    xref_called(ImportFile, Callable),
    atom(ImportFile),
    \+ xref_defined(ImportFile, Callable, _).

show_imports(W) :->
    "Show predicates we import"::
    get(W, prolog_file, File),
    findall(E-Cs,
            setof(C, export_link_1(E, File, C), Cs),
            Pairs),
    (   Pairs \== []
    ->  sort(Pairs, Sorted),        % TBD: use sort_files/2
        (   xref_module(File, _)
        ->  send(W, show_export_header, from, imports)
        ;   send(W, show_export_header, from, uses)
        ),
        forall(member(E-Cs, Sorted),
               send(W, show_import, E, Cs))
    ;   true
    ).

show_import(W, File:name, Callables:prolog) :->
    "Show imports from file"::
    get(W, tabular, T),
    send(T, append, xref_file_text(File)),
    send(T, append, new(XL, xref_graphical_list)),
    sort_callables(Callables, Sorted),
    forall(member(C, Sorted),
           send(XL, append, xref_predicate_text(C, @default, File))),
    send(T, next_row).


show_undefined(W) :->
    "Add underfined predicates to table"::
    get(W, prolog_file, File),
    findall(Undef, undefined(File, Undef), UndefList),
    (   UndefList == []
    ->  true
    ;   get(W, class_variable_value, header_colour, HC),
        get(W, class_variable_value, header_background, HBG),
        BG = (background := HBG),
        FG = (colour := HC),
        get(W, tabular, T),
        (   setting(warn_autoload, true)
        ->  Label = 'Undefined/autoload'
        ;   Label = 'Undefined'
        ),
        send(T, append, Label, bold, center, BG, FG),
        send(T, append, 'Called by', bold, center, BG, FG),
        send(T, next_row),
        sort_callables(UndefList, Sorted),
        forall(member(Callable, Sorted),
               send(W, show_undef, Callable))
    ).

show_undef(W, Callable:prolog) :->
    "Show undefined predicate"::
    get(W, prolog_file, File),
    get(W, module, Module),
    get(W, tabular, T),
    send(T, append,
         xref_predicate_text(Module:Callable, undefined, File)),
    send(T, append, new(L, xref_graphical_list)),
    findall(By, xref_called(File, Callable, By), By),
    sort_callables(By, Sorted),
    forall(member(P, Sorted),
           send(L, append, xref_predicate_text(Module:P, called_by, File))),
    send(T, next_row).


show_not_called(W) :->
    "Show predicates that are not called"::
    get(W, prolog_file, File),
    findall(NotCalled, not_called(File, NotCalled), NotCalledList),
    (   NotCalledList == []
    ->  true
    ;   get(W, class_variable_value, header_colour, HC),
        get(W, class_variable_value, header_background, HBG),
        BG = (background := HBG),
        FG = (colour := HC),
        get(W, tabular, T),
        send(T, append, 'Not called', bold, center, colspan := 2, BG, FG),
         send(T, next_row),
        sort_callables(NotCalledList, Sorted),
        forall(member(Callable, Sorted),
               send(W, show_not_called_pred, Callable))
    ).

show_not_called_pred(W, Callable:prolog) :->
    "Show a not-called predicate"::
    get(W, prolog_file, File),
    get(W, module, Module),
    get(W, tabular, T),
    send(T, append,
         xref_predicate_text(Module:Callable, not_called, File),
         colspan := 2),
    send(T, next_row).

:- pce_end_class(prolog_file_info).


:- pce_begin_class(xref_predicate_text, text,
                   "Text representing a predicate").

variable(callable,       prolog, get, "Predicate indicator").
variable(classification, [name], get, "Classification of the predicate").
variable(file,           name*,  get, "File of predicate").

class_variable(colour,            colour, xref_predicate).
class_variable(colour_autoload,   colour, xref_autoload).
class_variable(colour_global,     colour, xref_global).
class_variable(colour_undefined,  colour, xref_undefined).
class_variable(colour_not_called, colour, xref_not_called).


initialise(T, Callable0:prolog,
           Class:[{undefined,called_by,not_called}],
           File:[name]) :->
    "Create from callable or predicate indicator"::
    single_qualify(Callable0, Callable),
    send(T, slot, callable, Callable),
    callable_to_label(Callable, File, Label),
    send_super(T, initialise, Label),
    (   File \== @default
    ->  send(T, slot, file, File)
    ;   true
    ),
    send(T, classification, Class).

%!  single_qualify(+Term, -Qualified)
%
%   Strip redundant M: from the term, leaving at most one qualifier.

single_qualify(_:Q0, Q) :-
    is_qualified(Q0),
    !,
    single_qualify(Q0, Q).
single_qualify(Q, Q).

is_qualified(M:_) :-
    atom(M).

pi(IT, PI:prolog) :<-
    "Get predicate as predicate indicator (Name/Arity)"::
    get(IT, callable, Callable),
    to_predicate_indicator(Callable, PI).

classification(T, Class:[name]) :->
    send(T, slot, classification, Class),
    (   Class == undefined
    ->  get(T, callable, Callable),
        strip_module(Callable, _, Plain),
        (   autoload_predicate(Plain)
        ->  get(T, class_variable_value, colour_autoload, Colour),
            send(T, colour, Colour),
            send(T, slot, classification, autoload)
        ;   global_predicate(Plain)
        ->  get(T, class_variable_value, colour_global, Colour),
            send(T, colour, Colour),
            send(T, slot, classification, global)
        ;   get(T, class_variable_value, colour_undefined, Colour),
            send(T, colour, Colour)
        )
    ;   Class == not_called
    ->  get(T, class_variable_value, colour_not_called, Colour),
        send(T, colour, Colour)
    ;   true
    ).

:- pce_global(@xref_predicate_text_recogniser,
              new(handler_group(@arm_recogniser,
                                click_gesture(left, '', single,
                                              message(@receiver, edit))))).

event(T, Ev:event) :->
    (   send_super(T, event, Ev)
    ->  true
    ;   send(@xref_predicate_text_recogniser, event, Ev)
    ).


arm(TF, Val:bool) :->
    "Preview activiity"::
    (   Val == @on
    ->  send(TF, underline, @on),
        (   get(TF, classification, Class),
            Class \== @default
        ->  send(TF, report, status,
                 '%s predicate %s', Class?capitalise, TF?string)
        ;   send(TF, report, status,
                 'Predicate %s', TF?string)
        )
    ;   send(TF, underline, @off),
        send(TF, report, status, '')
    ).

edit(T) :->
    get(T, file, File),
    get(T, callable, Callable),
    edit_callable(Callable, File).

:- pce_end_class(xref_predicate_text).


:- pce_begin_class(xref_file_text, text,
                   "Represent a file-name").

variable(path,           name,         get, "Filename represented").
variable(default_action, name := edit, both, "Default on click").

initialise(TF, File:name) :->
    absolute_file_name(File, Path),
    file_name_on_path(Path, ShortId),
    short_file_name_to_atom(ShortId, Label),
    send_super(TF, initialise, Label),
    send(TF, name, Path),
    send(TF, slot, path, Path).

:- pce_global(@xref_file_text_recogniser,
              make_xref_file_text_recogniser).

make_xref_file_text_recogniser(G) :-
    new(C, click_gesture(left, '', single,
                         message(@receiver, run_default_action))),
    new(P, popup_gesture(@arg1?popup)),
    new(D, drag_and_drop_gesture(left)),
    send(D, cursor, @default),
    new(G, handler_group(C, D, P, @arm_recogniser)).

popup(_, Popup:popup) :<-
    new(Popup, popup),
    send_list(Popup, append,
              [ menu_item(edit, message(@arg1, edit)),
                menu_item(details, message(@arg1, details)),
                menu_item(show_file_call_graph, message(@arg1, structure)),
                gap,
                menu_item(generate_module_header, message(@arg1, header),
                          condition := message(@arg1, non_module_file)),
                menu_item(add_module_header,
                          message(@arg1, add_module_header),
                          condition := message(@arg1, non_module_file))
              ]).

non_module_file(T) :->
    "True if my file is not a module file"::
    get(T, path, Path),
    (   xref_tool(T, Tool)
    ->  send(Tool, xref_file, Path)
    ;   true
    ),
    \+ xref_module(Path, _).

add_module_header(T) :->
    "Add a module header to my file"::
    get(T, path, Path),
    xref_tool(T, Tool),
    send(Tool, add_module_headers, chain(Path)).

event(T, Ev:event) :->
    (   send_super(T, event, Ev)
    ->  true
    ;   send(@xref_file_text_recogniser, event, Ev)
    ).

arm(TF, Val:bool) :->
    "Preview activity"::
    (   Val == @on
    ->  send(TF, underline, @on),
        send(TF, report, status, 'File %s', TF?path)
    ;   send(TF, underline, @off),
        send(TF, report, status, '')
    ).

run_default_action(T) :->
    get(T, default_action, Def),
    send(T, Def).

edit(T) :->
    get(T, path, Path),
    auto_call(edit(file(Path))).

structure(T) :->
    "Show the internal structure of my file"::
    get(T, path, Path),
    xref_tool(T, Tool),
    send(Tool, file_structure, Path).

details(T) :->
    "Show the details of my file"::
    get(T, path, Path),
    xref_tool(T, Tool),
    send(Tool, file_details, Path).

header(T) :->
    get(T, path, Path),
    xref_tool(T, Tool),
    send(Tool, file_header, Path).

prolog_source(T, Src:string) :<-
    "Import declarations"::
    get(T, path, File),
    new(V, xref_view),
    send(V, file_header, File),
    get(V?text_buffer, contents, Src),
    send(V, destroy).

:- pce_end_class(xref_file_text).


:- pce_begin_class(xref_directory_text, text,
                   "Represent a directory-name").

variable(path,           name,         get, "Filename represented").

initialise(TF, Dir:name, Label:[name]) :->
    absolute_file_name(Dir, Path),
    (   Label == @default
    ->  file_base_name(Path, TheLabel)
    ;   TheLabel = Label
    ),
    send_super(TF, initialise, TheLabel),
    send(TF, slot, path, Path).

files(DT, Files:chain) :<-
    "List of files that belong to this directory"::
    new(Files, chain),
    get(DT, path, Path),
    (   source_file(File),
        sub_atom(File, 0, _, _, Path),
        send(Files, append, File),
        fail ; true
    ).

:- pce_global(@xref_directory_text_recogniser,
              make_xref_directory_text_recogniser).

make_xref_directory_text_recogniser(G) :-
    new(D, drag_and_drop_gesture(left)),
    send(D, cursor, @default),
    new(P, popup_gesture(@arg1?popup)),
    new(G, handler_group(D, P, @arm_recogniser)).

popup(_, Popup:popup) :<-
    "Popup on a directory"::
    new(Popup, popup),
    send_list(Popup, append,
              [ menu_item(show_dependencies,
                          message(@arg1, show_dependencies)),
                menu_item(add_module_headers,
                          message(@arg1, add_module_headers))
              ]).

show_dependencies(T) :->
    "Show the dependencies of the files in the directory"::
    xref_tool(T, Tool),
    send(Tool, drop_workspace, T).

add_module_headers(T) :->
    "Add a module header to the non-module files in the directory"::
    get(T, files, Files),
    xref_tool(T, Tool),
    send(Tool, add_module_headers, Files).

event(T, Ev:event) :->
    (   send_super(T, event, Ev)
    ->  true
    ;   send(@xref_directory_text_recogniser, event, Ev)
    ).

arm(TF, Val:bool) :->
    "Preview activiity"::
    (   Val == @on
    ->  send(TF, underline, @on),
        send(TF, report, status, 'Directory %s', TF?path)
    ;   send(TF, underline, @off),
        send(TF, report, status, '')
    ).

:- pce_end_class(xref_directory_text).


:- pce_begin_class(xref_imported_by, figure,
                   "Indicate import of callable into file").

variable(callable, prolog, get, "Callable term of imported predicate").

:- pce_global(@xref_horizontal_format,
              make_xref_horizontal_format).

make_xref_horizontal_format(F) :-
    new(F, format(vertical, 1, @on)),
    send(F, row_sep, 3),
    send(F, column_sep, 0).

initialise(IT, File:name, Imported:prolog) :->
    send_super(IT, initialise),
    send(IT, format, @xref_horizontal_format),
    send(IT, display, new(F, xref_file_text(File))),
    send(F, name, file_text),
    send(IT, slot, callable, Imported),
    send(IT, show_called_by).

path(IT, Path:name) :<-
    "Represented file"::
    get(IT, member, file_text, Text),
    get(Text, path, Path).

show_called_by(IT) :->
    "Add number indicating calls"::
    get(IT, called_by, List),
    length(List, N),
    send(IT, display, new(T, text(string('(%d)', N)))),
    send(T, name, called_count),
    (   N > 0
    ->  send(T, underline, @on),
        send(T, colour, dodger_blue),
        send(T, recogniser, @xref_called_by_recogniser)
    ;   send(T, colour, grey60)
    ).

called_by(IT, ByList:prolog) :<-
    "Return list of callables satisfied by the import"::
    get(IT, path, Source),
    get(IT, callable, Callable),
    findall(By, used_in(Source, Callable, By), ByList).

%!  used_in(+Source, +QCallable, -CalledBy)
%
%   Determine which the callers for   QCallable in Source. QCallable
%   is qualified with the module of the exporting file (if any).

used_in(Source, M:Callable, By) :-              % we are the same module
    xref_module(Source, M),
    !,
    xref_called(Source, Callable, By).
used_in(Source, _:Callable, By) :-              % we imported
    xref_defined(Source, Callable, imported(_)),
    !,
    xref_called(Source, Callable, By).
used_in(Source, Callable, By) :-
    xref_called(Source, Callable, By).
used_in(Source, Callable, '<export>') :-
    xref_exported(Source, Callable).

:- pce_group(event).

:- pce_global(@xref_called_by_recogniser,
              new(popup_gesture(@receiver?device?called_by_popup, left))).

called_by_popup(IT, P:popup) :<-
    "Show called where import is called"::
    new(P, popup(called_by, message(IT, edit_called_by, @arg1))),
    get(IT, called_by, ByList),
    sort_callables(ByList, Sorted),
    forall(member(C, Sorted),
           ( callable_to_label(C, Label),
             send(P, append, menu_item(prolog(C), @default, Label)))).

edit_called_by(IT, Called:prolog) :->
    "Edit file on the predicate Called"::
    get(IT, path, Source),
    edit_callable(Called, Source).

:- pce_end_class(xref_imported_by).


:- pce_begin_class(xref_graphical_list, figure,
                   "Show list of exports to files").

variable(wrap, {extend,wrap,wrap_fixed_width,clip} := extend, get,
         "Wrapping mode").

initialise(XL) :->
    send_super(XL, initialise),
    send(XL, margin, 500, wrap).

append(XL, I:graphical) :->
    (   send(XL?graphicals, empty)
    ->  true
    ;   send(XL, display, text(', '))
    ),
    send(XL, display, I).

:- pce_group(layout).

:- pce_global(@xref_graphical_list_format,
              make_xref_graphical_list_format).

make_xref_graphical_list_format(F) :-
    new(F, format(horizontal, 500, @off)),
    send(F, column_sep, 0),
    send(F, row_sep, 0).

margin(T, Width:int*, How:[{wrap,wrap_fixed_width,clip}]) :->
    "Wrap items to indicated width"::
    (   Width == @nil
    ->  send(T, slot, wrap, extend),
        send(T, format, @rdf_composite_format)
    ;   send(T, slot, wrap, How),
        How == wrap
    ->  FmtWidth is max(10, Width),
        new(F, format(horizontal, FmtWidth, @off)),
        send(F, column_sep, 0),
        send(F, row_sep, 0),
        send(T, format, F)
    ;   throw(tbd)
    ).

:- pce_end_class(xref_graphical_list).



                 /*******************************
                 *          PREDICATES          *
                 *******************************/

:- pce_begin_class(xref_predicate_browser, browser,
                 "Show the predicates of the loaded files").

variable(items,  prolog,       get, "List of item(Label, Callable, Class, File)").
variable(filter, regex*,       get, "Only show predicates that match").
variable(models, prolog,       get, "Call graph models File-Model").

class_variable(undefined_colour, colour, red,
               "Colour of predicates that are called but not defined").

initialise(PL) :->
    send_super(PL, initialise),
    send(PL, slot, items, []),
    send(PL, slot, models, []),
    get(PL, class_variable_value, undefined_colour, Colour),
    send(PL, style, undefined, style(colour := Colour)),
    send(PL, popup, new(P, popup)),
    Defined = (@arg1?kind == defined),
    send_list(P, append,
              [ menu_item(edit, message(@arg1, edit)),
                menu_item(focus, message(PL, show_focus, @arg1),
                          'Show callers and callees',
                          condition := Defined),
                menu_item(file_details, message(PL, file_details, @arg1),
                          'File details'),
                menu_item(summary, message(PL, file_summary, @arg1),
                          'File call graph summary')
              ]).

update(PL) :->
    "Collect the predicates of the files and show them"::
    findall(Key-item(Callable, defined, File),
            ( defined(File, Callable0),
              \+ library_file(File),
              item_callable(Callable0, Callable, Key)
            ), Defined),
    findall(Key-item(Callable, undefined, File),
            ( xref_current_source(File),
              atom(File),
              \+ library_file(File),
              undefined(File, Callable0),
              item_callable(Callable0, Callable, Key)
            ), Undefined),
    append(Defined, Undefined, Items0),
    sort(Items0, Items1),               % a predicate once per file
    maplist(item_goal, Items1, Items2),
    labelled_items(Items2, Items),
    send(PL, slot, items, Items),
    send(PL, slot, models, []),
    send(PL, show_items).

show_items(PL) :->
    "Show the items that match the filter"::
    send(PL, clear),
    get(PL, items, Items),
    get(PL, filter, Filter),
    forall(( member(item(Label, Callable, Class, File), Items),
             (   Filter == @nil
             ->  true
             ;   send(Filter, search, Label)
             )
           ),
           send_super(PL, append,
                      xref_predicate_dict_item(Label, Callable,
                                               Class, File))),
    send(PL, sort).

filter_predicates(PL, Filter:regex*) :->
    "Only show the predicates whose label matches Filter"::
    send(PL, slot, filter, Filter),
    send(PL, show_items),
    (   Filter == @nil
    ->  true
    ;   get(PL?dict?members, size, Count),
        send(PL, report, status, 'Filter on predicate: %d hits', Count)
    ).

model(PL, File:name, Model:prolog) :<-
    "Call graph model of File, cached until the next ->update"::
    get(PL, models, Models),
    (   memberchk(File-Model0, Models)
    ->  Model = Model0
    ;   catch(call_graph_model([files(File)], [auto_table(false)], Model),
              _, fail)
    ->  send(PL, slot, models, [File-Model|Models])
    ;   Model = (-),
        send(PL, slot, models, [File-Model|Models])
    ).

show_focus(PL, Item:xref_predicate_dict_item) :->
    "Show the callers and callees of the predicate of Item"::
    xref_tool(PL, Tool),
    get(Item, file, File),
    get(Item, pi, PI),
    send(Tool, predicate_graph, File, PI).

file_details(PL, Item:xref_predicate_dict_item) :->
    "Show the details of the file of Item"::
    xref_tool(PL, Tool),
    send(Tool, file_details, Item?file).

file_summary(PL, Item:xref_predicate_dict_item) :->
    "Show the call graph summary of the file of Item"::
    xref_tool(PL, Tool),
    send(Tool, file_structure, Item?file, overview).

:- pce_end_class(xref_predicate_browser).

%   item_callable(+Callable0, -Spec, -Key)
%
%   Spec is a ground copy of Callable0, such that sorting removes
%   duplicates, and Key is what the item is sorted on.  item_goal/2
%   turns Spec back into a goal.

item_callable(Callable0, Spec, Key) :-
    single_qualify(Callable0, Callable),
    strip_module(Callable, _, Plain),
    callable(Plain),
    callable_to_label(Callable, Key),
    copy_term(Callable, Spec),
    numbervars(Spec, 0, _).

item_goal(Key-item(Spec, Class, File), Key-item(Goal, Class, File)) :-
    varnumbers(Spec, Goal).

%   labelled_items(+KeyedItems, -Items)
%
%   Items is a list item(Label, Callable, Class, File).  The label is
%   the name of the predicate.  If it is not unique, it is qualified
%   with the module of the file and, if that is not unique either,
%   followed by the name of the file.

labelled_items(KeyedItems, Items) :-
    group_pairs_by_key(KeyedItems, Grouped),
    foldl(labelled_group, Grouped, Items, []).

labelled_group(Key-[item(C, Class, File)], [item(Key, C, Class, File)|T], T) :-
    !.
labelled_group(_-Group, Items, Tail) :-
    maplist(qualified_label, Group, Labels0),
    msort(Labels0, Sorted),
    maplist(unique_label(Sorted), Group, Labels0, Labels),
    foldl(labelled_item, Group, Labels, Items, Tail).

qualified_label(item(Callable, _, File), Label) :-
    item_pi(Callable, File, PI),
    term_to_atom(PI, Label).

unique_label(Sorted, item(_, _, File), Label0, Label) :-
    (   append(_, [Label0,Label0|_], Sorted)
    ->  file_base_name(File, Base),
        format(atom(Label), '~w (~w)', [Label0, Base])
    ;   Label = Label0
    ).

labelled_item(item(C, Class, File), Label, [item(Label, C, Class, File)|T], T).

%   item_pi(+Callable, +File, -PI)
%
%   PI is the qualified predicate indicator of Callable as seen from
%   File.

item_pi(Callable, File, M:Name/Arity) :-
    (   Callable = M0:Plain
    ->  M = M0
    ;   xref_module(File, M)
    ->  Plain = Callable
    ;   M = user,
        Plain = Callable
    ),
    functor(Plain, Name, Arity).


:- pce_begin_class(xref_predicate_dict_item, dict_item,
                   "Represent a Prolog predicate").

variable(callable, prolog,                get, "Callable term").
variable(file,     name*,                 get, "Origin file").
variable(kind,     {defined,undefined},   get, "Defined or only called").
variable(tip,      graphical*,            none, "Tooltip, made when needed").

initialise(PI, Label:name, Callable:prolog, Class:{defined,undefined},
           File:name) :->
    "Create from label, callable, class and file"::
    send_super(PI, initialise, Label),
    send(PI, slot, callable, Callable),
    send(PI, slot, kind, Class),
    send(PI, slot, file, File),
    (   Class == undefined
    ->  send(PI, style, undefined)
    ;   true
    ).

edit(PI) :->
    "Edit Associated prediate"::
    get(PI, file, File),
    get(PI, callable, Callable),
    edit_callable(Callable, File).

pi(DI, PI:prolog) :<-
    "Qualified predicate indicator"::
    get(DI, callable, Callable),
    get(DI, file, File),
    item_pi(Callable, File, PI).

help_message(DI, What:{tag,summary}, Tip:graphical) :<-
    "Tooltip: the same as in the call graph"::
    What == tag,
    (   get(DI, slot, tip, Tip0),
        Tip0 \== @nil
    ->  Tip = Tip0
    ;   get(DI, make_tip, Tip),
        send(DI, slot, tip, Tip)
    ).

make_tip(DI, Tip:graphical) :<-
    "Make the tooltip"::
    get(DI, pi, PI),
    get(DI, file, File),
    get(DI, kind, Class),
    get(DI, dict, Dict),
    get(Dict, browser, PL),
    get(PL, model, File, Model),
    (   Class == defined,
        Model \== (-),
        predicate_tip(Model, PI, Tip)
    ->  true
    ;   file_name_on_path(File, Spec),
        format(string(FileText), '~q', [Spec]),
        PI = _:PlainPI,
        format(string(Title), '~q', [PlainPI]),
        (   Class == defined
        ->  Pairs = ["File"-FileText]
        ;   Pairs = ["Status"-"Not defined", "Called from"-FileText]
        ),
        tip_graphical(tip(Title, "", Pairs, ""), Tip)
    ).

unlink(DI) :->
    (   get(DI, slot, tip, Tip),
        Tip \== @nil
    ->  free(Tip)
    ;   true
    ),
    send_super(DI, unlink).

:- pce_end_class(xref_predicate_dict_item).


                 /*******************************
                 *         UTIL CLASSES         *
                 *******************************/

:- pce_begin_class(xref_view, view,
                   "View with additional facilities for formatting").

initialise(V) :->
    send_super(V, initialise),
    send(V, font, tt).

update(_) :->
    true.                           % or ->clear?  ->destroy?

file_header(View, File:name) :->
    "Create import/export fileheader for File"::
    (   xref_module(File, _)
    ->  Decls = Imports
    ;   xref_file_exports(File, Export),
        Decls = [Export|Imports]
    ),
    xref_file_imports(File, Imports),
    send(View, clear),
    send(View, declarations, Decls),
    (   (   nonvar(Export)
        ->  send(View, report, status,
                 'Created module header for non-module file %s', File)
        ;   send(View, report, status,
                 'Created import header for module file %s', File)
        )
    ->  true
    ;   true
    ).

declarations(V, Decls:prolog) :->
    pce_open(V, append, Out),
    call_cleanup(print_decls(Decls, Out), close(Out)).

print_decls([], _) :- !.
print_decls([H|T], Out) :-
    !,
    print_decls(H, Out),
    print_decls(T, Out).
print_decls(Term, Out) :-
    portray_clause(Out, Term).

:- pce_end_class(xref_view).


                 /*******************************
                 *        FILE-NAME LOGIC       *
                 *******************************/

%!  short_file_name_to_atom(+ShortId, -Atom)
%
%   Convert a short filename into an atom

short_file_name_to_atom(Atom, Atom) :-
    atomic(Atom),
    !.
short_file_name_to_atom(Term, Atom) :-
    term_to_atom(Term, Atom).


%!  dep_source(?Src)
%
%   Generate all sources for the dependecy graph one-by-one.

dep_source(Src) :-
    source_file(Src),
    exists_file(Src),
    (   setting(hide_system_files, true)
    ->  \+ library_file(Src)
    ;   true
    ),
    (   setting(hide_config_files, true)
    ->  \+ config_file(Src)
    ;   true
    ).

%!  library_file(+Path)
%
%   True if Path comes from the Prolog tree and must be considered a
%   library.

library_file(Path) :-
    current_prolog_flag(home, Home),
    sub_atom(Path, 0, _, _, Home).

%!  config_file(+Path) is semidet.
%
%   True if Path is a configuration file of the user: a file in one of
%   the directories of the aliases `app_config`, `user_app_config` and
%   `user_profile`, such as `init.pl` or the PceEmacs init file, or a
%   profile file such as `.swiplrc` in the home directory.

config_file(Path) :-
    config_dir(Dir),
    atom_concat(Dir, /, Prefix),
    sub_atom(Path, 0, _, _, Prefix),
    !.
config_file(Path) :-
    file_name_on_path(Path, user_profile(File)),
    known_profile_file(File).

%   config_dir(-Dir) is nondet.
%
%   Dir is a directory that holds configuration files.  If an alias
%   resolves to the home directory, as `user_profile` may, it does not
%   count: not all files below it are configuration files.

config_dir(Dir) :-
    expand_file_name(~, [Home0]),
    absolute_file_name(Home0, Home),
    member(Alias, [app_config, user_app_config, user_profile]),
    Spec =.. [Alias, '.'],
    absolute_file_name(Spec, Dir,
                       [ file_type(directory),
                         solutions(all),
                         file_errors(fail)
                       ]),
    Dir \== Home.

known_profile_file('.swiplrc').
known_profile_file('swipl.ini').
known_profile_file('.pceemacsrc').
known_profile_file(File) :-             % old location of the PceEmacs init
    sub_atom(File, 0, _, _, 'lib/xpce/emacs').

%!  sort_files(+Files, -Sorted)
%
%   Sort files, keeping groups comming from the same alias together.

sort_files(Files0, Sorted) :-
    sort(Files0, Files),            % remove duplicates
    maplist(key_file, Files, Keyed),
    keysort(Keyed, KSorted),
    unkey(KSorted, Sorted).

key_file(File, Key-File) :-
    file_name_on_path(File, Key).


                 /*******************************
                 *           PREDICATES         *
                 *******************************/

%!  available(+File, +Callable, -HowDefined)
%
%   True if Callable is available in File.

available(File, Called, How) :-
    xref_defined(File, Called, How0),
    !,
    How = How0.
available(_, Called, How) :-
    built_in_predicate(Called),
    !,
    How = builtin.
available(_, Called, How) :-
    setting(warn_autoload, false),
    autoload_predicate(Called),
    !,
    How = autoload.
available(_, Called, How) :-
    setting(warn_autoload, false),
    global_predicate(Called),
    !,
    How = global.
available(_, Called, How) :-
    Called = _:_,
    defined(_, Called),
    !,
    How = module_qualified.
available(_, M:G, How) :-
    defined(ExportFile, G),
    xref_module(ExportFile, M),
    !,
    How = module_overruled.
available(_, Called, How) :-
    defined(ExportFile, Called),
    \+ xref_module(ExportFile, _),
    !,
    How == plain_file.


%!  built_in_predicate(+Callable)
%
%   True if Callable is a built-in

built_in_predicate(Goal) :-
    strip_module(Goal, _, Plain),
    xref_built_in(Plain).

%!  autoload_predicate(+Callable) is semidet.
%!  autoload_predicate(+Callable, -File) is semidet.
%
%   True if Callable can be autoloaded.  TBD: make sure the autoload
%   index is up-to-date.

autoload_predicate(Goal) :-
    '$autoload':library_index(Goal, _, _).


autoload_predicate(Goal, File) :-
    '$autoload':library_index(Goal, _, FileNoExt),
    file_name_extension(FileNoExt, pl, File).


%!  global_predicate(+Callable)
%
%   True if Callable can  be  auto-imported   from  the  global user
%   module.

global_predicate(Goal) :-
    predicate_property(user:Goal, _),
    !.

%!  to_predicate_indicator(+Term, -PI)
%
%   Convert to a predicate indicator.

to_predicate_indicator(PI, PI) :-
    is_predicate_indicator(PI),
    !.
to_predicate_indicator(Callable, PI) :-
    callable(Callable),
    predicate_indicator(Callable, PI).

%!  is_predicate_indicator(+PI) is semidet.
%
%   True if PI is a predicate indicator.

is_predicate_indicator(Name/Arity) :-
    atom(Name),
    integer(Arity).
is_predicate_indicator(Module:Name/Arity) :-
    atom(Module),
    atom(Name),
    integer(Arity).

%!  predicate_indicator(+Callable, -Name)
%
%   Generate a human-readable predicate indicator

predicate_indicator(Module:Goal, PI) :-
    atom(Module),
    !,
    predicate_indicator(Goal, PI0),
    (   hidden_module(Module)
    ->  PI = PI0
    ;   PI = Module:PI0
    ).
predicate_indicator(Goal, Name/Arity) :-
    callable(Goal),
    !,
    head_name_arity(Goal, Name, Arity).
predicate_indicator(Goal, Goal).

hidden_module(user) :- !.
hidden_module(system) :- !.
hidden_module(M) :-
    sub_atom(M, 0, _, _, $).

%!  sort_callables(+List, -Sorted)
%
%   Sort list of callable terms.

sort_callables(Callables, Sorted) :-
    key_callables(Callables, Tagged),
    keysort(Tagged, KeySorted),
    unkey(KeySorted, SortedList),
    ord_list_to_set(SortedList, Sorted).

key_callables([], []).
key_callables([H0|T0], [Key-H0|T]) :-
    key_callable(H0, Key),
    key_callables(T0, T).

key_callable(Callable, k(Name, Arity, Module)) :-
    predicate_indicator(Callable, PI),
    (   PI = Name/Arity
    ->  Module = user
    ;   PI = Module:Name/Arity
    ).

unkey([], []).
unkey([_-H|T0], [H|T]) :-
    unkey(T0, T).

%!  ord_list_to_set(+OrdList, -OrdSet)
%
%   Removed duplicates (after unification) from an ordered list,
%   creating a set.

ord_list_to_set([], []).
ord_list_to_set([H|T0], [H|T]) :-
    ord_remove_same(H, T0, T1),
    ord_list_to_set(T1, T).

ord_remove_same(H, [H|T0], T) :-
    !,
    ord_remove_same(H, T0, T).
ord_remove_same(_, L, L).


%!  callable_to_label(+Callable, +File, -Label:atom) is det.
%!  callable_to_label(+Callable, -Label:atom) is det.
%
%   Label is a textual label representing Callable in File.

callable_to_label(Callable, Label) :-
    callable_to_label(Callable, @nil, Label).

callable_to_label(pce_principal:send_implementation(Id,_,_), _, Id) :-
    atom(Id),
    !.
callable_to_label(pce_principal:get_implementation(Id,_,_,_), _, Id) :-
    atom(Id),
    !.
callable_to_label('<export>', _, '<export>') :- !.
callable_to_label('<directive>'(Line), _, Label) :-
    !,
    atom_concat('<directive>@', Line, Label).
callable_to_label(_:'<directive>'(Line), _, Label) :-
    !,
    atom_concat('<directive>@', Line, Label).
callable_to_label(Callable, File, Label) :-
    to_predicate_indicator(Callable, PI0),
    (   PI0 = M:PI1
    ->  (   atom(File),
            xref_module(File, M)
        ->  PI = PI1
        ;   PI = PI0
        )
    ;   PI = PI0
    ),
    term_to_atom(PI, Label).

%!  edit_callable(+Callable, +File)

edit_callable('<export>', File) :-
    !,
    edit(file(File)).
edit_callable(Callable, File) :-
    local_callable(Callable, File, Local),
    (   xref_defined(File, Local, How),
        xref_definition_line(How, Line)
    ->  edit_location(Line, File, Location),
        edit(Location)
    ;   autoload_predicate(Local)
    ->  functor(Local, Name, Arity),
        new(PP, prolog_predicate(Name/Arity)),
        send(PP, edit)
    ).
edit_callable(pce_principal:send_implementation(Id,_,_), _) :-
    atom(Id),
    atomic_list_concat([Class,Method], ->, Id),
    !,
    edit(send(Class, Method)).
edit_callable(pce_principal:get_implementation(Id,_,_,_), _) :-
    atom(Id),
    atomic_list_concat([Class,Method], <-, Id),
    !,
    edit(get(Class, Method)).
edit_callable('<directive>'(Line), File) :-
    File \== @nil,
    !,
    edit(file(File, line(Line))).
edit_callable(_:'<directive>'(Line), File) :-
    File \== @nil,
    !,
    edit(file(File, line(Line))).
edit_callable(Callable, _) :-
    to_predicate_indicator(Callable, PI),
    new(PP, prolog_predicate(PI)),
    send(PP, edit).

local_callable(M:Callable, File, Callable) :-
    xref_module(File, M),
    !.
local_callable(Callable, _, Callable).

edit_location(File:Line, _MainFile, Location) =>
    edit_location(Line, File, Location).
edit_location(Line, File, Location) =>
    Location = file(File, line(Line)).



                 /*******************************
                 *            WARNINGS          *
                 *******************************/

%!  file_warnings(+File:atom, -Warnings:list(atom))
%
%   Unify Warnings with a list  of   dubious  things  found in File.
%   Intended to create icons.  Fails if the file is totally ok.

file_warnings(File, Warnings) :-
    setof(W, file_warning(File, W), Warnings).

file_warning(File, undefined) :-
    undefined(File, _) -> true.
file_warning(File, not_called) :-
    setting(warn_not_called, true),
    not_called(File, _) -> true.


%!  not_called(+File, -Callable)
%
%   Callable is a term defined in File, and for which no callers can
%   be found.

not_called(File, NotCalled) :-          % module version
    xref_module(File, Module),
    !,
    defined(File, NotCalled),
    \+ (   xref_called(File, NotCalled)
       ;   xref_exported(File, NotCalled)
       ;   xref_hook(NotCalled)
       ;   xref_hook(Module:NotCalled)
       ;   NotCalled = _:Goal,
           xref_hook(Goal)
       ;   xref_called(_, Module:NotCalled)
       ;   NotCalled = _:_,
           xref_called(_, NotCalled)
       ;   NotCalled = M:G,
           xref_called(ModFile, G),
           xref_module(ModFile, M)
       ;   generated_callable(Module:NotCalled)
       ).
not_called(File, NotCalled) :-          % non-module version
    defined(File, NotCalled),
    \+ (   xref_called(ImportFile, NotCalled),
           \+ xref_module(ImportFile, _)
       ;   NotCalled = _:_,
           xref_called(_, NotCalled)
       ;   NotCalled = M:G,
           xref_called(ModFile, G),
           xref_module(ModFile, M)
       ;   xref_called(AutoImportFile, NotCalled),
           \+ defined(AutoImportFile, NotCalled),
           global_predicate(NotCalled)
       ;   xref_hook(NotCalled)
       ;   xref_hook(user:NotCalled)
       ;   generated_callable(user:NotCalled)
       ).

generated_callable(M:Term) :-
    head_name_arity(Term, Name, Arity),
    prolog:generated_predicate(M:Name/Arity).

%!  xref_called(?Source, ?Callable) is nondet.
%
%   True if Callable is called in   Source, after removing recursive
%   calls and calls made to predicates where the condition says that
%   the predicate should not exist.

xref_called(Source, Callable) :-
    gxref_called(Source, Callable).
xref_called(Source, Callable) :-
    xref_called_cond(Source, Callable, _).

xref_called_cond(Source, Callable, Cond) :-
    xref_called(Source, Callable, By, Cond),
    By \= Callable.                 % recursive calls

%!  defined(?File, ?Callable)
%
%   True if Callable is defined in File and not imported.

defined(File, Callable) :-
    xref_defined(File, Callable, How),
    atom(File),
    How \= imported(_),
    How \= (multifile).

%!  undefined(+File, -Callable)
%
%   Callable is called in File, but no   definition can be found. If
%   File is not a module file we   consider other files that are not
%   module files.

undefined(File, Undef) :-
    xref_module(File, _),
    !,
    xref_called_cond(File, Undef, Cond),
    \+ (   available(File, Undef, How),
           How \== plain_file
       ),
    included_if_defined(Cond, Undef).
undefined(File, Undef) :-
    xref_called_cond(File, Undef, Cond),
    \+ available(File, Undef, _),
    included_if_defined(Cond, Undef).

%!  included_if_defined(+Condition, +Callable) is semidet.

included_if_defined(true, _)  :- !.
included_if_defined(false, _) :- !, fail.
included_if_defined(fail, _)  :- !, fail.
included_if_defined(current_predicate(Name/Arity), Callable) :-
    \+ functor(Callable, Name, Arity),
    !.
included_if_defined(\+ Cond, Callable) :-
    !,
    \+ included_if_defined(Cond, Callable).
included_if_defined((A,B), Callable) :-
    !,
    included_if_defined(A, Callable),
    included_if_defined(B, Callable).
included_if_defined((A;B), Callable) :-
    !,
    (   included_if_defined(A, Callable)
    ;   included_if_defined(B, Callable)
    ).


                 /*******************************
                 *    IMPORT/EXPORT HEADERS     *
                 *******************************/

%!  file_imports(+File, -Imports)
%
%   Determine which modules must  be  imported   into  this  one. It
%   considers all called predicates that are   not covered by system
%   predicates. Next, we have three sources to resolve the remaining
%   predicates, which are tried in the   order below. The latter two
%   is dubious.
%
%           * Already existing imports
%           * Imports from other files in the project
%           * Imports from the (autoload) library
%
%   We first resolve all imports to   absolute  files. Localizing is
%   done afterwards.  Imports is a list of
%
%           use_module(FileSpec, Callables)

xref_file_imports(FileSpec, Imports) :-
    canonical_filename(FileSpec, File),
    findall(Called, called_no_builtin(File, Called), Resolve0),
    resolve_old_imports(Resolve0, File, Resolve1, Imports0),
    find_new_imports(Resolve1, File, Imports1),
    disambiguate_imports(Imports1, File, Imports2),
    flatten([Imports0, Imports2], ImportList),
    keysort(ImportList, SortedByFile),
    merge_by_key(SortedByFile, ImportsByFile),
    maplist(make_import(File), ImportsByFile, Imports).

canonical_filename(FileSpec, File) :-
    absolute_file_name(FileSpec,
                       [ file_type(prolog),
                         access(read),
                         file_errors(fail)
                       ],
                       File).

called_no_builtin(File, Callable) :-
    xref_called(File, Callable),
    \+ defined(File, Callable),
    \+ built_in_predicate(Callable).

resolve_old_imports([], _, [], []).
resolve_old_imports([H|T0], File, UnRes, [From-H|T]) :-
    xref_defined(File, H, imported(From)),
    !,
    resolve_old_imports(T0, File, UnRes, T).
resolve_old_imports([H|T0], File, [H|UnRes], Imports) :-
    resolve_old_imports(T0, File, UnRes, Imports).

find_new_imports([], _, []).
find_new_imports([H|T0], File, [FL-H|T]) :-
    findall(F, resolve(H, F), FL0),
    sort(FL0, FL),
    find_new_imports(T0, File, T).

disambiguate_imports(Imports0, File, Imports) :-
    ambiguous_imports(Imports0, Ambig, UnAmbig, _Undef),
    (   Ambig == []
    ->  Imports = UnAmbig
    ;   new(D, xref_disambiguate_import_dialog(File, Ambig)),
        get(D, confirm_centered, Result),
        (   Result == ok
        ->  get(D, result, List),
            send(D, destroy),
            append(UnAmbig, List, Imports)
        )
    ).

ambiguous_imports([], [], [], []).
ambiguous_imports([[]-C|T0], Ambig, UnAmbig, [C|T]) :-
    !,
    ambiguous_imports(T0, Ambig, UnAmbig, T).
ambiguous_imports([[F]-C|T0], Ambig, [F-C|T], Undef) :-
    !,
    ambiguous_imports(T0, Ambig, T, Undef).
ambiguous_imports([A-C|T0], [A-C|T], UnAmbig, Undef) :-
    is_list(A),
    !,
    ambiguous_imports(T0, T, UnAmbig, Undef).


%!  resolve(+Callable, -File)
%
%   Try to find files from which to resolve Callable.

resolve(Callable, File) :-              % Export from module files
    xref_exported(File, Callable),
    atom(File).
resolve(Callable, File) :-              % Non-module files
    defined(File, Callable),
    atom(File),
    \+ xref_module(File, _).
resolve(Callable, File) :-              % The Prolog autoload library
    autoload_predicate(Callable, File).


%!  merge_by_key(+KeyedList, -ListOfKeyValues) is det.
%
%   Example: [a-x, a-y, b-z] --> [a-[x,y], b-[z]]

merge_by_key([], []).
merge_by_key([K-V|T0], [K-[V|Vs]|T]) :-
    same_key(K, T0, Vs, T1),
    merge_by_key(T1, T).

same_key(K, [K-V|T0], [V|VT], T) :-
    !,
    same_key(K, T0, VT, T).
same_key(_, L, [], L).


%!  make_import(+RefFile, +ImportList, -UseModules)
%
%   Glues it all together to make a list of directives.

make_import(RefFile, File-Imports, (:-use_module(ShortPath, PIs))) :-
    local_filename(File, RefFile, ShortPath),
    sort_callables(Imports, SortedImports),
    maplist(predicate_indicator, SortedImports, PIs).

local_filename(File, RefFile, ShortPath) :-
    atom(RefFile),
    file_directory_name(File, Dir),
    file_directory_name(RefFile, Dir),     % i.e. same dir
    !,
    file_base_name(File, Base),
    remove_extension(Base, ShortPath).
local_filename(File, _RefFile, ShortPath) :-
    file_name_on_path(File, ShortPath0),
    remove_extension(ShortPath0, ShortPath).


remove_extension(Term0, Term) :-
    Term0 =.. [Alias,ShortPath0],
    file_name_extension(ShortPath, pl, ShortPath0),
    !,
    Term  =.. [Alias,ShortPath].
remove_extension(ShortPath0, ShortPath) :-
    atom(ShortPath0),
    file_name_extension(ShortPath, pl, ShortPath0),
    !.
remove_extension(Path, Path).

:- pce_begin_class(xref_disambiguate_import_dialog, auto_sized_dialog,
                   "Prompt for alternative sources").

initialise(D, File:name, Ambig:prolog) :->
    send_super(D, initialise, string('Disambiguate calls for %s', File)),
    forall(member(Files-Callable, Ambig),
           send(D, append_row, File, Callable, Files)),
    send(D, append, button(ok)),
    send(D, append, button(cancel)).

append_row(D, File:name, Callable:prolog, Files:prolog) :->
    send(D, append, xref_predicate_text(Callable, @default, File)),
    send(D, append, new(FM, menu(file, cycle)), right),
    send(FM, append, menu_item(@nil, @default, '-- Select --')),
    forall(member(Path, Files),
           (   file_name_on_path(Path, ShortId),
               short_file_name_to_atom(ShortId, Label),
               send(FM, append, menu_item(Path, @default, Label))
           )).

result(D, Disam:prolog) :<-
    "Get disambiguated files"::
    get_chain(D, graphicals, Grs),
    selected_files(Grs, Disam).

selected_files([], []).
selected_files([PreText,Menu|T0], [File-Callable|T]) :-
    send(PreText, instance_of, xref_predicate_text),
    send(Menu, instance_of, menu),
    get(Menu, selection, File),
    atom(File),
    !,
    get(PreText, callable, Callable),
    selected_files(T0, T).
selected_files([_|T0], T) :-
    selected_files(T0, T).


ok(D) :->
    send(D, return, ok).

cancel(D) :->
    send(D, destroy).

:- pce_end_class(xref_disambiguate_import_dialog).

is_module_file(File) :-
    xref_module(File, _).

%!  module_header_text(+File, -Header:string) is det.
%
%   Header is the module header for the non-module file File: the
%   module declaration and the imports it needs, as shown by the header
%   workspace.

module_header_text(File, Header) :-
    xref_file_exports(File, Export),
    xref_file_imports(File, Imports),
    with_output_to(string(Header),
                   forall(member(Decl, [Export|Imports]),
                          portray_clause(Decl))).

%!  add_header_to_file(+File, +Header) is det.
%
%   Insert Header into File, below the comment the file starts with.

add_header_to_file(File, Header) :-
    read_file_to_string(File, Text, [encoding(utf8)]),
    insert_module_header(Text, Header, New),
    setup_call_cleanup(
        open(File, write, Out, [encoding(utf8)]),
        write(Out, New),
        close(Out)).

%!  insert_module_header(+Text, +Header, -NewText) is det.
%
%   NewText is Text with Header inserted below the comment Text starts
%   with, if any, separated by blank lines.  The comment is a block
%   comment or a sequence of lines that start with `%`, optionally
%   after a `#!` line.

insert_module_header(Text, Header, New) :-
    header_insert_point(Text, Pos),
    sub_string(Text, 0, Pos, _, Before),
    sub_string(Text, Pos, _, 0, After0),
    strip_leading_newlines(After0, After),
    (   Before == ""
    ->  Pre = ""
    ;   Pre = "\n"
    ),
    atomics_to_string([Before, Pre, Header, "\n", After], New).

header_insert_point(Text, Pos) :-
    string_codes(Text, Codes),
    phrase(header_comment(Len), Codes, _),
    !,
    Pos = Len.

header_comment(Len) -->
    shebang(L0),
    comment_block(L1),
    { Len is L0+L1 }.

shebang(Len) -->
    "#!",
    !,
    rest_of_line(L),
    { Len is L+2 }.
shebang(0) --> [].

comment_block(Len) -->
    "/*",
    !,
    block_end(L0),
    rest_of_line(L1),
    { Len is 2+L0+L1 }.
comment_block(Len) -->
    percent_lines(Len).

block_end(2) -->
    "*/",
    !.
block_end(Len) -->
    [_],
    block_end(L0),
    { Len is L0+1 }.

percent_lines(Len) -->
    "%",
    !,
    rest_of_line(L0),
    percent_lines(L1),
    { Len is 1+L0+L1 }.
percent_lines(0) --> [].

%   rest_of_line(-Len)// skips to and including the end of the line.

rest_of_line(Len) -->
    "\n",
    !,
    { Len = 1 }.
rest_of_line(Len) -->
    [_],
    !,
    rest_of_line(L0),
    { Len is L0+1 }.
rest_of_line(0) --> [].

strip_leading_newlines(S0, S) :-
    (   sub_string(S0, 0, 1, _, "\n")
    ->  sub_string(S0, 1, _, 0, S1),
        strip_leading_newlines(S1, S)
    ;   S = S0
    ).

%!  xref_file_exports(+File, -Exports)
%
%   Produce the export-header for non-module files.  Fails if the
%   file is already a module file.

xref_file_exports(FileSpec, (:- module(Module, Exports))) :-
    canonical_filename(FileSpec, File),
    \+ xref_module(File, _),
    findall(C, export_link_1(File, _, C), Cs),
    sort_callables(Cs, Sorted),
    file_base_name(File, Base),
    file_name_extension(Module, _, Base),
    maplist(predicate_indicator, Sorted, Exports).
