/*  Part of SWI-Prolog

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

:- module(epilog,
          [ epilog/0,
            epilog/1,                  % :Options
            epilog_attach/1,           % +Options
            ep_main/0,
            epilog_frame/6,            % +Title,+W,+H,+Main,+TID,-Frame
            ep_has_console/1,          % +Thread
                                       % Adjust window
            set_epilog/1,	       % +Option
                                       % Misc helpers
            current_epilog/1,          % -PrologTerminal
            run_in_help_epilog/1       % :Goal
          ]).
:- use_module(library(pce)).
:- use_module(library(tabbed_window)).
:- use_module(library(tab_frame)).
:- use_module(library(pane_frame), [pane_frame_closed_tab/1]).
:- use_module(library(swi_ide), []).
:- use_module(library(pce_template)).
:- use_module(library(toolbar), []).
:- pce_autoload(partof_hyper, library(hyper)).
:- use_module(library(threadutil), []).
:- use_module(library(edit)).
:- use_module(library(pce_util)).
:- use_module(library(uri)).
:- use_module(library(www_browser)).
:- use_module(library(gensym)).
:- use_module(library(editline),
              [el_unwrap/1, el_history_events/2, el_add_history/2, el_wrap/1]).
:- use_module(library(solution_sequences), [distinct/2]).
:- use_module(library(lists),
              [reverse/2, member/2, memberchk/2, nth0/3, list_to_set/2]).
:- autoload(library(epilog_query), [query_wrapper/3, wrap_query/3]).
:- autoload(library(epilog_safe), [code_issues/2]).
:- use_module(library(apply), [exclude/3, maplist/3]).
:- use_module(library(option),
              [meta_options/3, option/3, option/2, merge_options/3,
               select_option/3]).
:- use_module(library(prolog_history), [prolog_history/1]).
:- use_module(library(ansi_term), [ansi_format/3]).
:- use_module(library(error),
              [existence_error/2, must_be/2, permission_error/3]).
:- use_module(library(prolog_code), [pi_head/2]).
:- use_module(library(thread), [call_in_thread/2, call_in_thread/3]).
:- autoload(library(pce_symbol_picker), [symbol_picker/1]).
:- autoload(library(pce_drop_target),
            [drop_target_event/5, drop_target_show_rejected/3]).
:- autoload(library(desktop), [desktop_open/1]).
:- autoload(library(open_document), [open_document_method/2]).
:- autoload(library(process), [process_create/3, process_wait/2]).
:- autoload(library(shell), [shell_command/1]).
:- autoload(library(pce_theme), [adaptive_colour/3]).

:- meta_predicate
    epilog(:),
    epilog_tab(+, :),
    set_epilog(:),
    run_in_help_epilog(0),
    win_insert_menu_item(+, +, +, 0).

:- multifile
    tty_link_hook/5,                     % +PT, +URL, -Label, -Goal, +Options
    auto_link/2,                                    % -Pattern, -Target
    profile/2.                                      % +Profile, -Options



/** <module> XPCE Embedded terminals

This module implements embedded terminals   for XPCE. Embedded terminals
replace `swipl-win`, both the native Win32 version and the Qt version.

@tbd   The   current   version   leans   on    the   console   code   of
library(thread_util). Eventually, this should be properly merged.
@tbd Add a frame with menu bar and tabbed windows for the terminals. Or,
    split horizontal/vertical, like terminator.
*/

%!  ep_main
%
%   Run epilog as main goal

:- dynamic ep_main_running/0.

ep_main :-
    epilog([object(Epilog)]),
    ep_wait(Epilog).

ep_wait(Epilog) :-
    set_thread(self, debug(false)),
    get(Epilog, current_terminal, PT),
    capture_messages(PT),
    setup_call_cleanup(
        ( asserta(ep_main_running),
          send(@prolog_ide, exit_when_idle, @on)
        ),
        ep_wait_,
        ( retractall(ep_main_running),
          ignore(send(@prolog_ide, exit_when_idle, @off))
        )).

ep_wait_ :-
    E = error(Formal,_),
    catch_with_backtrace(ep_wait__, E, true),
    (   var(Formal)
    ->  true
    ;   print_message(warning, E),
        ep_wait_
    ).

ep_wait__ :-
    repeat,
      pce_principal:pce_dispatch(-1, 0.25),         % fd, timeout
      ep_main_end,
    !,
    halt.

ep_main_end :-
    \+ send(@display_manager, has_visible_frames, @on),
    !.
ep_main_end :-
    \+ ep_main_running.

%!  epilog is det.
%!  epilog(:ProfileOrOptions) is det.
%
%   Create a new terminal and open it. If  the argument is an atom it is
%   taken as a _profile name_  and   options  are  taken from profile/2.
%   Options:
%
%     - title(+Title)
%     - rows(+Rows)
%       Height of the initial terminal in lines (default 25)
%     - cols(+Cols)
%       Width of the initial terminal in characters (default 80)
%     - profile(+Name)
%       Take the default options from the profile Name.  See profile/2.
%       A profile/2 clause may use this option itself to refine another
%       profile.
%     - init(:Goal)
%       Run Goal as initialization goal. Default is `version` for the
%       first and `true` for subsequent terminals.
%     - goal(:Goal)
%       Run Goal as REPL loop.  Default is `prolog`.
%     - cwd(+Directory)
%       Directory in which to start an OS shell using shell/0.
%     - inject(+Spec)
%       Type Spec at the terminal once it is connected.  Spec is an item
%       or a list of items.  A string is typed as a line of text, any
%       other item as a Prolog goal (see ->inject).  Unlike init(:Goal),
%       which runs in the Prolog thread, this is read by whoever reads
%       the terminal, e.g., the shell of goal(shell).
%     - background(+Colour)
%       Background colour for the terminal.  Colour is a colour name,
%       a term rgb(R,G,B), or a list `Theme = Colour`, e.g.,
%       `[light=lightgoldenrodyellow, dark='#33301e']`.  A single
%       colour, or the colour for the `light` theme, is adapted to the
%       active theme: if a dark theme is active, a light colour becomes
%       a dark colour of the same hue and vice versa.  See
%       adaptive_colour/3.
%     - foreground(+Colour)
%       Text colour for the terminal.  Colour is the same as for
%       background(Colour).
%     - main(+Bool)
%       If `true`, act as main window.   In this case epilog/1
%       runs the main thread and halts after the last window that
%       wants to keep the application alive has been closed.  See
%       `frame<-keep_alive`.
%     - object(-Epilog)
%       Get the xpce object reference for the created terminal.

epilog :-
    epilog([]).

epilog(M:Profile) :-
    atom(Profile),
    !,
    epilog(M:[profile(Profile)]).
epilog(M:Options0) :-
    option(profile(Profile), Options0, prolog),
    profile_options(Profile, ProfileOptions),
    merge_options(Options0, ProfileOptions, Options1),
    meta_options(is_meta, M:Options1, Options),
    fix_term,
    setup_history,
    option(name(Name),   Options, @default),
    option(title(Title), Options, @default),
    option(rows(Height), Options, @default),
    option(cols(Width),  Options, @default),
    option(main(IsMain), Options, @off),
    epilog_frame(Title, Width, Height, IsMain, @default, Epilog),
    epilog_name(Name, IsMain, TheName),
    send(Epilog, name, TheName),
    get(Epilog, current_terminal, PT),
    configure_terminal(PT, Profile, Options),
    ignore(send(PT?window, pane_exposed)),  % the tab was named before this
    ignore(option(object(Epilog), Options)),
    set_active_terminal(PT),

    send(Epilog, open),
    (   get(Epilog, attribute, main, @on)
    ->  ep_wait(Epilog)
    ;   true
    ).

is_meta(goal).
is_meta(init).

%!  epilog_frame(+Title, +Width, +Height, +Main, +TID, -Frame) is det.
%
%   A window of the IDE running one terminal, not yet open.  Every window
%   belongs to @prolog_ide, whichever tool opened it, so that one holding
%   a terminal and an editor behaves the same however it was made.

epilog_frame(Title, Width, Height, Main, TID, F) :-
    new(W, epilog_window(@default, Width, Height, TID)),
    (   current_prolog_terminal(_, _)
    ->  true
    ;   send(W, history, on)            % use history on the first
    ),
    new(F, pane_frame(@prolog_ide, 'SWI-Prolog')),
    (   is_true(Main)
    ->  send(F, attribute, main, @on)
    ;   true
    ),
    send(F, append_terminal, W, @on),
    (   Title == @default
    ->  true
    ;   send(F, tab_label, Title)
    ).

%!  is_true(+Bool) is semidet.
%
%   True for either way of saying yes.  This used to be a method, whose
%   `bool' argument XPCE converted for us; epilog/1 takes main(true) from
%   an option list -- that is how boot/toplevel.pl asks for the console
%   that must not return to the toplevel -- while a caller inside XPCE
%   says @on.

is_true(@on).
is_true(true).

%!  epilog_name(+Spec, +IsMain, -Name) is det.
%
%   <-name of an Epilog window.  The main console is `main'; the rest are
%   numbered, so that every window can be found back by name.

epilog_name(@default, Main, Name), is_true(Main) => Name = main.
epilog_name(@default, _,   Name) => gensym(epilog, Name).
epilog_name(Name0,    _,   Name) => Name = Name0.

%!  epilog_tab(+Frame, :Spec) is det.
%
%   Open a new tab in Frame.  Spec is a profile name or a list of options
%   as epilog/1 takes them; it is the same terminal in another place.

epilog_tab(Frame, M:Profile) :-
    atom(Profile),
    !,
    epilog_tab(Frame, M:[profile(Profile)]).
epilog_tab(Frame, M:Options0) :-
    option(profile(Profile), Options0, prolog),
    profile_options(Profile, ProfileOptions),
    merge_options(Options0, ProfileOptions, Options1),
    meta_options(is_meta, M:Options1, Options),
    new(W, epilog_window),
    get(W, terminal, PT),
    configure_terminal(PT, Profile, Options),
    send(Frame, append_terminal, W, @on),
    send(Frame, keyboard_focus, W).

%!  configure_terminal(+Terminal, +Profile, +Options) is det.
%
%   Set Terminal up for Profile.  Shared by the window epilog/1 opens and
%   the tab epilog_tab/2 adds to one.

configure_terminal(PT, Profile, Options) :-
    send(PT, profile, Profile),
    on_option(init(Init),            Options, send(PT, goal_init, Init)),
    on_option(goal(Goal),            Options, send(PT, goal, Goal)),
    on_option(cwd(CWD),              Options, send(PT, process_cwd, CWD)),
    on_option(inject(Text),          Options, set_inject(PT, Text)),
    on_option(background(Colour),    Options,
              set_profile_colour(PT, Profile, background, Colour)),
    on_option(foreground(Colour),    Options,
              set_profile_colour(PT, Profile, foreground, Colour)).

%!  set_profile_colour(+Terminal, +Profile, +Which, +Colour) is det.
%
%   Set a colour of a terminal from a profile.  The colour is the theme
%   colour `epilog_<profile>_<which>`.  Colour may also be a colour
%   object, e.g., when copying the colour of an existing terminal.

set_profile_colour(PT, Profile, Which, Spec) :-
    format(atom(Name), 'epilog_~w_~w', [Profile, Which]),
    theme_colour(Name, Which, Spec, Colour),
    set_colour(Which, PT, Colour).

%!  theme_colour(+Name, +Which, +Spec, -Colour) is det.
%
%   Define the theme colour Name from Spec, the colour the user asked
%   for, which adapts to the theme.  See adaptive_colour/3.  If Spec is
%   a colour object, e.g., the colour of an existing terminal, this is
%   used as is.

theme_colour(_Name, _Which, Colour, Colour) :-
    is_object_reference(Colour),
    !.
theme_colour(Name, Which, Spec0, Name) :-
    theme_spec(Spec0, Spec),
    colour_reference(Which, Reference),
    adaptive_colour(Name, Spec, Reference).

theme_spec(List, Spec), is_list(List) =>
    maplist(theme_spec_value, List, Spec).
theme_spec(Colour, Spec) =>
    pce_colour(Colour, Spec).

theme_spec_value(Theme=Colour0, Theme=Colour) :-
    pce_colour(Colour0, Colour).

%   The theme colour whose brightness the colour must agree with.

colour_reference(background,           ui_window_background).
colour_reference(foreground,           ui_window_foreground).
colour_reference(selection_background, ui_text_selection_background).
colour_reference(selection_foreground, ui_window_foreground).

%!  on_option(+Option, +Options, :Goal) is det.
%
%   Run Goal if Option appears in Options.

:- meta_predicate
    on_option(+, +, 0).

on_option(Opt, Options, Goal) :-
    (   option(Opt, Options)
    ->  call(Goal)
    ;   true
    ).

%!  epilog_attach(+Options) is det.
%
%   Attach an epilog window to the currently running thread.

epilog_attach(_Options) :-
    thread_self(Thread),
    current_prolog_terminal(Thread, PT),
    !,
    print_message(informational, epilog(already_attached(Thread, PT))).
epilog_attach(_Options) :-
    thread_self(Thread),
    pce_thread(Thread),
    !,
    print_message(warning, epilog(cannot_attach(Thread))).
epilog_attach(Options) :-
    thread_self(Thread),
    thread_property(Thread, id(TID)),
    fix_term,
    detach_context(RestoreContext),
    set_thread(Thread, class(console)),
    set_prolog_flag(save_history, false),
    in_pce_thread(create_epilog(TID, Options)),
    thread_get_message('$epilog'(PT, PTY)),
    prolog_listen(this_thread_exit, terminated),
    set_prolog_flag(query_debug_settings, debug(false, false)),
    set_terminal_flags,
    attach_terminal(PT, PTY, []),
    asserta(current_prolog_terminal(Thread, PT)),
    asserta(attached_terminal(PT, RestoreContext)).

create_epilog(TID, Options) :-
    option(name(Name),   Options, @default),
    option(title(Title), Options, @default),
    option(rows(Height), Options, @default),
    option(cols(Width),  Options, @default),
    epilog_frame(Title, Width, Height, @off, TID, Epilog),
    epilog_name(Name, @off, TheName),
    send(Epilog, name, TheName),
    send(Epilog, open).

detach_context(ctx(In,Out,Err,Class)) :-
    stream_property(In, alias(user_input)),
    stream_property(Out, alias(user_output)),
    stream_property(Err, alias(user_error)),
    thread_self(Self),
    ignore(thread_property(Self, class(Class))).


restore_io(ctx(OIn,OOut,OErr,Class)) :-
    dbg_format("Calling restore_io~n", []),
    unwrap_editline,
    stream_property(CIn, alias(user_input)),
    stream_property(COut, alias(user_output)),
    stream_property(CErr, alias(user_error)),
    dbg_format("Current streams: ~p~n", [t(CIn,COut,CErr)]),
    set_std_streams(OIn, OOut, OErr),
    close(CIn, [force(true)]),
    close(COut, [force(true)]),
    close(CErr, [force(true)]),
    (   atom(Class)
    ->  thread_self(Self),
        set_thread(Self, class(Class))
    ;   true
    ).

dbg_format(Fmt, Args) :-
    setup_call_cleanup(
        open("/proc/self/fd/2", write, Out),
        format(Out, Fmt, Args),
        close(Out)).


%!  fix_term
%
%   Ensure a sensible ``TERM`` setting. We  have   a  problem  if we use
%   `swipl` in a terminal that is not compatible with `xterm`.
%
%   We claim ``xterm-256color``: the  terminal   implements  the  string
%   capabilities of that description  and  the   colours  it  adds, from
%   ANSI 16 through the 256 colour cube  to   24  bit  RGB. What it does
%   ignore  are  the  attributes  it  cannot  draw  (dim, slow blink and
%   invisible), printer control and left/right margins.
%
%   ``TERM_PROGRAM`` must be updated along  with   it.  We  are not the
%   terminal we were started from, and  a   stale  value makes programs
%   apply that terminal's quirks to ours.   Notably ansi_get_color/2 does
%   not query a terminal that says it is `Apple_Terminal`, which would
%   leave every program started from an Epilog window unable to find out
%   the colours of the window it runs in.

fix_term :-
    current_prolog_flag(windows, true),
    !.
fix_term :-
    \+ current_prolog_flag(epilog, true),
    getenv('TERM', _),
    !.
fix_term :-
    setenv('TERM', 'xterm-256color'),
    setenv('TERM_PROGRAM', 'Epilog').

%!  ep_has_console(?Thread)
%
%   True when Thread has an Epilog console.

ep_has_console(Thread) :-
    current_prolog_terminal(Thread, _PT).

%!  current_epilog(-PrologTerminal) is semidet.
%
%   True when PrologTerminal is the currently active terminal.

current_epilog(PrologTerminal) :-
    active_terminal(PrologTerminal),
    !.

%!  setup_history
%
%   Whether or not to transfer the history.

setup_history :-
    current_prolog_terminal(_,_),
    !.
setup_history :-
    set_prolog_flag(save_history, false).

:- dynamic
    current_prolog_terminal/2,  % ?Thread, ?TerminalObject
    terminal_input/6,           % TerminalObject, PTY, In, Out, Error,
    attached_terminal/2,        % TerminalObject, RestoreInfo
                                % EditLine
    active_terminal/1.          % TerminalObject

%!  current_profile(-Name, -Label) is nondet.
%
%   True when Name is a known profile name to be announced using Label.

current_profile(Name, Label) :-
    distinct(Name, (default_profile(Name,_) ; profile(Name,_))),
    Error = error(_,_),
    catch(profile_options(Name, Options), Error,
          ( print_message(warning, Error),   % a broken profile may not
            fail                             % take the others with it
          )),
    option(label(Label), Options, Name).

%!  profile_options(+Name, -Options) is det.
%
%   True when Options are the options to   create a new Epilog window in
%   the profile Name.  A  profile  that   names  another  in  a profile/1
%   option refines that one: its own options win.

profile_options(Name, Options) :-
    profile_options(Name, [], Options).

profile_options(Name, Seen, _) :-
    memberchk(Name, Seen),
    !,
    permission_error(inherit, epilog_profile, Name).
profile_options(Name, Seen, Options) :-
    own_profile_options(Name, Options0),
    profile_label(Name, Options0, Options1),
    (   select_option(profile(Super), Options1, Options2)
    ->  profile_options(Super, [Name|Seen], SuperOptions),
        merge_options(Options2, SuperOptions, Options)
    ;   Options = Options1
    ).

%!  profile_label(+Name, +Options0, -Options) is det.
%
%   Give a profile a label of its own before  it takes any from the one
%   it refines: a profile is announced by  its label, else its title, and
%   else its name.  Inheriting the label  would   announce  it as the very
%   profile it refines.

profile_label(_, Options0, Options0) :-
    option(label(_), Options0),
    !.
profile_label(Name, Options0, [label(Label)|Options0]) :-
    option(title(Label), Options0, Name).

own_profile_options(Name, Options) :-
    default_profile(Name, Opts0),
    profile(Name, UserOpts),
    !,
    merge_options(UserOpts, Opts0, Options).
own_profile_options(Name, Options) :-
    profile(Name, Options),
    !.
own_profile_options(Name, Options) :-
    default_profile(Name, Options),
    !.
own_profile_options(Name, _) :-
    existence_error(epilog_profile, Name).

%!  profile(?Name, ?Options) is nondet.
%
%   Multifile hook that  defines  available   profiles  for  new  Epilog
%   windows. Name is the name of the  profile   and Options is an option
%   list for epilog/1. Options defined  here   overrule those of a built
%   in profile with the same name.  A   profile/1  option in Options is a
%   profile to refine, taking its options for  the ones we do not give
%   ourselves.  The label is the exception:  a   profile  is announced by
%   its own label, else its own title,  and else its name.  Note that
%   goals in Options are qualified in the module that calls epilog/1.
%
%   For example, a shell in a fixed place to build in:
%
%       ```
%       epilog:profile(build,
%                      [ profile(shell),
%                        label('Build'),
%                        cwd('/home/me/src/swipl-devel/build'),
%                        inject(["ninja"])
%                      ]).
%       ```

%!  default_profile(?Name, ?Options) is nondet.
%
%   Built-in profiles: `prolog` runs the  Prolog   top level and `shell`
%   runs the user's shell. A profile/2 clause with the same name
%   overrules the options below.

default_profile(prolog, [ label('Prolog')
                        ]).
default_profile(shell,  [ title('SWI-Prolog OS shell'),
                          label('OS shell'),
                          init(true),
                          goal(shell)
                        ]).


                /*******************************
                *            ICONS             *
                *******************************/

%   The icons of a terminal's tab; see `epilog_window <-pane_icon'.

resource(epilog_process, image, library('trace/icons/terminal.svg')).

:- pce_global(@epilog_done_icon, make_done_icon).
:- pce_global(@epilog_process_icon,
              new(image(resource(epilog_process)))).

make_done_icon(Ref) :-
    get(@pce_image, grayscale, Grey),
    Ref = @Name,
    send(Grey, name_reference, Name).


                /*******************************
                *           CLASSES            *
                *******************************/

:- pce_begin_class(prolog_terminal, terminal_image,
                   "Terminal for running a Prolog thread").

variable(goal_init,     prolog := version,    both, "Goal to run for init").
variable(goal,          prolog := prolog,     both, "Main goal").
variable(profile,       name := prolog,       both, "Profile used to create").
variable(process_cwd,   [name]*,              both, "Directory for processes").
variable(inject_items,  prolog := '',         both, "Lines/goals to type when connected").
variable(saved_input,   prolog := none,       both, "Line to restore after ->inject").
variable(popup,         popup*,               get,  "Terminal popup").
variable(popup_gesture, popup_gesture*,       none, "Gesture to show menu").
variable(block_popup,   popup*,               get,  "Popup for a block marker").
variable(block_gesture, popup_gesture*,       none, "Gesture to show that").
variable(history,       {on,off,copy} := off, none, "Support history").
variable(save_history,  bool := @off,         none, "Save history on exit").
variable(fold_previous, bool,                 both,
         "Fold the previous command when one is entered").
variable(current_link,	name*,                get,  "Link under popup").
variable(current_block,	terminal_block*,      get,  "Block under popup").
variable(query,         string*,              get,  "Last toplevel query").
variable(query_status,  {none,running,done} := none, get,
         "Whether <-query still runs").
variable(toplevel_prompt, bool := @off,       none, "Line read is a query").

class_variable(inject_tries, int, [windows(5), unix(20)]).
%!  .fold_previous
%
%   If @on, fold the output of the previous query when a new query is
%   entered, so only the last output is shown in full.  Folded output
%   can be shown again using the triangle in the margin beside the
%   query.

class_variable(fold_previous, bool, @off).

%!  binding(?Key, ?Method)
%
%   Epilog specific bindings. These are  used   to  create  the `epilog`
%   key_binding object.

binding('\\C-y',     paste_quoted).
binding('\\C-x',     prefix_or_cut).  % cut when there is a selection
binding('\\C-x8',    prefix).
binding('\\C-x8RET', insert_symbol).
binding('\\C-x8s',   insert_symbol).
binding('\\C-x2',    split_horizontally). % Emacs compatibility
binding('\\C-x3',    split_vertically).
binding('\\C-x0',    delete_window).
binding('\\C-x1',    only_window).
binding('\\C-xo',    other_window).
binding('\\C-\\S-o', split_horizontally). % Terminator compatibility
binding('\\C-\\S-e', split_vertically).
binding('\\C-\\S-i', new_window).
binding('\\C-\\S-t', new_tab).
binding('\\C-\\S-k', clear_screen).       % Gnome terminal
binding('\\C-\\S-w', close).
binding('\\C-\\S-m', make).
binding('\\C-\\S-v', paste).
binding('\\C-\\S-c', copy).
binding('\\C-\\S-x', cut).           % only inside the input
binding('\\C--',     font_reduce).
binding('\\C-=',     font_default).
binding('\\C-\\S-h', toggle_fold).       % hide the output
binding('\\C-\\S-<cursor_up>',   previous_prompt).
binding('\\C-\\S-<cursor_down>', next_prompt).
binding('<f5>',      trace_mode).
binding('\\S-<f5>',  debug_mode).
binding('\\C-<f5>',  gui_debug).
binding('<f6>',      debugging).
:- if(current_prolog_flag(apple, true)).
binding(Key, Method) :-
    pce_keybinding:binding(apple, epilog, Bindings),
    member(Key = Method, Bindings).
:- endif.

key_binding(KB) :-
    get(@key_bindings, member, epilog, KB),
    !.
key_binding(KB) :-
    new(KB, key_binding(epilog, terminal)),
    forall(binding(Key, Method),
           send(KB, function, Key, Method)),
    send(KB, apply_user_bindings).

:- multifile pce_keybinding:alt_binding_function/2.

pce_keybinding:alt_binding_function(copy,      copy_or_interrupt).
pce_keybinding:alt_binding_function(interrupt, copy_or_interrupt).

epilog_accelerators(Popup, KeyBinding) :-
    get_chain(Popup, members, Items),
    (   member(Item, Items),
        get(Item, value, MethodName),
        get(KeyBinding, accelerator_label, MethodName, Accell),
        send(Item, accelerator, Accell),
        fail
    ;   true
    ).

initialise(PT) :->
    "Create Prolog terminal"::
    send_super(PT, initialise),
    key_binding(KB),
    send(PT, bindings, KB),
    send(PT, name, terminal),
    send(PT, link_message, message(@receiver, open_link, @arg1)),
    send(PT, hover_message, message(@receiver, link_feedback, @arg1, @arg2)),
    forall(auto_link(Pattern, Target),
           send(PT, auto_link, regex(Pattern), Target)),
    send(PT, popup, new(P, pane_popup)),
    send(P, update_message, message(PT, update_popup, @receiver, @event)),
    Terminal = @event?receiver,
    send_list(P, append,
              [ menu_item(copy,
                          message(Terminal, copy),
                          condition := message(Terminal, has_selection)),
                menu_item(paste,
                          message(Terminal, paste)),
                menu_item(paste_quoted,
                          message(Terminal, paste_quoted)),
                menu_item(insert_symbol,
                          message(Terminal, insert_symbol)),
                menu_item(select_all,
                          message(Terminal, select_all),
                          end_group := @on),
                menu_item(link,
                          message(Terminal, link_action),
                          end_group := @on),
                menu_item(copy_command,
                          message(Terminal, copy_block, command)),
                menu_item(copy_output,
                          message(Terminal, copy_block, output)),
                menu_item(fold_output,
                          message(Terminal, fold_block),
                          end_group := @on),
                menu_item(clear_screen,
                          message(Terminal, clear_screen),
                          end_group := @on),
                menu_item(split_horizontally,
                          message(Terminal, split_horizontally)),
                menu_item(split_vertically,
                          message(Terminal, split_vertically)),
                menu_item(new_tab,
                          message(Terminal, new_tab)),
                menu_item(new_window,
                          message(Terminal, new_window),
                          end_group := @on),
                menu_item(interrupt,
                          message(Terminal, interrupt),
                          end_group := @on),
                menu_item(close,
                          message(Terminal, close))
              ]),
    epilog_accelerators(P, KB),
    block_popup(PT, Terminal).

%!  fill_solutions_popup(+Popup) is det.
%
%   Fill the menu that rewrites the query being edited.

fill_solutions_popup(Popup) :-
    findall(Group, query_wrapper(_, _, Group), Groups0),
    list_to_set(Groups0, Groups),
    forall(member(Group, Groups),
           ( forall(query_wrapper(Wrapper, Label, Group),
                    send(Popup, append,
                         menu_item(Wrapper, @default, Label))),
             send(Popup?members?tail, end_group, @on)
           )),
    send(Popup?members?tail, end_group, @off).

%!  block_popup(+Terminal, +Receiver) is det.
%
%   The menu of the triangle in the margin, which is about the one
%   command it stands beside rather than about the terminal.

block_popup(PT, Terminal) :-
    send(PT, block_popup, new(BP, pane_popup)),
    send(BP, update_message,
         message(PT, update_block_popup, @receiver, @event)),
    send_list(BP, append,
              [ menu_item(fold_output,
                          message(Terminal, fold_block)),
                menu_item(hide_all_outputs,
                          message(Terminal, fold_all_blocks, @on)),
                menu_item(show_all_outputs,
                          message(Terminal, fold_all_blocks, @off)),
                menu_item(remove_command,
                          message(Terminal, remove_block),
                          end_group := @on),
                menu_item(copy_command,
                          message(Terminal, copy_block, command)),
                menu_item(copy_output,
                          message(Terminal, copy_block, output)),
                menu_item(copy_both,
                          message(Terminal, copy_block, all)),
                menu_item(select_output,
                          message(Terminal, select_block, output),
                          end_group := @on),
                menu_item(repeat_command,
                          message(Terminal, repeat_block))
              ]).

unlink(PT) :->
    retractall(active_terminal(PT)),
    catch(unlink_terminal_thread(PT), error(_,_), true),
    uncapture_messages(PT),
    send_super(PT, unlink).

unlink_terminal_thread(PT) :- % Epilog attached to a running thread
    retract(attached_terminal(PT, RestoreContext)),
    retract(current_prolog_terminal(Thread, PT)),
    !,
    call_in_thread(Thread, restore_io(RestoreContext)).
unlink_terminal_thread(PT) :- % Normal Epilog window
    retract(current_prolog_terminal(Thread, PT)),
    !,
    send(PT, send, '\u0004'),
    thread_signal(Thread, clean_exit).
unlink_terminal_thread(_).


%!  clean_exit
%
%   Make the console thread exit immediately. Various things can happen,
%   depending in the timing. By setting   `debug_on_error`  to false, we
%   instruct the system not only to stop invoking the debugger, but also
%   to suppress print_message/2 reports if   the  `user_error` stream is
%   lost.

clean_exit :-
    set_prolog_flag(debug_on_error, false),
    thread_exit(console).

log(Fmt, Argv) :-
    setup_call_cleanup(
        open('epilog.log', append, Out),
        format(Out, Fmt, Argv),
        close(Out)).

%!  terminated
%
%   Called from at_exit(Goal) option of the created thread.

terminated :-
    delete_window,
    close_io.

delete_window :-            % Epilog attached to running thread
    thread_self(Me),
    thread_property(Me, id(Id)),
    current_prolog_terminal(Me, PT),
    attached_terminal(PT, _RestoreContext),
    !,
    get_time(Now),
    format_time(string(T), '%+', Now),
    ansi_format(comment, '~N<thread ~w finished at ~s>~n', [Id, T]).
delete_window :-            % Normal Epilog
    thread_self(Me),
    current_prolog_terminal(Me, PT),
    !,
    save_history(PT),
    retractall(terminal_input(PT, _Pty, _In, _Out, _Error, _Edit)),
    retractall(current_prolog_terminal(Me, PT)),
    (   '$run_state'(normal)
    ->  in_pce_thread(send(PT?frame, delete_pane, PT?window))
    ;   true
    ).
delete_window.

close_io :-
    unwrap_editline,
    close(user_input, [force(true)]),
    close(user_output, [force(true)]),
    close(user_error, [force(true)]).

unwrap_editline :-
    current_predicate(el_unwrap/1),
    '$run_state'(normal),            % hangs in el_end() on MacOS
    !,
    catch(el_unwrap(user_input), error(_,_), true).
unwrap_editline.

open_link(PT, Href:name) :->
    "Open a clicked hyperlink"::
    tty_link(PT, Href).

:- pce_group(prolog).

thread(PT, Thread:prolog) :<-
    "Prolog thread connected to this terminal"::
    current_prolog_terminal(Thread, PT).

connect(PT, TID:[name|int]) :->
    get(PT, connect, TID, _Title).

connect(PT, TID:[name|int], Title:[name]) :<-
    "Connect a Prolog thread to the terminal"::
    (   current_prolog_terminal(_Thread, PT)
    ->  Title = @default
    ;   connect(PT, TID, Title)
    ).

update_popup(PT, P:popup, Ev:event) :->
    "Update the popup"::
    update_block_items(PT, P, Ev),
    get(P, member, link, Item),
    (   get(PT, link, Ev, Link),
        link_action(PT, Link, _Action, Label)
    ->  send(Item, active, @on),
        send(PT, slot, current_link, Link),
        send(Item, label, Label)
    ;   send(Item, active, @off),
        send(PT, slot, current_link, @nil),
        send(Item, label, 'Linked file')
    ).

update_solutions(PT, Popup:popup) :->
    "Activate the ways to rewrite the query that apply to it"::
    (   pending_query(PT, Query)
    ->  findall(W, wrap_query(W, Query, _), Wrappers)
    ;   Wrappers = []
    ),
    forall(member_chain(Item, Popup?members),
           (   get(Item, value, Wrapper),
               memberchk(Wrapper, Wrappers)
           ->  send(Item, active, @on)
           ;   send(Item, active, @off)
           )).

%!  pending_query(+PT, -Query:atom) is semidet.
%
%   Query is the query the user is editing.  Fails if the terminal does
%   not read a query or reads the second or later line of one: the
%   toplevel already has the lines before.

pending_query(PT, Query) :-
    get(PT, slot, toplevel_prompt, @on),
    get(PT, input, tuple(TextObj, _Tail)),
    get(TextObj, value, Query).

wrap_query(PT, Wrapper:name) :->
    "Rewrite the query being edited, see library(epilog_query)"::
    pending_query(PT, Query),
    wrap_query(Wrapper, Query, NewQuery),
    !,
    send(PT, clear_input),
    send(PT, send_input, NewQuery).

link_action(PT) :->
    "Consult, open or copy the link the popup was on"::
    get(PT, current_link, Link),
    Link \== @nil,
    link_action(PT, Link, Action, _Label),
    run_link_action(Action, PT).

%!  link_action(+Terminal, +Link, -Action, -Label) is semidet.
%
%   What the popup offers for Link:  consult   a  Prolog  file, open any
%   other file with the desktop's application for it  and copy the link
%   of anything else, typically an http(s):// URL.

link_action(PT, Link, consult(File), Label) :-
    link_file_location(PT, Link, File, _Location),
    file_name_extension(_, Ext, File),
    user:prolog_file_type(Ext, prolog),
    !,
    file_base_name(File, Base),
    format(string(Label), 'Consult ~w', [Base]).
link_action(PT, Link, open(File), Label) :-
    link_file_location(PT, Link, File, _Location),
    !,
    file_base_name(File, Base),
    format(string(Label), 'Open ~w', [Base]).
link_action(_PT, Link, copy(Link), "Copy link").

run_link_action(consult(File), PT) :-
    send(PT, inject, consult(File), @on, signal, @off).
run_link_action(open(File), _PT) :-
    desktop_open(File).
run_link_action(copy(Link), _PT) :-
    send(@display, copy, Link).

:- pce_group(blocks).

prompt_mark(PT, Kind:{prompt,input,output,end}, Cont:[bool]) :->
    "Fold the previous command; restore the line ->inject took out"::
    send_super(PT, prompt_mark, Kind, Cont),
    ignore(track_query(PT, Kind)),
    (   Kind == output,                 % the line was entered
        get(PT, fold_previous, @on),
        get(PT, blocks, Blocks),
        get(Blocks, tail, Current),
        get(Blocks, previous, Current, Previous)
    ->  ignore(send(Previous, fold))
    ;   Kind == input,
        get(PT, saved_input, saved(Text, Tail)),
        get(PT, input, _)               % the first line of a query
    ->  send(PT, saved_input, none),
        restore_input(PT, Text, Tail)
    ;   true
    ).

%!  track_query(+PT, +Kind) is semidet.
%
%   Keep <-query, the last query of the toplevel, and <-query_status,
%   whether it still runs.  Every line the commandline editor reads is
%   marked, also those read/1 and the debugger ask for, so a query is a
%   line entered after a prompt of the toplevel, which is one that holds
%   `?-`.  It runs until the toplevel asks for the next.  A query that
%   spans lines is entered after its last, so the command of the block
%   is all of it.

track_query(PT, input) :-
    get(PT?blocks, tail, Block),
    get(Block, content, all, PromptObj), % no input yet: just the prompt
    get(PromptObj, value, Prompt),
    (   sub_atom(Prompt, _, _, _, '?-')
    ->  send(PT, slot, toplevel_prompt, @on),
        (   get(PT, query_status, running)
        ->  send(PT, slot, query_status, done),
            send(PT, activity_changed)
        ;   true
        )
    ;   send(PT, slot, toplevel_prompt, @off)
    ).
track_query(PT, output) :-
    get(PT, slot, toplevel_prompt, @on),
    get(PT?blocks, tail, Block),
    get(Block, content, command, Command),
    get(Command, value, Text),
    query_label(Text, Query),
    send(PT, slot, query, Query),
    send(PT, slot, query_status, running),
    send(PT, activity_changed).

%!  query_label(+Text, -Label:atom) is semidet.
%
%   A query as one line, without its full stop.  The tab stack shortens
%   it if it does not fit.

query_label(Text, Label) :-
    split_string(Text, " \t\r\n", " \t\r\n", Parts0),
    exclude(==(""), Parts0, Parts),
    atomic_list_concat(Parts, ' ', Line0),
    (   sub_atom(Line0, B, 1, 0, '.')
    ->  sub_atom(Line0, 0, B, _, Line)
    ;   Line = Line0
    ),
    Line \== '',
    Label = Line.

%!  restore_input(+PT, +Text, +Tail) is det.
%
%   Put back the line ->inject took out.  We may not write to the
%   terminal from ->prompt_mark, as the mark is still being parsed, so
%   a timer does it.  The timer is part of PT, like the one of
%   wait_for_reader/1.

restore_input(PT, Text, Tail) :-
    (   get(PT, hypered, restore_timer, Old)
    ->  free(Old)
    ;   true
    ),
    new(Timer, timer(0, message(PT, send_input, Text, Tail))),
    new(_, partof_hyper(PT, Timer, restore_timer, terminal)),
    send(Timer, start, once).


%       The OSC 133 marks of the commandline editor divide the window
%       into blocks: a prompt, the line the user entered and the output
%       it produced.  The terminal keeps them as `terminal_block`
%       objects; what follows is the commands that act on the one the
%       mouse or the caret is on.

update_block_popup(PT, P:popup, Ev:event) :->
    "Update the menu of a block marker"::
    (   get(PT, fold_at, Ev, Block)
    ->  send(PT, slot, current_block, Block)
    ;   get(PT, current_block, Block),
        Block \== @nil
    ),
    (   get(Block, folded, @on)
    ->  send(P?members, for_all, message(@arg1, active, @on)),
        set_label(P, fold_output, 'Show output')
    ;   send(P?members, for_all, message(@arg1, active, @on)),
        set_label(P, fold_output, 'Hide output')
    ),
    get(P, member, repeat_command, Repeat),
    (   at_prompt(PT)
    ->  send(Repeat, active, @on)
    ;   send(Repeat, active, @off)   % typing would go to what is running
    ),
    get(P, member, remove_command, Remove),
    (   get(Block, end, _)           % it has finished writing
    ->  send(Remove, active, @on)
    ;   send(Remove, active, @off)
    ).

set_label(P, Name, Label) :-
    get(P, member, Name, Item),
    send(Item, label, Label).

%!  at_prompt(+Terminal) is semidet.
%
%   True while the client is asking for a line rather than running
%   something, which is when text sent to it is typed rather than fed to
%   what it is doing.

at_prompt(PT) :-
    get(PT, blocks, Chain),
    get(Chain, tail, Last),
    Last \== @nil,
    \+ get(Last, output, _).

select_block(PT, What:[{command,output,all}]) :->
    "Make the block the selection"::
    get(PT, current_block, Block),
    Block \== @nil,
    send(Block, select, What).

remove_block(PT) :->
    "Take the block out of the buffer"::
    get(PT, current_block, Block),
    Block \== @nil,
    send(Block, remove),
    send(PT, slot, current_block, @nil).

repeat_block(PT) :->
    "Type the command of the block again"::
    get(PT, current_block, Block),
    Block \== @nil,
    get(Block, content, command, String),
    get(String, value, Text0),
    Text0 \== '',
    %  <-content hands over the command without the return that entered
    %  it, so what arrives is typed and left for the user to enter.  The
    %  lines of one collected over several do need their returns, and a
    %  line the client reads ends the way a keyboard ends one.
    atomic_list_concat(Lines, '\n', Text0),
    atomic_list_concat(Lines, '\r', Text),
    send(PT, send, Text).

update_block_items(PT, P, Ev) :-
    (   get(PT, block_at, Ev, Block)
    ->  send(PT, slot, current_block, Block),
        (   get(Block, folded, @on)
        ->  Label = 'Show output'
        ;   Label = 'Hide output'
        ),
        Active = @on
    ;   send(PT, slot, current_block, @nil),
        Label = 'Hide output',
        Active = @off
    ),
    get(P, member, fold_output, Fold),
    send(Fold, label, Label),
    forall(member(Name, [copy_command, copy_output, fold_output]),
           ( get(P, member, Name, Item),
             send(Item, active, Active) )).

copy_block(PT, What:[{command,output,all}]) :->
    "Copy the command or its output to the clipboard"::
    get(PT, current_block, Block),
    Block \== @nil,
    send(Block, copy, What, clipboard).

fold_block(PT) :->
    "Hide the output of the block the popup was on, or show it"::
    get(PT, current_block, Block),
    Block \== @nil,
    send(Block, toggle_fold).

fold_all_blocks(PT, Fold:[bool]) :->
    "Hide the output of all blocks"::
    default(Fold, @on, Value),
    %  Not ->for_all over <-blocks: folding a command that printed
    %  nothing, or one still running, fails, and this would report the
    %  work it did as a failure.  ->fold_all passes over those.
    (   Value == @on
    ->  send(PT, fold_all)
    ;   send(PT, unfold_all)
    ).

toggle_fold(PT) :->
    "Hide the output of the command being edited, or show it again"::
    get(PT, blocks, Blocks),
    enum_backwards(Blocks, Block),
    send(Block, toggle_fold),
    !.

enum_backwards(Chain, Member) :-
    get(Chain, tail, Last),
    enum_backwards(Chain, Last, Member).

enum_backwards(_, Current, Current).
enum_backwards(Chain, Current, Member) :-
    get(Chain, previous, Current, Prev),
    enum_backwards(Chain, Prev, Member).

previous_prompt(PT) :->
    "Scroll to the prompt before the topmost one in view"::
    prompt_step(PT, -1).

next_prompt(PT) :->
    "Scroll to the prompt after the topmost one in view"::
    prompt_step(PT, 1).

%!  prompt_step(+Terminal, +Dir) is semidet.
%
%   Scroll to the block Dir away from the one the top of the window is
%   in, which is what makes repeating the command walk the history
%   rather than return to where it started.

prompt_step(PT, Dir) :-
    get(PT, blocks, Chain),
    chain_list(Chain, Blocks),
    Blocks \== [],
    (   get(PT, block_at, point(0, 0), Here),
        nth0(At, Blocks, Here)
    ->  true
    ;   At = 0
    ),
    To is At+Dir,
    nth0(To, Blocks, Block),
    send(Block, scroll_to).

%  Without Now we type the command, whatever reads it.  With Now we
%  only type it if the toplevel reads the first line of a query.  If
%  the user started that line, we take it out and put it back when
%  the toplevel asks for the next query; see prompt_mark/3.
%
%  If Debug is @off, the command runs with the debugger switched off
%  using notrace/1.  This is used for commands the IDE issues on behalf
%  of the user, such as (re)loading a file, that should not be traced
%  when the user has put the toplevel in debug or trace mode.

inject(PT, Command0:prolog,
       Now:now=[bool], OnFail:on_fail=[{fail,warning,signal}],
       Debug:debug=[bool]) :->
    "Inject Prolog goal in commandline; if Now, run it now or fail"::
    (   Now == @on
    ->  (   get(PT, input, tuple(TextObj, Tail))
        ->  typed_command(PT, Debug, Command0, Command),
            (   get(TextObj, size, 0)
            ->  type_command(PT, Command)
            ;   send(PT, clear_input),
                type_command(PT, Command),
                send(PT, saved_input, saved(TextObj, Tail))
            )
        ;   OnFail == warning
        ->  get(PT, frame, Frame),
            plain_command(Command0, Plain),
            format(string(Cmd), '~q.', [Plain]),
            send(@display, inform, Frame, "SWI-Prolog",
                 "Cannot inject \"%s\" into the console \c
                 because the console is currently not reading commands.", Cmd)
        ;   OnFail == signal
        ->  get(PT, thread, Thread),
            (   atom(Thread)
            ->  Id = Thread
            ;   thread_property(Thread, id(Id))
            ),
            signal_command(Debug, Command0, Command),
            thread_signal(Thread, user:Command),
            plain_command(Command0, Plain),
            format(string(Cmd), '~q.', [Plain]),
            send(PT, report, status,
                 "Sent %s to thread %s", Cmd, Id)
        ;   fail
        )
    ;   typed_command(PT, Debug, Command0, Command),
        type_command(PT, Command)
    ).

%!  typed_command(+PT, +Debug, +Command0, -Command) is det.
%!  signal_command(+Debug, +Command0, -Command) is det.
%
%   Wrap Command0 in notrace/1 if Debug is @off.  When typing the
%   command we only do so if the toplevel runs queries in debug or
%   trace mode, so a plain command remains plain.  A signal may
%   interrupt traced code, so there we always wrap.

typed_command(PT, @off, Command0, Command) :-
    terminal_prolog_flag(PT, query_debug_settings,
                         debug(Debugging, Tracing), debug(false, false)),
    (   Debugging == true
    ;   Tracing == true
    ),
    !,
    plain_command(Command0, Plain),
    Command = notrace(Plain).
typed_command(_, _, Command, Command).

signal_command(@off, Command, notrace(Command)) :-
    !.
signal_command(_, Command, Command).

type_command(PT, Command) :-
    plain_command(Command, Plain),
    format(string(Cmd), '~q.\r', [Plain]),
    send(PT, send, Cmd).

plain_command(_M:Command, Command) :-
    pi_head(PI, Command),
    current_predicate(user:PI),
    !.
plain_command(Command, Command).

clear_screen(PT) :->
    "Clean all output (cls)"::
    send(PT, insert, "\e[3J\e[H\e[2J\e[3J\r"),
    send(PT, send, "\f").               % Ctrl-L: re-prompt.

undo(PT) :->
    "Undo the last change to the line being edited"::
    %  libedit binds undo to ^_ (and to ^Z while it is reading a line).
    %  Command-Z is the MacOS way to ask for it, so hand the program on
    %  the terminal the key it understands.
    send(PT, send, "\u001f").

interrupt(PT) :->
    "Interrupt the process running in this terminal"::
    (   send_super(PT, interrupt)       % external process: the tty signals it
    ->  true
    ;   current_prolog_terminal(Thread, PT),
        current_signal(int, SIGINT, debug),
        thread_signal(Thread, SIGINT)
    ).

debug_mode(PT) :->
    "Toggle Prolog debug mode"::
    (   terminal_prolog_flag(PT, query_debug_settings,
                             debug(Debugging, _Tracing), -)
    ->  debug_toggle_command(Debugging, Negate),
        send(PT, inject, Negate, @on, signal)
    ;   true
    ).

debug_toggle_command(true, nodebug).
debug_toggle_command(false, debug).

trace_mode(PT) :->
    "Toggle Prolog trace mode"::
    (   terminal_prolog_flag(PT, query_debug_settings,
                             debug(_Debugging, Tracing), -)
    ->  trace_toggle_command(Tracing, Negate),
        send(PT, inject, Negate, @on, signal)
    ;   true
    ).

trace_toggle_command(true, notrace).
trace_toggle_command(false, trace).

debugging(PT) :->
    "Show debugging status"::
    send(PT, inject, debugging, @on, signal).

gui_debug(PT) :->
    "Toggle Prolog GUI tracer"::
    (   terminal_prolog_flag(PT, gui_tracer, GuiDebug, false)
    ->  gui_debug_toggle_command(GuiDebug, Negate),
        send(PT, inject, Negate, @on, signal)
    ;   true
    ).

gui_debug_toggle_command(true,  noguitracer).
gui_debug_toggle_command(false, guitracer).

make(PT) :->
    "Inject make/0"::
    send(PT, inject, make, @on, signal, @off).

close(PT) :->
    "Close this Prolog shell"::
    get(PT, window, Window),
    (   send(Window, can_close)
    ->  get(PT, frame, Epilog),
        pane_frame_closed_tab(Epilog),
        send(Epilog, delete_pane, Window, @on)
    ;   true
    ).

%!  save_history(+PrologTerminal) is det.
%
%   Save the history for PrologTerminal.

save_history(PT) :-
    terminal_input(PT, _PTY, _In, _Out, _Err, true),
    current_prolog_terminal(Thread, PT),
    !,
    catch(call_in_thread(Thread,
                         catch(prolog_history(save), error(_,_), true),
                         [ timeout(0.1),
                           on_timeout(true)
                         ]),
          error(existence_error(thread, Thread), _),
          true).
save_history(_).

history_events(PT, Events:prolog) :<-
    "Get the CLI history of this terminal"::
    terminal_input(PT, _PTY, In, _Out, _Err, true),
    stream_property(In, file_no(Fd)),
    el_history_events(Fd, Events).

history_events(PT, Events:prolog) :->
    "Insert history events"::
    history_events(PT, Events).

%!  history_events(+PT, +History) is det.
%
%   Activate the history of the new thread.  History is one of
%
%     - []
%       No history
%     - load
%       Load the saved history for this directory
%     - list(Events)
%       Start with a list of events.  This is used if we split a window
%       to copy the contents of the parent.
%
%    Note that this runs in the newly   created thread and cannot invoke
%    methods on XPCE as that will deadlock.

history_events(_PT, []) :-
    !.
history_events(_PT, load) :-
    !,
    prolog_history(enable).
history_events(PT, Events) :-
    terminal_input(PT, _PTY, In, _Out, _Err, true),
    stream_property(In, file_no(Fd)),
    reverse(Events, OldFirst),
    forall(member(_N-Line, OldFirst),
           el_add_history(Fd, Line)).

history(PT, Enabled:enable={on,off,copy}, Save:save=[bool]) :->
    "Enable/disable history"::
    default(Enabled, on, TheEnabled),
    default(Save, @off, TheSave),
    send(PT, slot, history, TheEnabled),
    send(PT, slot, save_history, TheSave),
    ignore(activate_history(PT)).

activate_history(PT) :-
    terminal_input(PT, _PTY, _In, _Out, _Err, _EditLine),
    get(PT, slot, history, Enabled),
    get(PT, slot, save_history, Save),
    (   Enabled == off
    ->  prolog_history(disable)
    ;   Enabled == on
    ->  prolog_history(enable),
        (   Save \== @on
        ->  set_prolog_flag(save_history, false)
        ;   true
        )
    ;   true                            % e.g., `copy`
    ).

parent_history(PT, Events) :-
    get(PT, slot, history, copy),
    get(PT?window, hypered, parent, Parent),
    get(Parent, history_events, Events),
    !.
parent_history(PT, Events) :-
    get(PT, slot, history, on),
    Events = load.
parent_history(_PT, []).

insert_symbol(PT) :->
    "Open the Unicode symbol picker, targeting this terminal"::
    symbol_picker(PT).

paste_quoted(PT) :->
    "Paste as quoted material"::
    send(PT, send, "\u0019").         % Ctrl-Y

%!  parent_thread(+PT, -Thread) is det.
%
%   Find the thread of the terminal splitted.   We use this to clone its
%   Prolog flags.

parent_thread(PT, Thread) :-
    get(PT?window, hypered, parent, ParentEpilog),
    get(ParentEpilog, terminal, ParentPT),
    current_prolog_terminal(Thread, ParentPT),
    !.
parent_thread(_, main).


:- pce_group(event).

event(T, Ev:event) :->
    "Handle popup and drag-and-drop"::
    (   send_super(T, event, Ev)
    ->  (   send(Ev, is_a, activate_keyboard_focus)
        ->  activated(T)
        ;   send(Ev, is_a, 'RET')
        ->  set_active_terminal(T)
        ;   true
        )
    ;   send(Ev, is_popup)
    ->  send(T, show_popup, Ev)
    ;   drop_target_event(T, Ev,
                          'Drop Prolog files or code to load, \c
                           or a query to run',
                          epilog_consult_drop,
                          epilog_text_drop)
    ).

%   `terminal_image ->hover_message` sends ->link_feedback when the
%   pointer gets on or off a link, which includes output moving another
%   link, or none, under a pointer that stands still.

link_feedback(T, Link:name*, Y:int*) :->
    "Tell the report bar where the link under the pointer leads"::
    (   Link == @nil
    ->  Description = @nil,
        Alert = @off
    ;   link_description(T, Link, Description, Alert)
    ),
    report_bar_link(T, Description, Y, Alert).

%!  report_bar_link(+Terminal, +Description, +Y, +Alert) is det.
%
%   Have the report bar over Terminal say what clicking the link the
%   pointer is on does, like the status bar of a web browser.  The text
%   of a link and where it leads need not have anything to do with each
%   other.

report_bar_link(T, Description, Y, Alert) :-
    get(T, device, W),
    get(W, member, epilog_report, Bar),
    !,
    send(Bar, link, Description, Y, Alert).
report_bar_link(_, _, _, _).

%!  link_description(+Terminal, +Link, -Description, -Alert) is det.
%
%   What the report bar says about Link: how to follow it, what that does
%   and where it leads, e.g., "Ctrl-Click to edit /home/me/x.pl:12".
%   Alert is @on if the click hands a file to the application the
%   desktop associates with it and this application may run code from
%   the file.  See open_document_method/2.

link_description(_, 'ellipsis:', Description, @off) :-   % see write_term/2
    !,
    click_to('show the hidden text', [], Description).
link_description(PT, Link, Description, Alert) :-
    tty_link_action(PT, Link, Action),
    action_description(Action, Description, Alert).

action_description(hook(Label, _Goal), Description, @off) :-
    click_to('~w', [Label], Description).
action_description(edit(Location), Description, @off) :-
    location_text(Location, Where),
    click_to('edit ~w', [Where], Description).
action_description(open(File, Method), Description, Alert) :-
    method_verb(Method, Verb, Alert),
    click_to('~w ~w', [Verb, File], Description).
action_description(browse(URL), Description, @off) :-
    click_to('open ~w', [URL], Description).
action_description(none(Link), Description, @off) :-
    format(string(Description), 'Not opened: ~w', [Link]).

method_verb(view,        open, @off).
method_verb(application, open, @on).

%!  click_to(+Format, +Args, -Description) is det.
%
%   Describe following a link.  This is a click using a modifier: see
%   `BUTTON_follow_link` in terminal.c.

click_to(Format, Args, Description) :-
    follow_link_key(Key),
    get(@pce, convert, terminal_image, key_binding, KB),
    get(KB, key_label, Key, Click),
    format(string(What), Format, Args),
    format(string(Description), '~w to ~w', [Click, What]).

:- if(current_prolog_flag(apple, true)).
follow_link_key('\\s-<click>').
:- else.
follow_link_key('\\C-<click>').
:- endif.

location_text(file(File), File) :- !.
location_text(File:Line:Column, Text) :-
    !,
    format(string(Text), '~w:~w:~w', [File, Line, Column]).
location_text(File:Line, Text) :-
    format(string(Text), '~w:~w', [File, Line]).

%!  activated(+Terminal) is det.
%
%   Terminal was given the keyboard.  Tell the window it is a pane of, so
%   that the window knows which of its terminals the user is working in.
%
%   The window need not be a pane_frame: `epilog_window ->initialise' asks
%   class window for a frame by giving it a title, so a terminal that is
%   in no window of the IDE -- one taken out of its tab, or not yet put in
%   one -- still has a plain frame, and a plain frame knows nothing about
%   terminals.  Then all there is to do is note that this is the terminal
%   being worked in, which is what `pane_frame ->current_terminal' ends
%   with as well.

activated(T) :-
    (   get(T?window, pane_frame, Frame)
    ->  send(Frame, current_terminal, T)
    ;   set_active_terminal(T)
    ).

set_active_terminal(PT) :-
    retractall(active_terminal(_)),
    asserta(active_terminal(PT)).

split(T, Dir:{horizontally,vertically}) :->
    "Split this terminal"::
    send(T?window, split, Dir).

split_horizontally(T) :->
    "Split terminal horizontally"::
    send(T, split, horizontally).

split_vertically(T) :->
    "Split terminal vertically"::
    send(T, split, vertically).

delete_window(T) :->
    "Close this terminal, unless it is all its window shows"::
    get(T, window, Window),
    (   send(Window, last_in_frame)
    ->  send(T, report, status, 'Single terminal')
    ;   send(Window, request_close)
    ).

only_window(T) :->
    "Close the other panes of this tab"::
    get(T, window, Window),
    send(Window, only_pane).

other_window(T) :->
    "Move the focus to the next pane of this tab"::
    get(T, window, Window),
    get(Window, pane_frame, F),
    send(F, next_pane).

new_tab(T) :->
    "Open a new terminal in a tab of this window"::
    send(T?window, new_tab).

new_window(T) :->
    "Open a new window"::
    get(T, goal, Goal),
    get(T, background, BG),
    get(T, working_directory, WDir),
    get(T, profile, Profile),
    epilog([ profile(Profile),
             cwd(WDir),
             init(true),
             goal(Goal),
             background(BG)
           ]).

popup(T, Popup:popup*) :->
    "Associate a menu"::
    send(T, slot, popup, Popup),
    (   Popup == @nil
    ->  send(T, slot, popup_gesture, @nil)
    ;   menu_gesture(Popup, G),
        send(T, slot, popup_gesture, G)
    ).

block_popup(T, Popup:popup*) :->
    "Associate a menu with the fold marker of a block"::
    send(T, slot, block_popup, Popup),
    (   Popup == @nil
    ->  send(T, slot, block_gesture, @nil)
    ;   menu_gesture(Popup, G),
        send(T, slot, block_gesture, G)
    ).

%!  menu_gesture(+Popup, -Gesture) is det.
%
%   The gesture that opens Popup: the right   button,  with or without
%   Shift.  While  an  application  such  as  vim,  `less --mouse' or
%   tmux has asked for the mouse,  the   terminal  reports  every click
%   without Shift to it, the right button included.  Shift is the user's
%   way to the terminal itself,  as  it   is  in  xterm,  VTE, kitty,
%   WezTerm and Ghostty, on MacOS too.

menu_gesture(Popup, Gesture) :-
    Gesture = popup_gesture(Popup, right, modifier(@default, up, up, up)).

show_popup(T, Ev:event) :->
    "Open the popup for what the event is on"::
    (   get(T, fold_at, Ev, Block),      % the marker of a block
        get(T, slot, block_gesture, G),
        G \== @nil
    ->  send(T, slot, current_block, Block)
    ;   get(T, slot, popup_gesture, G),
        G \== @nil
    ),
    send(G, event, Ev).

:- pce_group(font).

resize_font(T, Factor:int) :->
    "Resize font to percentage, keep size in chars"::
    get(T, font, Font),
    get(Font, rescale, Factor, NewFont),
    send(T, font, NewFont),
    get(NewFont, points, Points),
    get(T, class_variable_value, font, DefaultFont),
    get(DefaultFont, points, DefPoints),
    Perc is round(Points*100/DefPoints),
    send(T, report, status, 'Resized to %d percent', Perc).

font_magnify(T) :->
    "Increase font 10%"::
    send(T, resize_font, 1.1).

font_reduce(T) :->
    "Decrease font 10%"::
    F is 1/1.1,
    send(T, resize_font, F).

font_default(T) :->
    "Use default font (size)"::
    get(T, class_variable_value, font, DefaultFont),
    send(T, font, DefaultFont),
    send(T, report, status, 'Resized to 100 percent').


                /*******************************
                *     MANAGE PROLOG THREAD     *
                *******************************/

%!  connect(+PT, +TID, -Title) is det.
%
%   Connect to a Prolog thread. If TID  = @default, create a new thread,
%   else connect to the  already  existing   thread.  Title  carries the
%   thread alias or `'Thead <id>'`.

connect(PT, @default, Title) =>
    get(PT, goal_init, Init),
    get(PT, goal, Goal),
    get(PT, process_cwd, CWD),
    gensym(con, Alias),
    send(PT?window, name, Alias),
    get(PT, pty_name, PTY),             % /dev/pty* on Unix, @nil on Windows
    thread_self(Me),
    parent_history(PT, Events),
    parent_thread(PT, Parent),
    console_thread_options(Parent, Alias, Options),
    thread_create(thread_run_interactor(PT, Me, PTY, Init, Goal, CWD, Title,
                                        Events),
                  Thread, Options),
    asserta(current_prolog_terminal(Thread, PT)),
    thread_get_message(Msg),
    (   Msg = title(Title0)
    ->  Title = Title0
    ;   Msg = throw(Error)
    ->  throw(Error)
    ;   Msg = false
    ->  fail
    ).
connect(PT, TID, Title) =>
    thread_property(Thread, id(TID)),
    get(PT, pty_name, PTY),
    thread_title(Title),
    thread_send_message(Thread, '$epilog'(PT, PTY)).

%!  console_thread_options(+Parent, +Alias, -Options) is det.
%
%   Options for the thread of a new  console. It takes the flags of the
%   console it was opened from, but  not   its  debugging:  a thread is
%   created debuggable or not as the  thread   it  inherits from is, and
%   the main thread turns its own debugging   off while it sits in the
%   event loop -- see ep_wait/1. A console  is a toplevel the user works
%   in, so it is debuggable whatever made  it, and so is everything the
%   user creates in it: thread_create/3 hands the flag on.

console_thread_options(Parent, Alias,
                       [ inherit_from(Parent),
                         debug(true),
                         detached(true),
                         alias(Alias),
                         at_exit(terminated),
                         class(console)
                       ]).


%!  set_inject(+PT, +Spec) is det.
%
%   Realise the inject(Spec) option of epilog/1.  As we cannot tell what
%   will run the terminal, the caller does:   a string is a line of text,
%   anything else a Prolog goal, typed by ->inject.

set_inject(PT, Spec) :-
    (   is_list(Spec)
    ->  Items = Spec
    ;   Items = [Spec]
    ),
    maplist(must_be_inject_item, Items),
    send(PT, inject_items, Items).

must_be_inject_item(Item) :-
    (   string(Item)
    ->  true
    ;   must_be(callable, Item)
    ).

%  Text that arrives while a client is  still setting the terminal up is
%  displayed twice: the client reads and echoes it during its setup, and
%  its line editor draws it again at   the prompt. We therefore wait for
%  inject_ready/1, and type anyway when it   does not come. First called
%  from thread_run_interactor/8, i.e., after  the   client  ran its init
%  goal, and by the timer below after that.

inject_pending(PT) :->
    "Type the inject(Spec) items once a client reads them"::
    (   get(PT, inject_items, Items),
        is_list(Items)                          % `` when there is nothing
    ->  (   inject_ready(PT)
        ->  inject_now(PT, Items)
        ;   get(PT, hypered, inject_timer, Timer)
        ->  (   get(Timer, times, 0)            % we just used our last
            ->  inject_now(PT, Items)           % try; type it blind
            ;   true                            % the timer calls us again
            )
        ;   wait_for_reader(PT)
        )
    ;   true
    ).

inject_now(PT, Items) :-
    send(PT, inject_items, ''),                 % once
    (   get(PT, hypered, inject_timer, Timer)
    ->  send(Timer, stop)
    ;   true
    ),
    maplist(inject_item(PT), Items).

%!  wait_for_reader(+PT) is det.
%
%   Have the terminal ask itself again every  50ms, `inject_tries` times.
%   The timer is a part of PT, so that   closing the terminal takes it
%   with it, and it reaches PT back over that same hyper.
%
%   Windows waits fewer times: it cannot  tell   a  reader from a client
%   still setting up (see inject_ready/1),   so the tries are a delay we
%   always pay rather than a bound we rarely reach.

wait_for_reader(PT) :-
    get(PT, class_variable_value, inject_tries, Tries),
    new(Timer, timer(0.05, message(@receiver, send_hyper,
                                   terminal, inject_pending))),
    new(_, partof_hyper(PT, Timer, inject_timer, terminal)),
    send(Timer, start, repeat, Tries).

%!  inject_ready(+PT) is semidet.
%
%   True when a client stopped the tty  from   echoing, which says a line
%   editor took the terminal over and  displays   what  it reads.  We do
%   not use <-foreground_process: a  shell   owns  the  tty from the ~exec
%   on, well before its editor is up.
%
%   Fails while nothing edits, e.g., a  plain   `sh' or a Prolog toplevel
%   without library(editline), and on a platform  that cannot tell.  The
%   tty then echoes our text itself and  nothing repeats it, so the wait
%   only costs us the timeout.

inject_ready(PT) :-
    get(PT, tty_echo, @off).

inject_item(PT, Item) :-
    string(Item),
    !,
    atomics_to_string([Item, "\r"], Line),
    send(PT, send, Line).
inject_item(PT, Goal) :-
    send(PT, inject, Goal).

%!  thread_run_interactor(+PrologTerminal, +CreatorThread, +PTY, +Init,
%!                        +Goal, +CWD, +Title, +History) is det.
%
%   Run the Prolog terminal main thread. Note that this code cannot talk
%   to xpce as  it  will  deadlock.  That   is  why  all  relevant  xpce
%   interaction is done in connect/2 above.
%
%   Q: Will this still deadlock after changes to the XPCE "GIL"?

thread_run_interactor(PT, Creator, PTY, Init, Goal, CWD, Title, History) :-
    set_prolog_flag(query_debug_settings, debug(false, false)),
    set_terminal_flags,
    set_prolog_flag(console_menu, true),
    Error = error(Formal,_),
    (   catch(attach_terminal(PT, PTY, History), Error, true)
    ->  (   var(Formal)
        ->  thread_title(Title),
            thread_send_message(Creator, title(Title)),
            set_process_working_directory(CWD),
            call(Init),
            in_pce_thread(send(PT, inject_pending)),
            ignore(epilog_run(PT, Goal))
        ;   thread_send_message(Creator, throw(Error))
        )
    ;   thread_send_message(Creator, false)
    ).

%!  set_terminal_flags is det.
%
%   Tell Prolog that our terminal  handles   colour,  OSC  8 hyperlinks
%   and ellipses that can be expanded.  The flags are set  _globally_.   Using
%   set_prolog_flag/2  would  only  affect  the  calling  thread  once  a
%   second thread has been created, while  other threads write to the
%   same terminal.  Notably, goals  handed   to  in_pce_thread/1  run in
%   the xpce event thread, which predates the terminal.

set_terminal_flags :-
    create_prolog_flag(hyperlink_term, true, [type(boolean)]),
    create_prolog_flag(ellipsis_term,  true, [type(boolean)]),
    '$update_debugger_write_options',
    create_prolog_flag(color_term,     true, [type(boolean)]).

attach_terminal(PT, PTY, History) :-
    exists_source(library(editline)),
    use_module(library(editline)),
    !,
    pce_open_terminal_image(PT, In, Out, Err),
    set_stream(In,  eof_action(reset)),
    set_std_streams(In, Out, Err),
    set_prolog_flag(tty_control, true),
    call(el_wrap([pipes(true)])),        % Option only for Windows
    register_input(PT, PTY, true, History).
attach_terminal(PT, PTY, History) :-
    pce_open_terminal_image(PT, In, Out, Err),
    set_prolog_IO(In, Out, Err),
    register_input(PT, PTY, false, History).

thread_title(Title) :-
    thread_self(Me),
    (   atom(Me)
    ->  Title = Me
    ;   thread_property(Me, id(Id)),
        format(atom(Title), 'Thread ~w', [Id])
    ).

set_std_streams(In, Out, Err) :-
    set_stream(In,  alias(user_input)),
    set_stream(Out, alias(user_output)),
    set_stream(Err, alias(user_error)),
    set_stream(In,  alias(current_input)),
    set_stream(Out, alias(current_output)).

register_input(PT, PTY, EditLine, History) :-
    stream_property(In, alias(user_input)),
    stream_property(Out, alias(user_output)),
    stream_property(Err, alias(user_error)),
    with_mutex(epilog_capture,
               asserta(terminal_input(PT, PTY, In, Out, Err, EditLine))),
    complete_capture(PT),
    history_events(PT, History).


%!  editline:el_wcwidth(+Code, -Columns) is semidet.
%
%   Hook for library(editline).  Report the number of terminal columns
%   occupied by Code when rendered by this thread's Epilog terminal.
%
%   The default libedit column tracker uses PL_wcwidth(), which reads
%   the static Unicode tables.  Those disagree with us for the symbol
%   and emoji code points an emoji-presenting font draws twice as wide.
%   We therefore ask the terminal itself using <-cwidth, keeping the
%   renderer as the single point of truth.  Failing here (no terminal,
%   or no cell metrics yet) makes libedit fall back to PL_wcwidth().

:- multifile
    editline:el_wcwidth/2.

editline:el_wcwidth(Code, Columns) :-
    thread_self(Thread),
    current_prolog_terminal(Thread, PT),
    object(PT),                         % terminal may already be gone
    get(PT, cwidth, Code, Columns).


%!  tty_link_hook(+Terminal, +Link, -Label, -Goal, +Options) is semidet.
%
%   Multifile hook to handle an OSC8 embedded hyperlink in Terminal, an
%   instance of the class `prolog_terminal`.  Link is an atom.  If the
%   hook takes Link, it binds Label to a text that says what a click
%   does, such as "get help on format/2", and Goal to what a click runs,
%   as call(Goal) in module `epilog`, so it is normally qualified.
%   Label completes the phrase "Ctrl-Click to ...".
%
%   Options is a list for future extensions; currently it is always
%   `[]`.  Options may ask the hook for more, e.g., icon(-Icon) for an
%   icon to show with Label, so hooks should leave options they do not
%   know unbound rather than fail.
%
%   The hook is called whenever the pointer gets on a link, so it must
%   not have side effects.  Goal is only called if the link is clicked.

%!  tty_link_action(+Terminal, +Link, -Action) is det.
%
%   What clicking Link does, which both the report bar and tty_link/2
%   use, so that the bar tells the truth.  Action is one of
%
%     - hook(Label, Goal)
%       Call Goal, as tty_link_hook/5 says.
%     - edit(Location)
%       Edit Location using edit/1.
%     - open(File, Method)
%       Open File using desktop_open/1, where Method is `view` or
%       `application` as in open_document_method/2.
%     - browse(URL)
%       Open URL in the web browser.
%     - none(Link)
%       We do not open Link.

tty_link_action(PT, Link, hook(Label, Goal)) :-
    tty_link_hook(PT, Link, Label, Goal, []),
    !.
tty_link_action(PT, Link, Action) :-
    link_file_location(PT, Link, File, Location),
    !,
    (   Location = file(_)
    ->  open_document_method(File, Method),
        (   Method == edit
        ->  Action = edit(Location)
        ;   Action = open(File, Method)
        )
    ;   Action = edit(Location)
    ).
tty_link_action(_PT, URL, browse(URL)) :-
    browser_url(URL),
    !.
tty_link_action(_PT, Link, none(Link)).

%!  tty_link(+Terminal, +Link) is det.
%
%   Handle clicking a terminal hyperlink.

tty_link(PT, Link) :-
    tty_link_action(PT, Link, Action),
    run_tty_link_action(Action, PT).

run_tty_link_action(hook(_Label, Goal), _PT) :-
    ignore(Goal).
run_tty_link_action(edit(Location), _PT) :-
    call(edit(Location)).
run_tty_link_action(open(File, _Method), _PT) :-
    desktop_open(File).
run_tty_link_action(browse(URL), _PT) :-
    call(www_open_url(URL)).
run_tty_link_action(none(Link), PT) :-
    send(PT, report, warning, 'Not opening %s', Link).

%!  browser_url(+URL) is semidet.
%
%   True when URL is a link we pass  to   the  browser.  The link may be
%   part of the output of any program, e.g.,   a file someone else wrote
%   being listed.  Some desktops  (notably   Windows)  have  handlers for
%   schemes that run code, so we only open the common web schemes.

browser_url(URL) :-
    uri_components(URL, Components),
    uri_data(scheme, Components, Scheme),
    atom(Scheme),
    downcase_atom(Scheme, LwrScheme),
    memberchk(LwrScheme, [http, https, mailto]).

%!  link_file_location(+Terminal, +Link, -File, -Location) is semidet.
%
%   True when Link is a `file:` link to  File, where Location is what to
%   pass to edit/1.  A relative File, as   found by auto_link/2, is
%   relative to the working directory of Terminal.

link_file_location(PT, Link, File, Location) :-
    uri_file_name(Link, File0),
    !,
    (   is_absolute_file_name(File0)
    ->  File = File0
    ;   get(PT, working_directory, Dir),
        directory_file_path(Dir, File0, File)
    ),
    uri_components(Link, Components),
    uri_data(fragment, Components, Fragment),
    fragment_location(Fragment, File, Location).

%!  fragment_location(?Fragment, +File, -Location) is semidet.
%
%   Translate the fragment of a `file://` link  into a location for
%   edit/1.  The fragment holds the line  and optionally the column,
%   both counting from 1 as in edit/1.  The line may be prefixed with
%   ``L``, the form used by GitHub and e.g., ``rg
%   --hyperlink-format=file://{path}#L{line}:{column}``.

fragment_location(Fragment, File, file(File)) :-
    var(Fragment),
    !.
fragment_location(Fragment, File, File:Line:Column) :-
    split_string(Fragment, ":", "L", [LineS,ColumnS]),
    number_string(Line, LineS),
    number_string(Column, ColumnS),
    !.
fragment_location(Fragment, File, File:Line) :-
    split_string(Fragment, "", "L", [LineS]),
    number_string(Line, LineS).

%!  auto_link(-Pattern, -Target) is nondet.
%
%   Text in the terminal that matches the  regex Pattern becomes a link
%   to Target, where `\N` is replaced  by   what  group  N matched (see
%   terminal_image->auto_link).  Text marked as  a   link  by the client
%   (OSC 8) is left alone.  Links are opened by tty_link/2.

auto_link('https?://[^[:space:]<>"\']*[^[:space:]<>"\'.,;:!?)]', @default).
auto_link('([[:alnum:]_./~+-]*[[:alnum:]_]\\.[[:alpha:]][[:alnum:]]*):([0-9]+)(:[0-9]+)?',
          'file:\\1#\\2\\3').

:- pce_group(drop).

%!  epilog_consult_drop(+Terminal, +Paths) is det.
%
%   Drop-target callback: consult dropped Prolog files; briefly flag
%   any non-Prolog files in red.

epilog_consult_drop(Terminal, Paths) :-
    split_dropped_files(Paths, PrologOS, OtherOS),
    (   PrologOS \== []
    ->  prolog_path_list(PrologOS, PrologFiles),
        send(Terminal, inject, consult(PrologFiles), @on, signal, @off)
    ;   OtherOS \== []
    ->  rejection_text(OtherOS, Msg),
        drop_target_show_rejected(Terminal, Msg, 1.5)
    ;   true
    ).

%!  epilog_text_drop(+Terminal, +Text) is det.
%
%   Drop-target callback for text, e.g., code dragged from a web page.
%   Text that starts with `?-` is a query, which we type at the prompt
%   without running it: the user must read it and press Enter.  Other
%   text is a program, which we load by typing `[user].` and the program,
%   such that the user sees what is loaded.  If library(epilog_safe)
%   finds issues, we ask the user first.

epilog_text_drop(Terminal, Text) :-
    split_string(Text, "", " \t\r\n", [Stripped]),
    (   string_concat("?-", QueryText, Stripped)
    ->  epilog_drop_query(Terminal, QueryText)
    ;   epilog_drop_program(Terminal, Stripped)
    ).

epilog_drop_query(Terminal, QueryText) :-
    (   query_line(QueryText, Line)
    ->  (   get(Terminal, input, tuple(TextObj, Tail))
        ->  format(string(Cmd), '~s', [Line]),
            (   get(TextObj, size, 0)
            ->  send(Terminal, send, Cmd)
            ;   send(Terminal, clear_input),
                send(Terminal, send, Cmd),
                send(Terminal, saved_input, saved(TextObj, Tail))
            )
        ;   drop_target_show_rejected(Terminal,
                                      'Not waiting for a query', 1.5)
        )
    ;   drop_target_show_rejected(Terminal,
                                  'Syntax error in dropped query', 1.5)
    ).

%!  query_line(+Text, -Line) is semidet.
%
%   Line is the query in Text, up to and including the full stop, on
%   a single line.  Fails if Text does not start with a valid term.

query_line(Text, Line) :-
    setup_call_cleanup(
        open_string(Text, In),
        catch(( read_term(In, _, [module(user)]),
                character_count(In, End)
              ),
              error(syntax_error(_), _),
              fail),
        close(In)),
    sub_string(Text, 0, End, _, QueryText),
    split_string(QueryText, "\n", "", [First|Rest]),
    maplist(strip_leading_blanks, Rest, Stripped),
    atomic_list_concat([First|Stripped], ' ', Line0),
    split_string(Line0, "", " \t\r", [Line]).

strip_leading_blanks(String, Stripped) :-
    split_string(String, "", " \t\r", [Stripped]).

%!  epilog_drop_program(+Terminal, +Code) is det.
%
%   Load Code by pasting `[user].` and the code at the prompt, followed
%   by Enter and end-of-file, such that the user sees what is loaded.
%   The paste uses bracketed paste mode: newlines do not end the input
%   and tabs do not complete.  When the toplevel runs `[user].`, the
%   code is already in the input buffer.  If library(epilog_safe)
%   finds issues, the user must confirm first.

epilog_drop_program(Terminal, Code) :-
    (   get(Terminal, input, tuple(TextObj, Tail))
    ->  code_issues(Code, Issues),
        (   (   Issues == []
            ->  true
            ;   confirm_drop_issues(Terminal, Issues)
            )
        ->  format(string(Input), "[user].~n~s", [Code]),
            (   get(TextObj, size, 0)
            ->  true
            ;   send(Terminal, clear_input),
                send(Terminal, saved_input, saved(TextObj, Tail))
            ),
            send(Terminal, send_input, Input),
            send(Terminal, send, "\r\u0004")
        ;   true
        )
    ;   drop_target_show_rejected(Terminal, 'Not waiting for a query', 1.5)
    ).

confirm_drop_issues(Terminal, Issues) :-
    atomic_list_concat(Issues, '\n    ', IssueText),
    format(string(Msg),
           'The dropped code may affect more than this Prolog session:~n~n\c
           ~t~4|~w~n~nLoad it anyway?',
           [IssueText]),
    send(@display, confirm, Terminal, 'Load dropped code?', '%s', Msg).

split_dropped_files([], [], []).
split_dropped_files([P|T], [P|PR], O) :-
    file_name_extension(_, Ext, P),
    user:prolog_file_type(Ext, prolog),
    !,
    split_dropped_files(T, PR, O).
split_dropped_files([P|T], PR, [P|O]) :-
    split_dropped_files(T, PR, O).

prolog_path_list([], []).
prolog_path_list([OS|TOS], [Pl|TPl]) :-
    prolog_to_os_filename(Pl, OS),
    prolog_path_list(TOS, TPl).

rejection_text([_], 'Ignored: not a Prolog source file') :- !.
rejection_text(Files, Msg) :-
    length(Files, N),
    format(string(Msg), 'Ignored ~d files: not Prolog source', [N]).

:- pce_group(process).

%       What a terminal runs: a query, a program another process group
%       runs, or a shell waiting in some directory.  The window it is on
%       may label itself after it; see `epilog_window <-pane_label'.

activity_changed(PT) :->
    "Tell my window that what I run may have changed"::
    (   get(PT, window, W),
        send(W, has_send_method, activity_changed)
    ->  send(W, activity_changed)
    ;   true
    ).

foreground_changed(PT) :->
    "Another program holds the terminal, or the shell is back"::
    send_super(PT, foreground_changed),
    send(PT, activity_changed).

%       A shell that does not report its directory (OSC 7) may have
%       changed it with any line it was given, and nothing tells us.
%       ->check_foreground runs shortly after each line sent, which is
%       when we look.

check_foreground(PT) :->
    "A line was sent a little while ago: look at what runs now"::
    send_super(PT, check_foreground),
    send(PT, activity_changed).

working_directory(PT, Dir:name*, Host:name*) :->
    "The client reported its directory (OSC 7)"::
    send_super(PT, working_directory, Dir, Host),
    send(PT, activity_changed).

working_directory(PT, CWD:name) :<-
    "Get the directory for running commands"::
    (   get_super(PT, working_directory, CWD),  % OSC 7 or 9
        CWD \== @nil
    ->  true
    ;   get(PT, foreground_directory, CWD),     % POSIX PTY/Process inspection
        CWD \== @nil
    ->  true
    ;   working_directory(CWD, CWD)             % Prolog default
    ).

consult(PT) :->
    "Ask for a file and consult it"::
    source_file_filter(Filter),
    working_directory(CWD, CWD),
    get(PT?frame, open_file,
        filters := Filter,
        default := CWD,
        allow_many := @on, FileChain),
    chain_list(FileChain, Files),
    send(PT, inject, consult(Files), @on, signal, @off).

edit_file(PT) :->
    "Ask for a file and edit it"::
    source_file_filter(Filter),
    (   current_prolog_flag(associated_file, Default)
    ->  true
    ;   working_directory(Default, Default)
    ),
    get(PT?frame, open_file,
        filters := Filter,
        default := Default,
        File),
    edit(file(File)).

new_file(PT) :->
    "Ask for a file and create it"::
    source_file_filter(Filter),
    working_directory(CWD, CWD),
    get(PT?frame, save_file,
        filters := Filter,
        default := CWD,
        File0),
    ensure_prolog_extension(File0, File),
    edit(file(File)).

toggle_fold_previous(PT) :->
    "Toggle folding the previous command"::
    get(PT, fold_previous, Old),
    (   Old == @on
    ->  New = @off
    ;   New = @on
    ),
    send(PT, fold_previous, New).

:- pce_group(menu).

%       The menu bar asks the terminal it acts on what its items should
%       look like, through `menu_item <-condition'.  Each reads a flag of
%       the Prolog thread this terminal runs, which may be busy, so
%       terminal_prolog_flag/4 gives up after a moment.

update_debug_mode(PT, MI:menu_item) :->
    "Tick the item while the thread is in debug mode"::
    (   terminal_prolog_flag(PT, query_debug_settings,
                             debug(Debugging, _Tracing), -)
    ->  send(MI, selected, Debugging)
    ;   true
    ).

update_trace_mode(PT, MI:menu_item) :->
    "Tick the item while the thread is tracing"::
    (   terminal_prolog_flag(PT, query_debug_settings,
                             debug(_Debugging, Tracing), -)
    ->  send(MI, selected, Tracing)
    ;   true
    ).

update_gui_debug(PT, MI:menu_item) :->
    "Tick the item while the thread uses the GUI tracer"::
    (   terminal_prolog_flag(PT, gui_tracer, GuiTracer, false)
    ->  send(MI, selected, GuiTracer)
    ;   true
    ).

update_fold_previous(PT, MI:menu_item) :->
    "Tick the item while the previous command is folded"::
    (   get(PT, fold_previous, Bool)
    ->  send(MI, selected, Bool)
    ;   true
    ).

:- pce_end_class(prolog_terminal).

%!  source_file_filter(-Filter) is det.
%
%   Chain the file finder takes, offering the Prolog source extensions.

source_file_filter(Filter) :-
    findall(Ext, user:prolog_file_type(Ext, source), Exts),
    chain_list(ExtChain, Exts),
    new(Filter, chain(tuple('Source', ExtChain))).

%!  ensure_prolog_extension(+File0, -File) is det.
%
%   Ensure File has a Prolog extension.

ensure_prolog_extension(File0, File) :-
    file_name_extension(_, Ext, File0),
    user:prolog_file_type(Ext, prolog),
    !,
    File = File0.
ensure_prolog_extension(File0, File) :-
    file_name_extension(File0, pl, File).

%!  terminal_prolog_flag(+Term, +Flag, -Value, +Default) is semidet.
%
%   Get the Prolog flag Flag for the toplevel thread running in Term. If
%   the flag is not defined, unify   Value  with Default. This predicate
%   uses a timeout of 0.1 seconds,   returning  Default on timeout. This
%   guarantees that the console will not  freeze   if  the thread is not
%   responsive.

terminal_prolog_flag(Term, Flag, Value, Default) :-
    current_prolog_terminal(Thread, Term),
    (   catch(call_in_thread(Thread,
                             current_prolog_flag(Flag, Value),
                             [ timeout(0.1),
                               on_timeout(fail)
                             ]),
              error(Formal,_),
              true)
    ->  var(Formal)
    ;   Value = Default
    ).


                /*******************************
                *           TERMINAL           *
                *******************************/

                 /*******************************
                 *          PREFERENCES         *
                 *******************************/

:- multifile pce_preferences:preferences/2.

%   The preferences a user may want to change for an Epilog window.
%   See library(pce_preferences) and the class variable editor.  The
%   caret, fonts and layout are general preferences (see
%   pce_preferences:general/2).

pce_preferences:preferences(epilog_window,
    [ terminal_image - [ font, background, colour,
                         link_style, save_lines, scroll_past_end,
                         scroll_on_output, ansi_colours,
                         exact_case, auto_copy, fold_previous
                       ],
      epilog_report  - [ placement, hide_after, show_links,
                         background, colour ],
      epilog_window  - [ follow_activity ]
    ]).

:- pce_begin_class(epilog_window, window, "Implement an embedded terminal").
:- use_class_template(pane).

variable(terminal, prolog_terminal, get, "The terminal_image").
variable(tab_label,    name*, get, "Name my tab was given").
variable(window_label, name*, get, "Title a client asked for").
variable(window_label_owner, int*, none,
         "Process group that asked for it (@nil: Prolog)").
variable(tid,      [name|int],      get, "Attached thread").
delegate_to(terminal).

%!  .follow_activity
%
%   If @on (default), the tab of a terminal says what it runs: the
%   query, the program another process runs or the directory of a shell
%   waiting for a command.  A tab the user renamed keeps their name.

class_variable(follow_activity, bool, @on,
               "Label my tab after the query, program or directory").

initialise(T, Title:title=[name],
           Width:width=[int], Height:height=[int], TID:[name|int]) :->
    "Create from title, width and height"::
    default(Title, "SWI-Prolog console", TheTitle),
    default(Width, 80, TheWidth),
    default(Height, 25, TheHeight),
    new(TI, prolog_terminal),
    send(TI, scroll_bar, new(SB, scroll_bar(TI, vertical))),
    get(TI, cells_size, TheWidth, TheHeight, size(TW, WH)),
    get(SB, width, SBW),
    WW is TW+SBW,
    send_super(T, initialise, TheTitle, size(WW,WH)),
    send(T, slot, tid, TID),
    send(T, slot, terminal, TI),
    send(T, display, SB),
    send(T, display, TI),
    send(T, display, new(Bar, epilog_report)),  % after TI: it draws on top
    send(Bar, displayed, @off),                 % ->display turned it on
    send(Bar, client, TI),
    send(T, display_fixed, new(split_handle)),  % puts itself in the corner
    send(T, keyboard_focus, TI).

resize(T) :->
    "Place terminal and scrollbar"::
    get(T, size, size(TW, TH)),
    get(T, member, scroll_bar, SB),
    get(SB, width, SBW),
    send(SB, set, round(TW-SBW), 0, @default, TH),
    get(T, member, terminal, TI),
    send(TI, set, 0, 0, round(TW-SBW), TH),
    get(T, member, epilog_report, Bar),
    send(Bar, place, 0, 0, round(TW-SBW), TH).

create(T, Parent:[window]) :->
    "Create the terminal and attach a Prolog thread to it"::
    send_super(T, create, Parent),      % a subwindow is created with the
    get(T, member, terminal, TI),       % window it is displayed on
    get(T, tid, TID),
    get(TI, connect, TID, Title),
    (   Title == @default               % it was connected already
    ->  true
    ;   ignore(send(T, thread_connected, Title))
    ).

%       A tab is named when it is added, which is before its terminal has
%       a thread to be named after, so the name it starts with says what
%       it runs.  Once the thread is there, a Prolog toplevel goes by its
%       alias -- con1, con2 -- and the user renames the thread to rename
%       the tab.  Anything else keeps the name of what it runs: a shell
%       has a thread too, and `con3' would say nothing about it.

keep_alive(_T, Keep:bool) :<-
    "A terminal keeps the application alive"::
    Keep = @on.

handles_prefix(_T, _Key:name) :->
    "The terminal handles all its key sequences"::
    true.

%       A terminal can be closed without asking when its Prolog sits at
%       an empty prompt.  The OSC 133 marks say where the prompt is: if
%       there is none, a query is running or the program reads from the
%       terminal itself.  Before the first prompt it is still starting
%       and can go.  A shell is busy if a program of its own runs
%       in the foreground.  The console that shows the messages of Prolog
%       (see capture_messages/1) is closed without asking only if that
%       ends the application.

can_close(T, Ask:[bool]) :->
    "Succeed if nothing is lost by closing me; unless Ask is @off, ask"::
    (   closing_ends_application(T)
    ->  Ends = @on
    ;   Ends = @off
    ),
    (   close_warning(T, Ends, Why)
    ->  ask_close(T, Ask, Why)
    ;   true
    ).

close_warnings(T, Ends:bool, Warnings:chain) :<-
    "What is lost by closing me"::
    new(Warnings, chain),
    (   close_warning(T, Ends, Why)
    ->  terminal_label(T, Label),
        send(Warnings, append, string('%s: %s', Label, Why))
    ;   true
    ).

close_warning(T, Ends, Why) :-
    get(T, terminal, PT),
    (   Ends == @off,
        capturing(PT, _, _)
    ->  Why = 'This console shows the messages of Prolog'
    ;   terminal_busy(PT, Why)
    ).

terminal_label(T, Label) :-
    (   get(T, pane_tab, Tab)
    ->  get(Tab, label, Label)
    ;   get(T, pane_label, Label)
    ).

closing_ends_application(T) :-
    get(T, pane_frame, F),
    get(F, application, App),
    App \== @nil,
    send(App, has_send_method, closing_ends_application),
    send(App, closing_ends_application, F, chain(T)).

terminal_busy(PT, Why) :-
    get(PT, profile, prolog),
    !,
    \+ send(PT?blocks, empty),         % no prompt yet: still starting
    (   get(PT, input, tuple(Text, _))
    ->  get(Text, size, Len),
        Len > 0,
        Why = 'The command being typed is lost'
    ;   Why = 'A query is running'
    ).
terminal_busy(PT, 'A program is running') :-
    get(PT, foreground_process, Group),
    \+ shell_process(PT, Group).         % a shell waiting for a command

%!  shell_process(?Terminal, ?PID) is nondet.
%
%   True when PID is the shell that run_shell/1 runs in Terminal.  The
%   shell leads its own session, so PID is also its process group.  It
%   puts a command it runs in a group of its own, so if the shell is
%   the foreground process group, it waits for the user to type a
%   command and closing the terminal loses nothing.

:- dynamic shell_process/2.

ask_close(T, Ask, Why) :-
    Ask \== @off,
    get(T, pane_frame, F),
    terminal_label(T, Label),
    send(F, confirm_danger, close, '%s: %s.  Close anyway?', Label, Why).

thread_connected(T, Thread:name) :->
    "Name my tab after the thread that has just been connected"::
    get(T, terminal, PT),
    get(PT, profile, prolog),
    send(T, tab_label, Thread),
    ignore(send(T, update_tab_icon)),
    get(T, pane_label, Label),
    send(T, retitle_tab, Label).

pane_exposed(T) :->
    "Take the name of what I run, which I may only know now"::
    send(T, activity_changed).

activity_changed(T) :->
    "What I run may have changed: relabel my tab"::
    ignore(( get(T, pane_label, Label),
             send(T, retitle_tab, Label)
           )),
    ignore(send(T, update_tab_icon)).

update_tab_icon(T) :->
    "Put <-pane_icon on my tab"::
    my_tab(T, Tab),
    get(T, pane_icon, Icon),
    (   get(Tab, icon, Icon)
    ->  true
    ;   send(Tab, icon, Icon)
    ).

%!  my_tab(+Window, -Tab) is semidet.
%
%   Tab is the tab I am in, if I am the pane it is named after: a tab
%   holding more than one pane is named after the one that has the
%   keyboard; see `pane_frame ->update_tab_label'.

my_tab(T, Tab) :-
    get(T, pane_tab, Tab),
    \+ ( get(Tab, current, Current),
         Current \== @nil,
         Current \== T
       ).

retitle_tab(T, Label:name) :->
    "Put Label on my tab, unless the user named it"::
    my_tab(T, Tab),
    get(Tab, renamed, @off),            % the user named it themselves
    (   get(Tab, label, Label)
    ->  true
    ;   send(Tab, label, Label)
    ).

sibling(T, W:epilog_window) :<-
    "A new terminal window that continues mine"::
    new(W, epilog_window),
    new(_, hyper(W, T, parent, child)),
    send(W, history, copy),
    get(W, terminal, PT),
    get(T, working_directory, WDir),
    send(PT, process_cwd, WDir),
    send(PT, goal_init, true),
    get(T, goal, Goal),
    send(PT, goal, Goal),
    send(PT, profile, T?profile),
    send(PT, background, T?terminal?background).

new_tab(T) :->
    "Add a new terminal in a tab of its own"::
    get(T, sibling, W),
    get(T, frame, Frame),
    send(Frame, append_terminal, W, @on),
    send(Frame, keyboard_focus, W),
    send(Frame, arranged).              % asked for by hand

%       What my tab says.  A program another process runs is named by
%       the title it asked for, else by the name the OS has for it.  A
%       shell waiting for a command is in a directory: what it says in
%       its title is the same, or old.  A query of Prolog runs here
%       rather than in another process, so it comes next, before a title
%       asked for from Prolog.  Failing all, my tab is named after the
%       thread or the profile.

pane_label(T, Label:name) :<-
    "What my tab is called"::
    get(T, terminal, PT),
    (   get(T, class_variable_value, follow_activity, @on)
    ->  activity_label(T, PT, Label)
    ;   client_title(T, _, L)
    ->  Label = L
    ;   base_label(T, PT, Label)
    ).

activity_label(T, PT, Label) :-
    get(PT, foreground_process, Group),
    !,
    (   shell_directory(PT, Group, Dir)
    ->  Label = Dir
    ;   client_title(T, Group, Title)
    ->  Label = Title
    ;   get(PT, foreground_command, Command)
    ->  Label = Command
    ;   base_label(T, PT, Label)
    ).
activity_label(T, PT, Label) :-
    (   get(PT, query_status, running)
    ->  get(PT, query, Label)
    ;   client_title(T, @nil, Title)
    ->  Label = Title
    ;   get(PT, query, Query),
        Query \== @nil
    ->  Label = Query
    ;   base_label(T, PT, Label)
    ).

%       The icon of my tab says what state what it names is in.  Prolog
%       is shown by its logo, greyed once the query has finished; a
%       program another process runs, and a shell, by a terminal.

pane_icon(T, Icon:image) :<-
    "Icon for my tab: what runs and whether it finished"::
    get(T, class_variable_value, follow_activity, @on),
    get(T, terminal, PT),
    (   get(PT, foreground_process, _)
    ->  Icon = @epilog_process_icon
    ;   get(PT, query_status, done)
    ->  Icon = @epilog_done_icon
    ;   Icon = @pce_image
    ).

%!  shell_directory(+PT, ?Group, -Label) is semidet.
%
%   True when the shell in PT waits for a command, in the directory that
%   Label names.

shell_directory(PT, Group, Label) :-
    (   var(Group)
    ->  get(PT, foreground_process, Group)
    ;   true
    ),
    shell_process(PT, Group),
    get(PT, working_directory, Dir),
    directory_label(Dir, Label).

%       A directory is shortened at its start: where it ends is where
%       the shell is.

ellipsize_tab_label(T, Tab:tab, Width:int, Short:char_array) :<-
    "Shorten the label of my tab if it names my directory"::
    get(T, class_variable_value, follow_activity, @on),
    get(T, terminal, PT),
    shell_directory(PT, _, Dir),
    get(Tab, label, Dir),
    get(Dir, ellipsize, Tab?label_font, Width, start, Short).

client_title(T, Owner, Title) :-
    get(T, slot, window_label, Title),
    Title \== @nil,
    get(T, slot, window_label_owner, Owner).

%!  base_label(+Window, +PT, -Label) is det.
%
%   What my tab is called when nothing runs.  `->thread_connected' may
%   tell us the thread before it is registered.

base_label(T, PT, Label) :-
    get(PT, profile, prolog),
    \+ ( current_prolog_terminal(Thread, PT), atom(Thread) ),
    get(T, slot, tab_label, Label),
    Label \== @nil,
    !.
base_label(_, PT, Label) :-
    terminal_base_label(PT, Label).

%!  directory_label(+Dir, -Label) is det.
%
%   Dir, with the home directory as `~`.

directory_label(Dir0, Label) :-
    (   atom_concat(Dir, '/', Dir0),
        Dir \== ''
    ->  true
    ;   Dir = Dir0
    ),
    (   expand_file_name(~, [Home]),
        atom_concat(Home, Rest, Dir),
        (   Rest == ''
        ;   sub_atom(Rest, 0, 1, _, '/')
        )
    ->  atom_concat(~, Rest, Label)
    ;   Label = Dir
    ).

tab_label(T, Label:name) :->
    "Remember the name my tab was given, so that I can put it back"::
    send(T, slot, tab_label, Label).

menu_bar_key(_T, Key:name) :<-
    "Every terminal asks for the same menu bar"::
    Key = epilog.

%       What is worth writing down about a terminal: what it runs and
%       where.  Not the thread, and not what has scrolled past: a restored
%       terminal is a new terminal running the same profile in the same
%       directory, which is what <-sibling makes of a live one.  Only what
%       differs from the profile is written, so a term stays short and
%       follows the profile when that is changed.

pane_kind(_T, Kind:name) :<-
    "How I am written in a description of a window"::
    Kind = terminal.

pane_term(T, Options:prolog) :<-
    "The profile I run and the directory I run it in"::
    get(T, terminal, PT),
    get(PT, profile, Profile),
    profile_options(Profile, FromProfile),
    findall(O, terminal_option(PT, FromProfile, O), Rest),
    Options = [profile(Profile)|Rest].

terminal_option(PT, FromProfile, cwd(CWD)) :-
    get(PT, working_directory, CWD),
    \+ option(cwd(CWD), FromProfile).
terminal_option(PT, FromProfile, goal(Goal)) :-
    get(PT, goal, Goal),
    Goal \== prolog,                    % what the slot says anyway
    \+ option(goal(Goal), FromProfile).
terminal_option(PT, FromProfile, init(Init)) :-
    get(PT, goal_init, Init),
    Init \== version,
    \+ option(init(Init), FromProfile).

pane_term(T, Options:prolog) :->
    "Run what a description asks for"::
    option(profile(Asked), Options, prolog),
    known_profile(Asked, Profile),
    profile_options(Profile, FromProfile),
    merge_options(Options, FromProfile, All),
    get(T, terminal, PT),
    configure_terminal(PT, Profile, All).

%!  known_profile(+Asked, -Profile) is det.
%
%   A description may name a profile that is no longer defined -- it was
%   written on another machine, or the clause defining it has gone.  Fall
%   back on the plain Prolog one rather than lose the terminal, as
%   current_profile/2 carries on past a profile it cannot work out.

known_profile(Asked, Profile) :-
    (   catch(profile_options(Asked, _), _, fail)
    ->  Profile = Asked
    ;   print_message(warning, pane_frame(no_such_profile(Asked, prolog))),
        Profile = prolog
    ).

unlink(T) :->
    "Save the command line history of my terminal"::
    ignore(send(T, save_history)),
    send_super(T, unlink).

%       What a terminal puts on the menu bar of whatever window it is in.
%       The frame has already put the menus of its application there, so
%       the File items go in front of that application's own, and the
%       Debug menu is made if it is not there.
%
%       `Term' is read when an item is chosen or a menu opens, so it is
%       whichever terminal is current then rather than the one that built
%       the bar.

fill_menu_bar(_T, MD:tool_dialog) :->
    "Put the menus of a terminal on the bar"::
    Term = @event?receiver?frame?current_terminal,
    %  Each goes immediately before the item the application put first,
    %  so they keep the order they are written in here.
    forall(member(Item,
                  [ menu_item(consult,
                              message(Term, consult)),
                    menu_item(edit,
                              message(Term, edit_file)),
                    menu_item(new_prolog_file,
                              message(Term, new_file),
                              end_group := @on),
                    menu_item(reload_modified_files,
                              message(Term, make),
                              accelerator := 'Shift-Ctrl-M',
                              end_group := @on)
                  ]),
           send(MD, append, Item, file, editor_in_a_new_tab)),
    send(MD, append, new(NewTab, menu_item(new_tab_with_profile)),
         file, editor_in_a_new_tab),
    send(MD, append, new(NewWindow, menu_item(new_window_with_profile)),
         file, editor_in_a_new_tab),
    send(NewTab, popup,
         new(NewTabPopup, popup(new_tab,
                                message(@prolog, epilog_tab_with_profile,
                                        @event?receiver?frame, @arg1)))),
    send(NewTabPopup, update_message,
         message(@prolog, epilog_profile_menu, @receiver)),
    send(NewWindow, popup,
         new(NewWindowPopup, popup(new_window,
                                   message(@prolog, epilog_with_profile,
                                           @arg1)))),
    send(NewWindowPopup, update_message,
         message(@prolog, epilog_profile_menu, @receiver)),
    get(MD, popup, settings, @on, Settings),
    send(Settings, append,
         new(FoldPrevious,
             menu_item(fold_previous_command,
                       message(Term, toggle_fold_previous)))),
    send(FoldPrevious, condition,
         message(Term, update_fold_previous, FoldPrevious)),
    get(MD, menu_bar, @on, MB),
    send(MB, append,
         new(Solutions, pane_popup(solutions,
                                   message(Term, wrap_query, @arg1)))),
    fill_solutions_popup(Solutions),
    send(Solutions, update_message,
         message(Term, update_solutions, @receiver)),
    debug_popup(MD, Debug),
    send_list(Debug, append,
              [ new(TraceMode,
                    menu_item(trace_mode,
                              message(Term, trace_mode),
                              accelerator := 'F5')),
                new(DebugMode,
                    menu_item(debug_mode,
                              message(Term, debug_mode),
                              accelerator := 'Shift-F5')),
                new(GuiDebug,
                    menu_item('GUI_debugger',
                              message(Term, gui_debug),
                              accelerator := 'Ctrl-F5',
                              end_group := @on)),
                menu_item(show_debug_status,
                          message(Term, debugging),
                          accelerator := 'F6',
                          end_group := @on)
              ]),
    send(Debug, show_current, @on),
    send(Debug, multiple_selection, @on),
    send(DebugMode, condition, message(Term, update_debug_mode, DebugMode)),
    send(TraceMode, condition, message(Term, update_trace_mode, TraceMode)),
    send(GuiDebug,  condition, message(Term, update_gui_debug, GuiDebug)).

%       A title is the client's that asked for it: the program in the
%       foreground, or Prolog itself if none is.  See <-pane_label for
%       when it is shown.

window_label(T, Label:char_array) :->
    "Show the title a client asked for on my tab"::
    (   send(Label, equal, '')          % no title: my tab gets its own
    ->  send(T, slot, window_label, @nil),
        send(T, slot, window_label_owner, @nil)
    ;   send(T, slot, window_label, Label),
        (   get(T?terminal, foreground_process, Owner)
        ->  true
        ;   Owner = @nil
        ),
        send(T, slot, window_label_owner, Owner)
    ),
    (   get(T, pane_tab, Tab),
        send(Tab, instance_of, pane_tab)
    ->  send(T, activity_changed)
    ;   get(T, container, tab_frame, Tab)
    ->  send(Tab, window_label, Label)
    ;   send_super(T, window_label, Label)
    ).

save_history(EW) :->
    "Save the commandline history"::
    get(EW, terminal, PT),
    save_history(PT).

report(T, Type:name, Fmt:[char_array], Args:any ...) :->
    "Show short messages on the bar over the terminal"::
    get(T, member, epilog_report, Bar),
    (   report_on_bar(Type),
        \+ get(Bar, placement, none)
    ->  (   (Fmt == @default ; Fmt == '')
        ->  send(Bar, hide)
        ;   Format =.. [format, Fmt|Args],
            new(S, string),
            send(S, Format),
            %  A message from something that holds the keyboard -- an
            %  incremental search -- is its prompt, not a remark: it
            %  stays until that something says it is done.
            get(T, member, terminal, TI),
            (   get(TI, focus_function, @nil)
            ->  Transient = @on
            ;   Transient = @off
            ),
            send(Bar, show, Type, S, Transient),
            %  The boxes say what counts as a match, which is what a
            %  search looks for and, when one is up, what the other
            %  occurrences of the selection are.  ->show takes them
            %  away again, so they go back after it.
            (   search_options(TI)
            ->  send(Bar, search_options,
                     TI?exact_case, TI?match_word)
            ;   true
            )
        )
    ;   Report =.. [report, Type, Fmt|Args],
        send_super(T, Report)
    ).

%!  report_on_bar(+Type) is semidet.
%
%   Message kinds the bar takes.  The ones that ask something of the
%   user, or that must not be missed, keep the dialog they had.

report_on_bar(status).
report_on_bar(warning).

%!  search_options(+Terminal) is semidet.
%
%   True when the terminal is matching something, so that the two boxes
%   saying what counts as a match are worth showing: an incremental
%   search is running, or a selection whose other occurrences are
%   highlighted.

search_options(TI) :-
    (   \+ get(TI, focus_function, @nil)
    ;   \+ get(TI, selection_string, @nil)
    ),
    !.

:- pce_end_class(epilog_window).

%!  epilog_profile_menu(+Popup) is det.
%!  epilog_tab_with_profile(+Frame, +Profile) is det.
%!  epilog_with_profile(+Profile) is det.
%
%   The profile pullrights of the File menu.  They belong to the terminal
%   rather than to the IDE: nothing but a terminal has a profile.

:- public
    epilog_profile_menu/1,
    epilog_tab_with_profile/2,
    epilog_with_profile/1.

epilog_profile_menu(Popup) :-
    send(Popup, clear),
    forall(current_profile(Name, Label),
           send(Popup, append, menu_item(Name, label := Label))).

epilog_tab_with_profile(Frame, Profile) :-
    epilog_tab(Frame, Profile).

epilog_with_profile(Profile) :-
    epilog(Profile).

%!  debug_popup(+MenuDialog, -Popup) is det.
%
%   The Debug menu, made if it is not there yet.  Where it goes is the
%   bar's business -- see `pane_menu_bar <-menu_order', which names it
%   before the GUI menu, where it has always been.

debug_popup(MD, Debug) :-
    get(MD, menu_bar, @on, MB),
    (   get(MB, member, debug, Debug)
    ->  true
    ;   send(MB, append, new(Debug, pane_popup(debug)))
    ).


%!  set_process_working_directory(+Dir) is det.
%
%   Initialisation goal for a  terminal  that   must  run  its external
%   processes in Dir.  We cannot use  working_directory/2 as the Prolog
%   working directory is  shared  by  all   threads.   Instead  we  let
%   run_shell/1 pass Dir to process_create/3.  Nothing needs to be done
%   if Dir is already the current directory.

:- public set_process_working_directory/1.

set_process_working_directory(Dir) :-
    (   atom(Dir),
        exists_directory(Dir),
        \+ same_file(Dir, '.')
    ->  nb_setval(epilog_process_working_directory, Dir)
    ;   true
    ).

%!  epilog_run(+Terminal, :Goal)
%
%   Run Goal under Epilog.  Redefines shell/0

epilog_run(PT, _:shell) :-
    !,
    run_shell(PT).
epilog_run(_, Goal) :-
    call(Goal).

%!  run_shell(+Terminal) is det.
%
%   Run an interactive shell  in  Terminal.  Unlike  shell/0, we
%   use process_create/3 to run the shell   in  the directory the user
%   was in when this terminal was created.  While the shell runs,
%   shell_process/2 tells can_close whether it waits for a command.
%
%   We wait using process_wait/2 rather   than leaving the waiting to
%   process_create/3, as the latter turns a  non-zero exit status into
%   an exception.  As for shell/0, the exit status is not our business.

run_shell(PT) :-
    findall(Option, shell_process_option(Option), Options),
    shell_command(Shell),
    shell_prog_argv(Shell, Prog, Argv),
    process_create(Prog, Argv, [process(PID)|Options]),
    assertz(shell_process(PT, PID)),
    call_cleanup(process_wait(PID, _Status),
                 retractall(shell_process(PT, PID))).

%!  shell_process_option(-Option) is nondet.
%
%   Options for the process we run in this terminal.

shell_process_option(cwd(Dir)) :-
    nb_current(epilog_process_working_directory, Dir).
shell_process_option(environment(Env)) :-
    terminal_environment(Env).

%!  terminal_environment(-Env:list) is semidet.
%
%   Environment variables that describe _this_ terminal.  A process we
%   start must be told about the terminal it talks to rather than
%   inherit the description of the terminal Epilog itself was started
%   from, which is what it finds in the environment if Epilog was
%   started from one.  See fix_term/0, which does the same for the
%   processes started from the Prolog top level of an Epilog window.
%
%   Fails on Windows, where process_create/3 handles environment/1 as
%   env/1 and the process would lose the rest of its environment.

terminal_environment(Env) :-
    \+ current_prolog_flag(windows, true),
    current_prolog_flag(version_data, swi(Major,Minor,Patch,_)),
    atomic_list_concat([Major,Minor,Patch], '.', Version),
    Env = [ 'TERM'            = 'xterm-256color',
            'TERM_PROGRAM'    = 'Epilog',
            'TERM_PROGRAM_VERSION' = Version
          ].

%!  shell_prog_argv(+Shell, -Prog, -Argv) is det.
%
%   Split the shell command into a  program and its arguments.  Shell is
%   either the executable or  a  term   Exe(Arg...),  e.g.,  bash('-l').

shell_prog_argv(Shell, Prog, Argv) :-
    must_be(callable, Shell),
    (   atom(Shell)
    ->  Name = Shell,
        Argv = []
    ;   compound_name_arguments(Shell, Name, Argv)
    ),
    process_prog(Name, Prog).

%!  process_prog(+Shell, -Prog) is det.
%
%   Turn the shell command into a  specification for process_create/3,
%   searching $PATH if Shell has no directory component.

process_prog(Name, Prog) :-
    (   file_base_name(Name, Name)
    ->  Prog = path(Name)
    ;   Prog = Name
    ).

                /*******************************
                *          REPORT BAR          *
                *******************************/

:- pce_begin_class(epilog_report, device,
                   "Transient bar for messages over the terminal").

/*  A place for `->report' messages that costs the terminal nothing
    when there is nothing to say.

    It has to be an overlay rather than a row of its own: the terminal
    derives its size in characters from its size in pixels, so a bar
    that took a row would resize the terminal, rewrap the whole
    scroll-back, drop the scrolling region and send the process on it a
    SIGWINCH -- on every keystroke of an incremental search.

    Covering a line of the terminal is a nuisance if that is the line
    being edited, so the `placement' class variable says which line we
    cover.  By default we go over the last one, unless that is where
    the user is looking -- see at_top/2 -- in which case we go over the
    first.  With

        epilog_report.placement: bottom

    in ~/.xpce/Defaults we always take the last line, `top' always
    takes the first and with `none' the messages go to the normal XPCE
    reporting instead.

    While the pointer is on a hyperlink the bar says where the link
    leads, as the status bar of a web browser does.  It then never
    covers the line with the pointer, whatever the placement.
*/

variable(timer,  timer*,          get, "Hides us again").
variable(client, terminal_image*, both, "Terminal whose search we show").
variable(placement, {top,bottom,smart,none}, get,
         "Where I appear over the terminal").
variable(covers,    area*, get, "Terminal area I am placed in").
variable(link,      name*, get, "Where the link I describe leads").
variable(link_y,    int*,  get, "Y of the pointer on that link").

%!  .background
%
%   Colour of the bar that shows messages over the terminal.  The
%   default is translucent black.

class_variable(background,  colour, '#0008',  "Colour behind the message").

%!  .colour
%
%   Colour of the text of a message.

class_variable(colour,      colour, white,    "Colour of the message").

%!  .hide_after
%
%   Number of seconds a message is shown.  Messages of an ongoing
%   operation such as an incremental search stay until it is finished.

class_variable(hide_after,  '0..',  5,        "Seconds a message stays up").

%!  .placement
%
%   Where messages appear.  The message bar covers a line of the
%   terminal.  Values:
%
%     - top
%       Cover the first line of the window.
%     - bottom
%       Cover the last line of the window.
%     - smart
%       Cover the last line, unless that is where the user is
%       looking, in which case cover the first.
%     - none
%       Do not show messages over the terminal, but use the normal
%       xpce reporting.

class_variable(placement,   {top,bottom,smart,none}, smart,
               "Show messages at the top, at the bottom, out of the \c
                way (`smart') or not at all").

%!  .show_links
%
%   If @on (default), show where a hyperlink leads while the pointer is
%   on it.

class_variable(show_links,  bool, @on,
               "Show where the hyperlink under the pointer leads").

initialise(R) :->
    send_super(R, initialise),
    get(R, class_variable_value, background, Background),
    get(R, class_variable_value, colour, Colour),
    send(R, display, new(B, box(100, 20))),
    send(B, pen, 0),
    send(B, fill, Background),
    send(R, display, new(Text, text('', left)), point(6, 3)),
    send(Text, colour, Colour),
    get(Text, height, IconSize),
    send(R, display,
         new(Alert, bitmap(image('ide/lsp/warning.svg', IconSize, IconSize))),
         point(6, 3)),
    send(Alert, name, alert),
    send(Alert, displayed, @off),
    send(R, display, new(Menu, menu(search_options, marked,
                                    message(R, option, @arg1, @arg2)))),
    send(Menu, multiple_selection, @on),
    send(Menu, label, 'Match:'),
    send(Menu, layout, horizontal),
    send(Menu, gap, size(10, 0)),
    send(Menu, colour, Colour),
    send_list(Menu, append,
              [ menu_item(exact_case,  @default, 'Case'),
                menu_item(search_word, @default, 'Word')
              ]),
    send(Menu, displayed, @off),
    %  The box must hold the text: my <-height is the union of the two,
    %  and ->layout uses it to put me on an edge of the terminal.
    get(Text, height, TextHeight),
    send(B, height, TextHeight+6).

option(R, Which:name, Value:bool) :->
    "A box was clicked; the box is named after what it sets"::
    get(R, client, Client),
    (   Client == @nil
    ->  true
    ;   send(Client, Which, Value)
    ).

unlink(R) :->
    send(R, stop_timer),
    send_super(R, unlink).

place(R, X:int, Y:int, Width:int, Height:int) :->
    "Cover the given area of the terminal"::
    get(R, covers, Old),
    (   Old == @nil
    ->  send(R, slot, covers, area(X, Y, Width, Height))
    ;   send(Old, set, X, Y, Width, Height)
    ),
    send(R, layout).

placement(R, Placement:{top,bottom,smart,none}) :->
    "Show me at the top, at the bottom or not at all"::
    send(R, slot, placement, Placement),
    (   Placement == none
    ->  send(R, hide)
    ;   send(R, layout)
    ).

layout(R) :->
    "Put me on the edge of the area I cover named by <-placement"::
    get(R, covers, Area),
    (   Area == @nil
    ->  true
    ;   object(Area, area(X, Y, Width, Height)),
        get(R, member, box, Box),
        send(Box, width, Width),
        get(R, member, search_options, Menu),
        send(Menu, compute),
        get(Menu, width, MW),
        get(Box, height, BH),
        get(Menu, height, MH),
        send(Menu, set, Width-MW-6, (BH-MH)/2),
        get(R, height, H),
        (   link_at_top(R, H)
        ->  send(R, set, X, Y)
        ;   send(R, set, X, Y+Height-H)
        )
    ).

%!  link_at_top(+Report, +BarHeight) is semidet.
%
%   As at_top/2, but a bar that describes a link moves to the other
%   edge if it would cover the line of the pointer.

link_at_top(R, BarHeight) :-
    get(R, link_y, Y),
    Y \== @nil,
    get(R, client, TI),
    TI \== @nil,
    !,
    get(TI, rows, Rows),
    get(TI, font, Font),
    get(Font, height, FontHeight),
    Covered is max(1, ceiling(BarHeight/FontHeight)),
    Row is floor(Y/FontHeight),
    (   at_top(R, BarHeight)
    ->  Row >= Covered
    ;   Row >= Rows-Covered
    ).
link_at_top(R, BarHeight) :-
    at_top(R, BarHeight).

%!  at_top(+Report, +BarHeight) is semidet.
%
%   True when the bar goes over the  first line of the terminal rather
%   than over the last.  With `smart' that is where it goes as soon as
%   the lines it would cover hold what the user is looking at: the
%   caret, or an end of the selection, which is also the hit of a
%   running incremental search.

at_top(R, _BarHeight) :-
    get(R, placement, top),
    !.
at_top(R, BarHeight) :-
    get(R, placement, smart),
    get(R, client, TI),
    TI \== @nil,
    get(TI, rows, Rows),
    get(TI, font, Font),
    get(Font, height, FontHeight),      % may be fractional
    Covered is max(1, ceiling(BarHeight/FontHeight)),
    First is Rows-Covered,
    watched_row(TI, Row),
    Row >= First,
    Row < Rows,
    !.

%!  watched_row(+Terminal, -Row) is nondet.
%
%   Rows of the terminal window the user has an eye on.  <-rows counts
%   from the top of the window, so a  row outside 0..<-rows-1 is one
%   scrolled out of view.

watched_row(TI, Row) :-
    get(TI, cursor_position, point(_, Row)).
watched_row(TI, Row) :-
    (   get(TI, selection_start, point(_, Row))
    ;   get(TI, selection_end, point(_, Row))
    ).

search_options(R, Case:bool, Word:bool) :->
    "Show the boxes and what they stand at"::
    get(R, member, search_options, Menu),
    send(Menu, selected, exact_case, Case),
    send(Menu, selected, search_word, Word),
    send(Menu, displayed, @on),
    send(R, layout).

show(R, _Type:name, Message:string, Transient:[bool]) :->
    "Show Message, and take it away again unless it is a prompt"::
    send(R, slot, link, @nil),
    send(R, slot, link_y, @nil),
    send(R, alert, @off),
    send(R, show_message, Message, Transient).

link(R, Description:name*, Y:int*, Alert:[bool]) :->
    "Say what clicking the link under the pointer does; @nil: off a link"::
    (   (   get(R, class_variable_value, show_links, @off)
        ;   get(R, placement, none)
        ;   get(R, client, TI),
            TI \== @nil,
            \+ get(TI, focus_function, @nil) % a search owns the bar
        )
    ->  true
    ;   Description == @nil
    ->  (   get(R, link, @nil)
        ->  true
        ;   send(R, hide)
        )
    ;   get(R, link, Description)
    ->  true
    ;   send(R, slot, link, Description),
        send(R, slot, link_y, Y),
        default(Alert, @off, TheAlert),
        send(R, alert, TheAlert),
        send(R, show_message, Description, @off)
    ).

alert(R, Alert:bool) :->
    "Show the alert icon in front of the message"::
    get(R, member, alert, Icon),
    get(R, member, text, Text),
    send(Icon, displayed, Alert),
    (   Alert == @on
    ->  get(Icon, right_side, IconRight),
        send(Text, x, IconRight+4)
    ;   send(Text, x, 6)
    ).

show_message(R, Message:char_array, Transient:[bool]) :->
    "Show Message without asking what it is about"::
    get(R, member, text, Text),
    send(Text, string, Message),
    get(R, member, search_options, Menu),
    send(Menu, displayed, @off),        % a search turns them back on
    send(R, layout),                    % `smart' looks where we are now
    send(R, displayed, @on),
    send(R, expose),
    send(R, stop_timer),
    (   Transient == @off
    ->  true                            % it stays until its mode is done
    ;   get(R, class_variable_value, hide_after, Seconds),
        send(R, slot, timer, new(Timer, timer(Seconds, message(R, hide)))),
        send(Timer, start, once)
    ).

hide(R) :->
    "Take the message away"::
    send(R, stop_timer),
    send(R, slot, link, @nil),
    send(R, slot, link_y, @nil),
    get(R, member, search_options, Menu),
    send(Menu, displayed, @off),
    send(R, displayed, @off).

stop_timer(R) :->
    "Forget the timer that would hide us"::
    get(R, timer, Timer),
    (   Timer == @nil
    ->  true
    ;   send(Timer, stop),
        send(R, slot, timer, @nil),
        free(Timer)
    ).

:- pce_end_class(epilog_report).



                 /*******************************
                 *        TERMINALS IN IT       *
                 *******************************/

%       A window of terminals.  ->append_terminal labels the tab after
%       the thread or the profile the terminal runs.  Two tabs may carry
%       the same label: a tab is found by its name, which `tabbed_window
%       ->tab' keeps unique.

:- pce_extend_class(pane_frame).

append_terminal(F, W:epilog_window, Expose:[bool]) :->
    "Add a terminal in a tab of its own, named after its profile"::
    get(W, terminal, PT),
    terminal_base_label(PT, Label),
    send(W, tab_label, Label),
    send(F, append_pane, W, Label, Expose).

tab_label(F, Label:name) :->
    "Rename the tab in view"::
    get(F, tab, Tab),
    send(Tab, label, Label).

current_terminal(F, Terminal:prolog_terminal) :<-
    "The terminal the user is working in"::
    get(F, current_pane, Window),
    get(Window, terminal, Terminal).

%       A terminal is told it has the keyboard whenever the window it is
%       in is activated -- including while the frame is telling everyone
%       that another tab has come to the front, at which point the window
%       being activated is the one on its way out.  Bringing its tab back
%       is the last thing wanted, so all I do here is pick the terminal
%       out of a tab that holds more than one pane.

current_terminal(F, Terminal:prolog_terminal) :->
    "Make Terminal the one the user is working in"::
    get(Terminal, window, Window),
    (   get(F, current_pane, Window)
    ->  true                            % it already is
    ;   in_view(Window)
    ->  send(F, current_pane, Window)
    ;   true
    ),
    set_active_terminal(Terminal).

%!  in_view(+Window) is semidet.
%
%   True when Window is in the tab that is in front.  A window on its way
%   out may be half taken apart by then, and not being able to tell is
%   the same answer as no.


in_view(Window) :-
    catch(( get(Window, container, tab, Tab),
            get(Tab, status, on_top)
          ), _, fail).

inject(F, Command:prolog,
       Now:now=[bool], OnFail:on_fail=[{fail,warning,signal}],
       Debug:debug=[bool]) :->
    "Inject a command into the terminal in view"::
    get(F, current_terminal, Term),
    send(Term, inject, Command, Now, OnFail, Debug).

:- pce_end_class.

%!  terminal_base_label(+PrologTerminal, -Label) is det.
%
%   What a tab holding PrologTerminal is called.

terminal_base_label(PT, Label) :-
    get(PT, profile, prolog),
    current_prolog_terminal(Thread, PT),
    atom(Thread),
    !,
    Label = Thread.
terminal_base_label(PT, Label) :-
    get(PT, profile, Profile),
    (   current_profile(Profile, Label)
    ->  true
    ;   Label = Profile
    ).

                /*******************************
                *     XPCE CONSOLE OUTPUT      *
                *******************************/

%!  capture_messages(+PrologTerminal) is det.
%!  uncapture_messages(?PrologTerminal) is det.
%
%   Capture messages from XPCE's main thread in an Epilog console.
%
%   The streams of PrologTerminal exist after its thread registered them
%   (see register_input/4).  If that did not yet happen, the capture is
%   pending and register_input/4 asks the main thread to complete it.
%   Waiting for the terminal here for a limited time lost the messages
%   of the main thread if the thread started slowly, as on Windows.

:- dynamic
    capturing/3,                        % PrologTerminal, Stdout, Stderr
    capture_pending/1.                  % PrologTerminal

capture_messages(PrologTerminal) :-
    thread_self(main),
    with_mutex(epilog_capture,
               (   terminal_input(PrologTerminal, _PTY, _In,Out,Error, _EditLine)
               ->  Ready = true
               ;   retractall(capture_pending(_)),
                   asserta(capture_pending(PrologTerminal)),
                   Ready = false
               )),
    Ready == true,
    stream_property(Stdout, alias(user_output)),
    stream_property(Stderr, alias(user_error)),
    Stdout \== Out,
    Stderr \== Error,
    !,
    set_stream(Out, alias(current_output)),
    set_stream(Out, alias(user_output)),
    set_stream(Error, alias(user_error)),
    retractall(capturing(_,_,_)),
    asserta(capturing(PrologTerminal,Stdout,Stderr)).
capture_messages(_).

%   complete_capture(+PrologTerminal)
%
%   Called by register_input/4 after registering the streams of
%   PrologTerminal: complete a pending capture.

complete_capture(PrologTerminal) :-
    with_mutex(epilog_capture,
               retract(capture_pending(PrologTerminal))),
    !,
    in_pce_thread(capture_messages(PrologTerminal)).
complete_capture(_).

uncapture_messages(PrologTerminal) :-
    thread_self(main),
    retractall(capture_pending(PrologTerminal)),
    retract(capturing(PrologTerminal,Stdout,Stderr)),
    !,
    set_stream(Stdout, alias(current_output)),
    set_stream(Stdout, alias(user_output)),
    set_stream(Stderr, alias(user_error)).
uncapture_messages(_).


                /*******************************
                *     TOPLEVEL INTEGRATION     *
                *******************************/

%!  prolog:set_app_file_config(+Files) is nondet.
%
%   Executed as forall(prolog:set_app_file_config(Files), true) to allow
%   the GUI to update.   This implementation sets the title.

:- multifile
    prolog:set_app_file_config/1.       % +Files

prolog:set_app_file_config([File|More]) :-
    (   More == []
    ->  Extra = []
    ;   Extra = ['...']
    ),
    atomic_list_concat(['SWI-Prolog --', File | Extra], ' ', Title),
    current_prolog_terminal(_, Term),
    send(Term, window_label, Title).


                /*******************************
                *      DEDICATED WINDOWS       *
                *******************************/

%!  run_in_help_epilog(:Goal)
%
%   Run Goal in the `help` epilog frame.  Create this frame
%   if necessary.

run_in_help_epilog(Goal) :-
    get(@prolog_ide, member, help, Epilog),
    !,
    send(Epilog, expose),
    send(Epilog, inject, Goal, @on).
run_in_help_epilog(Goal) :-
    epilog([ title('SWI-Prolog -- help'),
             name(help),
             init(true)
           ]),
    get(@prolog_ide, member, help, Epilog),
    !,
    send(Epilog, inject, Goal, @on).


                /*******************************
                *              API             *
                *******************************/

%!  set_epilog(:Option) is det.
%
%   Modify the Epilog console attached to the calling thread. Option is
%   one of:
%
%     - title(+Title)
%     - foreground(+Color)
%     - background(+Color)
%     - selection_foreground(+Color)
%     - selection_background(+Color)
%       Color is the same as for the background(Colour) option of
%       epilog/1.  It adapts to the active theme.
%     - menu(+Label, +Before)
%       Add a new popup to the Epilog   menu.  The popus is added before
%       Before. If Before is `-`, the new popup is added to the right.
%     - menu_item(+PopupName, +Item, +Before, :Goal)
%       Insert an item in the  Epilog   console  menu.  PopupName is the
%       popup in which to insert the item. Item  is the name for the new
%       item. If Item is `--`, a _separator_  is inserted. Before is the
%       name of the item before which to insert the new item. If this is
%       `-`, the item is appended.
%
%       Goal is _injected_ into  the  current   terminal  of  the Epilog
%       window. This implies that we assume  that the console is waiting
%       for the user. Eventually,  we  probably   want  a  more flexible
%       solution.
%
%   @error existence_error(epilog, Thread) if the   (calling) thread has
%   no attached Epilog window.

set_epilog(_:title(Title)) =>
    window_title(Title).
set_epilog(_:foreground(Color)) =>
    win_window_color(foreground, Color).
set_epilog(_:background(Color)) =>
    win_window_color(background, Color).
set_epilog(_:selection_foreground(Color)) =>
    win_window_color(selection_foreground, Color).
set_epilog(_:selection_background(Color)) =>
    win_window_color(selection_background, Color).
set_epilog(_:menu(Label, Before)) =>
    win_insert_menu(Label, Before).
set_epilog(M:menu_item(PopupName, Item, Before, Goal)) =>
    win_insert_menu_item(PopupName, Item, Before, M:Goal).

%!  win_window_color(+Which, +Color) is det.
%
%   Set console colours.

win_window_color(Which, Color) :-
    terminal(Term),
    Term = @Ref,
    format(atom(Name), 'epilog_terminal_~w_~w', [Ref, Which]),
    theme_colour(Name, Which, Color, Colour),
    set_colour(Which, Term, Colour).

pce_colour(rgb(R,G,B), Name) =>
    format(atom(Name), '#~|~`0t~16r~2+~`0t~16r~2+~`0t~16r~2+',
           [R,G,B]).
pce_colour(Atom, Name), atom(Atom) =>
    Name = Atom.

terminal(Term) :-
    thread_self(Me),
    current_prolog_terminal(Me, Term),
    !.
terminal(_) :-
    thread_self(Me),
    existence_error(epilog, Me).

set_colour(foreground, Term, Color) =>
    send(Term, colour, Color).
set_colour(background, Term, Color) =>
    send(Term, background, Color).
set_colour(selection_foreground, Term, Color) =>
    get(Term, selection_style, Style),
    get(Style, clone, NewStyle),
    send(NewStyle, colour, Color),
    send(Term, selection_style, NewStyle).
set_colour(selection_background, Term, Color) =>
    get(Term, selection_style, Style),
    get(Style, clone, NewStyle),
    send(NewStyle, background, Color),
    send(Term, selection_style, NewStyle).

%!  window_title(+Title) is det.
%
%   Ask for a title for the terminal of the calling thread.  Where it
%   lands is up to the window the terminal is on: a tab of its own puts
%   it on the tab and, while that tab is the one in view, on the frame.
%   This is the road a client that writes an OSC 0 takes as well.

window_title(Title) :-
    terminal(Term),
    send(Term, window_label, Title).

%!  win_insert_menu(+Label, +Before) is det.
%
%   Add a new popup to  the  Epilog   menu.  The  popus  is added before
%   Before. If Before is `-`, the new popup is added to the right.

win_insert_menu(Label, Before) :-
    terminal(Term),
    win_insert_menu(Term, Label, Before).

%       A menu added at runtime cannot simply be put on the bar: the bar
%       is rebuilt whenever the pane the user is working in changes, and
%       the next rebuild would take it away again.  It is registered with
%       the frame instead and replayed after every rebuild.

win_insert_menu(Term, Label, Before) :-
    get(Term, frame, Epilog),
    send(Epilog, extend_menu_bar,
         message(@prolog, ep_insert_menu, @arg1, Label, Before)).

:- public
    ep_insert_menu/3,
    ep_insert_menu_item/5.

ep_insert_menu(MD, Label, Before) :-
    get(MD, menu_bar, @on, MB),
    mb_insert_menu(MB, Label, Before).

%       `-' means the menu is added to the right.  A plain append would
%       now be ranked into the middle of the bar, so say `right', which
%       `pane_menu_bar ->append' lets through unranked.

mb_insert_menu(MB, Label, '-') =>
    send(MB, append, popup(Label), right).
mb_insert_menu(MB, Label, Before) =>
    send(MB, append, popup(Label), before := Before).


%!  win_insert_menu_item(+PopupName, +Item, +Before, :Goal) is det.
%
%   Insert an item in the Epilog console menu. PopupName is the popup in
%   which to insert the item. Item is the name for the new item. If Item
%   is `--`, a _separator_ is inserted. Before   is the name of the item
%   before which to insert the new item.  If   this  is `-`, the item is
%   appended.
%
%   Goal is _injected_ into the current   terminal of the Epilog window.
%   This implies that we assume that  the   console  is  waiting for the
%   user. Eventually, we probably want a more flexible solution.

win_insert_menu_item(PopupName, Item, Before, Goal) :-
    terminal(Term),
    win_insert_menu_item(Term, PopupName, Item, Before, Goal).

win_insert_menu_item(Term, PopupName, Item, Before, Goal) :-
    get(Term, frame, Epilog),
    send(Epilog, extend_menu_bar,
         message(@prolog, ep_insert_menu_item, @arg1,
                 PopupName, Item, Before, prolog(Goal))).

ep_insert_menu_item(MD, PopupName, Item, Before, Goal) :-
    get(MD, menu_bar, @on, MB),
    get(MB, member, PopupName, Popup),
    get(MD, frame, Epilog),
    insert_in_popup(Epilog, Popup, Item, Before, Goal).

insert_in_popup(_Epilog, Popup, '--', '-', _Goal) =>
    send(Popup, append, gap).
insert_in_popup(Epilog, Popup, Item, '-', Goal) =>
    message_to_prolog(Epilog, Goal, Msg),
    send(Popup, append, menu_item(Item, Msg)).
insert_in_popup(_Epilog, Popup, '--', Before, _Goal) =>
    get(Popup, member, Before, BeforeItem),
    send(BeforeItem, end_group, @on).
insert_in_popup(Epilog, Popup, Item, Before, Goal) =>
    message_to_prolog(Epilog, Goal, Msg),
    send(Popup, insert_before, Before, menu_item(Item, Msg)).

message_to_prolog(Epilog, Goal, Msg) :-
    new(Msg, message(Epilog, inject, prolog(Goal), @on)).


                /*******************************
                *           MESSAGES           *
                *******************************/

:- multifile prolog:message//1.

prolog:message(epilog(Message)) -->
    epilog_message(Message).

epilog_message(already_attached(Thread, _PT)) -->
    [ 'Thread ~p already has a console'-[Thread] ].
epilog_message(cannot_attach(Thread)) -->
    [ 'Can not attach a console to thread ~p'-[Thread] ].
