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


:- module(test_pane_frame, [test_pane_frame/0]).
:- encoding(utf8).

/** <module> Tests for library(pane_frame)

A pane_frame holds tools in tabs and panes: a menu bar on top, the panes
in the middle and optionally a report/prompt bar at the bottom.  These
check the frame it builds, the protocol it asks of the panes, and that a
pane answering none of that protocol still works.

The frames are never opened: nothing here needs pixels, and the fading of
an inactive pane can only be checked by its <-opacity, as the headless
SDL driver paints nothing.

Run with:

    swipl -Dxpce_defaults=none -g test_pane_frame -t halt \
          packages/xpce/tests/test_pane_frame.pl

`-Dxpce_defaults=none' is how ctest runs these, and is not optional: a
personal Defaults file setting e.g. the opacity of an inactive pane is
read otherwise, and the tests that check a class variable's default then
see the value you chose rather than the one shipped.
*/

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(pane_frame)).
:- use_module(library(pce_util), [chain_list/2, member_chain/2]).
:- use_module(library(lists), [member/2, reverse/2, append/2]).
:- use_module(library(apply), [exclude/3, maplist/3]).
:- use_module(library(pane_layouts), [forget_arrangements/0]).
:- use_module(xpce_test_sandbox,
              [sandbox_tracer_config/1, cleanup_tracer_config/1]).

%       An arrangements file of their own: the tests must neither read nor
%       write the arrangements of whoever runs them.

:- multifile pane_layouts:arrangements_file/1.

pane_layouts:arrangements_file(File) :-
    current_prolog_flag(tmp_dir, Tmp),
    current_prolog_flag(pid, PID),
    atomic_list_concat([Tmp, '/test_pane_frame_store_', PID], File).

test_pane_frame :-
    setup_call_cleanup(
        sandbox_tracer_config(Ctx),
        test_pane_frame_,
        cleanup_tracer_config(Ctx)).

test_pane_frame_ :-
    run_tests([ pane_frame_structure,
                pane_frame_menu_bar,
                menu_bar_chains,
                pane_menu_bar_order,
                pane_frame_label,
                pane_frame_icon,
                pane_frame_focus,
                pane_frame_move,
                pane_frame_opacity,
                pane_frame_panes,
                pane_frame_tab_order,
                pane_frame_only_pane,
                pane_frame_plain_pane,
                pane_frame_minimum,
                pane_frame_strips,
                pane_frame_term,
                pane_frame_split_beside,
                pane_frame_arranged,
                pane_frame_tab_focus,
                pane_frame_status,
                pane_frame_click
              ]).

                 /*******************************
                 *          TEST CLASSES        *
                 *******************************/

%       A pane that answers the whole protocol.  <-menu_bar_key is its
%       <-kind, so that two panes of this class can still ask for
%       different menu bars.

:- pce_begin_class(tp_pane, window, "Pane answering the pane protocol").
:- use_class_template(pane).

variable(kind,     name := plain, both, "Which menu bar I ask for").
variable(closable, bool := @on,   both, "Do I agree to be closed?").
variable(exposed,  int := 0,      both, "Times I was told I am current").
variable(setting,  name := none,  both, "Something to write down").

class_variable(inactive_opacity, num, 0.6,
               "Fade me while another pane has the focus").

variable(own_title_format, name*, both,
         "What a window showing me is called; @nil: not my business").

title_format(P, Format:name) :<-
    get(P, own_title_format, Format),
    Format \== @nil.

menu_bar_key(P, Key:name) :<-
    get(P, kind, Key).

fill_menu_bar(P, MD:tool_dialog) :->
    get(MD, popup, edit, @on, Popup),
    send(Popup, append, menu_item(P?kind)).

pane_exposed(P) :->
    get(P, exposed, N0),
    N is N0+1,
    send(P, exposed, N).

can_close(P, _Ask:[bool]) :->
    get(P, closable, @on).

sibling(P, New:window) :<-
    new(New, tp_pane),
    send(New, kind, P?kind).

%       The pair a pane answers to be written down and built back.

pane_term(P, Options:prolog) :<-
    get(P, setting, Setting),
    (   Setting == none
    ->  Options = []
    ;   Options = [setting(Setting)]
    ).

pane_term(P, Options:prolog) :->
    (   memberchk(setting(Setting), Options)
    ->  send(P, setting, Setting)
    ;   true
    ).

:- pce_end_class(tp_pane).

%       A pane whose class insists on an argument, as `prolog_debugger'
%       does: it is made for something live and cannot come from a term.

%       A pane that names the icon of its tab, as the tools of the IDE do.

:- pce_begin_class(tp_icon_pane, tp_pane, "Pane with an icon on its tab").

class_variable(pane_icon, name*, 'ide/tools/profiler.svg',
               "Image shown on my tab").

:- pce_end_class(tp_icon_pane).

:- pce_begin_class(tp_needs, window, "Pane that needs an argument").

initialise(P, Level:int) :->
    send_super(P, initialise),
    send(P, name, Level).

:- pce_end_class(tp_needs).

%       A pane that tells what is lost by closing it.

:- pce_begin_class(tp_losing_pane, tp_pane, "Pane that loses something").

:- dynamic close_confirmed/2.

can_close(_P, _Ask:[bool]) :->
    "Asking me would be a second question"::
    fail.

close_warnings(P, _Ends:bool, Warnings:chain) :<-
    get(P, name, Name),
    new(Warnings, chain(string('%s is lost', Name))).

close_confirmed(P, Ends:bool) :->
    get(P, name, Name),
    assertz(close_confirmed(Name, Ends)).

:- pce_end_class(tp_losing_pane).

%       A pane that answers none of it.

:- pce_begin_class(tp_bare, window, "Pane answering nothing at all").
:- pce_end_class(tp_bare).

%       A pane that handles its own Control-X sequences, as an editor or
%       terminal does.

:- pce_begin_class(tp_prefix_pane, tp_pane, "Pane with its own Control-X").

handles_prefix(_P, _Key:name) :->
    true.

:- pce_end_class(tp_prefix_pane).

:- pce_begin_class(tp_app, application, "Application of a test frame").

label_format(_App, Fmt:name) :<-
    Fmt = 'Test -- %s'.

variable(emptied, frame*, both, "Frame whose last pane went").

frame_empty(App, F:frame) :->
    "Remember rather than destroy, so a test can see it"::
    send(App, emptied, F).

fill_menu_bar(_App, MD:tool_dialog, _F:frame) :->
    get(MD, popup, file, @on, Popup),
    send(Popup, append, menu_item(quit)).

:- pce_end_class(tp_app).

%       The new-tab button is only there when the application answers
%       ->new_pane, and it is the application that appends the pane.
%       Only the tab-order tests want one, because a frame built on it
%       has the button in its label row.

:- pce_begin_class(tp_making_app, tp_app,
                   "Application that answers the new-tab button").

new_pane(_App, F:pane_frame, _Kind:[name]) :->
    "Make the pane the new-tab button asks for"::
    new(P, tp_pane),
    send(P, name, made),
    send(P, kind, alpha),
    send(F, append_pane, P, 'Made', @on).

:- pce_end_class(tp_making_app).

                 /*******************************
                 *            HELPERS           *
                 *******************************/

%!  frame(-Frame, -Application, -Pane) is det.
%
%   A pane_frame with one tp_pane named `one'.  The frames are not opened
%   and not destroyed: tearing one down is unreliable on dummy-SDL, and
%   nothing here outlives the process.

frame(F, App, P) :-
    frame(F, App, P, @off).

frame(F, App, P, Bar) :-
    new(App, tp_app(test)),
    new(P, tp_pane),
    send(P, name, one),
    send(P, kind, alpha),
    new(F, pane_frame(App, @default, P, Bar)).

%!  pane(+Name, +Kind, -Pane) is det.

pane(Name, Kind, P) :-
    new(P, tp_pane),
    send(P, name, Name),
    send(P, kind, Kind).

%!  losing_frame(-Frame) is det.
%
%   A frame with three tabs of which the last two lose something.

losing_frame(F) :-
    retractall(close_confirmed(_,_)),
    frame(F, _App, _P),
    forall(member(Name, [three,two]),   % added after the current tab
           ( new(P, tp_losing_pane),
             send(P, name, Name),
             send(P, kind, alpha),
             send(F, append_pane, P, Name)
           )).

%!  close_frame(+Frame, +Answer, -Questions) is det.
%
%   Close Frame as the window manager does, pressing the button Answer in
%   each dialog that is shown.  Questions are the texts of the dialogs.

:- dynamic question/1.

close_frame(F, Answer, Questions) :-
    retractall(question(_)),
    new(T, timer(0.1, message(@prolog, press_in_confirm, Answer))),
    send(T, start),
    send(F, close),
    send(T, stop),
    free(T),
    findall(Q, retract(question(Q)), Questions).

press_in_confirm(Answer) :-
    get(@display?frames, find, @arg1?label == 'Confirm action', Fr),
    get(Fr, member, dialog, D),
    get(D, member, Answer, Button),
    get(D, member, message, Label),
    get(Label?selection, value, Question),
    assertz(question(Question)),
    send(Button, execute).

%!  menus(+Frame, -Menus:list) is det.
%
%   The menu bar as Name-Items pairs, in the order it carries them.

menus(F, Menus) :-
    get(F, menu_bar, MB),
    get(MB, members, Popups),
    findall(Name-Items,
            ( member_chain(Popup, Popups),
              get(Popup, name, Name),
              items(Popup, Items)
            ),
            Menus).

items(Popup, Items) :-
    get(Popup, members, Chain),
    findall(V, (member_chain(MI, Chain), get(MI, value, V)), Items).

%!  bar_members(+MenuBar, -Names:list) is det.
%!  bar_buttons(+MenuBar, -Names:list) is det.
%
%   The popups of a bar by name, off each of its two chains.  <-buttons
%   is what XPCE draws; <-members is what the native menu bar walks and
%   what ->key steps through.  The two must agree.

bar_members(MB, Names) :-
    get(MB, members, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Names).

bar_buttons(MB, Names) :-
    get(MB, buttons, Chain),
    findall(N, (member_chain(B, Chain), get(B, popup, P), get(P, name, N)), Names).

%!  opacities(+Frame, -Pairs:list) is det.
%
%   <-opacity of every pane of the tab in view, by name.

opacities(F, Pairs) :-
    get(F, tab, Tab),
    get(Tab, windows, Chain),
    findall(Name-Opacity,
            ( member_chain(P, Chain),
              get(P, name, Name),
              get(P, opacity, Opacity)
            ),
            Pairs).

%!  faded(+Frame, -Names:list) is det.
%
%   The panes of the tab in view that are faded.

faded(F, Names) :-
    opacities(F, Pairs),
    findall(N, (member(N-O, Pairs), O < 1.0), Names).

                 /*******************************
                 *           STRUCTURE          *
                 *******************************/

:- begin_tests(pane_frame_structure).

test(three_rows_when_a_status_bar_is_asked_for, Names == [pane_menu_dialog,
                                                          pane_tabbed_window,
                                                          pane_status_dialog]) :-
    frame(F, _App, _P, @on),
    get(F, members, Chain),
    findall(N, (member_chain(M, Chain), get(M, class_name, N)), Names).

test(two_rows_when_it_is_not, Names == [pane_menu_dialog,
                                        pane_tabbed_window]) :-
    frame(F, _App, _P),
    get(F, members, Chain),
    findall(N, (member_chain(M, Chain), get(M, class_name, N)), Names).

%       A pane starts at the top of the window that holds it.  The stack
%       inside my tabbed window is a device, placed by the <-offset that
%       puts the bounding box of what it holds where the dialog wants it,
%       and that is worked out while a tab still sits <-label_height
%       below its own top-left -- `relayout_tab_stack' in
%       src/men/tabstack.c puts the tabs back afterwards.  An offset left
%       behind draws every pane a label's height too high: the first line
%       of a terminal, the top of its scrollbar and the grip in its
%       corner go off the top of the window, and a strip is left blank at
%       the bottom.

test(a_pane_starts_at_the_top_of_the_window, Y == 0) :-
    frame(F, _App, P),
    send(F, open),
    get(P, area, area(_, PY, _, _)),
    get(P, device, Tab),
    get(Tab, area, area(_, TY, _, _)),
    get(Tab, device, Stack),
    get(Stack, area, area(_, SY, _, _)),
    Y is PY+TY+SY.

test(a_frame_without_a_status_bar_has_no_status_dialog, [fail]) :-
    frame(F, _App, _P),
    get(F, status_dialog, _).

%       A window that never prompts stays bare; one that does grows a bar
%       the first time it is wanted, which is what lets an editor dropped
%       into a window of terminals prompt on one.

test(a_bar_is_grown_when_it_is_first_wanted, true(Names == [pane_menu_dialog,
                                                           pane_tabbed_window,
                                                           pane_status_dialog])) :-
    frame(F, _App, _P),
    get(F, ensure_status_dialog, _),
    get(F, members, Chain),
    findall(N, (member_chain(M, Chain), get(M, class_name, N)), Names).

test(and_only_one_is_ever_grown, true(SD1 == SD2)) :-
    frame(F, _App, _P),
    get(F, ensure_status_dialog, SD1),
    get(F, ensure_status_dialog, SD2).

test(showing_no_line_number_does_not_grow_one, [fail]) :-
    frame(F, _App, _P),
    send(F, show_line_number, @nil),
    get(F, status_dialog, _).

test(showing_one_does, true(Shown == 'Line: 42')) :-
    frame(F, _App, _P),
    send(F, show_line_number, 42),
    get(F, status_dialog, SD),
    get(SD, member, line, Text),
    get(Text?string, value, Shown).

test(the_first_pane_is_the_current_one, true(P == P0)) :-
    frame(F, _App, P0),
    get(F, current_pane, P).

test(the_tab_in_view_is_the_one_holding_it, true(W == P)) :-
    frame(F, _App, P),
    get(F, tab, Tab),
    get(Tab, current, W).

test(a_pane_reaches_its_frame_through_the_template, true(Frame == F)) :-
    frame(F, _App, P),
    get(P, pane_frame, Frame).

:- end_tests(pane_frame_structure).

                 /*******************************
                 *           MENU BAR           *
                 *******************************/

:- begin_tests(pane_frame_menu_bar).

test(the_application_and_the_pane_both_fill_it,
     Menus == [file-[quit], edit-[alpha]]) :-
    frame(F, _App, _P),
    menus(F, Menus).

test(switching_tabs_rebuilds_it_for_the_new_pane,
     Menus == [file-[quit], edit-[beta]]) :-
    frame(F, _App, _P),
    pane(two, beta, P2),
    send(F, append_pane, P2, @default, @on),
    menus(F, Menus).

test(switching_back_rebuilds_it_again,
     Menus == [file-[quit], edit-[alpha]]) :-
    frame(F, _App, P1),
    pane(two, beta, P2),
    send(F, append_pane, P2, @default, @on),
    send(F, current_pane, P1),
    menus(F, Menus).

test(moving_the_focus_inside_a_tab_rebuilds_it,
     Menus == [file-[quit], edit-[gamma]]) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    menus(F, Menus).

%       The bar is rebuilt when <-menu_bar_key changes, and only then:
%       that is what keeps a click from rebuilding a native menu bar.

test(a_pane_asking_for_the_same_bar_does_not_rebuild_it, true(MB1 == MB2)) :-
    frame(F, _App, P1),
    pane(three, alpha, P3),             % same kind, same key
    send(F, split, P3, P1, vertically),
    get(F, menu_bar, MB),
    get(MB, member, edit, Popup1),
    get(Popup1, members, C1), get(C1, head, MB1),
    send(F, keyboard_focus, P1),
    get(MB, member, edit, Popup2),
    get(Popup2, members, C2), get(C2, head, MB2).

test(a_pane_asking_for_another_bar_does_rebuild_it, true(MB1 \== MB2)) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    get(F, menu_bar, MB),
    get(MB, member, edit, Popup1),
    get(Popup1, members, C1), get(C1, head, MB1),
    send(F, keyboard_focus, P1),
    get(MB, member, edit, Popup2),
    get(Popup2, members, C2), get(C2, head, MB2).

test(an_extension_is_put_on_at_once,
     Menus == [file-[quit], tools-[extra], edit-[alpha]]) :-
    frame(F, _App, _P),
    send(F, extend_menu_bar,
         message(@arg1, append, create(menu_item, extra), tools)),
    menus(F, Menus).

test(an_extension_survives_a_rebuild,
     Menus == [file-[quit], tools-[extra], edit-[gamma]]) :-
    frame(F, _App, P1),
    send(F, extend_menu_bar,
         message(@arg1, append, create(menu_item, extra), tools)),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    menus(F, Menus).

test(a_menu_item_without_a_message_goes_to_the_current_pane,
     true(Client == P)) :-
    frame(F, _App, P),
    get(F, menu_dialog, MD),
    get(MD, client, Client).

%       Alt-<char> to open a popup and the same again to run an item only
%       works on a bar XPCE draws itself, where the character is
%       underlined.  A popup has to be able to say which bar it is on --
%       through however many pull-rights -- for the assignment to know.

test(a_popup_on_the_bar_knows_the_bar, true(Bar == MB)) :-
    frame(F, _App, _P),
    get(F, menu_bar, MB),
    get(MB, member, file, Popup),
    get(Popup, menu_bar, Bar).

test(and_so_does_a_pull_right_under_it, true(Bar == MB)) :-
    frame(F, _App, _P),
    get(F, menu_bar, MB),
    get(MB, member, file, Popup),
    send(Popup, append, menu_item(more)),
    get(Popup, member, more, Item),
    send(Item, popup, new(Sub, popup(more))),
    get(Sub, menu_bar, Bar).

test(while_a_popup_on_no_bar_says_nothing, [fail]) :-
    new(P, popup(loose)),
    get(P, menu_bar, _).

test(a_popup_of_the_bar_leaves_its_items_alone, true(Accelerators == [@default])) :-
    frame(F, _App, _P),
    get(F, menu_bar, MB),
    get(MB, member, file, Popup),
    send(Popup, append, menu_item(alpha)),
    send(Popup, assign_accelerators),
    get(Popup, member, alpha, Item),
    get(Item, accelerator, A),
    Accelerators = [A].

%       The bar is rebuilt from new popups.  Taking the old ones off the
%       bar did not free them: their items refer to them.  A pull-right
%       is freed with the item that owns it.
%
%       `pane_popup ->append' hands the items of a menu to Prolog, and a
%       Prolog reference keeps an item alive until the atom garbage
%       collector drops it.  So we reclaim before counting.  That
%       collector scans the stacks conservatively and may keep a few, so
%       the bar may grow by less than one rebuild: without freeing the
%       old popups five rebuilds leave some forty menu objects behind.

:- public tp_pull_right/1.

tp_pull_right(MD) :-
    get(MD, popup, tools, @on, Tools),
    send(Tools, append, popup(more)),
    send(Tools?members?tail?popup, append, menu_item(deeper)).

live_menus(N) :-
    garbage_collect,
    garbage_collect_atoms,
    ignore(get(@pce, version, _)),      % drains what the collector freed
    garbage_collect_atoms,              % what the drain freed may free more
    ignore(get(@pce, version, _)),
    aggregate_all(sum(Live),
                  ( member(Class, [menu_item, popup]),
                    get(class(Class), no_created, @on, Created),
                    get(class(Class), no_freed, @on, Freed),
                    Live is Created-Freed
                  ),
                  N).

test(rebuilding_frees_the_old_menus, true(Grown < 8)) :-
    frame(F, _App, _P),
    send(F, extend_menu_bar, message(@prolog, tp_pull_right, @arg1)),
    live_menus(N0),
    forall(between(1, 5, _), send(F, update_menu_bar, @on)),
    live_menus(N1),
    Grown is N1-N0.

:- end_tests(pane_frame_menu_bar).

%       A plain menu_bar, to say what ->append and ->delete owe the two
%       chains.  <-members used to be plain append order whatever was
%       asked for, so a bar built with `before' walked one way and drew
%       another.

:- begin_tests(menu_bar_chains).

test(before_places_the_popup_on_both_chains,
     Chains == [[a,c,b],[a,c,b]]) :-
    new(MB, menu_bar),
    send(MB, append, new(popup(a))),
    send(MB, append, new(popup(b))),
    send(MB, append, new(popup(c)), @default, b),
    bar_members(MB, M),
    bar_buttons(MB, B),
    Chains = [M,B].

test(a_right_aligned_popup_stays_last_on_both,
     Chains == [[a,b,h],[a,b,h]]) :-
    new(MB, menu_bar),
    send(MB, append, new(popup(a))),
    send(MB, append, new(popup(h)), right),
    send(MB, append, new(popup(b))),
    bar_members(MB, M),
    bar_buttons(MB, B),
    Chains = [M,B].

test(delete_takes_the_popup_off_both,
     Chains == [[a,c],[a,c]]) :-
    new(MB, menu_bar),
    send(MB, append, new(popup(a))),
    send(MB, append, new(P, popup(b))),
    send(MB, append, new(popup(c))),
    send(MB, delete, P),
    bar_members(MB, M),
    bar_buttons(MB, B),
    Chains = [M,B].

:- end_tests(menu_bar_chains).

%       The bar of a pane_frame is assembled from two sides -- the
%       application, then the pane in view, then whatever an extension
%       added -- so the bar decides where a menu goes rather than the
%       order in which it arrives.

:- begin_tests(pane_menu_bar_order).

test(the_menus_come_out_in_the_order_the_bar_names,
     Chains == [[file,settings,'GUI',edit,browse,help],
                [file,settings,'GUI',edit,browse,help]]) :-
    new(MB, pane_menu_bar),
    forall(member(Name, [help, settings, edit, file, browse, 'GUI']),
           send(MB, append, new(pane_popup(Name)))),
    bar_members(MB, M),
    bar_buttons(MB, B),
    Chains = [M,B].

%       Two menus the list does not name both take the place of `*', and
%       there they keep the order they were appended in.

test(a_menu_the_list_does_not_name_goes_before_help,
     Names == [file,alpha,beta,help]) :-
    new(MB, pane_menu_bar),
    forall(member(Name, [help, alpha, beta, file]),
           send(MB, append, new(pane_popup(Name)))),
    bar_members(MB, Names).

test(a_caller_who_names_the_menu_to_come_before_is_obeyed,
     Names == [edit,file,help]) :-
    new(MB, pane_menu_bar),
    send(MB, append, new(pane_popup(file))),
    send(MB, append, new(pane_popup(help))),
    send(MB, append, new(pane_popup(edit)), @default, file),
    bar_members(MB, Names).

%       `right' is the escape hatch: it means "after them all", which is
%       what win_insert_menu/2 promises for a menu added with `-'.

test(and_so_is_a_caller_who_says_right,
     Names == [file,help,loose]) :-
    new(MB, pane_menu_bar),
    send(MB, append, new(pane_popup(file))),
    send(MB, append, new(pane_popup(help))),
    send(MB, append, new(pane_popup(loose)), right),
    bar_members(MB, Names).

%       A Defaults file cannot say `GUI' or `*' without quoting them, and
%       the parser reads a quoted name as a string.  The order must be
%       read all the same.

test(an_order_written_in_a_defaults_file_is_read_as_names,
     [ setup(set_menu_order(chain(string(file), string('GUI'),
                                  string('*'), string(help)), Old)),
       cleanup(set_menu_order(Old, _)),
       Names == [file,'GUI',prolog,help]
     ]) :-
    new(MB, pane_menu_bar),
    forall(member(Name, [help, prolog, 'GUI', file]),
           send(MB, append, new(pane_popup(Name)))),
    bar_members(MB, Names).

set_menu_order(New, Old) :-
    get(@pce, convert, pane_menu_bar, class, Class),
    get(Class, class_variable, menu_order, CV),
    get(CV, value, Old),
    send(CV, value, New).

:- end_tests(pane_menu_bar_order).

                 /*******************************
                 *            LABEL             *
                 *******************************/

:- begin_tests(pane_frame_label).

test(the_application_says_how_the_title_is_made,
     Label == 'Test -- One') :-
    frame(F, _App, _P),
    get(F, label, Label).

test(the_title_follows_the_tab_in_view, Label == 'Test -- Two') :-
    frame(F, _App, _P),
    pane(two, beta, P2),
    send(F, append_pane, P2, @default, @on),
    get(F, label, Label).

test(renaming_a_tab_renames_the_frame, Label == 'Test -- Renamed') :-
    frame(F, _App, _P),
    get(F, tab, Tab),
    send(Tab, label, 'Renamed'),
    get(F, label, Label).

test(a_frame_of_its_own_overrules_the_application,
     Label == 'Just One') :-
    frame(F, _App, _P),
    send(F, label_format, 'Just %s'),
    get(F, label, Label).

test(no_format_at_all_is_the_bare_tab_label, Label == 'One') :-
    frame(F, _App, _P),
    send(F, label_format, @nil),
    get(F, label, Label).

%       A tab holding two panes is named after the one the user is
%       working in, and the title follows it.

test(the_tab_is_named_after_the_pane_with_the_focus, Label == 'Test -- Three') :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    get(F, label, Label).

test(and_follows_the_focus_back, Label == 'Test -- One') :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    send(F, keyboard_focus, P1),
    get(F, label, Label).

test(a_pane_may_say_what_a_window_showing_it_is_called,
     Label == 'Pane -- Three') :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(P3, own_title_format, 'Pane -- %s'),
    send(F, split, P3, P1, vertically),
    get(F, label, Label).

test(and_the_application_has_it_back_when_the_focus_moves_on,
     Label == 'Test -- One') :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(P3, own_title_format, 'Pane -- %s'),
    send(F, split, P3, P1, vertically),
    send(F, keyboard_focus, P1),
    get(F, label, Label).

test(a_tab_the_user_renamed_keeps_the_name_they_gave_it,
     Label == 'Test -- Mine') :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    get(F, tab, Tab),
    send(Tab, label_edited, 'Mine'),    % what the label editor sends
    send(F, keyboard_focus, P1),
    get(F, label, Label).

:- end_tests(pane_frame_label).


                 /*******************************
                 *             FOCUS            *
                 *******************************/

%       One class variable says whether the pointer entering a pane is
%       enough to give it the focus, for every pane of every window.

:- begin_tests(pane_frame_icon).

/* A pane names the icon of its tab with the class variable pane_icon.
   The tab gets it when it is made and whenever the pane gets the
   keyboard in a tab it shares.
*/

icon_pane(Name, P) :-
    new(P, tp_icon_pane),
    send(P, name, Name).

tab_of(P, Tab) :-
    get(P, container, tab_frame, Tab).

test(a_new_tab_shows_the_icon_of_its_pane, true(Icon \== @nil)) :-
    frame(F, _App, _P1),
    icon_pane(two, P2),
    send(F, append_pane, P2, @default, @on),
    tab_of(P2, Tab),
    get(Tab, icon, Icon).

test(a_pane_without_one_has_no_icon, Icon == @nil) :-
    frame(F, _App, _P1),
    pane(two, beta, P2),
    send(F, append_pane, P2, @default, @on),
    tab_of(P2, Tab),
    get(Tab, icon, Icon).

test(tabs_share_the_image, true((I2 == I3, I2 \== @nil))) :-
    frame(F, _App, _P1),
    icon_pane(two, P2),
    icon_pane(three, P3),
    send(F, append_pane, P2, @default, @on),
    send(F, append_pane, P3, @default, @on),
    tab_of(P2, T2), get(T2, icon, I2),
    tab_of(P3, T3), get(T3, icon, I3).

test(the_icon_follows_the_pane_with_the_keyboard, true(Icon \== @nil)) :-
    frame(F, _App, P1),
    icon_pane(two, P2),
    send(F, split, P2, P1, vertically),
    send(F, current_pane, P2),
    tab_of(P1, Tab),
    get(Tab, icon, Icon).

:- end_tests(pane_frame_icon).

:- begin_tests(pane_frame_focus).

%!  enter(+Pane) is det.
%
%   Post the event a pointer entering Pane would deliver.

%   An event nothing acts on answers failure, which is not the same as
%   something going wrong, so the answer is not the point here.

enter(P) :-
    get(P, area, area(X, Y, _, _)),
    ignore(send(event(area_enter, P, X, Y), post, P)).

%!  with_focus_on_enter(+Bool, :Goal) is det.

:- meta_predicate with_focus_on_enter(+, 0).

with_focus_on_enter(Bool, Goal) :-
    get(@pce, convert, pane_frame, class, Class),
    get(Class, class_variable, focus_on_enter, Var),
    get(Var, value, Old),
    setup_call_cleanup(
        send(Class, class_variable_value, focus_on_enter, Bool),
        Goal,
        send(Class, class_variable_value, focus_on_enter, Old)).

test(the_pointer_alone_does_not_move_the_focus, true(Current == P1)) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    send(F, keyboard_focus, P1),
    with_focus_on_enter(@off, enter(P3)),
    get(F, current_pane, Current).

test(unless_it_is_asked_to, true(Current == P3)) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    send(F, keyboard_focus, P1),
    with_focus_on_enter(@on, enter(P3)),
    get(F, current_pane, Current).

%       A pane is not a member of its frame -- it lives on a device in
%       the tree -- so the frame cannot find it by scanning members.  It
%       is armed through <-keyboard_focus, and used to be disarmed by a
%       scan, which reached nothing: the pane went on drawing an active
%       caret and telling its client the focus was in while the window
%       system had given the keyboard to another window.  Moving the
%       focus between panes always worked, because that does not come
%       through ->input_focus.

test(the_window_system_taking_the_focus_deactivates_the_pane,
     true([Focus,Left] == [@off,@off])) :-
    focused_frame(F, P1, P2),
    send(F, input_focus, @off),
    get(P2, input_focus, Focus),
    get(P1, input_focus, Left).

test(and_giving_it_back_activates_the_same_pane,
     true([Focus,Left] == [@on,@off])) :-
    focused_frame(F, P1, P2),
    send(F, input_focus, @off),
    send(F, input_focus, @on),
    get(P2, input_focus, Focus),
    get(P1, input_focus, Left).

%       The other half of the same asymmetry.  A tab put on top
%       initialises the keyboard focus of what it holds, but the first
%       tab appended to a stack becomes the top one without going
%       through ->on_top, so it did not.  A window that had only ever
%       been appended to therefore showed a pane it had never made its
%       <-keyboard_focus, and the window system handing it the keyboard
%       activated nothing: the first keystroke went nowhere until the
%       pointer entered the pane or another tab was made current.

test(a_new_window_arms_the_pane_it_was_built_with,
     true([Focus,Armed] == [one,@on])) :-
    frame(F, _App, P1),
    focus_name(F, Focus),
    send(F, input_focus, @on),
    get(P1, input_focus, Armed).

test(and_so_does_one_whose_first_pane_is_appended,
     true([Focus,Armed] == [alone,@on])) :-
    new(App, tp_app(test)),
    new(F, pane_frame(App)),
    pane(alone, alpha, P),
    send(F, append_pane, P, @default, @on),
    focus_name(F, Focus),
    send(F, input_focus, @on),
    get(P, input_focus, Armed).

%!  focused_frame(-Frame, -Pane1, -Pane2) is det.
%
%   A frame of two panes holding the focus, as if the window system had
%   given it, with Pane2 the one that has it.

focused_frame(F, P1, P2) :-
    frame(F, _App, P1),
    pane(two, beta, P2),
    send(F, split, P2, P1, vertically),
    send(F, keyboard_focus, P2),
    send(F, input_focus, @on),
    assertion(get(P2, input_focus, @on)).

%!  focus_name(+Frame, -Name) is det.
%
%   The name of the window Frame would send a keystroke to, or `none'.

focus_name(F, Name) :-
    (   get(F, keyboard_focus, W),
        W \== @nil
    ->  get(W, name, Name)
    ;   Name = none
    ).

:- end_tests(pane_frame_focus).


                 /*******************************
                 *          MOVING A PANE       *
                 *******************************/

%       A pane lives on a device, so it can change frame without its
%       `frame' slot ever changing and without any frame being told it
%       lost a member.  The frame it leaves has to let go of it, or it
%       stays that frame's keyboard focus and keeps the ->input_focus it
%       had -- which is edge triggered, so it would never be armed again
%       in the frame it moved to.

:- begin_tests(pane_frame_move).

%!  two_frames(-A, -B, -Pane) is det.
%
%   Two frames of two panes each, with Pane the current one of A and A
%   holding the focus, as if the window system had given it.

two_frames(A, B, Pane) :-
    frame(A, App, _P1),
    pane(second, alpha, P2),
    send(A, append_pane, P2, @default, @on),
    new(B, pane_frame(App, @default, new(P3, tp_pane))),
    send(P3, name, other),
    get(A, current_pane, Pane),
    send(A, input_focus, @on),
    send(A, keyboard_focus, Pane).

%!  move(+Pane, +Frame) is det.
%
%   Put Pane beside the current pane of Frame, as ->drop does.

move(Pane, F) :-
    get(F, current_pane, Rel),
    get(Rel, container, tab_frame, Tab),
    send(Tab, append, Pane, Rel, right),
    send(Tab, current, Pane).

test(the_frame_it_leaves_stops_naming_it, [fail]) :-
    two_frames(A, B, Pane),
    move(Pane, B),
    get(A, hypered, keyboard_focus, Pane).

test(the_pane_is_disarmed_so_that_it_can_be_armed_again,
     true(Focus == @off)) :-
    two_frames(_A, B, Pane),
    move(Pane, B),
    get(Pane, input_focus, Focus).

test(the_frame_it_arrives_in_names_it, true(Named == Pane)) :-
    two_frames(_A, B, Pane),
    move(Pane, B),
    get(B, hypered, keyboard_focus, Named).

%       `second' is the pane that moves: two_frames/3 exposed it last, so
%       it is the current one of A.

test(both_frames_keep_a_sensible_current_pane, true(Names == [one, second])) :-
    two_frames(A, B, Pane),
    move(Pane, B),
    get(A, current_pane, CA), get(CA, name, NA),
    get(B, current_pane, CB), get(CB, name, NB),
    CB == Pane,                         % the moved one is current in B
    Names = [NA, NB].

%       Dragging the grip moves a pane onto another one and clicking it
%       picks the pane up, so a window of its own is offered on a popup.

test(detaching_takes_the_pane_out_of_the_window_it_was_in,
     Names == [one]) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, detach),
    get(F, panes, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Names).

test(and_gives_it_a_window_of_its_own, true(Alone == [second])) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, detach),
    get(P2, frame, New),
    New \== F,
    get(New, panes, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Alone).

test(the_new_window_belongs_to_the_same_application, true(App2 == App)) :-
    frame(F, App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, detach),
    get(P2?frame, application, App2).

%       And it counts from the moment it is made.  A window the IDE placed
%       and the user never touched teaches nothing -- see "arranged by
%       hand" in library(pane_frame) -- but one the user has just dragged
%       a pane out into is as arranged as they come, and until it said so
%       a tool given a window of its own could never be learned.

test(and_starts_counting_at_once, true(Arranged == @on)) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, detach),
    get(P2?frame, arranged, Arranged).

test(as_does_a_window_a_pane_was_asked_to_make, true(Arranged == @on)) :-
    frame(_F, _App, P1),
    send(P1, new_window),
    get(P1, sibling, _),                % it made one like itself
    the_other_frame(P1, New),
    get(New, arranged, Arranged).

%!  the_other_frame(+Pane, -Frame) is semidet.
%
%   The window ->new_window has just made: the one its application holds
%   that is not the one Pane is in.

the_other_frame(Pane, Frame) :-
    get(Pane, pane_frame, Mine),
    get(Mine, application, App),
    get(App, members, Chain),
    member_chain(Frame, Chain),
    Frame \== Mine,
    !.

test(a_pane_that_is_already_alone_has_nowhere_to_go, [fail]) :-
    frame(_F, _App, P1),
    send(P1, detach).

%       And a pane sharing a tab with another can be given a tab of its
%       own, which is the other half of the same offer.

test(a_pane_in_a_split_can_be_given_a_tab_of_its_own,
     true(Sizes == 1-2)) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, split, P2, P1, vertically),
    send(P2, move_to_tab),
    get(P2?pane_tab?windows, size, InItsTab),
    get(F?tabs?tabs, size, Tabs),
    Sizes = InItsTab-Tabs.

test(and_stays_in_the_window_it_was_in, true(F2 == F)) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, split, P2, P1, vertically),
    send(P2, move_to_tab),
    get(P2, frame, F2).

test(while_a_pane_that_has_a_tab_already_has_nowhere_to_go, [fail]) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, move_to_tab).

%       And the way back: a pane that has a tab to itself folds into the
%       tab beside it, taking its own tab away with it.

test(a_lone_pane_moves_into_the_tab_before_its_own, true(Sizes == 2-1)) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, move_to_neighbour_tab, previous),
    get(P2?pane_tab?windows, size, InItsTab),
    get(F?tabs?tabs, size, Tabs),
    Sizes = InItsTab-Tabs.

test(and_shares_the_tab_of_the_pane_that_was_there) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, move_to_neighbour_tab, previous),
    get(P1, pane_tab, Tab),
    get(P2, pane_tab, Tab).

test(and_is_the_one_the_user_is_working_in, true(Current == P2)) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, move_to_neighbour_tab, previous),
    get(F, current_pane, Current).

test(the_tab_after_mine_works_the_same_way) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P1, move_to_neighbour_tab, next),
    get(P1, pane_tab, Tab),
    get(P2, pane_tab, Tab).

test(the_first_tab_has_none_before_it, [fail]) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P1, move_to_neighbour_tab, previous).

test(the_last_tab_has_none_after_it, [fail]) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    send(P2, move_to_neighbour_tab, next).

test(a_pane_sharing_a_tab_stays_where_it_is, [fail]) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, split, P2, P1, vertically),
    pane(third, alpha, P3),
    send(F, append_pane, P3, @default, @on),
    send(P2, move_to_neighbour_tab, next).

%       Each move is offered only where it changes something; closing is
%       always on offer.  What the popup shows is what the grip's own menu
%       shows: the same object.

test(the_only_pane_of_a_window_is_offered_no_move, true(Offered == [close])) :-
    frame(_F, _App, P1),
    grip_offers(P1, Offered).

test(a_pane_in_a_tab_of_its_own_is_offered_a_window_and_the_tab_before_it,
     true(Offered == [move_to_new_window, move_to_previous_tab, close])) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    grip_offers(P2, Offered).

test(a_lone_pane_with_a_tab_on_either_side_is_offered_both,
     true(Offered == [move_to_new_window,
                      move_to_previous_tab,
                      move_to_next_tab,
                      close])) :-
    frame(F, _App, _P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @on),
    pane(third, alpha, P3),
    send(F, append_pane, P3, @default, @on),
    grip_offers(P2, Offered).

test(a_pane_sharing_a_tab_is_offered_both,
     true(Offered == [move_to_new_window, move_to_new_tab, close])) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, split, P2, P1, vertically),
    grip_offers(P2, Offered).

test(and_closing_takes_it_out_of_the_window, Names == [one]) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, split, P2, P1, vertically),
    send(P2, close_pane),
    get(F, panes, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Names).

%!  grip_offers(+Pane, -Items) is det.
%
%   What the popup on Pane's grip offers, once its conditions have run.

grip_offers(Pane, Items) :-
    new(H, split_handle),
    send(H, pane, Pane),
    send(@split_handle_popup, update, H),
    get(@split_handle_popup, members, Chain),
    findall(V,
            ( member_chain(MI, Chain),
              get(MI, active, @on),
              get(MI, value, V)
            ),
            Items),
    send(H, destroy).

:- end_tests(pane_frame_move).

                 /*******************************
                 *           OPACITY            *
                 *******************************/

:- begin_tests(pane_frame_opacity).

test(a_lone_pane_is_not_faded, Faded == []) :-
    frame(F, _App, _P),
    faded(F, Faded).

test(the_pane_without_the_focus_is_faded, Faded == [one]) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    faded(F, Faded).

test(the_focus_moving_back_swaps_them_round, Faded == [three]) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    send(F, keyboard_focus, P1),
    faded(F, Faded).

test(a_pane_that_says_nothing_takes_the_frames_word_for_it,
     Opacity =:= 1.0) :-
    frame(F, _App, P1),
    new(P3, tp_bare),
    send(P3, name, bare),
    send(F, split, P3, P1, vertically),
    send(F, keyboard_focus, P1),        % so that P3 is the faded one
    get(P3, opacity, Opacity).          % pane_frame says 1.0, i.e. off

:- end_tests(pane_frame_opacity).

                 /*******************************
                 *            PANES             *
                 *******************************/

:- begin_tests(pane_frame_panes).

test(a_pane_is_told_when_it_becomes_current, true(N >= 1)) :-
    frame(F, _App, P),
    get(F, current_pane, _),
    get(P, exposed, N).

test(a_tab_is_named_after_the_pane_it_holds, Label == 'One') :-
    frame(F, _App, _P),
    get(F, tab, Tab),
    get(Tab, label, Label).

test(all_panes_over_all_tabs, Names == [one, three, two]) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    pane(two, beta, P2),
    send(F, append_pane, P2, @default, @off),
    get(F, panes, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Names0),
    msort(Names0, Names).

test(deleting_a_pane_leaves_the_others, Names == [one]) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    send(F, delete_pane, P3, @on),
    get(F, panes, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Names).

%       What the last pane going means is the application's to say --
%       Epilog warns when the main console is closed with other windows
%       open.  A frame whose application says nothing is destroyed.

test(the_application_is_asked_what_an_empty_frame_means, true(Gone == F)) :-
    frame(F, App, P1),
    send(F, delete_pane, P1, @on),
    get(App, emptied, Gone).

test(and_a_frame_whose_application_says_nothing_is_destroyed, [fail]) :-
    new(P, tp_bare),
    new(F, pane_frame(@default, @default, P)),
    send(F, delete_pane, P, @on),
    object(F).

test(every_frame_gets_a_name_of_its_own, true(N1 \== N2)) :-
    frame(F1, _A1, _P1),
    frame(F2, _A2, _P2),
    get(F1, name, N1),
    get(F2, name, N2).

test(the_template_splits_a_pane_beside_itself, true(Panes == [P1, New])) :-
    frame(F, _App, P1),
    send(P1, split, vertically),
    get(F, tab, Tab),
    get(Tab, windows, Chain),
    chain_list(Chain, Panes),
    get(F, current_pane, New).          % the new one takes the focus

test(the_template_gives_a_pane_a_tab_of_its_own, true(Tabs == 2)) :-
    frame(F, _App, P1),
    send(P1, new_tab),
    get(F, tabs, TW),
    get(TW?tabs, size, Tabs).

test(the_template_closes_a_pane, Names == [one]) :-
    frame(F, _App, P1),
    pane(three, gamma, P3),
    send(F, split, P3, P1, vertically),
    send(P3, close_pane),
    get(F, panes, Chain),
    findall(N, (member_chain(P, Chain), get(P, name, N)), Names).

test(a_pane_that_refuses_to_close_stops_the_frame, fail) :-
    frame(F, _App, P),
    send(P, closable, @off),
    send(F, can_close).

test(closing_a_frame_with_one_tab_destroys_it, [fail]) :-
    frame(F, _App, _P),
    send(F, close),
    object(F).

test(a_pane_that_refuses_keeps_the_frame_alive, true(Alive == true)) :-
    frame(F, _App, P),
    send(P, closable, @off),
    send(F, close),
    (   object(F) ->  Alive = true ;  Alive = false ).

%       Closing a window asks one question that tells all that is lost.

test(closing_a_frame_asks_once,
     [ Text-Alive-Confirmed ==
       'Close this window with 3 tabs?\n  \u2022 two is lost\n  \u2022 \c
        three is lost'-false-[two,three]
     ]) :-
    losing_frame(F),
    close_frame(F, close_window, [Text]),
    (   object(F) ->  Alive = true ;  Alive = false ),
    findall(Name, close_confirmed(Name, @off), Confirmed).
test(cancel_keeps_the_frame_as_it_was,
     [ Asked-Alive-Tabs-Confirmed == 1-true-3-[]
     ]) :-
    losing_frame(F),
    close_frame(F, cancel, Questions),
    length(Questions, Asked),
    (   object(F) ->  Alive = true ;  Alive = false ),
    get(F?tabs?tabs, size, Tabs),
    findall(Name, close_confirmed(Name, _), Confirmed).
test(a_pane_that_refuses_keeps_a_frame_with_tabs, [Asked-Alive == []-true]) :-
    losing_frame(F),
    get(F, panes, Panes),
    get(Panes, find, @arg1?name == one, P),
    send(P, closable, @off),
    close_frame(F, close_window, Asked),
    (   object(F) ->  Alive = true ;  Alive = false ).

test(a_pane_that_says_nothing_agrees_to_close) :-
    new(App, tp_app(test)),
    new(P, tp_bare),
    new(F, pane_frame(App, @default, P)),
    send(F, can_close).

:- end_tests(pane_frame_panes).

                 /*******************************
                 *          PLAIN PANE          *
                 *******************************/

%       Every message of the protocol is optional.  A window that answers
%       none of it must still make a usable frame.

                 /*******************************
                 *          TAB ORDER           *
                 *******************************/

/* A tab made on purpose -- Command-T, the new-tab button, File->New, a
   tool being placed -- goes next to the one it was made from rather than
   at the far end of a row that may be long.  Rebuilding a saved
   arrangement is the exception, and says so with `@nil'; that the order
   survives a round trip is checked by pane_frame_term.
*/

:- begin_tests(pane_frame_tab_order).

%!  tab_row(+Frame, -Labels:list) is det.
%
%   The labels of Frame's tabs, left to right.

tab_row(F, Labels) :-
    get(F, tabs, TW),
    get(TW, tabs, Tabs),
    findall(L, ( member_chain(T, Tabs), get(T, label, L) ), Labels).

%!  back_in_the_middle(-Frame, -Middle) is det.
%
%   A frame whose row reads One, A, B, with the user back in A -- the
%   middle of the row, so that where the next tab lands says something.
%   The three are built left to right: each is added beside the one
%   before it, which is the end of the row.

back_in_the_middle(F, A) :-
    frame(F, _App, _P1),
    pane(a, alpha, A), send(F, append_pane, A, 'A', @on),
    pane(b, beta,  B), send(F, append_pane, B, 'B', @on),
    assertion(tab_row(F, ['One', 'A', 'B'])),
    send(F, current_pane, A).

test(a_new_tab_goes_beside_the_one_it_was_made_from,
     Row == ['One', 'A', 'New', 'B']) :-
    back_in_the_middle(F, _A),
    pane(new, alpha, New),
    send(F, append_pane, New, 'New', @on),
    tab_row(F, Row).

test(and_the_new_one_is_the_one_in_view, Current == new) :-
    back_in_the_middle(F, _A),
    pane(new, alpha, New),
    send(F, append_pane, New, 'New', @on),
    get(F, current_pane, Pane),
    get(Pane, name, Current).

%       The pane the user is in need not be the tab: a tab holds a whole
%       split.  What the new one goes after is the tab, not the pane.

test(a_pane_in_a_split_puts_the_tab_after_the_whole_split,
     Row == ['One', 'S', 'New', 'B']) :-
    back_in_the_middle(F, A),
    pane(s, alpha, S),
    send(F, split, S, A, vertically),   % A's tab now holds A and S
    pane(new, alpha, New),
    send(F, append_pane, New, 'New', @on),
    tab_row(F, Row).

%       The button, though, is at the end of the label row, and that is
%       where the tab it makes belongs.

test(the_new_tab_button_puts_its_tab_at_the_end,
     Row == ['One', 'A', 'B', 'Made']) :-
    making_frame(F, A),
    send(F, current_pane, A),
    send(F, new_pane),                  % the button was pressed
    tab_row(F, Row).

test(and_that_tab_is_the_one_in_view, Current == made) :-
    making_frame(F, A),
    send(F, current_pane, A),
    send(F, new_pane),
    get(F, current_pane, Pane),
    get(Pane, name, Current).

%!  making_frame(-Frame, -Middle) is det.
%
%   back_in_the_middle/2 over an application that answers the new-tab
%   button.

making_frame(F, A) :-
    new(App, tp_making_app(test)),
    new(P1, tp_pane), send(P1, name, one), send(P1, kind, alpha),
    new(F, pane_frame(App, @default, P1)),
    pane(a, alpha, A), send(F, append_pane, A, 'A', @on),
    pane(b, beta,  B), send(F, append_pane, B, 'B', @on),
    assertion(tab_row(F, ['One', 'A', 'B'])).

test(a_tab_can_still_be_asked_for_at_the_end,
     Row == ['One', 'A', 'B', 'Last']) :-
    back_in_the_middle(F, _A),
    pane(last, alpha, Last),
    send(F, append_pane, Last, 'Last', @on, @nil),
    tab_row(F, Row).


%       Control-Page-Up and Control-Page-Down show the previous and next
%       tab from whatever pane has the keyboard: the frame offers each key
%       to ->shortcut before the pane sees it.

%!  on_top(+Frame, -Label) is det.

on_top(F, Label) :-
    get(F, tabs, TW),
    get(TW, on_top, Tab),
    get(Tab, label, Label).

%!  typed(+Pane, +Id, +Buttons) is det.
%
%   Type Id in Pane with Buttons held down (1: Control, 2: Shift).  The
%   pane takes every key, as an editor or terminal does, so only the
%   frame can switch tabs.

typed(P, Id, Buttons) :-
    send(P, recogniser, handler(keyboard, new(and))),
    new(Ev, event(Id, P, 0, 0, Buttons, 1000)),
    send(P, post_event, Ev).

test(next_and_previous, Shown == ['B', 'One', 'A', 'One', 'B']) :-
    back_in_the_middle(F, _A),
    findall(L, ( member(Method, [next_tab, next_tab, next_tab,
                                 previous_tab, previous_tab]),
                 send(F, Method),
                 on_top(F, L)
               ), Shown).

test(control_page_down, Shown == 'B') :-
    back_in_the_middle(F, A),
    send(F, open),
    typed(A, page_down, 0x1),
    on_top(F, Shown).

test(control_page_up, Shown == 'One') :-
    back_in_the_middle(F, A),
    send(F, open),
    typed(A, page_up, 0x1),
    on_top(F, Shown).

test(control_tab_is_left_to_the_pane, Shown == 'A') :-
    back_in_the_middle(F, A),
    send(F, open),
    typed(A, 9, 0x1),
    on_top(F, Shown).

:- end_tests(pane_frame_tab_order).


:- begin_tests(pane_frame_only_pane).

%!  three_in_a_tab(-Frame, -Panes) is det.
%
%   An open frame whose only tab holds three panes, `one` (the current
%   one), `two` and `three`.

three_in_a_tab(F, [P1, P2, P3]) :-
    three_in_a_tab(F, tp_pane, [P1, P2, P3]).

three_in_a_tab(F, Class, [P1, P2, P3]) :-
    new(App, tp_app(test)),
    new(P1, Class),
    send(P1, name, one),
    new(F, pane_frame(App, @default, P1)),
    pane(two, alpha, P2),
    pane(three, alpha, P3),
    send(F, split, P2, P1, vertically),
    send(F, split, P3, P1, vertically),
    send(F, open),
    send(F, current_pane, P1),
    send(F, keyboard_focus, P1).

%!  tab_panes(+Frame, -Tabs) is det.
%
%   Tabs holds, per tab of Frame, the names of its panes.

tab_panes(F, Tabs) :-
    get(F, tabs, TW),
    get(TW, tabs, Chain),
    findall(Names,
            ( member_chain(Tab, Chain),
              get(Tab, windows, Ws),
              findall(N, ( member_chain(W, Ws), get(W, name, N) ), Names0),
              msort(Names0, Names)
            ), Tabs).

%!  keys(+Pane, +Ids) is det.
%
%   Type Ids in Pane, which takes every key the frame leaves it.

keys(P, Ids) :-
    send(P, recogniser, handler(keyboard, new(and))),
    forall(member(Id, Ids),
           ( control(Id, Buttons),
             new(Ev, event(Id, P, 0, 0, Buttons, 1000)),
             ignore(send(P, post_event, Ev))
           )).

control(Id, 0x1) :- Id < 32, !.          % a control character
control(_, 0).

test(only_pane_closes_the_others, Tabs == [[one]]) :-
    three_in_a_tab(F, _),
    get(F, current_pane, P),
    send(P, only_pane),
    tab_panes(F, Tabs).

test(a_pane_that_refuses_moves_to_a_new_tab,
     [Tabs, Destroyed] == [[[one], [three]], true]) :-
    three_in_a_tab(F, [P1, P2, P3]),
    send(P3, closable, @off),
    send(P1, only_pane),
    tab_panes(F, Tabs),
    (   object(P2) -> Destroyed = false ; Destroyed = true ).

test(the_pane_stays_in_view, Current == one) :-
    three_in_a_tab(F, [_, _, P3]),
    send(P3, closable, @off),
    get(F, current_pane, P1),
    send(P1, only_pane),
    get(F, current_pane, P),
    get(P, name, Current).

test(control_x_1, Tabs == [[one]]) :-
    three_in_a_tab(F, [P1|_]),
    keys(P1, [24, 0'1]),
    tab_panes(F, Tabs).

test(control_x_0, Tabs == [[three, two]]) :-
    three_in_a_tab(F, [P1|_]),
    keys(P1, [24, 0'0]),
    tab_panes(F, Tabs).

test(a_pane_with_its_own_control_x_keeps_it,
     Tabs == [[one, three, two]]) :-
    three_in_a_tab(F, tp_prefix_pane, [P1|_]),
    keys(P1, [24, 0'1]),
    tab_panes(F, Tabs).

%       Control-X cuts the selection of a text item in a dialog pane, as
%       the CUA style of dialogs has it.  Without a selection it starts
%       a sequence.

dialog_pane(F, TI) :-
    new(App, tp_app(test)),
    new(D, dialog),
    send(D, append, new(TI, text_item(name, 'some text'))),
    new(F, pane_frame(App, @default, D)),
    send(F, open),
    send(F, keyboard_focus, D),
    send(D, keyboard_focus, TI).

control_x_starts_sequence(F, TI, Starts) :-
    new(Ev, event(24, TI?device, 0, 0, 0x1, 1000)),
    ignore(send(F, shortcut, Ev)),
    get(@pane_frame_bindings, slot, prefix, Prefix),
    (   Prefix == ''
    ->  Starts = false
    ;   Starts = true,
        send(@pane_frame_bindings, typed, 7, F)   % Control-G
    ).

test(control_x_without_selection, Starts == true) :-
    dialog_pane(F, TI),
    control_x_starts_sequence(F, TI, Starts).

test(control_x_with_selection_cuts, Starts == false) :-
    dialog_pane(F, TI),
    send(TI?value_text, selection, 0, 4),
    control_x_starts_sequence(F, TI, Starts).

%       F6 and Shift-F6 visit the panes of the tab, left to right, and
%       wrap around.

current_name(F, Name) :-
    get(F, current_pane, P),
    get(P, name, Name).

visit(F, P, Key, Buttons, Name) :-
    new(Ev, event(Key, P, 0, 0, Buttons, 1000)),
    ignore(send(P, post_event, Ev)),
    current_name(F, Name).

test(f6_visits_all_panes, Visited == [three, two, one]) :-
    three_in_a_tab(F, [P1|_]),
    send(P1, recogniser, handler(keyboard, new(and))),
    findall(N, ( between(1, 3, _),
                 get(F, current_pane, P),
                 visit(F, P, f6, 0, N)
               ), Visited).

test(shift_f6_goes_back, [Next, Back] == [three, one]) :-
    three_in_a_tab(F, [P1|_]),
    visit(F, P1, f6, 0, Next),
    get(F, current_pane, P),
    visit(F, P, f6, 0x2, Back).

:- end_tests(pane_frame_only_pane).

:- begin_tests(pane_frame_plain_pane).

test(a_frame_is_built_around_it, true(Pane == P)) :-
    new(App, tp_app(test)),
    new(P, tp_bare),
    send(P, name, bare),
    new(F, pane_frame(App, @default, P)),
    get(F, current_pane, Pane).

test(the_menu_bar_is_the_applications_alone, Menus == [file-[quit]]) :-
    new(App, tp_app(test)),
    new(P, tp_bare),
    new(F, pane_frame(App, @default, P)),
    menus(F, Menus).

test(its_name_is_its_tab_label_and_its_title, Label == 'Test -- Bare') :-
    new(App, tp_app(test)),
    new(P, tp_bare),
    send(P, name, bare),
    new(F, pane_frame(App, @default, P)),
    get(F, label, Label).

test(a_frame_without_an_application_at_all, Label == 'SWI-Prolog -- Bare') :-
    new(P, tp_bare),
    send(P, name, bare),
    new(F, pane_frame(@default, @default, P)),
    get(F, label, Label).

:- end_tests(pane_frame_plain_pane).


                 /*******************************
                 *           MINIMUM            *
                 *******************************/

/* How small a pane may be made.

A window made full screen and shrunk back used to leave the pane at the
bottom below the edge of the window, where it could not be reached: a tab
with less room than its windows want left them where they were, and the
share-out of what there was drove a small pane to nothing.  A pane is
kept visible (`MIN_TILE_SIZE' of tile.c) while there is room for that,
and inside the window when there is not.
*/

:- begin_tests(pane_frame_minimum).

test(a_small_pane_is_not_shrunk_away, true(Kept == [20,20,20])) :-
    frame(F, _App, One, @off),
    pane(two, beta, Two),
    send(F, split, Two, One, below),
    resize(F, 600, 800),
    small_pane(Two, 40),                        % dragged down to 40 pixels
    findall(H,
            ( member(Height, [400, 200, 120]),
              resize(F, 600, Height),
              pane_area(Two, area(_,_,_,H))
            ),
            Kept),
    send(F, destroy).

test(and_the_one_beside_it_gets_what_is_left) :-
    frame(F, _App, One, @off),
    pane(two, beta, Two),
    send(F, split, Two, One, below),
    resize(F, 600, 800),
    small_pane(Two, 40),
    resize(F, 600, 800),
    pane_area(One, area(_,_,_,H0)),
    resize(F, 600, 200),
    pane_area(One, area(_,_,_,H)),
    H < H0,                                     % it gives what the other
    send(F, destroy).                           % may not

%       And when even that will not fit, a pane is squeezed to nothing
%       rather than left where it was, which is over whatever the window
%       is drawn beside.  A pane with nothing to show is not "outside":
%       it draws nowhere.

test(a_pane_that_shows_anything_is_inside_the_window,
     true(Outside == [])) :-
    frame(F, _App, One, @off),
    pane(two, beta, Two),
    send(F, split, Two, One, below),
    findall(Name-Area,
            ( member(Height, [800, 400, 200, 120, 60, 40, 20, 18, 16, 14,
                              12, 10, 800]),
              resize(F, 600, Height),
              member(P, [One, Two]),
              pane_area(P, area(_, Y, _, H)),   % the pattern is xpce's to
              H > 0,                            % fill in, not =/2's
              Y+H > Height,
              get(P, name, Name),
              Area = Y-H
            ),
            Outside),
    send(F, destroy).

test(and_comes_back_when_there_is_room_again) :-
    frame(F, _App, One, @off),
    pane(two, beta, Two),
    send(F, split, Two, One, below),
    resize(F, 600, 800),
    pane_area(Two, area(_,_,_,H0)),
    resize(F, 600, 40),                         % too small for both
    resize(F, 600, 800),
    pane_area(Two, area(_,_,_,H)),
    H =:= H0,                                   % as it was
    send(F, destroy).

:- end_tests(pane_frame_minimum).


                 /*******************************
                 *            STRIPS            *
                 *******************************/

/* The menu bar and the status bar are as high as what they carry and no
more: they are laid out by the frame, not by hand, and the user cannot
drag them.  They stopped being that as soon as one of them asked for the
room it needed -- the status bar growing for a prompter, the menu strip
taking a second row -- because `tile ->set' made every tile it froze
resizable, whether the size came from a hand or from the window in it.
The gap under the menu bar then became a handle, and the strip dragged
shut could not be opened again.
*/

:- begin_tests(pane_frame_strips).

test(the_menu_bar_is_not_a_handle, true(Can == @off)) :-
    frame(F, _App, _One, @on),
    resize(F, 600, 800),
    strip_can_resize(F, pane_menu_dialog, Can),
    send(F, destroy).

test(a_grown_status_bar_leaves_the_menu_bar_alone, true(Kept == [H0,@off])) :-
    frame(F, _App, _One, @on),
    resize(F, 600, 800),
    strip_height(F, pane_menu_dialog, H0),
    grow_status_bar(F, 20),                     % what ->prompter does
    strip_height(F, pane_menu_dialog, H),
    strip_can_resize(F, pane_menu_dialog, Can),
    Kept = [H,Can],
    send(F, destroy).

test(a_grown_status_bar_leaves_the_panes_the_room, true(Grown == One)) :-
    frame(F, _App, _One, @on),
    resize(F, 600, 800),
    grow_status_bar(F, 20),
    frame_heights(F, 600, 900, [Menu0,Panes0,Status0]),
    frame_heights(F, 600, 1100, [Menu,Panes,Status]),
    findall(What,
            ( member(What-Was-Is, [menu-Menu0-Menu,
                                   panes-Panes0-Panes,
                                   status-Status0-Status]),
              Is > Was
            ),
            Grown),
    One = [panes],
    send(F, destroy).

%       What the frame's own drag gesture does must still work: a pane
%       given a size holds it, and the gap after it stays a handle.

test(a_pane_given_a_size_stays_a_handle, true(Can == @on)) :-
    frame(F, _App, One, @off),
    pane(two, beta, Two),
    send(F, split, Two, One, below),
    resize(F, 600, 800),
    small_pane(One, 100),
    pane_tile(One, Tile),
    can_resize(Tile, Can),
    send(F, destroy).

%       A pane dragged shut keeps enough of itself to be grabbed again.

test(a_pane_dragged_shut_can_be_opened, true(H > 0)) :-
    frame(F, _App, One, @off),
    pane(two, beta, Two),
    send(F, split, Two, One, below),
    resize(F, 600, 800),
    small_pane(One, 0),
    pane_area(One, area(_,_,_,H)),
    send(F, destroy).

:- end_tests(pane_frame_strips).

%!  strip_can_resize(+Frame, +Class, -Can) is det.
%!  strip_height(+Frame, +Class, -Height) is det.
%
%   Whether the gap under the menu or status bar is a handle, and how
%   high the bar is.

strip_can_resize(F, Class, Can) :-
    get(F, member(Class), W),
    get(W, tile, Tile),
    can_resize(Tile, Can).

strip_height(F, Class, H) :-
    get(F, member(Class), W),
    get(W, height, H).

%!  can_resize(+Tile, -Can) is det.
%
%   <-can_resize is cached until tiles are related or dropped; ask it
%   afresh, as splitting a pane would.

can_resize(Tile, Can) :-
    send(Tile, can_resize, @default),
    get(Tile, can_resize, Can).

%!  grow_status_bar(+Frame, +Extra) is det.
%
%   Give the status bar Extra pixels, as `pane_status_dialog ->prompter'
%   does for a prompter that does not fit.

grow_status_bar(F, Extra) :-
    get(F, member(pane_status_dialog), SD),
    get(SD, height, H0),
    H is H0+Extra,
    send(SD, height, H).

%!  frame_heights(+Frame, +W, +H, -Heights) is det.
%
%   Lay the frame out at W by H and answer the height of the menu bar,
%   the panes and the status bar.

frame_heights(F, W, H, [Menu,Panes,Status]) :-
    resize(F, W, H),
    strip_height(F, pane_menu_dialog, Menu),
    strip_height(F, pane_status_dialog, Status),
    get(F, member(pane_tabbed_window), TW),
    get(TW, height, Panes).

%!  pane_tile(+Pane, -Tile) is det.

pane_tile(P, Tile) :-
    (   get(P, decoration, D), D \== @nil
    ->  Placed = D
    ;   Placed = P
    ),
    get(Placed, tile, Tile).

%!  resize(+Frame, +W, +H) is det.
%
%   Lay Frame out at that size.  ->size asks the window system, which has
%   nothing to say headless; the area is what ->resize works from.

resize(F, W, H) :-
    get(F, area, Area),
    send(Area, set, @default, @default, W, H),
    send(F, resize).

%!  small_pane(+Pane, +Height) is det.
%
%   Make Pane as high as dragging the separator between it and the one
%   above would.

small_pane(P, Height) :-
    (   get(P, decoration, D), D \== @nil
    ->  Placed = D
    ;   Placed = P
    ),
    get(Placed, tile, Tile),
    send(Tile, height, Height).

%!  pane_area(+Pane, -Area) is det.

pane_area(P, Area) :-
    (   get(P, decoration, D), D \== @nil
    ->  Placed = D
    ;   Placed = P
    ),
    get(Placed, area, Area).


                 /*******************************
                 *          PANE TERM           *
                 *******************************/

/* A window can be written down as a Prolog term and built back from it.
   These check what goes into the term, that a window built from a term
   gives the same term again, and that a term naming something that
   cannot be made restores everything else all the same.
*/

:- begin_tests(pane_frame_term).

%!  described(-Frame, -Application) is det.
%
%   A frame of two tabs: the first holds a tp_pane beside a tp_pane over a
%   tp_bare, the second a tp_pane that has something to say about itself.

described(F, App) :-
    frame(F, App, A),
    send(A, setting, alpha),
    send(F, split, new(B, tp_pane), A, right),
    send(B, name, two),
    send(F, split, new(C, tp_bare), A, below),
    send(C, name, three),
    send(F, append_pane, new(D, tp_pane), second, @off),
    send(D, name, four),
    send(D, setting, delta).

test(a_pane_that_says_nothing_is_its_class_name, Content == tp_bare) :-
    frame(F, _App, _P),
    send(F, append_pane, new(Bare, tp_bare), bare, @off),
    send(Bare, name, bare),
    get(F, pane_term, pane_frame(_, [_, tab(_, Content)])).

test(a_pane_that_says_something_carries_its_options,
     Options == [setting(alpha)]) :-
    frame(F, _App, P),
    send(P, setting, alpha),
    get(F, pane_term, pane_frame(_, [tab(_, tp_pane(Options))])).

test(a_tab_with_one_pane_has_no_split, Content == tp_pane) :-
    frame(F, _App, _P),
    get(F, pane_term, pane_frame(_, [tab(_, Content)])).

test(a_split_tab_is_a_tree) :-
    described(F, _App),
    get(F, pane_term, pane_frame(_, [tab(_, Content)|_])),
    assertion(Content = horizontal([_-vertical([_-tp_pane([setting(alpha)]),
                                                _-current(tp_bare)]),
                                    _-tp_pane])).

test(the_tab_in_view_is_marked) :-
    described(F, _App),
    get(F, pane_term, pane_frame(_, [tab(First, _), tab(Second, _)])),
    assertion(memberchk(current(true), First)),
    assertion(\+ memberchk(current(true), Second)).

test(a_renamed_tab_says_so) :-
    frame(F, _App, P),
    get(P, container, tab_frame, Tab),
    send(Tab, rename, 'By hand'),
    get(F, pane_term, pane_frame(_, [tab(Options, _)])),
    assertion(memberchk(renamed(true), Options)),
    assertion(memberchk(label('By hand'), Options)).

test(a_window_of_its_own_label_format_says_so) :-
    frame(F, _App, _P),
    get(F, pane_term, pane_frame(Plain, _)),
    assertion(\+ memberchk(label_format(_), Plain)),
    send(F, label_format, 'Mine -- %s'),
    get(F, pane_term, pane_frame(Own, _)),
    assertion(memberchk(label_format('Mine -- %s'), Own)).

%       A window that was never opened has no geometry worth writing:
%       <-geometry answers 0x0+0+0 for one, and reading that back would
%       ask for a window of no size at all.

test(a_window_that_was_never_opened_writes_no_geometry) :-
    frame(F, _App, _P),
    get(F, pane_term, pane_frame(Options, _)),
    assertion(\+ memberchk(geometry(_), Options)).

test(describing_a_window_built_from_a_term_gives_the_same_term) :-
    described(F, App),
    get(F, pane_term, Term),
    open_pane_frame(Term, F2, [application(App), open(false)]),
    get(F2, pane_term, Again),
    assertion(Term == Again).

test(a_term_written_by_hand_is_enough,
     Shape == vertical([tp_pane,tp_pane])) :-
    new(App, tp_app(test)),
    open_pane_frame(pane_frame([], [tab([], vertical([tp_pane, tp_pane]))]),
                    F, [application(App), open(false)]),
    get(F, pane_term, pane_frame(_, [tab(_, Content)])),
    pane_term_shape(Content, Shape).

test(a_renamed_tab_keeps_its_name_when_it_is_built_back) :-
    frame(F, App, P),
    get(P, container, tab_frame, Tab),
    send(Tab, rename, 'By hand'),
    get(F, pane_term, Term),
    open_pane_frame(Term, F2, [application(App), open(false)]),
    get(F2, pane_term, pane_frame(_, [tab(Options, _)])),
    assertion(memberchk(label('By hand'), Options)),
    assertion(memberchk(renamed(true), Options)).

test(the_marked_tab_is_the_one_in_view) :-
    described(F, App),
    get(F, pane_term, pane_frame(FrameOptions, [First, Second])),
    open_pane_frame(pane_frame(FrameOptions, [Second, First]), F2,
                    [application(App), open(false)]),
    get(F2, pane_term, pane_frame(_, [tab(_, _), tab(Options, _)])),
    assertion(memberchk(current(true), Options)).

%       A class that insists on arguments is made for something live --
%       the debugger for a break level -- and cannot be built from a term.
%       What is around it is built all the same.

test(a_pane_that_cannot_be_made_is_left_out, Shape == tp_pane) :-
    new(App, tp_app(test)),
    pane_term_messages(
        open_pane_frame(pane_frame([], [tab([], vertical([tp_needs,
                                                          tp_pane]))]),
                        F, [application(App), open(false)]),
        Messages),
    get(F, pane_term, pane_frame(_, [tab(_, Content)])),
    pane_term_shape(Content, Shape),
    assertion(memberchk(pane_frame(needs_arguments(tp_needs)), Messages)).

test(a_kind_that_is_no_class_is_left_out) :-
    new(App, tp_app(test)),
    pane_term_messages(
        open_pane_frame(pane_frame([], [tab([], vertical([no_such_pane,
                                                          tp_pane]))]),
                        F, [application(App), open(false)]),
        Messages),
    get(F, pane_term, pane_frame(_, [tab(_, tp_pane)])),
    assertion(memberchk(pane_frame(no_class(no_such_pane)), Messages)).

test(a_term_with_nothing_in_it_opens_no_window, fail) :-
    new(App, tp_app(test)),
    pane_term_messages(
        open_pane_frame(pane_frame([], [tab([], no_such_pane)]),
                        _F, [application(App), open(false)]),
        _Messages).

%       A term sent to a window replaces what it held: the window ends up
%       holding what the term says and nothing else, and it is still the
%       window it was.

test(a_term_sent_to_a_window_replaces_what_it_held) :-
    described(F, _App),
    send(F, pane_term, pane_frame([], [tab([], tp_pane)])),
    get(F, pane_term, pane_frame(_, Tabs)),
    assertion(Tabs = [tab(_, tp_pane)]),
    get(F, panes, Panes),
    assertion(get(Panes, size, 1)).

test(a_pane_that_refuses_to_close_stops_the_replacement, fail) :-
    frame(F, _App, P),
    send(P, closable, @off),
    send(F, pane_term, pane_frame([], [tab([], tp_pane)])).

:- end_tests(pane_frame_term).

%!  pane_term_shape(+Content, -Shape) is det.
%
%   The content of a tab with the shares dropped, so that a test can
%   compare the shape alone.

pane_term_shape(current(Content), Shape) :-
    !,
    pane_term_shape(Content, Shape).
pane_term_shape(Content, Shape) :-
    compound(Content),
    Content =.. [Orientation, Shares],
    pane_term_orientation(Orientation),
    !,
    findall(S, ( member(Share, Shares),
                 pane_term_share(Share, Sub),
                 pane_term_shape(Sub, S)
               ), Subs),
    Shape =.. [Orientation, Subs].
pane_term_shape(Content, Content).

pane_term_orientation(horizontal).
pane_term_orientation(vertical).

pane_term_share(_-Content, Content) :- !.
pane_term_share(Content, Content).

%!  pane_term_messages(:Goal, -Messages) is semidet.
%
%   Run Goal with the messages it prints collected rather than printed.

:- meta_predicate pane_term_messages(0, -).

pane_term_messages(Goal, Messages) :-
    nb_setval(pane_term_messages, []),
    setup_call_cleanup(
        asserta((user:message_hook(Term, _, _) :-
                     pane_term_message(Term)), Ref),
        Goal,
        ( erase(Ref),
          nb_getval(pane_term_messages, Collected),
          reverse(Collected, Messages)
        )).

pane_term_message(Term) :-
    nb_getval(pane_term_messages, Old),
    nb_setval(pane_term_messages, [Term|Old]).


                 /*******************************
                 *         SPLIT BESIDE         *
                 *******************************/

/* A tool that belongs down an edge is put beside a group of panes at a
   share of their room, rather than beside whichever pane is current at
   half of it.
*/

:- begin_tests(pane_frame_split_beside).

%!  column(-Frame, -Panes) is det.
%
%   A frame whose tab holds one pane above another.

column(F, [A,B]) :-
    frame(F, _App, A),
    send(A, name, one),
    send(F, split, new(B, tp_pane), A, below),
    send(B, name, two).

pane_shape(Tree, Name) :-
    object(Tree),
    !,
    get(Tree, name, Name).
pane_shape(Tree, Shape) :-
    Tree =.. [Orientation, Shares],
    findall(S, ( member(Share, Shares),
                 pane_term_share(Share, Content),
                 pane_shape(Content, S)
               ), Subs),
    Shape =.. [Orientation, Subs].

test(a_pane_can_be_put_beside_them_all,
     Shape == horizontal([nav,vertical([one,two])])) :-
    column(F, [A,B]),
    new(Nav, tp_pane),
    send(Nav, name, nav),
    send(F, split_beside, Nav, chain(A,B), left),
    get(A, container, tab_frame, Tab),
    get(Tab, window_tree, Tree),
    pane_shape(Tree, Shape).

test(and_takes_the_share_it_was_given) :-
    column(F, [A,B]),
    new(Nav, tp_pane),
    send(Nav, name, nav),
    send(F, split_beside, Nav, chain(A,B), left, 0.2),
    get(A, container, tab_frame, Tab),
    get(Tab, window_tree, Tree),
    Tree = horizontal([Share-_|_]),
    assertion(abs(Share-0.2) < 0.02).

test(the_new_pane_gets_the_keyboard) :-
    column(F, [A,B]),
    new(Nav, tp_pane),
    send(F, split_beside, Nav, chain(A,B), left, 0.2),
    assertion(get(F, keyboard_focus, Nav)).

:- end_tests(pane_frame_split_beside).


                 /*******************************
                 *       ARRANGED BY HAND       *
                 *******************************/

/* A window only teaches the IDE anything once the user has arranged it by
   hand.  What the IDE does of its own accord must not count, or it would
   learn its own guesses back.
*/

:- begin_tests(pane_frame_arranged,
               [ setup(forget_arrangements),
                 cleanup(forget_arrangements)
               ]).

test(a_window_starts_saying_nothing, Arranged == @off) :-
    frame(F, _App, _P),
    get(F, arranged, Arranged).

%       And it holds no arrangement and no clock until it does.  A slot of
%       type `prolog' takes a Prolog term, so `none' rather than @nil says
%       "nothing yet": @nil is not one, and declaring it as the default
%       costs a warning for every window ever made.

test(and_holds_no_arrangement_and_no_clock, Slots == [none, none]) :-
    frame(F, _App, _P),
    get(F, slot, arrangement, Arrangement),
    get(F, slot, arranged_since, Since),
    Slots = [Arrangement, Since].

test(and_a_pane_the_ide_puts_there_says_nothing_either, Arranged == @off) :-
    frame(F, _App, _P),
    send(F, append_pane, new(_, tp_pane), @default, @on),
    get(F, arranged, Arranged).

test(nor_does_one_it_puts_beside_what_is_there, Arranged == @off) :-
    frame(F, _App, A),
    send(F, split, new(_, tp_pane), A, below),
    get(F, arranged, Arranged).

test(a_pane_split_by_hand_counts, Arranged == @on) :-
    frame(F, _App, P),
    send(P, split, vertically),
    get(F, arranged, Arranged).

test(a_pane_closed_by_hand_counts, Arranged == @on) :-
    frame(F, _App, A),
    send(F, split, new(B, tp_pane), A, below),
    send(B, close_pane),
    get(F, arranged, Arranged).

test(a_pane_moved_into_a_tab_of_its_own_counts, Arranged == @on) :-
    frame(F, _App, A),
    send(F, split, new(B, tp_pane), A, below),
    send(B, move_to_tab),
    get(F, arranged, Arranged).

test(and_a_tab_tells_the_window_it_is_in, Arranged == @on) :-
    frame(F, _App, P),
    get(P, container, tab_frame, Tab),
    send(Tab, arranged),
    get(F, arranged, Arranged).

%       What is learned is the time an arrangement is lived in.  The clock
%       is wound back rather than waited on.

test(an_arrangement_lived_in_reaches_the_store) :-
    frame(F, _App, A),
    send(F, split, new(_B, tp_pane), A, below),
    send(F, arranged),
    get_time(Now),
    Then is Now-7200,
    send(F, slot, arranged_since, Then),
    send(F, record_arrangement),
    assertion(pane_layouts:stored(_, _, Earned, _)),
    pane_layouts:stored(_, _, Earned, _),
    assertion(Earned > 7000),
    forget_arrangements.

test(and_one_that_lasted_seconds_does_not, fail) :-
    frame(F, _App, A),
    send(F, split, new(_B, tp_pane), A, below),
    send(F, arranged),
    send(F, record_arrangement),
    pane_layouts:stored(_, _, _, _).

:- end_tests(pane_frame_arranged).


                 /*******************************
                 *        FOCUS AND TABS        *
                 *******************************/

/* Switching tabs has to move the keyboard with it.  The pane in view must
   be the one the frame sends keys to, and it must be the only one that
   believes it has them: ->input_focus is edge triggered, so a pane left
   holding @on is never armed again and the window system is never told to
   send it text.  That is the shape of the bug where a tab looks focused
   and typing does nothing until you leave the application and come back.
*/

:- begin_tests(pane_frame_tab_focus).

%!  two_tabs(-Frame, -First, -Second) is det.
%
%   An open frame of two tabs, holding the window-system focus as it would
%   when the user is working in it.

two_tabs(F, A, B) :-
    frame(F, _App, A),
    send(A, name, first),
    send(F, append_pane, new(B, tp_pane), second, @on),
    send(B, name, second),
    send(F, open),
    send(F, input_focus, @on).

%!  focused(+Frame, -Panes) is det.
%
%   The panes of Frame that believe they have the keyboard.

focused(F, Names) :-
    get(F, panes, Chain),
    findall(Name, ( member_chain(P, Chain),
                    get(P, input_focus, @on),
                    get(P, name, Name)
                  ), Names).

%!  keys_go_to(+Frame, -Name) is semidet.
%
%   The pane the frame sends what is typed to.

keys_go_to(F, Name) :-
    get(F, hypered, input_window, W),
    get(W, name, Name).

test(the_pane_in_view_is_the_one_that_gets_the_keys, Goes == second) :-
    two_tabs(F, _A, _B),
    keys_go_to(F, Goes).

test(and_it_is_still_so_after_switching_tabs, Goes == first) :-
    two_tabs(F, A, _B),
    send(F, current_pane, A),
    keys_go_to(F, Goes).

test(and_after_switching_back, Goes == second) :-
    two_tabs(F, A, B),
    send(F, current_pane, A),
    send(F, current_pane, B),
    keys_go_to(F, Goes).

%       The one that matters: a pane left holding the focus it no longer
%       has is never armed again, so it looks focused and takes nothing.

test(only_the_pane_in_view_believes_it_has_the_keys, Focused == [first]) :-
    two_tabs(F, A, _B),
    send(F, current_pane, A),
    focused(F, Focused).

test(and_the_one_left_behind_lets_go, Focused == [second]) :-
    two_tabs(F, A, B),
    send(F, current_pane, A),
    send(F, current_pane, B),
    focused(F, Focused).

:- end_tests(pane_frame_tab_focus).


                 /*******************************
                 *          STATUS BAR          *
                 *******************************/

%   A pane remembers what it said last.  It is said again when the pane
%   comes back into view, also in another window it was moved to.  A
%   window drops the bar it grew when no pane left uses it.

%!  status_text(+Frame, -Text) is det.
%
%   Text on the reporter of Frame, or `no_bar` if Frame has no bar.

status_text(F, Text) :-
    (   get(F, status_dialog, SD)
    ->  get(SD, member, reporter, L),
        get(L, selection, S),
        (   S == @nil
        ->  Text = ''
        ;   get(S, value, Text)
        )
    ;   Text = no_bar
    ).

%!  two_pane_frame(-Frame, -P1, -P2) is det.
%
%   An open frame with two panes in tabs of their own, P1 in view.

two_pane_frame(F, P1, P2) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @off),
    send(F, open),
    send(F, current_pane, P1),
    send(F, pane_changed).

show(F, P) :-
    send(F, current_pane, P),
    send(F, pane_changed).

:- begin_tests(pane_frame_status).

test(a_report_is_shown, Text == 'Summary 42') :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, inform, 'Summary %d', 42),
    status_text(F, Text).
test(another_pane_does_not_show_it, Text == '') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, inform, 'Summary %d', 42),
    show(F, P2),
    status_text(F, Text).
test(it_is_shown_again_when_the_pane_comes_back, Text == 'Summary 42') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, inform, 'Summary %d', 42),
    show(F, P2),
    show(F, P1),
    status_text(F, Text).
test(an_empty_inform_forgets_it, Text == '') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, report, inform, ''),
    show(F, P2),
    show(F, P1),
    status_text(F, Text).

%       Moving a pane by its grip reports an instruction on it and clears
%       it when done (see `tab_frame` move mode).  That must not take the
%       message the pane remembers away.

test(a_status_message_leaves_it, Text == 'Summary 42') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, report, status, 'Click the window to put this one beside'),
    send(P1, report, status, ''),
    show(F, P2),
    show(F, P1),
    status_text(F, Text).

%       A warning stands until the user does something, e.g., answers a
%       prompt for the next command.  The outcome of that command may
%       then take its place.

test(a_prompt_ends_a_warning, Text == 'Found 2 matches') :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, warning, 'Trailing backslash'),
    get(F, status_dialog, SD),
    send(SD, prompter, new(Item, text_item(pattern))),
    send(SD, prompter, @nil),
    send(Item, free),
    send(P1, report, status, 'Found %d matches', 2),
    status_text(F, Text).

%       A command cannot hide the warning it gave with the status
%       message that follows.  A warning holds for `report_hold` seconds
%       only though: a command started with the mouse does not end it as
%       a key does, and its status messages used to be lost for good.

test(a_status_message_does_not_hide_a_fresh_warning,
     Text == 'Trailing backslash') :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, warning, 'Trailing backslash'),
    send(P1, report, status, 'Found %d matches', 2),
    status_text(F, Text).
test(an_older_warning_gives_way, Text == 'Found 2 matches') :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, warning, 'Trailing backslash'),
    age_report(F),
    send(P1, report, status, 'Found %d matches', 2),
    status_text(F, Text).
test(an_older_error_gives_way, Text == 'Found 2 matches') :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, error, 'No such file'),
    age_report(F),
    send(P1, report, status, 'Found %d matches', 2),
    status_text(F, Text).

%       Switching panes says a warning again.  That does not alert, and
%       the warning holds from when it was given, not from when it was
%       said again.

test(a_restored_warning_does_not_alert,
     [Alerts, Text] == [0, 'Trailing backslash']) :-
    two_pane_frame(F, P1, P2),
    send(P1, report, warning, 'Trailing backslash'),
    show(F, P2),
    get(F, status_dialog, SD),
    get(SD, member, reporter, Label),
    new(Count, number(0)),
    send(Label, send_method,
         send_method(alert, new(vector), message(Count, plus, 1))),
    show(F, P1),
    get(Count, value, Alerts),
    status_text(F, Text).
test(a_restored_warning_holds_from_when_it_was_given,
     Text == 'Found 2 matches') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, warning, 'Trailing backslash'),
    get(P1, attribute, last_report, Report),
    get(Report, time, T0),
    get(F, status_dialog, SD),
    get(SD, report_hold, Hold),
    T is T0 - Hold - 1,
    send(Report, slot, time, T),
    show(F, P2),
    show(F, P1),
    send(P1, report, status, 'Found %d matches', 2),
    status_text(F, Text).

%   age_report(+Frame)
%
%   Pretend the report on the bar of Frame was shown longer ago than
%   `report_hold`.

age_report(F) :-
    get(F, status_dialog, SD),
    get(SD, report_time, T0),
    get(SD, report_hold, Hold),
    T is T0 - Hold - 1,
    send(SD, report_time, T).

%       A pane that starts something new forgets what it said about the
%       previous one, e.g., a hit list that runs another search.

test(a_forgotten_report_does_not_come_back, Text == '') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, warning, 'Trailing backslash'),
    show(F, P2),
    send(P1, forget_report),
    show(F, P1),
    status_text(F, Text).
test(forgetting_takes_it_off_the_bar, Texts == ['', 'Found 2 matches']) :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, warning, 'Trailing backslash'),
    send(P1, forget_report),
    status_text(F, T0),
    send(P1, report, status, 'Found %d matches', 2),
    status_text(F, T1),
    Texts = [T0, T1].
test(progress_is_not_remembered, Text == 'Summary 42') :-
    two_pane_frame(F, P1, P2),
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, report, progress, 'Working ...'),
    show(F, P2),
    show(F, P1),
    status_text(F, Text).
test(it_follows_the_pane_to_another_window, Text == 'Summary 42') :-
    two_pane_frame(_F, P1, _P2),
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, detach),
    get(P1, frame, New),
    status_text(New, Text).
test(the_window_left_drops_its_bar, Text == no_bar) :-
    two_pane_frame(F, P1, _P2),
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, detach),
    status_text(F, Text).
test(but_not_if_a_pane_left_uses_it, Text == 'Other') :-
    two_pane_frame(F, P1, P2),
    send(P2, report, inform, 'Other'),  % not in view: said when shown
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, detach),
    status_text(F, Text).
test(nor_a_bar_the_window_was_made_with, true(Text \== no_bar)) :-
    frame(F, _App, P1, @on),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @off),
    send(F, open),
    send(P2, detach),
    send(F, pane_changed),
    status_text(F, Text),
    P1 \== P2.

%       A window that is not open yet drops its bar too, and the bar must
%       go from its layout.  It used to stay there, freed, and laying out
%       the window raised errors.

test(an_unopened_window_drops_its_bar_from_its_layout,
     [Text, Freed] == [no_bar, []]) :-
    frame(F, _App, P1),
    pane(second, alpha, P2),
    send(F, append_pane, P2, @default, @off),
    send(F, current_pane, P1),
    send(P1, report, inform, 'Summary %d', 42),
    send(P1, detach),
    status_text(F, Text),
    get(F, tabs, TW),
    get(TW?tile, root, Root),
    tile_objects(Root, Objects),
    exclude(object, Objects, Freed).

tile_objects(T, Objects) :-
    get(T, members, Members),
    Members \== @nil,
    !,
    chain_list(Members, List),
    maplist(tile_objects, List, Nested),
    append(Nested, Objects).
tile_objects(T, [Object]) :-
    get(T, object, Object).

:- end_tests(pane_frame_status).


                 /*******************************
                 *            CLICK             *
                 *******************************/

%   A click in a window that does not want the keyboard, such as a graph,
%   does not move the keyboard focus.  It still makes the pane holding it
%   the one the user works in (see `pane_frame ->window_clicked`).

:- pce_begin_class(tp_view, view, "Pane that wants the keyboard").
:- use_class_template(pane).
:- pce_end_class(tp_view).

click(W) :-
    get(W, area, area(_, _, Wd, H)),
    X is Wd//2, Y is H//2,
    ignore(send(W, post_event, event(ms_left_down, W, X, Y))),
    ignore(send(W, post_event, event(ms_left_up, W, X, Y))).

%!  view_and_pane(-Frame, -View, -Pane) is det.
%
%   An open frame with a view that has the keyboard focus and below it a
%   pane that does not want the keyboard.

view_and_pane(F, V, P) :-
    new(V, tp_view),
    new(F, pane_frame(@default, @default, V)),
    pane(other, alpha, P),
    send(F, split, P, V, below),
    send(F, open),
    send(F, input_focus, @on),
    send(F, keyboard_focus, V).

:- begin_tests(pane_frame_click).

test(the_view_has_the_focus, Current == V) :-
    view_and_pane(F, V, _P),
    get(F, current_pane, Current).
test(a_click_in_a_pane_without_keyboard_makes_it_current, Current == P) :-
    view_and_pane(F, _V, P),
    click(P),
    get(F, current_pane, Current).
test(a_click_in_the_current_pane_keeps_the_focus, Focus == V) :-
    view_and_pane(F, V, _P),
    send(F, window_clicked, V),
    get(F, keyboard_focus, Focus).
test(a_click_on_the_menu_bar_keeps_the_focus, Focus == V) :-
    view_and_pane(F, V, _P),
    get(F, menu_dialog, MD),
    send(F, window_clicked, MD),
    get(F, keyboard_focus, Focus).

:- end_tests(pane_frame_click).

