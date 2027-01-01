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

:- module(test_menu, [test_menu/0]).

/** <module> Test class menu

Run with:

    swipl -g test_menu -t halt packages/xpce/tests/test_menu.pl
*/

:- use_module(library(pce)).
:- use_module(library(plunit)).

test_menu :-
    run_tests([menu_kind, menu_solo, menu_keyboard, menu_accelerator,
               menu_mnemonic,
               menu_layout, menu_max_value_width, menu_markup,
               menu_bar, popup_position]).

%   toggle_menu(-Dialog, -Menu, -Log)
%
%   An open dialog with a toggle menu holding a, b, c and d, of which
%   a, b and c are selected.  Log collects the values the message of the
%   menu is called with.

toggle_menu(D, M, Log) :-
    new(D, dialog),
    new(Log, chain),
    send(D, append, new(M, menu(m, toggle, message(Log, append, @arg1)))),
    send_list(M, append, [a,b,c,d]),
    send(M, selection, chain(a,b,c)),
    send(D, open),
    (   nb_current(test_menu_time, _)
    ->  pause                           % no double-click across tests
    ;   nb_setval(test_menu_time, 100000)
    ).

selection(M, List) :-
    get(M, selection, Chain),
    chain_list(Chain, List).

%   click(+Dialog, +Menu, +Item, +Modifiers)
%
%   Click on Item.  The events have their own time, so that two clicks
%   are a double click unless pause/0 separates them.

click(D, M, Item, Modifiers) :-
    item_position(D, M, Item, X, Y),
    Down is 0x10 \/ Modifiers,
    post(D, ms_left_down, X, Y, Down),
    post(D, ms_left_up, X, Y, Modifiers).

alt_click(D, M, Item) :-
    click(D, M, Item, 0x4).             % BUTTON_meta

pause :-
    nb_getval(test_menu_time, T0),
    T is T0+3000,
    nb_setval(test_menu_time, T).

post(D, Id, X, Y, Buttons) :-
    nb_getval(test_menu_time, T0),
    T is T0+20,
    nb_setval(test_menu_time, T),
    new(Ev, event(Id, D, X, Y, Buttons, T)),
    send(@event, assign, Ev, global),
    ignore(send(D, post_event, Ev)),
    send(@event, assign, @nil, global).

item_position(D, M, Item, X, Y) :-
    get(M, area, area(MX, MY, MW, MH)),
    between(0, MH, DY),
    Y is MY+DY,
    between(0, MW, DX),
    X is MX+DX,
    new(Ev, event(loc_move, D, X, Y)),
    get(M, item_from_event, Ev, MI),
    get(MI, value, Item),
    !.

:- begin_tests(menu_kind).

test(toggle, [K-MS == toggle-(@on)]) :-
    new(M, menu(m, toggle)),
    get(M, kind, K),
    get(M, multiple_selection, MS).
test(marked_multiple_is_toggle, K == toggle) :-
    new(M, menu(m, marked)),
    send(M, multiple_selection, @on),
    get(M, kind, K).
test(kind_resets_multiple, [K-MS == marked-(@off)]) :-
    new(M, menu(m, toggle)),
    send(M, kind, marked),
    get(M, kind, K),
    get(M, multiple_selection, MS).
test(choice_multiple, [K-MS == choice-(@on)]) :-
    new(M, menu(m, choice)),
    send(M, multiple_selection, @on),
    get(M, kind, K),
    get(M, multiple_selection, MS).
test(default_kind, K == marked) :-
    new(M, menu(m)),
    get(M, kind, K).
test(feedback_to_cycle, K == cycle) :-
    new(M, menu(m, choice)),
    send(M, feedback, show_selection_only),
    get(M, kind, K).
test(feedback_keeps_multiple, K == toggle) :-
    new(M, menu(m, choice)),
    send(M, multiple_selection, @on),
    send(M, feedback, image),
    get(M, kind, K).
test(cycle_has_single_selection, fail) :-
    new(M, menu(m, cycle)),
    send(M, multiple_selection, @on).

:- end_tests(menu_kind).

:- begin_tests(menu_solo).

test(alt_click_selects_only_the_item, [Sel-Calls == [b]-1]) :-
    toggle_menu(D, M, Log),
    alt_click(D, M, b),
    selection(M, Sel),
    get(Log, size, Calls),
    send(D, destroy).
test(alt_click_again_restores, Sel == [a,b,c]) :-
    toggle_menu(D, M, _),
    alt_click(D, M, b),
    pause,
    alt_click(D, M, b),
    selection(M, Sel),
    send(D, destroy).
test(double_click_selects_only_the_item, Sel == [b]) :-
    toggle_menu(D, M, _),
    click(D, M, b, 0),
    click(D, M, b, 0),
    selection(M, Sel),
    send(D, destroy).
test(double_click_again_restores, Sel == [a,b,c]) :-
    toggle_menu(D, M, _),
    click(D, M, b, 0),
    click(D, M, b, 0),
    pause,
    click(D, M, b, 0),
    click(D, M, b, 0),
    selection(M, Sel),
    send(D, destroy).
test(single_click_toggles, Sel == [a,c]) :-
    toggle_menu(D, M, _),
    click(D, M, b, 0),
    selection(M, Sel),
    send(D, destroy).

:- end_tests(menu_solo).

%   focused_menu(+Kind, -Dialog, -Menu, -Log)
%
%   An open dialog with a menu of Kind holding a, b and c, of which b is
%   selected, that has the keyboard focus.

focused_menu(Kind, D, M, Log) :-
    new(D, dialog),
    new(Log, chain),
    send(D, append, new(M, menu(m, Kind, message(Log, append, @arg1)))),
    send_list(M, append, [a,b,c]),
    send(M, selection, b),
    send(D, open),
    send(D, keyboard_focus, M),
    send(D, input_focus, @on).

key(D, Key) :-
    post(D, Key, 0, 0, 0).

:- begin_tests(menu_keyboard).

test(wants_focus, true) :-
    new(M, menu(m, marked)),
    send(M, append, a),
    send(M, '_wants_keyboard_focus').
test(inactive_no_focus, fail) :-
    new(M, menu(m, marked)),
    send(M, append, a),
    send(M, active, @off),
    send(M, '_wants_keyboard_focus').
test(right_moves_selection, [Sel-Log == c-[c]]) :-
    focused_menu(marked, D, M, L),
    key(D, cursor_right),
    get(M, selection, Sel),
    chain_list(L, Log),
    send(D, destroy).
test(up_moves_selection, Sel == a) :-
    focused_menu(choice, D, M, _),
    key(D, cursor_up),
    get(M, selection, Sel),
    send(D, destroy).
test(right_at_end_keeps_selection, Sel == c) :-
    focused_menu(marked, D, M, _),
    key(D, cursor_right),
    key(D, cursor_right),
    get(M, selection, Sel),
    send(D, destroy).
test(skips_inactive, Sel == c) :-
    focused_menu(marked, D, M, _),
    send(M, selection, a),
    send(M, off, b),
    key(D, cursor_right),
    get(M, selection, Sel),
    send(D, destroy).
test(toggle_right_moves_focus, [Sel-FI == [b]-c]) :-
    focused_menu(toggle, D, M, _),
    key(D, cursor_right),
    selection(M, Sel),
    get(M, focus_item, MI),
    get(MI, value, FI),
    send(D, destroy).
test(toggle_space_toggles, [Sel-Log == [b,c]-[c]]) :-
    focused_menu(toggle, D, M, L),
    key(D, cursor_right),
    key(D, 32),
    selection(M, Sel),
    chain_list(L, Log),
    send(D, destroy).
test(cycle_down_up, [Sels-Log == [c,b]-[c,b]]) :-
    focused_menu(cycle, D, M, L),
    key(D, cursor_down),
    get(M, selection, S1),
    key(D, cursor_up),
    get(M, selection, S2),
    Sels = [S1,S2],
    chain_list(L, Log),
    send(D, destroy).
%   The list a click opens is operated by keys that are sent to the menu
test(cycle_click_focusses, Focus == mode) :-
    new(D, dialog),
    send(D, append, new(B, button(left))),
    send(D, append, new(M, menu(mode, cycle))),
    send_list(M, append, [a,b]),
    send(D, open),
    send(D, keyboard_focus, B),
    get(M, area, area(MX, MY, MW, MH)),
    X is MX+MW-5,
    Y is MY+MH//2,
    nb_setval(test_menu_time, 200000),
    post(D, ms_left_down, X, Y, 0x10),
    get(D?keyboard_focus, name, Focus),
    send(D, destroy).

:- end_tests(menu_keyboard).

:- begin_tests(menu_accelerator).

%   A menu in a dialog gets one accelerator, which moves the keyboard
%   focus to it.  Its items get none, so they cannot clash with the
%   other items of the dialog.

accelerator_dialog(D, M, B) :-
    new(D, dialog),
    send(D, append, new(B, button(left))),
    send(D, append, new(M, menu(align, marked))),
    send_list(M, append, [left, center, right]),
    send(D, open).

test(items_have_none, Accs == []) :-
    accelerator_dialog(D, M, _),
    get(M?members, find_all, message(@prolog, atom, @arg1?accelerator),
        Chain),
    chain_list(Chain, Accs),
    send(D, destroy).
test(menu_key_focusses, Focus == align) :-
    accelerator_dialog(D, M, B),
    send(D, keyboard_focus, B),
    get(M, accelerator, '\\ea'),
    post(D, 0'a, 0, 0, 0x4),            % Alt-A
    get(D?keyboard_focus, name, Focus),
    send(D, destroy).

:- end_tests(menu_accelerator).

:- begin_tests(menu_mnemonic).

%   The items of a popup have a <-mnemonic, the underlined letter.  Their
%   <-accelerator is the shortcut shown at the right.

%   mnemonics(+Items, -Pairs)
%
%   Pairs is a list Value-Mnemonic of a computed popup holding Items.

mnemonics(Items, Pairs) :-
    new(P, popup(test)),
    send_list(P, append, Items),
    send(P, compute),
    get_chain(P, members, MIs),
    findall(V-M, ( member(MI, MIs),
                   get(MI, value, V),
                   get(MI, mnemonic, M)
                 ), Pairs).

get_chain(Obj, Sel, List) :-
    get(Obj, Sel, Chain),
    chain_list(Chain, List).

test(popup_items_have_one, M == '\\ec') :-
    mnemonics([copy, paste], [copy-M|_]).
test(shortcut_kept, Acc-M == 'Ctrl-S'-'\\es') :-
    new(MI, menu_item(save, accelerator := 'Ctrl-S')),
    mnemonics([MI], [save-M]),
    get(MI, accelerator, Acc).
test(preferred, Pairs == [sort-'\\eo', save-'\\es']) :-
    mnemonics([sort, save], Pairs).
test(fixed, Pairs-Fixed == [rename-'\\ee', run-'\\er']-(@on)) :-
    new(Run, menu_item(run, mnemonic := 'R')),
    mnemonics([rename, Run], Pairs),
    get(Run, mnemonic_fixed, Fixed).
test(none, Pairs == [run-(@nil)]) :-
    mnemonics([menu_item(run, mnemonic := @nil)], Pairs).
test(key_selects, Sel == save) :-
    new(P, popup(file)),
    send_list(P, append, [open, save]),
    send(P, compute),
    send(P, key, '\\es'),
    get(P?selected_item, value, Sel).
test(dialog_menu_items_have_none, M == @nil) :-
    new(D, dialog),
    send(D, append, new(Menu, menu(align, marked))),
    send_list(Menu, append, [left, right]),
    send(D, open),
    get(Menu?members?head, mnemonic, M),
    send(D, destroy).

test(markup_label, M == '\\eg') :-            % not b from <b>
    mnemonics([menu_item(x, @default, markup('<b>go</b>'))], [x-M]).

:- end_tests(menu_mnemonic).

%   layout_dialog(-Dialog, -Marked, -Other, +Kind, +Layout)
%
%   A dialog with a marked menu with long labels above a menu Other
%   of Kind and Layout.

layout_dialog(D, M1, M2, Kind, Layout) :-
    new(D, dialog),
    send(D, append, new(M1, menu(a_long_label, marked))),
    send_list(M1, append, [a_very_long_value, another_long_value]),
    send(D, append, new(M2, menu(c, Kind))),
    send(M2, layout, Layout),
    send_list(M2, append, [x, y]),
    send(D, layout).

:- begin_tests(menu_layout).

test(choice_keeps_own_value_width, VW == 0) :-
    layout_dialog(D, _, M2, choice, horizontal),
    get(M2, slot, value_width, VW),
    send(D, destroy).
test(marked_aligns_value_width, VW == W1) :-
    layout_dialog(D, M1, M2, marked, horizontal),
    get(M1, value_width, W1),
    get(M2, slot, value_width, VW),
    send(D, destroy).
test(vertical_label_aligned, X1 == X2) :-
    layout_dialog(D, M1, M2, marked, vertical),
    get(M1, item_offset, point(X1, _)),
    get(M2, item_offset, point(X2, _)),
    send(D, destroy).
test(horizontal_label_aligned, X1 == X2) :-
    layout_dialog(D, M1, M2, marked, horizontal),
    get(M1, item_offset, point(X1, _)),
    get(M2, item_offset, point(X2, _)),
    send(D, destroy).

:- end_tests(menu_layout).

%   long_cycle(-Menu)
%
%   A cycle menu without label that selects a long value.

long_cycle(M) :-
    new(M, menu(m, cycle)),
    send(M, show_label, @off),
    send_list(M, append, [short, 'A rather long value that will not fit']),
    send(M, selection, 'A rather long value that will not fit').

:- begin_tests(menu_max_value_width).

test(capped, [W1 == 100, true(W0 > 100)]) :-
    long_cycle(M),
    get(M, value_width, W0),
    send(M, max_value_width, 100),
    get(M, value_width, W1).
test(fits_not_capped, W1 == W0) :-
    new(M, menu(m, cycle)),
    send_list(M, append, [a, b]),
    get(M, value_width, W0),
    send(M, max_value_width, 300),
    get(M, value_width, W1).
test(ellipsized_label, L == 'A rather long value that will not fit') :-
    long_cycle(M),
    send(M, max_value_width, 100),
    get(M, ellipsized_label, L).
test(not_ellipsized, fail) :-
    long_cycle(M),
    get(M, ellipsized_label, _).
test(short_selection_not_ellipsized, fail) :-
    long_cycle(M),
    send(M, max_value_width, 100),
    send(M, selection, short),
    get(M, ellipsized_label, _).

:- end_tests(menu_max_value_width).

%   cycle_width(+Label, -Width)
%
%   Width of the value of a cycle menu without label that shows Label.

cycle_width(Label, W) :-
    new(M, menu(m, cycle)),
    send(M, show_label, @off),
    send(M, append, menu_item(v, @default, Label)),
    get(M, value_width, W).

:- begin_tests(menu_markup).

test(markup_label_kept, Classes == [markup, name]) :-
    new(MI1, menu_item(a, @default, markup('<b>Bold</b>'))),
    new(MI2, menu_item(b, @default, 'A name')),
    get(MI1?label, class_name, C1),
    get(MI2?label, class_name, C2),
    Classes = [C1, C2].
test(markup_measured_without_tags, true((WM >= WP, WM < WN))) :-
    cycle_width(markup('<b>Wide</b>'), WM),
    cycle_width('Wide', WP),
    cycle_width('<b>Wide</b>', WN).
test(markup_ellipsized_label, Text == "Bold and italic text") :-
    new(M, menu(m, cycle)),
    send(M, show_label, @off),
    send(M, append,
         menu_item(v, @default, markup('<b>Bold</b> and <i>italic</i> text'))),
    send(M, max_value_width, 50),
    get(M, ellipsized_label, L),
    get(L, value, Value),
    atom_string(Value, Text).

:- end_tests(menu_markup).

:- begin_tests(menu_bar).

%   ->clear lets go of the popup that is showing: it usually goes away
%   with the bar's contents, and a freed popup left in <-current was
%   freed for real by the next popup shown, which then sent ->close to
%   it.  ->slot stands in for ->show_popup, as popups cannot open on the
%   dummy video driver.

test(clear_resets_current, C == @nil) :-
    new(MB, menu_bar),
    send(MB, append, new(P, popup(file))),
    send(MB, slot, current, P),
    send(MB, clear),
    get(MB, current, C),
    send(MB, free).

:- end_tests(menu_bar).


:- begin_tests(popup_position).

%   True if popups can be opened: not so with the dummy video driver.

popup_windows :-
    \+ getenv('SDL_VIDEODRIVER', dummy).

popup_frame_position(Popup, Gr, Pos, X-Y) :-
    send(Popup, open, Gr, Pos),
    get(Popup?frame, position, point(X, Y)),
    send(Popup, close).

%   A popup opened on a graphical in a zoomed figure opens at the
%   pointer, i.e., where the same popup opens on the window at the
%   position of the event in the window.

test(zoomed, [condition(popup_windows), OnBox == OnWindow]) :-
    new(P, picture('', size(600, 600))),
    new(Fig, figure),
    send(Fig, display, new(B, box(80, 80)), point(400, 400)),
    send(P, display, Fig, point(0, 0)),
    new(T, transform),
    send(T, scale, 0.5),
    send(Fig, transform, T),
    send(P, open),
    get(B, window_point, point(10, 10), point(WX, WY)),
    new(E, event(ms_right_down, P, WX, WY)),
    get(E, area_position, B, point(BX, BY)),
    new(Popup, popup),
    send_list(Popup, append, [menu_item(a), menu_item(b)]),
    popup_frame_position(Popup, B, point(BX, BY), OnBox),
    popup_frame_position(Popup, P, point(WX, WY), OnWindow),
    send(P, destroy).

:- end_tests(popup_position).
