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

:- module(test_emacs_markdown_mode, [test_emacs_markdown_mode/0]).

/** <module> PceEmacs markdown mode

Run with:

    swipl -g test_emacs_markdown_mode -t halt packages/xpce/tests/test_emacs_markdown_mode.pl
*/

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(pce_emacs)).

test_emacs_markdown_mode :-
    run_tests([ emacs_markdown_mode ]).

:- meta_predicate with_editor(+, -, 0).

with_editor(Text, E, Goal) :-
    tmp_file_stream(File, Out, [extension(md), encoding(utf8)]),
    write(Out, Text),
    close(Out),
    call_cleanup(
        ( new(B, emacs_buffer(File)),
          send(B, open),
          get(B?editors, head, E),
          Goal
        ),
        ( send(B, modified, @off), delete_file(File) )).

:- begin_tests(emacs_markdown_mode,
               [ condition(current_prolog_flag(threads, true)),
                 setup(start_emacs)
               ]).

test(mode, Mode == markdown) :-
    with_editor("Hello\n", E, get(E?mode, name, Mode)).
test(insert_comment, [Text == "Hel<!--  -->lo\n", Caret == 8]) :-
    with_editor("Hello\n", E,
                ( send(E, caret, 3),
                  get(E, key_binding, '\\e;', Cmd),
                  send(E, Cmd),
                  get(E?text_buffer?contents, value, Text0),
                  atom_string(Text0, Text),
                  get(E, caret, Caret)
                )).

:- end_tests(emacs_markdown_mode).
