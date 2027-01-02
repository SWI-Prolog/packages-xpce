:- encoding(utf8).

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


/** <module> Tests for class annotation_fragment

These show text behind a line of an editor that is not part of the text.  We
use a red block as annotation and draw the editor in an image to find the
lines that show it.

Run with:

    swipl -g test_annotation_fragment -t halt \
          packages/xpce/tests/test_annotation_fragment.pl
*/

:- module(test_annotation_fragment, [test_annotation_fragment/0]).

:- set_prolog_flag('SDL_VIDEODRIVER', dummy).

:- use_module(library(pce)).
:- use_module(library(plunit)).
:- use_module(library(lists)).

test_annotation_fragment :-
    run_tests([ annotation_fragment
              ]).

red_block("<span background='#ff0000'>      </span>").

%!  editor(+Text, -Editor) is det.

editor(Text, E) :-
    editor(Text, 40, E).

editor(Text, Width, E) :-
    new(E, editor(@default, Width, 10)),
    send(E, append, Text).

annotate(E, Start, Len, A) :-
    red_block(Markup),
    new(A, annotation_fragment(E, Start, Len, Markup)).

%!  red_lines(+Editor, -Lines) is det.
%
%   Lines is a list Line-Pixels, where Line is the screen line that shows a
%   red annotation, counting from 1, and Pixels is the width that is red.

red_lines(E, Lines) :-
    findall(Line-Count,
            ( red_columns(E, Line, Columns),
              Columns \== [],
              length(Columns, Count)
            ), Lines).

red_columns(E, Line, Columns) :-
    get(E, text_image, TI),
    send(E, compute),
    send(TI, compute),
    get(TI?area, width, W),
    get(TI?area, height, H),
    new(I, image(@nil, W, H)),
    send(I, draw_in, TI, point(0,0)),
    get(E?font, height, FH),
    Last is min(6, truncate(H/FH)-1),   % FH may be a float
    W1 is W-1,
    findall(Line-Columns,
            ( between(1, Last, Line),
              Y is 2+truncate((Line-1)*FH+FH/2),
              findall(X, ( between(0, W1, X),
                           get(I, pixel, X, Y, C),
                           get(C, rgba, 0xffff0000)
                         ), Columns)
            ), Pairs),
    free(I),
    member(Line-Columns, Pairs).

lines(E, Lines) :-
    red_lines(E, Pairs),
    findall(L, member(L-_, Pairs), Lines).

:- begin_tests(annotation_fragment, [setup(opacity(1.0, Old)), cleanup(opacity(Old, _))]).


test(line, [ Lines == [2] ]) :-
    editor("one\ntwo\nthree\n", E),
    annotate(E, 4, 3, _),
    lines(E, Lines).
test(line_end, [ Lines == [1] ]) :-     % does not include the next line
    editor("one\ntwo\n", E),
    annotate(E, 0, 4, _),
    lines(E, Lines).
test(no_newline, [ Lines == [2] ]) :-
    editor("one\ntwo", E),
    annotate(E, 4, 3, _),
    lines(E, Lines).
test(end_of_text, [ Lines == [2] ]) :-
    editor("one\n", E),
    annotate(E, 4, 0, _),
    lines(E, Lines).
test(multi_line, [ Lines == [2] ]) :-   % line of the end of the fragment
    editor("one\ntwo\nthree\n", E),
    annotate(E, 1, 5, _),
    lines(E, Lines).
test(not_in_text, [ Text == 'one\ntwo\n' ]) :-
    editor("one\ntwo\n", E),
    annotate(E, 0, 1, _),
    get(E?contents, value, Text).
test(two, [ true(Double =:= 2*Single) ]) :-
    editor("one two\n", E),
    annotate(E, 0, 1, _),
    red_lines(E, [1-Single]),
    annotate(E, 4, 1, _),
    red_lines(E, [1-Double]).
test(wrapped, [ Lines == [3] ]) :-      % behind the last screen line
    editor("one two three four five six seven eight nine ten\n", 20, E),
    annotate(E, 0, 1, _),
    lines(E, Lines).
test(cut, [ true(Cut < Full) ]) :-            % does not fit
    editor("one\n", 40, E1),
    annotate(E1, 0, 1, _),
    red_lines(E1, [1-Full]),
    editor("one two three four\n", 24, E2),
    annotate(E2, 0, 1, _),
    red_lines(E2, [1-Cut]).
test(no_space, [ Lines == [] ]) :-
    editor("one two three four five si\n", 26, E),
    annotate(E, 0, 1, _),
    lines(E, Lines).
test(remove, [ L1-L2 == [1]-[] ]) :-
    editor("one\ntwo\n", E),
    annotate(E, 0, 1, A),
    lines(E, L1),
    free(A),
    lines(E, L2).
test(remove_wrapped, [ L1-L2 == [3]-[] ]) :-
    editor("one two three four five six seven eight nine ten\n", 20, E),
    annotate(E, 0, 1, A),
    lines(E, L1),
    free(A),
    lines(E, L2).
test(change_markup, [ L1-L2 == [1]-[] ]) :-
    editor("one\ntwo\n", E),
    annotate(E, 0, 1, A),
    lines(E, L1),
    send(A, markup, "x"),
    lines(E, L2).
test(insert_line, [ L1-L2 == [2]-[3] ]) :-
    editor("one\ntwo\nthree\n", E),
    annotate(E, 4, 1, _),
    lines(E, L1),
    send(E, caret, 0),
    send(E, insert, "zero\n"),
    lines(E, L2).
test(type, [ L1-L2 == [1]-[1] ]) :-     % moves behind the longer line
    editor("one\ntwo\n", E),
    annotate(E, 0, 1, _),
    first_column(E, X1),
    lines(E, L1),
    send(E, caret, 3),
    send(E, insert, " and more"),
    lines(E, L2),
    first_column(E, X2),
    assertion(X2 > X1).
test(delete_text, [ L-Annotations == []-[] ]) :-
    editor("one\ntwo\n", E),
    annotate(E, 0, 3, A),
    get(E, text_buffer, TB),
    send(TB, delete, 0, 3),
    lines(E, L),
    assertion(\+ object(A)),
    chain_list(TB?annotations, Annotations).
test(two_editors, [ L1-L2 == [1]-[1] ]) :-
    editor("one\n", E1),
    new(E2, editor(E1?text_buffer, 30, 10)),
    annotate(E1, 0, 1, _),
    lines(E1, L1),
    lines(E2, L2).
test(clear, [ L1-L2 == [1]-[] ]) :-
    editor("one\n", E),
    annotate(E, 0, 1, _),
    lines(E, L1),
    send(E, clear),
    send(E, append, "two\n"),
    lines(E, L2).
test(colour, [ Lines == [1] ]) :-
    editor("one\n", E),
    new(A, annotation_fragment(E, 0, 1, "████")),
    assertion(lines(E, [])),
    send(A, colour, red),
    lines(E, Lines).
test(text, [ Text == 'X < 1' ]) :-
    editor("one\n", E),
    new(A, annotation_fragment(E, 0, 1, "<b>X</b> &lt; 1")),
    get(A?text, value, Text).
test(invalid, [ Markup-Count == ok-1 ]) :-
    editor("one\n", E),
    new(A, annotation_fragment(E, 0, 1, "ok")),
    \+ send(A, markup, "<b>x"),
    get(A?markup, value, Markup),
    \+ new(_, annotation_fragment(E, 0, 1, "<b>x")),
    get(E?text_buffer?annotations, size, Count).

first_column(E, X) :-
    red_columns(E, 1, [X|_]),
    !.

%   The text is translucent, the background is not.

test(opacity, [ L1-L2 == [1]-[], setup(true), cleanup(opacity(1.0, _)) ]) :-
    editor("one\n", E),
    annotate(E, 0, 1, _),
    lines(E, L1),
    opacity(0.5, _),
    lines(E, L2).
test(background, [ L1-L2-L3 == []-[1]-[] ]) :-
    editor("one\n", E),
    new(A, annotation_fragment(E, 0, 1, "abcd")),
    lines(E, L1),
    send(A, background, red),
    lines(E, L2),
    send(A, background, @nil),
    lines(E, L3).
%   Each of several wide annotations gets some space.

test(share, [ true(Shared < Full), true(Shared > Full/3) ]) :-
    editor("one two\n", 60, E),
    wide(E, 0, '#ff0000', _),
    red_lines(E, [1-Full]),
    wide(E, 4, '#00ff00', _),
    red_lines(E, [1-Shared]).
test(share_short, [ true(Full-Shared < Full/3) ]) :-
    editor("one two\n", 60, E),        % short one needs no equal share
    wide(E, 0, '#ff0000', _),
    red_lines(E, [1-Full]),
    new(_, annotation_fragment(E, 4, 1, "ab")),
    red_lines(E, [1-Shared]).

wide(E, Start, Colour, A) :-
    format(string(Markup),
           "<span background='~w'>~*c</span>", [Colour, 100, 0's]),
    new(A, annotation_fragment(E, Start, 1, Markup)).

test(event, [ Found == [none,a1,a2,none] ]) :-
    new(W, view),
    send(W, size, size(40, 5)),
    send(W, append, "one two\nthree\n"),
    new(A1, annotation_fragment(W, 0, 1, "abcd")),
    new(A2, annotation_fragment(W, 4, 1, "efgh")),
    send(W, create),
    send(W, compute),
    get(W, text_image, TI),
    send(TI, compute),
    get(TI, character_position, 0, point(X0, Y)),
    get(TI, character_position, 1, point(X1, _)),
    Ex is X1-X0,
    findall(Name,
            ( member(Column-Y1, [3-Y, 11-Y, 16-Y, 11-(Y+20)]),
              X is X0+Column*Ex,
              Y2 is Y1-2,
              annotation_at(TI, X, Y2, A1, A2, Name)
            ), Found),
    free(W).

annotation_at(TI, X, Y, A1, A2, Name) :-
    new(Ev, event(loc_move, TI, X, Y)),
    (   get(TI, annotation, Ev, A)
    ->  (   A == A1
        ->  Name = a1
        ;   A == A2
        ->  Name = a2
        )
    ;   Name = none
    ).

:- end_tests(annotation_fragment).

opacity(New, Old) :-
    get(class(text_image), class_variable, annotation_opacity, CV),
    get(CV, value, Old),
    send(CV, value, New).
