/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2027, SWI-Prolog Solutions b.v.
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


:- module(prolog_soft_ellipsis,
          [ soft_ellipsis_text/5        % :Print, +Expanded, -Text, -Ellipses,
                                        % +Options
          ]).
:- autoload(library(apply), [maplist/2, maplist/4]).
:- autoload(library(lists), [append/3]).
:- autoload(library(option), [option/3]).
:- autoload(library(pairs), [pairs_keys_values/3]).

/** <module> Print terms using ellipses that can be expanded

To show a large term, we replace what is deeper than some limit by an ellipsis.
The user can expand an ellipsis.  As this normally changes the layout of the
text around it, we cannot simply insert the hidden text.  Instead, each
ellipsis is identified by a _path_ and we print the term again, passing the
paths of the ellipses that are expanded.

Instead of using the option max_depth(Depth) of write_term/2, we replace the
hidden subterms before printing.  This way any predicate that prints a term and
processes the option portray_goal(:Goal) can do the layout.  We print a hidden
subterm as a single character from a private plane of Unicode that identifies
it, such that we can find it in the output.
*/

:- meta_predicate
    soft_ellipsis_text(2, +, -, -, +).

%!  soft_ellipsis_text(:Print, +Expanded, -Text:string, -Ellipses, +Options)
%
%   Call call(Print, Abbreviate, WriteOptions), which must write a term to the
%   current output.   It must replace the term by calling call(Abbreviate,
%   Index, Term0, Term) and write Term using the options WriteOptions.  Index
%   is an integer that is unique for each term.  See the option abbreviate(Goal)
%   of print_term/2.
%
%   Ellipses is a list Offset-Path, where Offset  is the offset of an ellipsis
%   in Text.  Expanded is a list of such paths.  Options:
%
%     - max_depth(+Depth)
%       Hide terms that are nested deeper.  A sequence of the same infix
%       operator counts as one level.
%     - max_length(+Count)
%       Maximum number of elements of a list, arguments of a compound or
%       operands of a sequence of the same infix operator.
%     - max_text(+Length)
%       Hide the middle of strings and atoms that are longer.
%     - max_size(+Count)
%       Maximum number of compound terms that are printed.   This avoids
%       printing huge terms that satisfy the above limits.
%     - portray(+Boolean)
%       If `true` (default), use portray/1.
%     - quoted(+Boolean)
%       If `true` (default), quote atoms and strings.
%
%   Each expanded ellipsis is subject to the same limits.

soft_ellipsis_text(Print, Expanded, Text, Ellipses, Options) :-
    limits(Options, Expanded, Limits),
    #{max_size:Size, portray:Portray, quoted:Quoted} :< Limits,
    State = state(0, [], Size),
    with_output_to(
        string(Text0),
        call(Print,
             prolog_soft_ellipsis:abbreviate(State, Limits),
             [ portray(true),
               portray_goal(prolog_soft_ellipsis:portray_hidden(Portray,
                                                                Quoted)),
               quoted(Quoted)
             ])),
    State = state(Count, Paths, _),
    place_ellipses(Count, Paths, Text0, Text, Ellipses).

limits(Options, Expanded, Limits) :-
    option(max_depth(MaxDepth), Options, 10),
    option(max_length(MaxLength), Options, 50),
    option(max_text(MaxText), Options, 1000),
    option(max_size(MaxSize), Options, 5000),
    option(portray(Portray), Options, true),
    option(quoted(Quoted), Options, true),
    Limits = #{ max_depth:MaxDepth, max_length:MaxLength, max_text:MaxText,
                max_size:MaxSize, portray:Portray, quoted:Quoted,
                expanded:Expanded }.

                /*******************************
                *           ABBREVIATE         *
                *******************************/

%   abbreviate(+State, +Limits, +Index, +Term0, -Term)
%
%   Replace subterms of Term0 by '$hidden'(Id) or '$hidden'(Id,Start,End),
%   where the latter represents a long atom or string.  State is a term
%   state(Count, Paths, Size), where Count is the last Id we used, Paths is a
%   list Id-Path and Size is the number of compounds we may still print.  This
%   is updated destructively.

:- public abbreviate/5.

abbreviate(State, Limits, Index, Term0, Term) :-
    abbreviate(Term0, [Index], Limits.max_depth, State, Limits, Term).

abbreviate(Term0, Path, Depth, State, Limits, Term), compound(Term0) =>
    (   shown_as_is(Term0, Limits)
    ->  Term = Term0
    ;   Depth > 0,
        arg(3, State, Size),
        Size > 0
    ->  subterms(Term0, Path, Depth, State, Limits, Term)
    ;   memberchk(Path, Limits.expanded)
    ->  extend_size(State, Limits),
        subterms(Term0, Path, Limits.max_depth, State, Limits, Term)
    ;   hidden(Path, State, Id),
        Term = '$hidden'(Id)
    ).
abbreviate(Text, Path, _, State, Limits, Term), is_text(Text) =>
    Max = Limits.max_text,
    (   atom_length(Text, Len),
        Len > Max,
        \+ memberchk([text|Path], Limits.expanded)
    ->  hidden([text|Path], State, Id),
        End is Max//4,
        Start is Max-End,
        sub_text(Text, 0, Start, _, Prefix),
        sub_text(Text, _, End, 0, Postfix),
        Term = '$hidden'(Id, Prefix, Postfix)
    ;   Term = Text
    ).
abbreviate(Term0, _, _, _, _, Term) =>
    Term = Term0.

is_text(Text) :-
    (   string(Text)
    ->  true
    ;   atom(Text)
    ).

sub_text(Text, B, L, A, Sub) :-
    (   string(Text)
    ->  sub_string(Text, B, L, A, Sub)
    ;   sub_atom(Text, B, L, A, Sub)
    ).

%   Hooks for portray/1 must see the real term.

shown_as_is('$VAR'(_), _) :-
    !.
shown_as_is(Term, Limits) :-
    Limits.portray == true,
    \+ \+ catch(with_output_to(string(_), user:portray(Term)), error(_,_), fail).

hidden(Path, State, Id) :-
    State = state(Id0, Paths, _),
    Id is Id0+1,
    nb_setarg(1, State, Id),
    nb_setarg(2, State, [Id-Path|Paths]).

count_compound(State) :-
    arg(3, State, Size0),
    Size is Size0-1,
    nb_setarg(3, State, Size).

extend_size(State, Limits) :-
    arg(3, State, Size),
    (   Size < Limits.max_size
    ->  nb_setarg(3, State, Limits.max_size)
    ;   true
    ).

subterms(Term0, Path, Depth, State, Limits, Term), Term0 = [_|_] =>
    count_compound(State),
    Depth1 is Depth-1,
    elements(Term0, 1, Limits.max_length, Path, Depth1, State, Limits, Term).
subterms(Term0, Path, Depth, State, Limits, Term), is_dict(Term0) =>
    count_compound(State),
    Depth1 is Depth-1,
    dict_pairs(Term0, Tag, Pairs0),
    pairs_keys_values(Pairs0, Keys, Values0),
    maplist(dict_value(Path, Depth1, State, Limits), Keys, Values0, Values),
    pairs_keys_values(Pairs, Keys, Values),
    dict_pairs(Term, Tag, Pairs).
subterms(Term0, Path, Depth, State, Limits, Term),
    sequence_operator(Term0, Op, Nested) =>
    sequence(Term0, Op, Nested, 1, Path, Depth, State, Limits, Term).
subterms(Term0, Path, Depth, State, Limits, Term) =>
    count_compound(State),
    Depth1 is Depth-1,
    compound_name_arguments(Term0, Name, Args0),
    elements(Args0, 1, Limits.max_length, Path, Depth1, State, Limits, Args1),
    close_arguments(Args1, Args),
    compound_name_arguments(Term, Name, Args).

dict_value(Path, Depth, State, Limits, Key, Value0, Value) :-
    abbreviate(Value0, [Key|Path], Depth, State, Limits, Value).

%   elements(+List0, +I, +Max, +Path, +Depth, +State, +Limits, -List)
%
%   If there are more than Max elements, the tail of List is '$hidden'(Id).

elements(List0, I, Max, Path, Depth, State, Limits, List), List0 = [H0|T0] =>
    (   I =< Max
    ->  List = [H|T],
        abbreviate(H0, [I|Path], Depth, State, Limits, H),
        I1 is I+1,
        elements(T0, I1, Max, Path, Depth, State, Limits, T)
    ;   T0 == []                        % do not hide one element
    ->  List = [H],
        abbreviate(H0, [I|Path], Depth, State, Limits, H)
    ;   memberchk([tail(I)|Path], Limits.expanded)
    ->  extend_size(State, Limits),
        Max1 is Max+Limits.max_length,
        elements(List0, I, Max1, Path, Depth, State, Limits, List)
    ;   hidden([tail(I)|Path], State, Id),
        List = '$hidden'(Id)
    ).
elements([], _, _, _, _, _, _, List) =>
    List = [].
elements(Tail0, _, _, Path, Depth, State, Limits, Tail) =>
    abbreviate(Tail0, [tail|Path], Depth, State, Limits, Tail).

close_arguments([H|T0], [H|T]) :-
    !,
    close_arguments(T0, T).
close_arguments([], []) :-
    !.
close_arguments(Hidden, [Hidden]).

%   sequence_operator(+Term, -Name, -Nested) is semidet.
%
%   Term is a sequence, e.g., (a,b,c) or a+b+c.   Nested is the argument that
%   holds the remainder of the sequence.

sequence_operator(Term, Name, Nested) :-
    compound_name_arity(Term, Name, 2),
    current_op(_, Type, user:Name),
    sequence_type(Type, Nested),
    arg(Nested, Term, Arg),
    same_operator(Arg, Name),
    !.

sequence_type(xfy, 2).
sequence_type(yfx, 1).

same_operator(Term, Name) :-
    compound(Term),
    compound_name_arity(Term, Name, 2).

sequence(Term0, Op, Nested, I, Path, Depth, State, Limits, Term) :-
    count_compound(State),
    Depth1 is Depth-1,
    Other is 3-Nested,
    arg(Nested, Term0, Seq0),
    arg(Other, Term0, Arg0),
    functor(Term, Op, 2),
    arg(Nested, Term, Seq),
    arg(Other, Term, Arg),
    abbreviate(Arg0, [Other|Path], Depth1, State, Limits, Arg),
    NPath = [Nested|Path],
    I1 is I+1,
    (   \+ same_operator(Seq0, Op)
    ->  abbreviate(Seq0, NPath, Depth1, State, Limits, Seq)
    ;   I1 =< Limits.max_length
    ->  sequence(Seq0, Op, Nested, I1, NPath, Depth, State, Limits, Seq)
    ;   memberchk(NPath, Limits.expanded)
    ->  extend_size(State, Limits),
        sequence(Seq0, Op, Nested, 1, NPath, Depth, State, Limits, Seq)
    ;   hidden(NPath, State, Id),
        Seq = '$hidden'(Id)
    ).

                /*******************************
                *             PRINT            *
                *******************************/

%   portray_hidden(+Portray, +Quoted, +Term, +Options) is semidet.
%
%   Goal for the option portray_goal(:Goal) of write_term/2.

:- public portray_hidden/4.

portray_hidden(_, _, '$hidden'(Id), _) =>
    hidden_code(Id, Code),
    put_code(Code).
portray_hidden(_, Quoted, '$hidden'(Id, Prefix, Postfix), _) =>
    hidden_code(Id, Code),
    quoted_part(Quoted, Prefix, start, Start),
    quoted_part(Quoted, Postfix, end, End),
    format('~s~c~s', [Start, Code, End]).
portray_hidden(true, _, Term, _) =>
    user:portray(Term).
portray_hidden(_, _, _, _) =>
    fail.

hidden_code(Id, Code) :-
    Code is 0xF0000+Id.

%   Text with the quote at one end.  Adding a space makes sure an atom needs
%   quotes.

quoted_part(true, Text, Side, Codes) =>
    (   Side == start
    ->  atomics_to_string([Text, ' '], Text1)
    ;   atomics_to_string([' ', Text], Text1)
    ),
    (   string(Text)
    ->  Text2 = Text1
    ;   atom_string(Text2, Text1)
    ),
    format(codes(Codes0), '~q', [Text2]),
    length(Codes0, Len0),
    Len is Len0-2,
    length(Codes1, Len),
    (   Side == start                   % delete ` '`
    ->  append(Codes1, [_,_], Codes0),
        Codes = Codes1
    ;   Codes0 = [_,_|Codes]
    ).
quoted_part(_, Text, _, Codes) =>
    string_codes(Text, Codes).

%   place_ellipses(+Count, +Paths, +Text0, -Text, -Ellipses)
%
%   Replace the characters that identify hidden terms by ellipses.

place_ellipses(0, _, Text0, Text, Ellipses) =>
    Text = Text0,
    Ellipses = [].
place_ellipses(Count, Paths, Text0, Text, Ellipses) =>
    string_codes(Text0, Codes0),
    functor(Map, paths, Count),
    maplist(map_path(Map), Paths),
    place_ellipses(Codes0, 0, Map, Count, Codes, Ellipses),
    string_codes(Text, Codes).

map_path(Map, Id-Path) :-
    arg(Id, Map, Path).

place_ellipses([], _, _, _, [], []).
place_ellipses([H0|T0], Offset, Map, Count, [H|T], Ellipses) :-
    (   H0 > 0xF0000,
        Id is H0-0xF0000,
        Id =< Count
    ->  arg(Id, Map, Path),
        H = 0'\u2026,
        Ellipses = [Offset-Path|Ellipses1]
    ;   H = H0,
        Ellipses1 = Ellipses
    ),
    Offset1 is Offset+1,
    place_ellipses(T0, Offset1, Map, Count, T, Ellipses1).
