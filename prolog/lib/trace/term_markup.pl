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

:- module(prolog_term_markup,
          [ syntax_colours/0,
            goal_ranges/3,              % +Goal, -Start, -Ranges
            data_markup/2,              % +Text, -Markup
            data_ranges/2,              % +Text, -Ranges
            ranges_markup/4,            % +Text, +Start, +Ranges, -Markup
            span_markup/3,              % +Attributes, +Markup0, -Markup
            escape_markup/2             % +Text, -Markup
          ]).
:- autoload(library(apply), [foldl/4]).
:- autoload(library(lists), [member/2]).
:- autoload(library(pce_theme),
            [ ensure_theme_colours/0, syntax_colour_name/3 ]).
:- autoload(library(prolog_colour),
            [ prolog_colourise_query/3, prolog_colourise_data/3,
              syntax_colour/2
            ]).

/** <module> Syntax highlighting for goals and terms as Pango markup

Translate the text of a goal or term to Pango markup using the colours of
Prolog mode.  The colours are those of the theme.  As xpce finds these when it
draws the text, there is no need to do anything if the theme changes.
*/

%!  syntax_colours is det.
%
%   Create the syntax colours.  This is too slow to do for each goal.  Once
%   these exist, apply_theme/1 maintains them.

:- dynamic have_syntax_colours/0.

syntax_colours :-
    have_syntax_colours,
    !.
syntax_colours :-
    syntax_colour(var, _),              % autoload library(prolog_colour)
    !,
    ensure_theme_colours,
    assertz(have_syntax_colours).

%!  goal_ranges(+Goal:string, -Start, -Ranges) is det.
%
%   Ranges is a list range(Start,End,Attributes).  Attributes is a list holding
%   `bold`, foreground(Colour) and background(Colour).  Start is the start of
%   the goal without its module.

goal_ranges(Goal, Start, Ranges) :-
    found_classes(prolog_colourise_query, Goal, Found),
    (   memberchk(found(_,_,syntax_error(_,_)), Found)
    ->  plain_ranges(Goal, Start, Ranges)
    ;   (   Found = [found(0,End,module(_))|_]
        ->  Start is End+1
        ;   Start = 0
        ),
        class_ranges(Found, Start, Ranges)
    ).

%!  data_markup(+Text:string, -Markup:string) is det.
%
%   Markup shows Text, which is a term that is not a goal.  If we cannot read
%   Text, e.g., due to operators or portray/1, it is shown without colours.

data_markup(Text, Markup) :-
    data_ranges(Text, Ranges),
    ranges_markup(Text, 0, Ranges, Markup).

%!  data_ranges(+Text:string, -Ranges) is det.
%
%   Ranges is a list range(Start,End,Attributes) as goal_ranges/3 for a term
%   that is not a goal.  If we cannot read Text, Ranges is empty.

data_ranges(Text, Ranges) :-
    syntax_colours,
    found_classes(prolog_colourise_data, Text, Found),
    (   memberchk(found(_,_,syntax_error(_,_)), Found)
    ->  Ranges = []
    ;   class_ranges(Found, 0, Ranges)
    ).

:- meta_predicate
    found_classes(3, +, -).

found_classes(Colourise, Text, Found) :-
    State = ranges([]),
    call(Colourise, Text, module(user), add_range(State, Text)),
    arg(1, State, Found0),
    sort(1, @<, Found0, Found).

class_ranges(Found, Start, Ranges) :-
    findall(range(B,E,Attributes),
            ( member(found(B,E,Class), Found),
              B >= Start,
              class_attributes(Class, Attributes)
            ), Ranges).

add_range(State, Text, Class0, Start, Length) :-
    (   leaf_class(Class0)
    ->  End is Start+Length,
        text_class(Class0, Text, Start, Class),
        arg(1, State, Found),
        duplicate_term(Class, Copy),
        nb_setarg(1, State, [found(Start,End,Copy)|Found])
    ;   true
    ).

%   As in PceEmacs, quoted atoms have their own class.

text_class(atom, Text, Start, Class), sub_string(Text, Start, 1, _, "'") =>
    Class = quoted_atom.
text_class(Class0, _, _, Class) =>
    Class = Class0.

%   Classes that do not contain others.

leaf_class(goal(_,_)).
leaf_class(module(_)).
leaf_class(syntax_error(_,_)).
leaf_class(var).
leaf_class(singleton).
leaf_class(atom).
leaf_class(quoted_atom).
leaf_class(functor).
leaf_class(function).
leaf_class(empty_list).
leaf_class(string).
leaf_class(codes).
leaf_class(chars).
leaf_class(int).
leaf_class(float).
leaf_class(rational(_)).
leaf_class(dict_tag).
leaf_class(dict_key).

%   Whether a predicate is undefined, etc. depends on the module.  As we do not
%   know this, only use the colour for built-in predicates.  Fails for classes
%   that have no style.

class_attributes(goal(built_in,_), Attributes) =>
    syntax_colour_name(goal(built_in,_), colour, Name),
    Attributes = [bold,foreground(Name)].
class_attributes(goal(_,_), Attributes) =>
    Attributes = [bold].
class_attributes(singleton, Attributes) =>
    class_attributes(var, Attributes).
class_attributes(Class, Attributes) =>
    syntax_colour(Class, Style),
    findall(A, ( member(S, Style), style_attribute(S, Class, A) ), Attributes),
    Attributes \== [].

style_attribute(bold(true), _, bold).
style_attribute(colour(_), Class, foreground(Name)) :-
    syntax_colour_name(Class, colour, Name).
style_attribute(background(_), Class, background(Name)) :-
    syntax_colour_name(Class, background, Name).

%   We cannot read the goal, e.g., due to operators or portray/1.

plain_ranges(Goal, 0, [range(0,End,[bold])]) :-
    (   sub_string(Goal, End, _, _, "(")
    ->  true
    ;   string_length(Goal, End)
    ).

%!  ranges_markup(+Text, +Start, +Ranges, -Markup) is det.
%
%   Split Text at the start and end of all ranges.

ranges_markup(Goal, Start, Ranges, Markup) :-
    string_length(Goal, End),
    findall(P, ( member(P, [Start,End])
               ; member(range(B,E,_), Ranges), ( P = B ; P = E )
               ), Points0),
    sort(Points0, Points),
    parts(Points, Goal, Ranges, Parts),
    atomics_to_string(Parts, Markup).

parts([B,E|T], Goal, Ranges, [Part|Parts]) :-
    !,
    Len is E-B,
    sub_string(Goal, B, Len, _, Text),
    escape_markup(Text, Escaped),
    findall(A, ( member(range(B1,E1,As), Ranges),
                 B1 =< B, E1 >= E,
                 member(A, As)
               ), Attributes),
    span_markup(Attributes, Escaped, Part),
    parts([E|T], Goal, Ranges, Parts).
parts(_, _, _, []).

%!  span_markup(+Attributes, +Markup0, -Markup) is det.
%
%   Add Attributes to Markup0.  Attributes is a list as for goal_ranges/3 that
%   may also hold `italic`.

span_markup([], Text, Markup) =>
    Markup = Text.
span_markup(Attributes, Text, Markup) =>
    findall(S, ( member(A, Attributes), span_attribute(A, S) ), Parts0),
    sort(Parts0, Parts),
    atomics_to_string(Parts, AttText),
    format(string(Markup), '<span~w>~w</span>', [AttText, Text]).

span_attribute(bold, ' weight="bold"').
span_attribute(italic, ' style="italic"').
span_attribute(foreground(Name), S) :-
    format(atom(S), ' foreground="~w"', [Name]).
span_attribute(background(Name), S) :-
    format(atom(S), ' background="~w"', [Name]).

%!  escape_markup(+Text, -Markup) is det.
%
%   Escape the characters that have a meaning in markup.

escape_markup(Text, Escaped) :-
    foldl(replace, ["&"-"&amp;","<"-"&lt;",">"-"&gt;"], Text, Escaped).

replace(From-To, Text0, Text) :-
    split_string(Text0, From, "", Parts),
    atomic_list_concat(Parts, To, Atom),
    atom_string(Atom, Text).
