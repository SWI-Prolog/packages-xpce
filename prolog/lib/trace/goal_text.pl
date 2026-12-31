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

:- module(goal_text, []).
:- use_module(library(pce)).
:- use_module(library(help_message)).
:- autoload(library(apply), [foldl/4]).
:- autoload(library(lists), [member/2, nth0/3]).
:- autoload(library(pairs), [pairs_keys_values/3]).
:- autoload(library(pce_theme),
            [ ensure_theme_colours/0, syntax_colour_name/3 ]).
:- autoload(library(prolog_colour),
            [ prolog_colourise_query/3, syntax_colour/2 ]).

/** <module> Show a goal with syntax highlighting

Class `goal_text` shows a goal on a single line, using the colours of Prolog
mode.  The name of the predicate is bold.  If the goal is module qualified the
module is not shown.  Instead, the full goal is in the tooltip.

The colours are the colours of the theme.  As class markup_text finds these if
it draws the text, there is no need to do anything if the theme changes.
*/

:- pce_begin_class(goal_text, markup_text,
                   "Goal with syntax highlighting").

variable(goal,     string,      get, "Text of the goal, including the module").
variable(prefix,   string*,     get, "Text to show before the goal").
variable(remark,   string*,     get, "Text to show after the goal").
variable(warning,  bool := @off, get, "Show <-remark as a warning").
variable(match,    char_array*, get, "Highlight this text").
variable(inverted, bool := @off, get, "I am the selected node of the tree").

initialise(GT, Goal:goal=string, Prefix:prefix=[string]*,
           Remark:remark=[string]*, Warning:warning=[bool]) :->
    default(Prefix, @nil, ThePrefix),
    default(Remark, @nil, TheRemark),
    send_super(GT, initialise, ''),
    send(GT, slot, goal, Goal),
    send(GT, slot, prefix, ThePrefix),
    send(GT, slot, remark, TheRemark),
    default(Warning, @off, TheWarning),
    send(GT, slot, warning, TheWarning),
    send(GT, update).

match(GT, Text:char_array*) :->
    "Highlight Text, ignoring white space and, without upper case, case"::
    send(GT, slot, match, Text),
    send(GT, update).

%       Class toc_image uses these to show the selected node.  We do not use
%       graphical <->selected as this draws a box.

selected(GT, Selected:bool) :->
    "Show as selected text"::
    (   get(GT, inverted, Selected)
    ->  true
    ;   send(GT, slot, inverted, Selected),
        send(GT, update)
    ).
selected(GT, Selected:bool) :<-
    "True if shown as selected text"::
    get(GT, inverted, Selected).

string(GT, String:string) :<-
    "The text as shown"::
    get(GT, text, String).

update(GT) :->
    "Compute the markup"::
    syntax_colours,
    get(GT?goal, value, Goal0),
    atom_string(Goal0, Goal),
    goal_ranges(Goal, Start, Ranges0),
    (   Start > 0
    ->  send(GT, help_message, tag, GT?goal)
    ;   true
    ),
    (   get(GT, match, Match),
        Match \== @nil
    ->  get(Match, value, MatchText),
        match_range(Goal, MatchText, Start, MB, ME),
        Ranges = [range(MB,ME,[background(ui_isearch_background)])|Ranges0]
    ;   Ranges = Ranges0
    ),
    (   get(GT, inverted, @on)          % use the colours of the selection
    ->  findall(range(B,E,[bold]), bold_range(Ranges, B, E), Ranges1),
        RemarkAttributes = []
    ;   Ranges1 = Ranges,
        get(GT, warning, Warning),
        remark_attributes(Warning, RemarkAttributes)
    ),
    goal_markup(Goal, Start, Ranges1, GoalMarkup),
    get(GT, prefix, Prefix),
    extra_markup(Prefix, '~w ', [], PrefixMarkup),
    get(GT, remark, Remark),
    extra_markup(Remark, '  (~w)', RemarkAttributes, RemarkMarkup),
    atomics_to_string([PrefixMarkup,GoalMarkup,RemarkMarkup], Markup0),
    (   get(GT, inverted, @on)
    ->  span([ foreground(ui_selection_foreground),
               background(ui_selection_background)
             ], Markup0, Markup)
    ;   Markup = Markup0
    ),
    send(GT, markup, Markup).

:- pce_end_class(goal_text).

extra_markup(@nil, _, _, Markup) =>
    Markup = "".
extra_markup(String, Format, Attributes, Markup) =>
    get(String, value, Text),
    format(string(Text1), Format, [Text]),
    escape(Text1, Escaped),
    span(Attributes, Escaped, Markup).

remark_attributes(@on, [foreground(ui_warning)]).
remark_attributes(@off, [foreground(Name)]) :-
    syntax_colour_name(comment(_), colour, Name).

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

bold_range(Ranges, B, E) :-
    member(range(B,E,Attributes), Ranges),
    memberchk(bold, Attributes).

%!  goal_ranges(+Goal:string, -Start, -Ranges) is det.
%
%   Ranges is a list range(Start,End,Attributes).  Attributes is a list holding
%   `bold`, foreground(Colour) and background(Colour).  Start is the start of
%   the goal without its module.

goal_ranges(Goal, Start, Ranges) :-
    State = ranges([]),
    prolog_colourise_query(Goal, module(user), add_range(State)),
    arg(1, State, Found0),
    sort(1, @<, Found0, Found),
    (   memberchk(found(_,_,syntax_error(_,_)), Found)
    ->  plain_ranges(Goal, Start, Ranges)
    ;   (   Found = [found(0,End,module(_))|_]
        ->  Start is End+1
        ;   Start = 0
        ),
        findall(range(B,E,Attributes),
                ( member(found(B,E,Class), Found),
                  B >= Start,
                  class_attributes(Class, Attributes)
                ), Ranges)
    ).

add_range(State, Class, Start, Length) :-
    (   leaf_class(Class)
    ->  End is Start+Length,
        arg(1, State, Found),
        duplicate_term(Class, Copy),
        nb_setarg(1, State, [found(Start,End,Copy)|Found])
    ;   true
    ).

%   Classes that do not contain others.

leaf_class(goal(_,_)).
leaf_class(module(_)).
leaf_class(syntax_error(_,_)).
leaf_class(var).
leaf_class(singleton).
leaf_class(quoted_atom).
leaf_class(string).
leaf_class(codes).
leaf_class(chars).
leaf_class(rational(_)).

%   Whether a predicate is undefined, etc. depends on the module.  As we do not
%   know this, only use the colour for built-in predicates.

class_attributes(goal(built_in,_), Attributes) =>
    syntax_colour_name(goal(built_in,_), colour, Name),
    Attributes = [bold,foreground(Name)].
class_attributes(goal(_,_), Attributes) =>
    Attributes = [bold].
class_attributes(rational(_), Attributes) =>
    syntax_colour_name(rational(_), colour, Name),
    Attributes = [foreground(Name)].
class_attributes(singleton, Attributes) =>
    class_attributes(var, Attributes).
class_attributes(Class, Attributes) =>
    syntax_colour(Class, Style),
    memberchk(colour(_), Style),
    syntax_colour_name(Class, colour, Name),
    Attributes = [foreground(Name)].

%   We cannot read the goal, e.g., due to operators or portray/1.

plain_ranges(Goal, 0, [range(0,End,[bold])]) :-
    (   sub_string(Goal, End, _, _, "(")
    ->  true
    ;   string_length(Goal, End)
    ).

%!  match_range(+Goal, +Text, +Start, -B, -E) is det.
%
%   Find Text in Goal the way dd_text_matches/2 does.   If the match is (also)
%   in the module, this is the entire goal.

match_range(Goal, Text, Start, B, E) :-
    string_lower(Text, Lower),
    (   atom_string(Text, Lower)
    ->  string_lower(Goal, Goal1)
    ;   Goal1 = Goal
    ),
    no_space(Text, TextCodes, _),
    no_space(Goal1, GoalCodes, Places),
    string_codes(Find, TextCodes),
    string_codes(In, GoalCodes),
    sub_string(In, B0, Len, _, Find),
    Len > 0,
    nth0(B0, Places, B),
    B >= Start,
    !,
    Last is B0+Len-1,
    nth0(Last, Places, E0),
    E is E0+1.
match_range(Goal, _, Start, Start, End) :-
    string_length(Goal, End).

no_space(Text, Codes, Places) :-
    string_codes(Text, All),
    findall(I-C, ( nth0(I, All, C), \+ memberchk(C, `\s\t\n`) ), Pairs),
    pairs_keys_values(Pairs, Places, Codes).

%!  goal_markup(+Goal, +Start, +Ranges, -Markup) is det.
%
%   Split Goal at the start and end of all ranges.

goal_markup(Goal, Start, Ranges, Markup) :-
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
    escape(Text, Escaped),
    findall(A, ( member(range(B1,E1,As), Ranges),
                 B1 =< B, E1 >= E,
                 member(A, As)
               ), Attributes),
    span(Attributes, Escaped, Part),
    parts([E|T], Goal, Ranges, Parts).
parts(_, _, _, []).

span([], Text, Markup) =>
    Markup = Text.
span(Attributes, Text, Markup) =>
    findall(S, ( member(A, Attributes), span_attribute(A, S) ), Parts0),
    sort(Parts0, Parts),
    atomics_to_string(Parts, AttText),
    format(string(Markup), '<span~w>~w</span>', [AttText, Text]).

span_attribute(bold, ' weight="bold"').
span_attribute(foreground(Name), S) :-
    format(atom(S), ' foreground="~w"', [Name]).
span_attribute(background(Name), S) :-
    format(atom(S), ' background="~w"', [Name]).

escape(Text, Escaped) :-
    foldl(replace, ["&"-"&amp;","<"-"&lt;",">"-"&gt;"], Text, Escaped).

replace(From-To, Text0, Text) :-
    split_string(Text0, From, "", Parts),
    atomic_list_concat(Parts, To, Atom),
    atom_string(Atom, Text).
