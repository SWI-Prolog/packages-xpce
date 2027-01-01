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
:- autoload(library(lists), [member/2, nth0/3]).
:- autoload(library(pairs), [pairs_keys_values/3]).
:- autoload(library(pce_theme), [syntax_colour_name/3]).
:- autoload(term_markup,
            [ syntax_colours/0, goal_ranges/3, ranges_markup/4, span_markup/3,
              escape_markup/2
            ]).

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
variable(match,    [char_array]*, get,
         "Highlight this text or, if @default, the entire goal").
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

match(GT, Text:[char_array]*) :->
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
    ->  (   Match == @default
        ->  MB = Start,
            string_length(Goal, ME)
        ;   get(Match, value, MatchText),
            match_range(Goal, MatchText, Start, MB, ME)
        ),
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
    ranges_markup(Goal, Start, Ranges1, GoalMarkup),
    get(GT, prefix, Prefix),
    extra_markup(Prefix, '~w ', [], PrefixMarkup),
    get(GT, remark, Remark),
    extra_markup(Remark, '  (~w)', RemarkAttributes, RemarkMarkup),
    atomics_to_string([PrefixMarkup,GoalMarkup,RemarkMarkup], Markup0),
    (   get(GT, inverted, @on)
    ->  span_markup([ foreground(ui_selection_foreground),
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
    escape_markup(Text1, Escaped),
    span_markup(Attributes, Escaped, Markup).

remark_attributes(@on, [foreground(ui_warning)]).
remark_attributes(@off, [foreground(Name)]) :-
    syntax_colour_name(comment(_), colour, Name).

bold_range(Ranges, B, E) :-
    member(range(B,E,Attributes), Ranges),
    memberchk(bold, Attributes).

%!  match_range(+Goal, +Text, +Start, -B, -E) is det.
%
%   Find Text in Goal the way dd_find/3 does.   If the match is (also)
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
