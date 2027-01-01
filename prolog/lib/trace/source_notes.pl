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

:- module(prolog_source_notes,
          [ clause_notes/3,             % +Clause, +Bindings, -Notes
            goal_notes/3,               % +Clause, +Children, -Notes
            note_markup/2,              % +What, -Markup
            binding_markup/3,           % +Name, +ValueText, -Markup
            long_value_text/2           % +Value, -Text
          ]).
:- autoload(library(apply), [foldl/4]).
:- autoload(library(pprint), [print_term/2]).
:- autoload(term_markup, [data_markup/2, span_markup/3, escape_markup/2]).
:- autoload(library(lists),
            [append/3, member/2, same_length/2, sum_list/2]).
:- autoload(library(pairs), [group_pairs_by_key/2]).
:- autoload(library(prolog_clause), [read_term_at_line/6]).
:- autoload(library(prolog_diagnose), [dd_call_site/3, dd_property/2]).
:- autoload(library(terms), [term_size/2]).
:- autoload(trace, [subgoal_position/6]).

/** <module> Notes to show in the source of a recorded goal

Create notes that tell the values of variables and results of goals.  These
are shown behind the lines of the source using class annotation_fragment.
Notes are terms note(Start, Length, What), where Start and Length are the
location in the file.  What is one of

  - value(Clause, Name, Text, Places)
    Variable Name of Clause has the value Text.  Places are the start
    locations of the other occurrences of the variable.
  - unbound(Places)
    The variable is unbound.  Places as above.  This is only shown if the
    user hovers the variable.
  - result(Text)
    Result of a goal.

The notes are created in the thread that is being debugged.  note_markup/2 and
binding_markup/3 are used by the thread that runs xpce.
*/

%!  clause_notes(+Clause, +Bindings, -Notes) is det.
%
%   Notes for the values of variables, placed at the first time the variable
%   appears in the clause.  Bindings is a list Name=Value.  There are no
%   notes for variables whose name starts with `_`.

clause_notes(Clause, Bindings0, Notes) :-
    copy_term(Bindings0, Bindings, _),
    name_unbound(Bindings, Named, Unbound),
    numbervars(Named, 0, _, [singletons(true)]),
    (   Bindings \== [],
        clause_variables(Clause, Variables)
    ->  findall(note(Start, Length, value(Clause,Name,Text,Places)),
                ( member(Name=Value, Named),
                  occurrences(Name, Variables, Start, Places, Length),
                  value_text(Value, Text)
                ), Notes, Notes1),
        findall(note(Start, Length, unbound(Places)),
                ( member(Name, Unbound),
                  occurrences(Name, Variables, Start, Places, Length)
                ), Notes1)
    ;   Notes = []
    ).

occurrences(Name, Variables, Start, Places, Length) :-
    findall(P, member(var(Name,P), Variables), [Start|Places]),
    atom_length(Name, Length).

%   name_unbound(+Bindings, -Named, -Unbound)
%
%   Give unbound variables their name and return these names in Unbound.

name_unbound([], Named, Unbound) =>
    Named = [],
    Unbound = [].
name_unbound([Name=Value|T], Named, Unbound), var(Value) =>
    Value = '$VAR'(Name),
    Unbound = [Name|Unbound1],
    name_unbound(T, Named, Unbound1).
name_unbound([Name=_|T], Named, Unbound), sub_atom(Name, 0, _, _, '_') =>
    name_unbound(T, Named, Unbound).
name_unbound([Name=Value|T], Named, Unbound) =>
    Named = [Name=Value|Named1],
    name_unbound(T, Named1, Unbound).

%   Text for a single line.  This is cut at the right margin, so there is no
%   need for a long text.

value_text(Value, Text) :-
    too_large(Value, Text),
    !.
value_text(Value, Text) :-
    member(Depth, [8,5,3]),
    term_string(Value, Text0,
                [ quoted(true), portray(true), numbervars(true),
                  max_depth(Depth), spacing(next_argument)
                ]),
    single_line(Text0, Text),
    string_length(Text, Len),
    (   Len =< 200
    ->  true
    ;   Depth == 3
    ),
    !.

single_line(Text0, Text) :-
    split_string(Text0, "\n\r", " \t", Lines),
    atomic_list_concat(Lines, ' ', Atom),
    atom_string(Atom, Text).

too_large(Value, Text) :-
    term_size(Value, Size),
    Size > 10 000,
    format(string(Text), '<term of ~D cells>', [Size]).

%!  long_value_text(+Value, -Text) is det.
%
%   Text for a tooltip.  This uses several lines if needed.

long_value_text(Value, Text) :-
    too_large(Value, Text),
    !.
long_value_text(Value0, Text) :-
    copy_term(Value0, Value, _),
    numbervars(Value, 0, _, [singletons(true)]),
    with_output_to(
        string(Text0),
        print_term(Value,
                   [ output(current_output), right_margin(80),
                     write_options([ quoted(true), portray(true),
                                     numbervars(true), max_depth(25),
                                     spacing(next_argument)
                                   ])
                   ])),
    split_string(Text0, "\n", "", Lines),
    length(Lines, Count),
    (   Count > 40
    ->  length(First, 40),
        append(First, _, Lines),
        append(First, ["..."], Shown),
        atomics_to_string(Shown, "\n", Text)
    ;   Text = Text0
    ).

atomics_to_string(List, Sep, String) :-
    atomic_list_concat(List, Sep, Atom),
    atom_string(Atom, String).

%!  goal_notes(+Clause, +Children, -Notes) is det.
%
%   Notes for the goals called by Clause.  Children are the calls, i.e., nodes
%   of kind `call`.

goal_notes(Clause, Children, Notes) :-
    findall(range(Start,End)-Child,
            ( member(Child, Children),
              dd_call_site(Child, Clause, PC),
              goal_range(Clause, PC, Start, End)
            ), Pairs0),
    keysort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Groups),
    findall(note(Start, Length, result(Text)),
            ( member(range(Start,End)-Calls, Groups),
              Length is End-Start,
              calls_text(Calls, Text)
            ), Notes).

goal_range(Clause, PC, Start, End) :-
    catch(subgoal_position(-, Clause, PC, _File, Start, End),
          error(_,_), fail),
    integer(Start),
    integer(End).

calls_text(Calls, Text) :-
    findall(Count,
            ( member(Call, Calls),
              dd_property(Call, answer_count(Count))
            ), Counts),
    sum_list(Counts, Answers),
    length(Calls, Count),
    (   member(Call, Calls),
        dd_property(Call, status(raised))
    ->  Result = "exception"
    ;   Answers == 0
    ->  Result = "failed"
    ;   Answers == 1
    ->  Result = "1 answer"
    ;   format(string(Result), '~D answers', [Answers])
    ),
    (   Count == 1
    ->  Text = Result
    ;   format(string(Text), '~D calls, ~s', [Count, Result])
    ).

%!  clause_variables(+Clause, -Variables) is semidet.
%
%   Variables is a list var(Name, Start), ordered by Start.

clause_variables(Clause, Variables) :-
    clause_property(Clause, file(File)),
    clause_property(Clause, line_count(Line)),
    (   module_property(Module, file(File))
    ->  true
    ;   Module = user
    ),
    catch(read_term_at_line(File, Line, Module, Term, Pos, Names),
          error(syntax_error(_),_), fail),
    term_variables_at(Pos, Term, Vars, []),
    findall(Start-var(Name,Start),
            ( member(Start-Var, Vars),
              member(Name=Var1, Names),
              Var1 == Var
            ), Pairs0),
    keysort(Pairs0, Pairs),
    findall(V, member(_-V, Pairs), Variables).

%   List Start-Var for the variables in a term from its layout.  See the
%   option subterm_positions(Pos) of read_term/2.

term_variables_at(Pos, _, Vars, Tail), var(Pos) =>
    Vars = Tail.
term_variables_at(From-_, Term, Vars, Tail), var(Term) =>
    Vars = [From-Term|Tail].
term_variables_at(parentheses_term_position(_,_,Pos), Term, Vars, Tail) =>
    term_variables_at(Pos, Term, Vars, Tail).
term_variables_at(brace_term_position(_,_,Pos), {Term}, Vars, Tail) =>
    term_variables_at(Pos, Term, Vars, Tail).
term_variables_at(list_position(_,_,Elements,TailPos), List, Vars, Tail) =>
    list_variables_at(Elements, List, TailPos, Vars, Tail).
term_variables_at(term_position(_,_,_,_,ArgPos), Term, Vars, Tail),
    compound(Term),
    compound_name_arguments(Term, _, Args),
    same_length(Args, ArgPos) =>
    args_variables_at(ArgPos, Args, Vars, Tail).
term_variables_at(dict_position(_,_,_,_,Pairs), Dict, Vars, Tail),
    is_dict(Dict) =>
    foldl(pair_variables_at(Dict), Pairs, Vars, Tail).
term_variables_at(_, _, Vars, Tail) =>
    Vars = Tail.

pair_variables_at(Dict, key_value_position(_,_,_,_,Key,_,Pos), Vars, Tail) :-
    get_dict(Key, Dict, Value),
    term_variables_at(Pos, Value, Vars, Tail).

list_variables_at([Pos|PosT], [H|T], TailPos, Vars, Tail) =>
    term_variables_at(Pos, H, Vars, Vars1),
    list_variables_at(PosT, T, TailPos, Vars1, Tail).
list_variables_at([], List, TailPos, Vars, Tail), TailPos \== none =>
    term_variables_at(TailPos, List, Vars, Tail).
list_variables_at(_, _, _, Vars, Tail) =>
    Vars = Tail.

args_variables_at([], [], Vars, Tail) =>
    Vars = Tail.
args_variables_at([Pos|PosT], [Arg|ArgT], Vars, Tail) =>
    term_variables_at(Pos, Arg, Vars, Vars1),
    args_variables_at(PosT, ArgT, Vars1, Tail).

%!  note_markup(+What, -Markup) is det.
%
%   Markup shows a note behind a line.

note_markup(value(_Clause,Name,Text,_), Markup) =>
    binding_markup(Name, Text, Markup0),
    span_markup([italic], Markup0, Markup).
note_markup(result(Text), Markup) =>
    escape_markup(Text, Markup0),
    span_markup([italic], Markup0, Markup).

%!  binding_markup(+Name, +Text, -Markup) is det.
%
%   Markup shows that variable Name has the value Text.

binding_markup(Name, Text, Markup) :-
    atom_string(Name, NameText),
    data_markup(NameText, NameMarkup),
    data_markup(Text, TextMarkup),
    atomics_to_string([NameMarkup, TextMarkup], " = ", Markup).
