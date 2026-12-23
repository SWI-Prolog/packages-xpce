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

:- module(epilog_safe,
          [ code_issues/2               % +Code, -Issues
          ]).
:- use_module(library(sandbox), [safe_goal/2]).
:- use_module(library(modules), [in_temporary_module/3]).
:- use_module(library(lists), [append/3, member/2, reverse/2]).
:- use_module(library(apply), [maplist/3]).
:- use_module(library(error), [must_be/2]).
:- use_module(library(time), [call_with_time_limit/2]).
                                        % for the extra safe predicates
:- use_module(library(readutil), []).
:- use_module(library(csv), []).
:- use_module(library(json), []).
:- use_module(library(terms), [mapsubterms/3]).
:- use_module(library(dicts), []).
:- use_module(library(pure_input), []).
:- use_module(library(listing), []).

/** <module> Check code dropped on Epilog

Code that is dragged onto Epilog, e.g., from  a web page, need not be
what the page shows.  Before loading it, Epilog calls code_issues/2 to
find what may harm the user's computer.  The code is not run: we read
it, compile its clauses into a temporary module and use library(sandbox)
to check what each clause and directive may call.

This is not meant to reject all  code   that  does  more than pure
computation: Epilog shows the issues and lets the user decide.
*/

%!  code_issues(+Code:string, -Issues:list(string)) is det.
%
%   Issues is a list of descriptions of what makes Code unsafe to load
%   without the user's consent.  Issues is `[]` if the sandbox accepts
%   all directives and all predicates that Code defines.

code_issues(Code, Issues) :-
    must_be(string, Code),
    setup_call_cleanup(
        asserta(checking),
        catch(call_with_time_limit(
                  5,
                  in_temporary_module(M, true,
                                      module_issues(M, Code, Issues0))),
              Error,
              check_failed(Error, Issues0)),
        retractall(checking)),
    maplist(issue_string, Issues0, Issues1),
    sort(Issues1, Issues).

check_failed(time_limit_exceeded, [Msg]) :-
    !,
    Msg = "the code is too complex to check".
check_failed(error(resource_error(_), _), [Msg]) :-
    !,
    Msg = "the code is too complex to check".
check_failed(E, [Msg]) :-
    error_message_string(E, Msg).

issue_string(Fmt-Args, String) :-
    !,
    format(string(String), Fmt, Args).
issue_string(String, String).

%   Read and process the terms one by one, such that the operators of
%   libraries loaded by the code are known when reading the rest.

module_issues(M, Code, Issues) :-
    set_module(M:class(temporary)),
    add_import_module(M, user, end),
    catch(M:use_module(library(yall)), error(_,_), true),
    setup_call_cleanup(
        open_string(Code, In),
        read_issues(In, M, Issues, PredIssues),
        close(In)),
    (   var(PredIssues)                 % no syntax error
    ->  defined_predicates(M, Heads),
        foldl_issues(Heads, M, PredIssues)
    ;   true
    ).

read_issues(In, M, Issues, Tail) :-
    catch(read_term(In, T0, [module(M)]), error(F, C), true),
    (   nonvar(F)
    ->  syntax_error_issue(error(F, C), Issue),
        Issues = [Issue],
        Tail = []
    ;   T0 == end_of_file
    ->  Issues = Tail
    ;   T0 = (:- _)                     % keep directives as written
    ->  phrase(term_issues(T0, M), Issues, Issues1),
        read_issues(In, M, Issues1, Tail)
    ;   catch(M:expand_term(T0, T), error(_,_), T = T0),
        (   is_list(T)
        ->  Terms = T
        ;   Terms = [T]
        ),
        phrase(terms_issues(Terms, M), Issues, Issues1),
        read_issues(In, M, Issues1, Tail)
    ).

syntax_error_issue(error(Formal, stream(_, Line, _, _)),
                   "line ~d: ~s"-[Line, Msg]) :-
    !,
    error_message_string(error(Formal, _), Msg).
syntax_error_issue(E, Msg) :-
    error_message_string(E, Msg).

terms_issues([], _) --> [].
terms_issues([H|T], M) --> term_issues(H, M), terms_issues(T, M).

term_issues(Var, _) -->
    { var(Var) },
    !,
    [ "a clause is a variable" ].
term_issues((:- Directive), M) -->
    !,
    directive_issues(Directive, M).
term_issues((?- Directive), M) -->
    !,
    directive_issues(Directive, M).
term_issues(Clause, M) -->
    { clause_head(Clause, Head) },
    head_issues(Head),
    { assert_clause(Clause, M, E) },
    (   { var(E) }
    ->  []
    ;   [ Msg ],
        { error_message_string(E, Msg) }
    ).

%   assertz/1 does not accept `Head, Guard => Body`, but it accepts the
%   term `'?=>'(Head, (Guard, !, Body))`, which is how the compiler
%   represents it.

assert_clause(((Head, Guard) => Body), M, E) :-
    !,
    assert_clause('?=>'(Head, (Guard, !, Body)), M, E).
assert_clause(Clause0, M, E) :-
    mapsubterms(dict_key_call, Clause0, Clause),
    catch(assertz(M:Clause), E, true),
    (   var(E)
    ->  true
    ;   E = error(_,_)
    ->  true
    ;   throw(E)
    ).

%   The sandbox rejects Dict.Key if Key is not known, as Key may be a
%   function on the dict.  We accept it as get_dict/3.

dict_key_call('.'(Dict, Key, Value), get_dict(Key, Dict, Value)) :-
    var(Key).

clause_head((Head :- _), Head) :- !.
clause_head((Head => _), Head) :- !.
clause_head(Head, Head).

head_issues(Head) -->
    { var(Head) },
    !,
    [ "a clause head is a variable" ].
head_issues((Head, _Guard)) -->
    !,
    head_issues(Head).
head_issues(Q:Head) -->
    !,
    { pi_text(Q:Head, PI) },
    [ "defines ~s in another module"-[PI] ].
head_issues(Head) -->
    { callable(Head),
      predicate_property(user:Head, multifile),
      functor(Head, Name, Arity)
    },
    !,
    [ "defines the hook ~q, which the system calls"-[Name/Arity] ].
head_issues(_) --> [].

%!  directive_issues(+Directive, +M)//
%
%   Declarations and loading libraries are   fine. We execute them in
%   the temporary module, such that the  sandbox   can  check calls to
%   libraries and to dynamic predicates.  Other directives are checked
%   as goals: they run when the code is loaded.

directive_issues(Var, _) -->
    { var(Var) },
    !,
    [ "a directive is a variable" ].
directive_issues((A,B), M) -->
    !,
    directive_issues(A, M),
    directive_issues(B, M).
directive_issues(Directive, M) -->
    { load_directive(Directive, Spec) },
    !,
    (   { Spec = library(_) }
    ->  { catch(M:Directive, error(_,_), true) }
    ;   [ "loads ~q"-[Spec] ]
    ).
directive_issues(module(_Name, _Exports), _) -->
    !.
directive_issues(Directive, _) -->              % only affect performance
    { harmless_directive(Directive) },
    !.
directive_issues(multifile(PIs), _) -->
    !,
    [ "declares ~q multifile, which may extend hooks"-[PIs] ].
directive_issues(Directive, M) -->
    { declaration(Directive, PIs) },
    !,
    pis_issues(PIs),
    (   { functor(Directive, table, 1) }  % the sandbox cannot check
    ->  []                                % the table wrappers
    ;   { catch(M:Directive, error(_,_), true) }
    ).
directive_issues(initialization(Goal), M) -->
    !,
    goal_issues(Goal, M, "runs at load time: ").
directive_issues(initialization(Goal, _When), M) -->
    !,
    goal_issues(Goal, M, "runs at load time: ").
directive_issues(Goal, M) -->
    goal_issues(Goal, M, "runs at load time: ").

load_directive(use_module(Spec), Spec).
load_directive(use_module(Spec, _), Spec).
load_directive(ensure_loaded(Spec), Spec).
load_directive(autoload(Spec), Spec).
load_directive(autoload(Spec, _), Spec).
load_directive(reexport(Spec), Spec).
load_directive(reexport(Spec, _), Spec).

declaration(dynamic(PIs), PIs).
declaration(discontiguous(PIs), PIs).
declaration(table(PIs), PIs).
declaration(det(PIs), PIs).
declaration(thread_local(PIs), PIs).
declaration(meta_predicate(Heads), Heads).
declaration(non_terminal(PIs), PIs).

pis_issues(Var) -->
    { var(Var) },
    !,
    [ "a declaration is a variable" ].
pis_issues((A,B)) -->
    !,
    pis_issues(A),
    pis_issues(B).
pis_issues(List) -->
    { is_list(List) },
    !,
    pis_list_issues(List).
pis_issues(user:_) -->
    !.
pis_issues(Q:PI) -->
    !,
    [ "declares ~q in another module"-[Q:PI] ].
pis_issues(_) --> [].

pis_list_issues([]) --> [].
pis_list_issues([H|T]) --> pis_issues(H), pis_list_issues(T).

goal_issues(Goal, M, Prefix) -->
    { catch(safe_goal(M:Goal, [module(M)]), error(F,C), true) },
    (   { var(F) }
    ->  []
    ;   [ Msg ],
        { error_text(error(F,C), Text),
          format(string(Msg), "~s~s", [Prefix, Text])
        }
    ).

%!  defined_predicates(+M, -Heads) is det.
%
%   Heads are the most general heads of the predicates defined in M.

defined_predicates(M, Heads) :-
    findall(Head,
            ( current_predicate(M:Name/Arity),
              \+ sub_atom(Name, 0, _, _, $),   % e.g., tabling wrappers
              functor(Head, Name, Arity),
              \+ predicate_property(M:Head, imported_from(_))
            ),
            Heads0),
    sort(Heads0, Heads).

foldl_issues([], _, []).
foldl_issues([Head|T], M, Issues) :-
    catch(safe_goal(M:Head, [module(M)]), error(F,C), true),
    (   var(F)
    ->  Issues = Issues1
    ;   error_text(error(F,C), Text),
        functor(Head, Name, Arity),
        format(string(Msg), "~q: ~s", [Name/Arity, Text]),
        Issues = [Msg|Issues1]
    ),
    foldl_issues(T, M, Issues1).

error_text(error(permission_error(call, sandboxed, Goal), Context),
           Text) :-
    !,
    (   Context = sandbox(_, Parents)
    ->  true
    ;   Parents = []
    ),
    reverse(Parents, Outside),          % outermost call first
    append(Outside, [Goal], Candidates),
    (   member(Called, Candidates),
        reportable_call(Called)
    ->  true
    ;   Called = Goal
    ),
    pi_text(Called, PI),
    format(string(Text), "calls ~s", [PI]).
error_text(error(instantiation_error, _), Text) :-
    !,
    Text = "calls a goal that is not known in advance".
error_text(error(existence_error(procedure, PI), _), Text) :-
    !,
    (   PI = Q:Plain,
        is_temporary(Q)
    ->  true
    ;   Plain = PI
    ),
    (   Plain = _/_
    ->  format(string(Text), "calls the unknown predicate ~q", [Plain])
    ;   pi_text(Plain, PIText),
        format(string(Text), "calls the unknown predicate ~s", [PIText])
    ).

error_text(error(resource_error(_), _), Text) :-
    !,
    Text = "too complex to check".
error_text(E, Text) :-
    error_message_string(E, Text).

%   The unsafe call as the user wrote it: the outermost call that is
%   not to a system internal (a module starting with `$`) and not to a
%   predicate of the dropped code.

reportable_call(Q:Goal) :-
    !,
    atom(Q),
    \+ sub_atom(Q, 0, _, _, $),
    callable(Goal),
    \+ ( is_temporary(Q),
          predicate_property(Q:Goal, defined),
          \+ predicate_property(Q:Goal, imported_from(_))
        ).
reportable_call(Goal) :-
    callable(Goal).

%   Calls in the temporary module are printed without a qualifier.

pi_text(Goal, Text) :-
    (   Goal = Q:Plain
    ->  true
    ;   Q = user,
        Plain = Goal
    ),
    (   callable(Plain)
    ->  functor(Plain, Name, Arity),
        (   ( memberchk(Q, [user, system]) ; is_temporary(Q) )
        ->  format(string(Text), "~q", [Name/Arity])
        ;   format(string(Text), "~q", [Q:Name/Arity])
        )
    ;   format(string(Text), "~p", [Goal])
    ).

is_temporary(M) :-
    atom(M),
    module_property(M, class(temporary)).

error_message_string(E, Text) :-
    catch(message_to_codes(E, Codes), _, fail),
    !,
    string_codes(Text0, Codes),
    split_string(Text0, "", " \n", [Text]).
error_message_string(E, Text) :-
    format(string(Text), "~p", [E]).

message_to_codes(Term, Codes) :-
    '$messages':translate_message(Term, Lines, []),
    with_output_to(codes(Codes),
                   print_message_lines(current_output, '', Lines)).

harmless_directive(set_prolog_flag(optimise, _)).
harmless_directive(set_prolog_flag(double_quotes, _)).
harmless_directive(set_prolog_flag(occurs_check, _)).
harmless_directive(style_check(_)).
harmless_directive(auto_table).
harmless_directive(auto_table(_)).
harmless_directive(mode(_)).


		 /*******************************
		 *     EXTRA SAFE PREDICATES	*
		 *******************************/

%   library(sandbox) is designed for running untrusted code on a server.
%   Code dropped on Epilog runs as the user, so we also accept what may
%   only affect the user's own Prolog process: using global variables,
%   flags, tries and engines, writing to streams and reading files.
%   Writing or deleting files, running programs and accessing the
%   network remain unsafe.  These rules only apply while code_issues/2
%   runs, so they do not affect other users of library(sandbox), such
%   as SWISH and Pengines.

:- thread_local checking/0.

:- multifile
    sandbox:safe_primitive/1,
    sandbox:safe_meta_predicate/1,
    sandbox:safe_global_variable/1.

sandbox:safe_global_variable(Name) :-    % `$` variables are the system's
    checking,
    atom(Name),
    \+ sub_atom(Name, 0, _, _, $).

%   extra_primitive(Goal) and extra_meta_predicate(PI) facts become
%   clauses of the sandbox hooks that only apply while checking.  The
%   module of an unqualified Goal or PI is where it is defined.

term_expansion(extra_primitive(Goal),
               (sandbox:safe_primitive(M:Plain) :- checking)) :-
    qualify(Goal, M, Plain).
term_expansion((extra_primitive(Goal) :- Body),
               (sandbox:safe_primitive(M:Plain) :- checking, Body)) :-
    qualify(Goal, M, Plain).
term_expansion(extra_meta_predicate(PI),
               (sandbox:safe_meta_predicate(M:Name/Arity) :- checking)) :-
    strip_module(PI, Q, Name/Arity),
    functor(Head, Name, Arity),
    qualify(Q:Head, M, _).

qualify(Q:Goal, M, Goal) :-
    !,
    (   predicate_property(Q:Goal, imported_from(M0))
    ->  M = M0
    ;   M = Q
    ).
qualify(Goal, M, Plain) :-
    qualify(system:Goal, M, Plain).

extra_primitive(nl).
extra_primitive(nl(_)).
extra_primitive(write(_)).
extra_primitive(write(_,_)).
extra_primitive(writeln(_)).
extra_primitive(writeln(_,_)).
extra_primitive(writeq(_)).
extra_primitive(writeq(_,_)).
extra_primitive(print(_)).
extra_primitive(print(_,_)).
extra_primitive(write_canonical(_)).
extra_primitive(write_canonical(_,_)).
extra_primitive(write_term(_,_)).
extra_primitive(write_term(_,_,_)).
extra_primitive(put_char(_)).
extra_primitive(put_char(_,_)).
extra_primitive(tab(_)).
extra_primitive(tab(_,_)).
extra_primitive(flush_output).
extra_primitive(flush_output(_)).
extra_primitive(listing:portray_clause(_)).
extra_primitive(listing:portray_clause(_,_)).
extra_primitive(flag(_,_,_)).
extra_primitive(create_prolog_flag(Name,_,_)) :- % not, e.g., `editor`
    atom(Name),
    \+ current_prolog_flag(Name, _).
extra_primitive(trie_new(_)).
extra_primitive(trie_destroy(_)).
extra_primitive(trie_insert(_,_)).
extra_primitive(trie_insert(_,_,_)).
extra_primitive(trie_update(_,_,_)).
extra_primitive(trie_lookup(_,_,_)).
extra_primitive(trie_delete(_,_,_)).
extra_primitive(trie_gen(_,_)).
extra_primitive(trie_gen(_,_,_)).
extra_primitive(trie_term(_,_)).
extra_primitive(engine_next(_,_)).
extra_primitive(engine_next_reified(_,_)).
extra_primitive(engine_post(_,_)).
extra_primitive(engine_post(_,_,_)).
extra_primitive(engine_fetch(_)).
extra_primitive(engine_yield(_)).
extra_primitive(engine_self(_)).
extra_primitive(engine_destroy(_)).
extra_primitive(open(_, Mode, _)) :-
    Mode == read.
extra_primitive(open(_, Mode, _, _)) :-
    Mode == read.
extra_primitive(read_string(_,_,_)).
extra_primitive(read_string(_,_,_,_,_)).
extra_primitive(read_term(_,_,_)).
extra_primitive(read_term(_,_)).
extra_primitive(read(_,_)).
extra_primitive(close(_)).
extra_primitive(close(_,_)).
extra_primitive(absolute_file_name(_,_,_)).
extra_primitive(exists_file(_)).
extra_primitive(exists_directory(_)).
extra_primitive(read_util:read_file_to_string(_,_,_)).
extra_primitive(read_util:read_file_to_terms(_,_,_)).
extra_primitive(read_util:read_line_to_string(_,_)).
extra_primitive(read_util:read_line_to_codes(_,_)).
extra_primitive(read_util:read_line_to_codes(_,_,_)).
extra_primitive(csv:csv_read_file(_,_)).
extra_primitive(csv:csv_read_file(_,_,_)).
extra_primitive(terms:term_factorized(_,_,_)).
extra_primitive(json:json_write_dict(_,_)).
extra_primitive(json:json_write_dict(_,_,_)).
extra_primitive(json:json_write(_,_)).
extra_primitive(json:json_write(_,_,_)).
extra_primitive(json:json_read_dict(_,_)).
extra_primitive(json:json_read_dict(_,_,_)).

extra_meta_predicate(engine_create/3).
extra_meta_predicate(engine_create/4).
extra_meta_predicate(transaction/1).
extra_meta_predicate(snapshot/1).
extra_meta_predicate(dicts:mapdict/2).
extra_meta_predicate(dicts:mapdict/3).
extra_meta_predicate(dicts:mapdict/4).
extra_meta_predicate(pure_input:phrase_from_file/2).
extra_meta_predicate(pure_input:phrase_from_file/3).

%   Loading libraries into the temporary module may print warnings,
%   e.g., about autoloading.  They are not for the user.

:- multifile user:message_hook/3.

user:message_hook(_, Kind, _) :-
    checking,
    Kind \== error.
