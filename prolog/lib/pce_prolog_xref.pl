/*  Part of XPCE --- The SWI-Prolog GUI toolkit

    Author:        Jan Wielemaker and Anjo Anjewierden
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org/packages/xpce/
    Copyright (c)  2003-2023, University of Amsterdam
                              VU University Amsterdam
                              SWI-Prolog Solutions b.v.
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

:- module(pce_prolog_xref, []).
:- use_module(library(pce)).

/** <module> XPCE plugin for library(prolog_xref)

This library facilitates using  PceEmacs  editors   as  sources  for the
Prolog cross referencer.
*/

:- multifile
    prolog:xref_source_identifier/2,        % +Source, -Id
    prolog:xref_source_directory/2,         % +Source, -Dir
    prolog:xref_open_source/2.              % +SourceId, -Stream

%!  prolog:xref_source_identifier(+Object, -Ref)
%
%   An object reference is its own source identifier.  It is an opaque
%   handle, so it indexes as well as an atom would, and unlike the
%   integer it used to be reduced to it cannot go stale.

%   is_object_reference/1 rather than object/1: xref_clean/1 and friends
%   re-canonicalise an identifier that is already canonical, and that has to
%   keep working for a buffer that has since been freed.

prolog:xref_source_identifier(Object, Object) :-
    is_object_reference(Object),
    !.


%!  prolog:xref_source_directory(+Source, -Dir)
%
%   Find the directory of a PceEmacs buffer to resolve relative paths.

prolog:xref_source_directory(SourceId, Dir) :-
    xref_source_object(SourceId, Obj),
    object_path(Obj, Path),
    file_directory_name(Path, Dir).

%!  prolog:xref_open_source(+Source, -Stream)
%
%   Open the PceEmacs as a Prolog stream.

prolog:xref_open_source(SourceId, Stream) :-
    xref_source_object(SourceId, Obj),
    pce_open(Obj, read, Stream),
    (   object_path(Obj, Path)
    ->  set_stream(Stream, file_name(Path))
    ;   true
    ).

%!  object_path(+Object, -Path) is semidet.
%
%   Path is the file of Object.  Fails if Object has no <-file or this is
%   @nil, such as for a buffer that holds a listing.

object_path(Obj, Path) :-
    send(Obj, has_get_method, file),
    get(Obj, file, File),
    File \== @nil,
    get(File, absolute_path, Path).

%!  xref_source_object(+SourceId, -Object) is semidet.
%
%   Object is the XPCE object SourceId refers to.

xref_source_object(SourceId, Object) :-
    is_object_reference(SourceId),
    object(SourceId),                   % fails on a freed object
    Object = SourceId.
