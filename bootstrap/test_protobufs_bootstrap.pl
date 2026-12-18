/*  Part of SWI-Prolog

    Author:        Jeffrey Rosenwald, extended by Peter Ludemann
    E-mail:        jeffrose@acm.org, peter.ludemann@gmail.com
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2010-2018, Jeffrey Rosenwald; 2021-2026, SWI-Prolog Solutions b.v.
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

:- module(test_protobufs_bootstrap,
        [ test_protobufs_bootstrap/0,
          test_protobufs_bootstrap/1
        ]).

:- use_module(library(protobufs)).

test_protobufs_bootstrap(Path) :-
    assert(test_protobufs_bootstrap:test_protobufs_bootstrap_infile(Path)).

test_protobufs_bootstrap :- run_tests.

:- use_module(library(plunit)).

:- begin_tests(protobuf_segment).

test(segment_messages) :-
    test_protobufs_bootstrap:test_protobufs_bootstrap_infile(Path),
    read_file_to_codes(Path, WireStream, [encoding(octet),type(binary)]),
    protobufs:protobuf_segment_message(Segments, WireStream), !,
    % Check that it reverses:
    protobufs:protobuf_segment_message(Segments, WireStream2), !,
    assertion(WireStream == WireStream2),
    true.

    % debug output:
    % Segments = [message(1, MessageSegments)],
    % length(MessageSegments, MessageSegmentsLen),
    % format('test_segment_messages succeeded with ~d segment(s) in the message.~n', [MessageSegmentsLen]),
    % % Don't print it out in all its glory because it's rather long.
    % true. % print_term(Segments, [indent_arguments(4), tab_width(0), right_margin(88)]), nl.

:- end_tests(protobuf_segment).
