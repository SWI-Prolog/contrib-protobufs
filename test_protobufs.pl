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

% TODO: many of the tests throw representation_error when domain_error
%       is probably more appropriate (and provides the value that
%       triggered the error) ... there is a discussion about this,
%       which will probably go to the ISO Prolog committee. In the
%       meantime, the questionable errors are marked with commented
%       "fixme". See also
%       https://swi-prolog.discourse.group/t/representation-error-domain-error-type-error/9881

:- module(test_protobufs,
        [ test_protobufs/0
        ]).

:- use_module(library(plunit)).

:- use_module(library(protobufs)).
:- ensure_loaded(library(protobufs/include/google/protobuf/descriptor_pb)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(debug), [assertion/1]).
:- use_module(library(readutil), [read_file_to_codes/3]).

gmp :-
    current_prolog_flag(bounded, false).


check_exception(Goal, ExpectedError) :-
    catch(Goal, E, true),
    assertion(subsumes_term(ExpectedError, E)).

protobufs:nested_enum(Key, Value) :-
    nested_enum(Key, Value).

nested_enum(foo, 1).
nested_enum(bar, 2).
nested_enum(baz, 3).

protobufs:foreign_enum(Key, Value) :-
    foreign_enum(Key, Value).

foreign_enum(foo, 4).
foreign_enum(bar, 5).
foreign_enum(baz, 6).

protobufs:import_enum(Key, Value) :-
    import_enum(Key, Value).

import_enum(foo, 7).
import_enum(bar, 8).
import_enum(baz, 9).

:- meta_predicate sorted_findall(?, 0, ?).
%! sorted_findall(+Template, :Goal, -Bag) is semidet.
% Call findall and msort - the result is similar to
% setof/3 except it always succeeds and it can contain duplicates.
% This is useful for testing where "all results" where we don't care
% about the order but we do care about duplicates.
sorted_findall(Template, Goal, Bag) :-
    findall(Template, Goal, Bag0),
    msort(Bag0, Bag).

:- det(test_numbers/1).
test_numbers(Numbers) :-
    Numbers =
    numbers{
            max_signed32:          MaxSigned32,
            max_signed32_plus1:    MaxSigned32Plus1,
            max_signed64:          MaxSigned64,
            max_signed64_plus1:    MaxSigned64Plus1,
            max_unsigned32:        MaxUnsigned32,
            max_unsigned32_plus1:  MaxUnsigned32Plus1,
            max_unsigned64:        MaxUnsigned64,
            max_unsigned64_plus1:  MaxUnsigned64Plus1,
            min_signed32:          MinSigned32,
            min_signed32_minus1:   MinSigned32Minus1,
            min_signed64:          MinSigned64,
            min_signed64_minus1:   MinSigned64Minus1,
            min_unsigned32:        MinUnsigned32,
            min_unsigned32_minus1: MinUnsigned32Minus1,
            min_unsigned64:        MinUnsigned64,
            min_unsigned64_minus1: MinUnsigned64Minus1
           },
    % SWI-Prolog doesn't distinguish between int32, int64 and GNU
    % Multi-precision arithmetic integers. However, protobufs do, so
    % the following values get min and max 32- and 64-bit values.
    assertion(gmp),

    MaxSigned32         is 0x7fffffff, % 2147483647
    MaxSigned32Plus1    is MaxSigned32 + 1,
    MaxUnsigned32       is 0xffffffff,              % 4294967295
    MaxUnsigned32Plus1  is MaxUnsigned32 + 1,
    MinSigned32         is -0x7fffffff - 1,         % -2147483648
    MinSigned32Minus1   is MinSigned32 - 1,
    MinUnsigned32       is 0,
    MinUnsigned32Minus1 is MinUnsigned32 - 1,

    MaxSigned64         is 0x7fffffffffffffff,      %  9223372036854775807
    MaxSigned64Plus1    is MaxSigned64 + 1,
    MaxUnsigned64       is 0xffffffffffffffff,      % 18446744073709551615
    MaxUnsigned64Plus1  is MaxUnsigned64 + 1,
    MinSigned64         is -0x7fffffffffffffff - 1, % -9223372036854775808
    MinSigned64Minus1   is MinSigned64 - 1,
    MinUnsigned64       is 0,
    MinUnsigned64Minus1 is MinUnsigned64 - 1,

    % The values were hand-checked against limits.h on a 64-bit
    % machine. The following might fail on some weird architecture.
    assertion(Numbers ==
             numbers{
                     max_signed32:          2147483647,
                     max_signed32_plus1:    2147483648,
                     max_signed64:          9223372036854775807,
                     max_signed64_plus1:    9223372036854775808,
                     max_unsigned32:        4294967295,
                     max_unsigned32_plus1:  4294967296,
                     max_unsigned64:        18446744073709551615,
                     max_unsigned64_plus1:  18446744073709551616,
                     min_signed32:          -2147483648,
                     min_signed32_minus1:   -2147483649,
                     min_signed64:          -9223372036854775808,
                     min_signed64_minus1:   -9223372036854775809,
                     min_unsigned32:        0,
                     min_unsigned32_minus1: -1,
                     min_unsigned64:        0,
                     min_unsigned64_minus1: -1
                    }).

:- det(test_value/2).
test_value(Key, Value) :-
    test_numbers(Numbers),
    get_dict(Key, Numbers, Value).

golden_message(Proto) :-
    % This corresponds to protobuf_unittest.TestAllTypes
    % defined in google/protobuf/unittest.proto
    % (from git@github.com:protocolbuffers/protobuf.git).
    % There's a similar test in interop.test_interop.pl,
    % which uses the unittest.prot definition.

    string_codes("116", Codes116),
    string_codes("216", Codes216),
    string_codes("316", Codes316),
    string_codes("225", Codes225),
    string_codes("325", Codes325),
    string_codes("416", Codes416),
    string_codes("424", Codes424),
    string_codes("425", Codes425),
    string_codes(String124, "124"),
    string_codes(String125, "125"),
    string_codes(String224, "224"),
    string_codes(String324, "324"),
    string_codes(String415, "415"),

    Proto = protobuf([ unsigned(1, 101),
                       unsigned(2, 102),
                       unsigned(3, 103),
                       unsigned(4, 104),
                       integer(5,105),
                       integer(6, 106),
                       integer32(7, 107),
                       integer64(8, 108),
                       integer32(9, 109),
                       integer64(10, 110),
                       float(11, 111.0),
                       double(12, 112.0),
                       boolean(13, true),
                       atom(14, '115'),
                       codes(15, Codes116),
                       group(16, [unsigned(17, 117)]),
                       embedded(18, protobuf([unsigned(1, 118)])),             % nested_message
                       embedded(19, protobuf([unsigned(1, 119)])),             % foreign_message
                       embedded(20, protobuf([unsigned(1, 120)])),             % import message
                       enum(21, nested_enum(baz)),                             % nested_enum  BAZ
                       enum(22, foreign_enum(baz)),                            % nested_enum  FOREIGN_BAZ
                       enum(23, import_enum(baz)),                             %  nested_enum IMPORT_BAZ
                       string(24, String124),                                  % string_piece
                       string(25, String125),                                  % cord
                       codes(26, [8, 126]),                                    % public_import_message
                       codes(27, [8, 127]),                                    % lazy message
                       repeated(31, unsigned([201, 301])),
                       repeated(32, unsigned([202, 302])),
                       repeated(33, unsigned([203, 303])),
                       repeated(34, unsigned([204, 304])),
                       repeated(35, integer([205, 305])),
                       repeated(36, integer([206, 306])),
                       repeated(37, integer32([207, 307])),
                       repeated(38, integer64([208, 308])),
                       repeated(39, integer32([209, 309])),
                       repeated(40, integer64([210, 310])),
                       repeated(41, float([211.0, 311.0])),
                       repeated(42, double([212.0, 312.0])),
                       repeated(43, boolean([true, false])),
                       repeated(44, atom(['215', '315'])),
                       repeated(45, codes([Codes216, Codes316])),
                       repeated(46, group([[unsigned(47, 217)], [unsigned(47, 317)]])),
                       repeated(48, embedded([protobuf([unsigned(1, 218)]),
                                              protobuf([unsigned(1,318)])])),  % nested
                       repeated(49, embedded([protobuf([unsigned(1, 219)]),
                                              protobuf([unsigned(1, 319)])])), % foreign
                       repeated(50, embedded([protobuf([unsigned(1, 220)]),
                                              protobuf([unsigned(1, 320)])])), % import
                       repeated(51, enum(nested_enum([bar, baz]))),
                       repeated(52, enum(foreign_enum([bar, baz]))),
                       repeated(53, enum(import_enum([bar, baz]))),
                       repeated(54, string([String224, String324])),           % string_piece
                       repeated(55, codes([Codes225, Codes325])),              % cord
                       repeated(57, embedded([protobuf([unsigned(1,227)]),     % lazy msg
                                              protobuf([unsigned(1,327)])])),
                       unsigned(61, 401),                                      % default_int32
                       unsigned(62, 402),
                       unsigned(63, 403),
                       unsigned(64, 404),
                       integer(65, 405),
                       integer(66, 406),
                       integer32(67, 407),
                       integer64(68, 408),
                       integer32(69, 409),
                       integer64(70, 410),
                       float(71, 411.0),
                       double(72, 412.0),
                       boolean(73, false),
                       string(74, String415),
                       codes(75, Codes416),
                       enum(81, nested_enum(foo)),
                       enum(82, foreign_enum(foo)),
                       enum(83, import_enum(foo)),
                       codes(84, Codes424),
                       codes(85, Codes425)
                     ]).

golden_message_template(Proto) :-
    Proto = protobuf([ unsigned(_, _),
                       unsigned(_, _),
                       unsigned(_, _),
                       unsigned(_, _),
                       integer(_,_),
                       integer(_, _),
                       integer32(_, _),
                       integer64(_, _),
                       integer32(_, _),
                       integer64(_, _),
                       float(_, _),
                       double(_, _),
                       boolean(_, _),
                       atom(_, _),
                       codes(_, _),
                       group(_, [unsigned(_, _)]),
                       embedded(_, protobuf([unsigned(_, _)])),             % nested_message
                       embedded(_, protobuf([unsigned(_, _)])),             % foreign_message
                       embedded(_, protobuf([unsigned(_, _)])),             % import message
                       enum(_, nested_enum(_)),                             % nested_enum  BAZ
                       enum(_, foreign_enum(_)),                            % nested_enum  FOREIGN_BAZ
                       enum(_, import_enum(_)),                             %  nested_enum IMPORT_BAZ
                       string(_, _),                                        % string_piece
                       string(_, _),                                        % cord
                       codes(_, _),                                         % public_import_message
                       codes(_, _),                                         %lazy message
                       repeated(_, unsigned(_)),
                       repeated(_, unsigned(_)),
                       repeated(_, unsigned(_)),
                       repeated(_, unsigned(_)),
                       repeated(_, integer(_)),
                       repeated(_, integer(_)),
                       repeated(_, integer32(_)),
                       repeated(_, integer64(_)),
                       repeated(_, integer32(_)),
                       repeated(_, integer64(_)),
                       repeated(_, float(_)),
                       repeated(_, double(_)),
                       repeated(_, boolean(_)),
                       repeated(_, atom(_)),
                       repeated(_, codes(_)),
                       repeated(_, group([[unsigned(_, _)], [unsigned(_, _)]])),
                       repeated(_, embedded([protobuf([unsigned(_, _)]),
                                             protobuf([unsigned(_,_)])])),  % nested
                       repeated(_, embedded([protobuf([unsigned(_, _)]),
                                             protobuf([unsigned(_, _)])])), % foreign
                       repeated(_, embedded([protobuf([unsigned(_, _)]),
                                             protobuf([unsigned(_, _)])])), % import
                       repeated(_, enum(nested_enum(_))),
                       repeated(_, enum(foreign_enum(_))),
                       repeated(_, enum(import_enum(_))),
                       repeated(_, string(_)),                              % string_piece
                       repeated(_, codes(_)),                               % cord
                       repeated(_, embedded([protobuf([unsigned(_,_)]),
                                             protobuf([unsigned(_,_)])])),
                       unsigned(_, _),                                      % default_int_
                       unsigned(_, _),
                       unsigned(_, _),
                       unsigned(_, _),
                       integer(_, _),
                       integer(_, _),
                       integer32(_, _),
                       integer64(_, _),
                       integer32(_, _),
                       integer64(_, _),
                       float(_, _),
                       double(_, _),
                       boolean(_, _),
                       string(_, _),
                       codes(_, _),
                       enum(_, nested_enum(_)),
                       enum(_, foreign_enum(_)),
                       enum(_, import_enum(_)),
                       codes(_, _),
                       codes(_, _)
                     ]).

% Define the my_enum callback -- see interop/test.proto MyEnum:
protobufs:my_enum(Key, Value) :-
    nth0(Value,
         ['E1',
          'Enum2',
          'AnotherEnum'],
         Key).

% For testing C implementation of protobufs:uint64_codes/2.
pl_uint64_codes(X, Codes) :-
    Codes = [C0,C1,C2,C3,C4,C5,C6,C7],
    (   integer(X)
    ->  X =< 18446744073709551615,  % 0xff ff ff ff ff ff ff ff
        X >= -9223372036854775808,  % ( 2s complement) 0x80.....
        C0 is  X        /\ 0xff,
        C1 is (X >>  8) /\ 0xff,
        C2 is (X >> 16) /\ 0xff,
        C3 is (X >> 24) /\ 0xff,
        C4 is (X >> 32) /\ 0xff,
        C5 is (X >> 40) /\ 0xff,
        C6 is (X >> 48) /\ 0xff,
        C7 is (X >> 56) /\ 0xff
    ;   X is C0 + (C1 << 8) + (C2 << 16) + (C3 << 24) +
             (C4 << 32) + (C5 << 40) + (C6 << 48) + (C7 << 56)
    ).

% For testing C implementation of protobufs:uint32_codes/2.
pl_uint32_codes(X, Codes) :-
    Codes = [C0,C1,C2,C3],
    (   integer(X)
    ->  X =<  4294967295,   % 0xff ff ff ff
        X >= -2147483648,   % ( 2s complement) 0x80.....
        C0 is  X        /\ 0xff,
        C1 is (X >>  8) /\ 0xff,
        C2 is (X >> 16) /\ 0xff,
        C3 is (X >> 24) /\ 0xff
    ;   X is C0 + (C1 << 8) + (C2 << 16) + (C3 << 24)
    ).

% For testing uint64_int64/2:
pl_uint64_int64(Uint64, Int64) :-
    (   nonvar(Uint64)
    ->  (   Uint64 > 0x7fffffffffffffff
        ->  Int64 is -(Uint64 xor 0xffffffffffffffff + 1) % 2s complement
        ;   Int64 = Uint64
        )
    ;   (   Int64 < 0
        ->  Uint64 is -(Int64 xor 0xffffffffffffffff + 1) % 2s complement
        ;   Uint64 = Int64
        )
    ).

% For testing uint64_int32/2:
pl_uint64_int32(Uint64, Int32) :-
    (   nonvar(Uint64)
    ->  (   Uint64 > 0x7fffffff
        ->  Int32 is -(Uint64 xor 0xffffffffffffffff + 1) % 2s complement
        ;   Int32 = Uint64
        )
    ;   (   Int32 < 0
        ->  Uint64 is -(Int32 xor 0xffffffffffffffff + 1) % 2s complement
        ;   Uint64 = Int32
        )
    ).

% For testing uint64_zigzag/2:
pl_uint64_zigzag(Uint64, ZigZag) :-
    (   integer(Uint64)
    ->  ZigZag is (Uint64 << 1) xor (Uint64 >> 63)
    ;   Uint64 is (ZigZag >> 1) xor (-1 * (ZigZag /\ 1))
    ).


test_protobufs :- run_tests. % ([ protobuf_message,
                             %    protobuf_message_2,
                             %    some_message_example,
                             %    repeated_fields,
                             %    protobuf_segment_convert,
                             %    codes,
                             %    zigzag,
                             %    coerce
                             %  ]).

test_input(Name, Path) :-
    source_file(test_protobufs, MyFile),
    file_directory_name(MyFile, MyDir),
    atomic_list_concat([MyDir, Name], /, Path).

golden_message_codes(Wirestream) :-
    test_input('./golden_message.2.5.0', Gold250),
    read_file_to_codes(Gold250, Wirestream, [encoding(octet),type(binary)]).

:- begin_tests(protobuf_message).

% The original test suite had a series of tests that built on each
% other.  The tests below have taken those tests and separated them
% out, so there's some duplication on setup between tests.

% The "Test...-" at the beginning of a test name references the
% original test that was written before the tests were converted to
% use plunit.

% TODO: Google's source has multiple golden messages -- add tests for them.
%       See v3.6.1
%       https://github.com/protocolbuffers/protobuf/tree/main/src/google/protobuf/testdata/golden_*
%       Note that the latest version (v37.1, v38.0-rc1) puts some "golden"
%       files elsewhere, e.g.
%       https://github.com/protocolbuffers/protobuf/tree/main/editions/golden

test(original) :-
    % These are the executable parts from the original test. It is
    % preserved here, in case there was a mistake in defining the
    % indvidual tests.
    golden_message(Message),
    golden_message_template(Template),
    copy_term(Template, Template1),
    copy_term(Template, Template2),
    test_input('./golden_message.2.5.0', Gold250),
    read_file_to_codes(Gold250, Wirestream, [type(binary)]), % Test1a - Loading Google''s Golden Wirestream (2.5.0)
    (Message = Template, Message == Template),               % Test1  - Unifying canned Golden Message with canned Golden Template
    protobuf_message(Message, Wirestream),                   % Test2  - Unifying canned Golden Message with Google''s Golden Wirestream
    protobuf_message(Template2, Wirestream),                 % Test3  - Parsing Google''s Golden Wirestream to canned Golden Template
    Message == Template2,                                    % Test3a - Comparing canned Golden Message to parsed Golden Template
    protobuf_message(Message, Codes ),                       % Test4  - Serializing canned Golden Message to Codes
    (Wirestream == Codes),                                   % Test4a - Comparing Google''s Golden Wirestream to Codes
    protobuf_message(Template1, Codes),                      % Test5  - Parsing Codes to canned Golden Template
    (Message == Template1).                                  % Test6  - Comparing canned Golden Message to parsed Golden Template

test("Test1a,Test1 - test set-up check: Unifying canned Golden Message with canned Golden Template") :-
    golden_message(Message),
    golden_message_template(Template),
    % golden_message_template/1, golden_message/1 have same "shape":
    assertion(subsumes_term(Template, Message)),
    Message = Template,
    % TODO: Why the following test? (It was in the original test file.)
    Message == Template.

test("Test2 - Unifying canned Golden Message with Google's Golden Wirestream") :-
    golden_message_codes(Wirestream),
    golden_message(Message),
    protobuf_message(Message, Wirestream).

test("Test3,Test3a - Parsing Google's Golden Wirestream to canned Golden Template, Comparing canned Golden Message to parsed Golden Template") :-
    golden_message_codes(Wirestream),
    golden_message_template(Template2),
    protobuf_message(Template2, Wirestream),
    golden_message(Message),
    assertion(Message == Template2).

test("Test4,Test4a - Serializing canned Golden Message to Codes, Comparing Google's Golden Wirestream to Codes") :-
    golden_message(Message),
    protobuf_message(Message, Codes),
    golden_message_codes(Wirestream),
    assertion(Wirestream == Codes).

test("Test5,Test6 - Parsing Codes to canned Golden Template, Comparing canned Golden Message to parsed Golden Template") :-
    golden_message(Message),
    golden_message_template(Template1),
    protobuf_message(Message, Codes),
    protobuf_message(Template1, Codes),
    assertion(Message == Template1).

:- end_tests(protobuf_message).

:- begin_tests(protobuf_message_2).

% Some additional tests that aren't fully exercised by the original
% tests or that are useful as examples.

test(my_enum_msg) :-
    % include interop/test.proto MyEnum
    % message M0 {
    %   repeated MyEnum v_enum = 1 [packed=false];
    % }
    % M0(v_enum=[MyEnum.E1, MyEnum.Enum2, MyEnum.E1])
    Wire = [8,0,8,1,8,0],
    Template = protobuf([repeated(1, enum(my_enum(V_enum)))]),
    protobuf_message(Template, Wire),
    assertion(V_enum == ['E1','Enum2','E1']).

test(embedded_key_value) :-
    % message KeyValue {
    %   optional string key = 15;
    %   optional string value = 128;
    % }
    % message M2 {
    %   optional KeyValue v_key_value = 5;
    % }
    % M2(v_key_value=KeyValue(key="foo", value="bar"))
    Wire = [42,11,122,3,102,111,111,130,8,3,98,97,114],
    Template = protobuf([embedded(5, protobuf([string(15,Key),string(128,Value)]))]),
    protobuf_message(Template, Wire),
    assertion(Key == "foo"),
    assertion(Value == "bar").

:- end_tests(protobuf_message_2).

:- begin_tests(some_message_example).

some_message_wire(Wire) :-
    % This is output generated by some_message.py
    Wire = [8, 100, 18, 4, 97, 98, 99, 100, 26, 3, 102, 111, 111, 26, 3, 98, 97, 114, 32, 1, 42, 17, 8, 179, 10, 18, 12, 110, 101, 103, 97, 116, 105, 118, 101, 32, 54, 54, 54, 50, 20, 8, 164, 19, 18, 15, 111, 110, 101, 116, 119, 111, 116, 104, 114, 101, 101, 102, 111, 117, 114, 50, 14, 8, 220, 34, 18, 9, 102, 111, 117, 114, 32, 116, 119, 111, 115, 56, 2, 56, 4, 56, 6, 56, 8, 66, 6, 200, 1, 143, 3, 208, 15].

some_message_template(Template) :-
    Template = protobuf([
        unsigned(1, 100),
        string(2, "abcd"),
        repeated(3, atom([foo, bar])),
        boolean(4, true),
        embedded(5, protobuf([integer(1, -666), string(2, "negative 666")])),
        repeated(6, embedded([protobuf([integer(1, 1234), string(2, "onetwothreefour")]),
                              protobuf([integer(1, 2222), string(2, "four twos")])])),
        repeated(7, integer([1,2,3,4])),
        packed(8, integer([100,-200,1000]))
       ]).

test(some_message_wire) :-
    some_message_template(Template),
    some_message_wire(ExpectedWire),
    protobuf_message(Template, WireStream),
    assertion(WireStream == ExpectedWire).

:- end_tests(some_message_example).

:- begin_tests(repeated_fields).

% Taken from https://developers.google.com/protocol-buffers/docs/encoding#packed
%
% message Test4 {
%  repeated int32 d = 4 [packed=true];
% }

% Construct a Test4, providing the values 3, 270, and 86942 for the
% repeated field d. Then, the encoded form would be:
%   22        // key (field number 4, wire type 2)
%   06        // payload size (6 bytes)
%   03        // first element (varint 3)
%   8E 02     // second element (varint 270)
%   9E A7 05  // third element (varint 86942)

test(packed1) :-
    % WireCodes = [250,163,232,3,8,34,6,3,142,2,158,167,5].
    % verified by writing WireCodes to file ww.wire and defining ww.proto:
    %   message WW1 { repeated sfixed32 m1 = 999999 [packed=true]; }
    %   message WW2 { repeated sfixed64 m2 = 999999 [packed=true]; }
    % protoc --decode=WW1 ww.proto <ww.wire
    Segment = message(999999,[packed(4,varint([3,270,86942]))]),
    sorted_findall(S, protobufs:protobuf_segment_convert(Segment, S), Ss),
    assertion(Ss == [length_delimited(999999,[34,6,3,142,2,158,167,5]),
                     message(999999,[length_delimited(4,[3,142,2,158,167,5])]),
                     message(999999,[packed(4,varint([3,270,86942]))]),
                     packed(999999,fixed32([-1912404446,94871042])),
                     packed(999999,fixed64([407468025110005282])),
                     packed(999999,varint([34,6,3,270,86942]))
                    ]).

test(not_packed_repeated) :-
    Message = protobuf([repeated(4, unsigned([3, 270, 86942]))]),
    Template = protobuf([repeated(Tag, unsigned(Ints))]),
    protobuf_message(Message, WireStream),
    sorted_findall(Segments, protobufs:protobuf_segment_message(Segments, WireStream), AllSegments),
    % Note: this leaves a choicepoint even though there's
    %       no alternative (it's not a length_delimited segment,
    %       so there's no "Codes" to backtrack over).
    assertion(AllSegments == [[varint(4,3), varint(4,270), varint(4,86942)]]),
    protobuf_message(Template, WireStream),
    assertion(Template == Message),
    assertion(Tag == 4),
    assertion(Ints == [3, 270, 86942]),
    assertion(WireStream == [32,3,32,142,2,32,158,167,5]).

test(not_packed_repeated2) :-
    % Same as not_packed_repeated, but wrapped in a length_delimited
    % segment, so it backtracks.
    % The protobuf_segment_message/2 test has been moved to
    % not_packed_repeated2_gmp.
    Message = protobuf([embedded(666,
                                 protobuf([repeated(4, unsigned([3, 270, 86942]))]))]),
    Template = protobuf([embedded(_Tag0,
                                  protobuf([repeated(_Tag, unsigned(_Ints))]))]),
    protobuf_message(Message, WireStream),
    protobuf_message(Template, WireStream),
    assertion(Template == Message),
    assertion(WireStream == [210,41,9,32,3,32,142,2,32,158,167,5]).

test(not_packed_repeated2_gmp, condition(gmp)) :-
    % The protobuf_segment_message/2 part of not_packed_repeated2.
    % TODO: why does protobuf_segment_message/2 need GMP?
    WireStream = [210,41,9,32,3,32,142,2,32,158,167,5], % See not_packed_repeated2.
    sorted_findall(Segments, protobufs:protobuf_segment_message(Segments, WireStream), AllSegments),
    assertion(AllSegments == [[length_delimited(666,[32,3,32,142,2,32,158,167,5])],
                              [message(666,[varint(4,3), varint(4,270), varint(4,86942)])],
                              [packed(666,varint([32,3,32,270,32,86942]))]
                             ]).

test(packed_repeated) :-
    % Example from https://developers.google.com/protocol-buffers/docs/encoding#packed
    %   message Test 4 { repeated int32 d = 4 [packed=true]; }
    %   22        // key (field number 4, wire type 2)
    %   06        // payload size   (6 bytes)
    %   03        // first element  (varint 3)
    %   8E 02     // second element (varint 270)
    %   9E A7 05  // third element  (varint 86942)
    Message = protobuf([packed(4, unsigned([3, 270, 86942]))]),
    Template = protobuf([packed(_Tag, unsigned([_I0, _I1, _I2]))]),
    protobuf_message(Message, WireStream),
    sorted_findall(Segments, protobufs:protobuf_segment_message(Segments, WireStream), AllSegments),
    protobuf_message(Template, WireStream),
    assertion(AllSegments == [[length_delimited(4,[3,142,2,158,167,5])],
                              [packed(4, varint([3, 270, 86942]))]
                             ]),
    %                       [  34,    6,    3,  142,    2,  158,  167,    5]
    assertion(WireStream == [0x22, 0x06, 0x03, 0x8E, 0x02, 0x9E, 0xA7, 0x05]),
    assertion(Template == Message).

test(packed_repeated2) :-
    % Same as packed_repeated, but wrapped in a length_delimited segment,
    % so it backtracks.
    Message = protobuf([embedded(999999,
                                 protobuf([packed(4, unsigned([3, 270, 86942]))]))]),
    Template = protobuf([embedded(_Tag0,
                                  protobuf([packed(_Tag, unsigned(_Ints))]))]),
    protobuf_message(Message, WireStream),
    sorted_findall(Segments, protobufs:protobuf_segment_message(Segments, WireStream), AllSegments),
    protobuf_message(Template, WireStream),
    assertion(AllSegments == [[length_delimited(999999,[34,6,3,142,2,158,167,5])],
                              [message(999999,[length_delimited(4,[3,142,2,158,167,5])])],
                              [message(999999,[packed(4,varint([3,270,86942]))])],
                              [packed(999999,fixed32([-1912404446,94871042]))],
                              [packed(999999,fixed64([407468025110005282]))],
                              [packed(999999,varint([34,6,3,270,86942]))]
                             ]),
    assertion(WireStream == [250,163,232,3,8,34,6,3,142,2,158,167,5]),
    assertion(Template == Message).

test(packed_and_unpacked_repeated) :- % , condition(gmp)) :-
    % Combines not_packed_repeated2 and packed_repeated2
    % The protobuf_segment_message/2 part has been moved to packed_and_unpacked_repeated_gmp.
    Message = protobuf([embedded(666,
                                 protobuf([repeated(4, unsigned([3, 270, 86942]))])),
                        embedded(999999,
                                 protobuf([packed(4, unsigned([3, 270, 86942]))]))]),
    Template = protobuf([embedded(_Tag0_a,
                                  protobuf([repeated(_Tag1_a, unsigned(_Ints0_a))])),
                         embedded(_Tag0_b,
                                  protobuf([packed(_Tag1_b, unsigned(_Ints0_b))]))]),
    protobuf_message(Message, WireStream),
    assertion(WireStream == [210,41,9,32,3,32,142,2,32,158,167,5,250,163,232,3,8,34,6,3,142,2,158,167,5]),
    protobuf_message(Template, WireStream),
    assertion(Template == Message).

test(packed_and_unpacked_repeated_gmp, condition(gmp)) :-
    % The protobuf_segment_message/2 part of packed_and_unpacked_repeated.
    % TODO: why does protobuf_segment_message/2 need GMP?
    WireStream = [210,41,9,32,3,32,142,2,32,158,167,5,250,163,232,3,8,34,6,3,142,2,158,167,5], % see packed_and_unpacked_repeated.
    sorted_findall(Segments, protobufs:protobuf_segment_message(Segments, WireStream), AllSegments),
    % The result is combinatoric explosion:
    sorted_findall([S1,S2], ( member(S1, [ length_delimited(666,[32,3,32,142,2,32,158,167,5]),
                                           message(666,[varint(4,3),varint(4,270),varint(4,86942)]),
                                           packed(666,varint([32,3,32,270,32,86942]))
                                  ]),
                              member(S2, [ length_delimited(999999,[34,6,3,142,2,158,167,5]),
                                           message(999999,[packed(4,varint([3,270,86942]))]),
                                           message(999999,[length_delimited(4,[3,142,2,158,167,5])]),
                                           packed(999999,varint([34,6,3,270,86942])),
                                           packed(999999,fixed64([407468025110005282])),
                                           packed(999999,fixed32([-1912404446,94871042]))
                                         ]) ),
                   ExpectedSegments),
    assertion(AllSegments == ExpectedSegments).

test(repeated_key_value) :-
    % KeyValue as in embedded_key_value
    % message M1 {
    %   repeated KeyValue v_key_value = 12 [packed=false];
    % }
    % M1(v_key_value=[KeyValue(key="foo", value="bar"), KeyValue(key="x", value="y")])
    % --decode_raw:
    %   12 { 15: "foo", 128: "bar" }
    %   12 { 15: "x",   128: "y" }
    Wire = [98,11,122,3,102,111,111,130,8,3,98,97,114,98,7,122,1,120,130,8,1,121],
    Template = protobuf([repeated_embedded(12,
                                           protobuf([string(15,Key),string(128,Value)]),
                                           KeyValueList)]),
    protobuf_message(Template, Wire),
    assertion(var(Key)),    % "template" variable shouldn't get instantiated
    assertion(var(Value)),  % "template" variable shouldn't get instantiated
    assertion(KeyValueList == [protobuf([string(15,"foo"),string(128,"bar")]),
			       protobuf([string(15,"x"),string(128,"y")])]).

:- end_tests(repeated_fields).

:- begin_tests(protobuf_segment_convert).

test_data(Ld, Msg, Packed, Str, Codes) :-
    Ld  = length_delimited(10,[105,110,112,117,116,84,121,112,101]),
    Msg = message(10,[fixed64(13,7309475598860382318)]),
    Str = string(10,"inputType"),
    Packed = packed(10,varint([105,110,112,117,116,84,121,112,101])),
    Codes = [82,9,105,110,112,117,116,84,121,112,101].

test(protobuf_message) :-
    test_data(Ld, Msg, Packed, Str, Codes),
    sorted_findall(Segments, protobufs:protobuf_segment_message(Segments, Codes), AllSegments),
    assertion(AllSegments == [[Ld], [Msg], [Packed], [Str]]),
    protobufs:protobuf_segment_message([Msg], CodesFromMsg),
    assertion(CodesFromMsg == Codes).

test(protobuf_message2) :-
    test_data(Ld, Msg, Packed, Str, _Codes),
    % Check that we can reinterpret a segment that comes out
    % in an unexpected form:
    sorted_findall(S, protobufs:protobuf_segment_convert(Msg, S), Ss),
    assertion(Ss == [Ld, Msg, Packed, Str]).

test(message_string1,
     [true(Strs == [Ld, Msg, Packed, Str])]) :-
    test_data(Ld, Msg, Packed, Str, _Codes),
    sorted_findall(S, protobufs:protobuf_segment_convert(Msg, S), Strs).

test(message_string2,
     [true(Strs == [Str])]) :-
    test_data(_, Msg, _, Str, _),
    % protobufs:protobuf_segment_convert/2 leaves a choicepoint - ensure that
    % there's only one result
    sorted_findall(Str, protobufs:protobuf_segment_convert(Msg, Str), Strs).

test(message_string3,
     [true(Strs == [Str])]) :-
    test_data(_, Msg, _, Str, _),
    % protobufs:protobuf_segment_convert/2 leaves a choicepoint - ensure that
    % there's only one result
    sorted_findall(S,
                   ( S = string(_,_), protobufs:protobuf_segment_convert(Msg, S ) ),
                   Strs).

test(message_length_delimited1) :-
    test_data(Ld, Msg, _, _, _),
    protobufs:protobuf_segment_convert(Msg, Ld).

test(message_length_delimited2,
     [true(Ld == Ld2)]) :-
    test_data(Ld, Msg, _, _, _),
    Ld2 = length_delimited(_,_),
    protobufs:protobuf_segment_convert(Msg, Ld2).

test(string_length_delimited1) :-
    test_data(Ld, _, _,  Str, _),
    protobufs:protobuf_segment_convert(Str, Ld).

test(string_length_delimited2,
     [true(Xs == [Ld, Msg, Packed, Str])]) :-
    test_data(Ld, Msg, Packed, Str,_),
    sorted_findall(X, protobufs:protobuf_segment_convert(Str, X), Xs).

:- end_tests(protobuf_segment_convert).

:- begin_tests(codes).

% See https://github.com/SWI-Prolog/contrib-protobufs/issues/5

round_trip_uint32(In, Codes, Out) :-
    assertion(ground([In,Codes,Out])),
    protobufs:uint32_codes(In, Codes0),
    assertion(Codes0 == Codes),
    protobufs:uint32_codes(I0, Codes),
    assertion(I0 == Out),
    % repeat above, for pl_...
    pl_uint32_codes(In, Codes1),
    assertion(Codes1 == Codes),
    pl_uint32_codes(I1, Codes),
    assertion(I1 == Out).

round_trip_uint64(In, Codes, Out) :-
    assertion(ground([In,Codes,Out])),
    protobufs:uint64_codes(In, Codes0),
    assertion(Codes0 == Codes),
    protobufs:uint64_codes(I0, Codes),
    assertion(I0 == Out),
    % repeat above, for pl_...
    pl_uint64_codes(In, Codes1),
    assertion(Codes1 == Codes),
    pl_uint64_codes(I1, Codes),
    assertion(I1 == Out).

round_trip_uint32_int32(Uint, Int) :-
    protobufs:uint32_int32(Uint, ComputedInt),
    assertion(ComputedInt == Int),
    protobufs:uint32_int32(ComputedUint, Int),
    assertion(ComputedUint = Uint).

round_trip_int64_float64(Float0) :-
    must_be(ground, Float0),
    protobufs:float64_codes(Float0, Codes0),
    protobufs:uint64_codes(Uint0, Codes0),
    protobufs:uint64_int64(Uint0, Int0),
    protobufs:int64_float64(Int0, Float1),
    protobufs:int64_float64(Int1, Float0),
    assertion(Int0 == Int1),
    assertion(Float0 == Float1),
    protobufs:uint64_int64(Uint1, Int1),
    protobufs:uint64_codes(Uint1, Codes2),
    protobufs:float64_codes(Float1, Codes3),
    assertion(Codes2 == Codes3).

round_trip_int32_float32(Float0) :-
    must_be(ground, Float0),
    protobufs:float32_codes(Float0, Codes0),
    protobufs:uint32_codes(Uint0, Codes0),
    protobufs:uint32_int32(Uint0, Int0),
    protobufs:int32_float32(Int0, Float1),
    protobufs:int32_float32(Int1, Float0),
    assertion(Int0 == Int1),
    assertion(Float0 == Float1),
    protobufs:uint32_int32(Uint1, Int1),
    protobufs:uint32_codes(Uint1, Codes2),
    protobufs:float32_codes(Float1, Codes3),
    assertion(Codes2 == Codes3).

test(uint32_codes, condition(gmp)) :-
    test_value(max_unsigned32, V),
    round_trip_uint32(V, [0xff,0xff,0xff,0xff], V),
    round_trip_uint32(2147483648, [0,0,0,0x80], 2147483648).

test(uint32_codes_e1, [error(instantiation_error,context(protobufs:uint32_codes/2,_))]) :-
    protobufs:uint32_codes(_, _).

test(uint32_codes_e2,
     [ condition(gmp)
       % , fixme('gets representation_error')
     ]) :-
    test_value(max_unsigned32_plus1, V),
    check_exception(protobufs:uint32_codes(V, _),
                    % error(domain_error(uint,V), context(protobufs:uint32_codes/2,_))).
                    error(representation_error(uint(V)), context(protobufs:uint32_codes/2,_))).

test(uint32_codes_e3, [error(type_error(list,[1,2,3,4,5]),context(protobufs:uint32_codes/2,_))]) :-
    protobufs:uint32_codes(_, [1,2,3,4,5]).

test(uint32_codes_e4,
     [ % , fixme('gets representation_error')
       ]) :-
    check_exception(protobufs:uint32_codes(-1, _),
                    % error(domain_error(uint,-1),context(protobufs:uint32_codes/2,_))).
                    error(domain_error(not_less_than_zero,-1),context(protobufs:uint32_codes/2,_))).

test(uint64_codes, condition(gmp)) :-
    test_numbers(Numbers),
    round_trip_uint64(Numbers.max_unsigned64, [0xff,0xff,0xff,0xff,0xff,0xff,0xff,0xff], Numbers.max_unsigned64),
    protobufs:uint64_int64(MinSigned64, Numbers.min_signed64),
    round_trip_uint64(MinSigned64, [0,0,0,0,0,0,0,0x80], Numbers.max_signed64_plus1).

test(uint32_int32, condition(gmp)) :-
    test_numbers(Numbers),
    round_trip_uint32_int32(0, 0),
    round_trip_uint32_int32(1, 1),
    round_trip_uint32_int32(Numbers.max_signed32, Numbers.max_signed32),
    round_trip_uint32_int32(0x80000000, -2147483648),
    round_trip_uint32_int32(0xffffffff, -1),
    round_trip_uint32_int32(0xfffffffe, -2).

test(uint32_int32_e1, condition(gmp)) :-
    test_value(max_unsigned32_plus1, V),
    check_exception(protobufs:uint32_int32(V, _),
                    error(domain_error('32_bit_integer',V),context(protobufs:uint32_int32/2,_))).

test(uint32_int32_e2,
     [ condition(gmp)
       % , fixme('gets representation_error(int)')
     ]) :-
    test_value(max_signed32_plus1, V),
    check_exception(protobufs:uint32_int32(_, V),
                    % error(domain_error(int,V),context(protobufs:uint32_int32/2,_))).
                    error(representation_error(int(V)),context(protobufs:uint32_int32/2,_))).

test(uint32_int32_e3,
     [ condition(gmp)
       % , fixme('gets representation_error')
     ]) :-
    test_value(min_signed32_minus1, V),
    check_exception(protobufs:uint32_int32(_, V),
                    % error(domain_error(int,V),context(protobufs:uint32_int32/2,_)))
                    error(representation_error(int(V)),context(protobufs:uint32_int32/2,_))).

test(int64_float64, condition(gmp)) :-
    % Not all bit patterns are normalized floating point, so we can't test, e.g. 0xffffffffffffffff;
    % instead, we use the min and max floating point values, plus a few others.
    prolog_flag(float_max, PosFloatMax),
    prolog_flag(float_min, PosFloatMin),
    NegFloatMax is - PosFloatMax,
    NegFloatMin is - PosFloatMin,
    % PosFloatMax:  1.7976931348623157e+308: [255, 255, 255, 255, 255, 255, 239, 127]
    % NegFloatMax: -1.7976931348623157e+308: [255, 255, 255, 255, 255, 255, 239, 255]
    % PosFloatMin:  2.2250738585072014e-308: [0, 0, 0, 0, 0, 0, 16, 0]
    % NegFloatMin: -2.2250738585072014e-308: [0, 0, 0, 0, 0, 0, 16, 128]
    round_trip_int64_float64(0.0),
    round_trip_int64_float64(1.0),
    round_trip_int64_float64(-1.0),
    round_trip_int64_float64(1234567890.0),
    round_trip_int64_float64(-987654321.5),
    round_trip_int64_float64(PosFloatMax),
    round_trip_int64_float64(PosFloatMin),
    round_trip_int64_float64(NegFloatMax),
    round_trip_int64_float64(NegFloatMin).

test(int32_float32) :- % , [blocked("equality tests fail due to float32 precision")]) :-
    % See comments with test(int64_float64).
    % https://softwareengineering.stackexchange.com/questions/294269/how-to-calculate-min-max-values-of-floating-point-numbers
    % PosFloatMax = 1.8e38,  % TODO: get the real value - ? protobufs:float32_codes(F, [255,255,255,126]).
    % PosFloatMin = 1.8e-38, % TODO: get the real value - ?                            [255,255,255,0]
    % NegFloatMax is - PosFloatMax,
    % NegFloatMin is - PosFloatMin,
    % TODO: the following require an "epsilon" test for the round-trip.
    %       round_trip_int32_float32(PosFloatMax),
    %       round_trip_int32_float32(PosFloatMin),
    %       round_trip_int32_float32(NegFloatMax),
    %       round_trip_int32_float32(NegFloatMin),
    round_trip_int32_float32(0.0),
    round_trip_int32_float32(1.0),
    round_trip_int32_float32(-1.0),
    round_trip_int32_float32(12345.0),
    round_trip_int32_float32(-98765.5),
    round_trip_int32_float32(1.0e10).

:- end_tests(codes).

:- begin_tests(zigzag).

round_trip_zigzag(Original, Encoded) :-
    protobufs:int64_zigzag(Original, ComputedEncoded),
    assertion(ComputedEncoded == Encoded),
    protobufs:int64_zigzag(ComputedOriginal, Encoded),
    assertion(ComputedOriginal == Original).

% Examples from https://developers.google.com/protocol-buffers/docs/encoding#types
test(zigzag, condition(gmp)) :-
    test_numbers(Numbers),
    round_trip_zigzag(0, 0),
    round_trip_zigzag(-1, 1),
    round_trip_zigzag(1, 2),
    round_trip_zigzag(2147483647, 4294967294),
    round_trip_zigzag(-2147483648, 4294967295),
    % 64-bit: 0x7fffffffffffffff
    round_trip_zigzag(Numbers.max_signed64, 18446744073709551614),
    round_trip_zigzag(Numbers.min_signed64, 18446744073709551615).

test(zigzag_e1, [error(instantiation_error,context(protobufs:int64_zigzag/2,_))]) :-
    protobufs:int64_zigzag(_, _).

test(zigzag_e2, [ condition(gmp)
                  % , fixme('gets representation_error'),
     ]) :-
    test_value(max_signed64_plus1, V),
    check_exception(protobufs:int64_zigzag(V, _),
                    % error(domain_error(int64_t,V),context(protobufs:int64_zigzag/2,_))).
                    error(representation_error(int64_t(V)),context(protobufs:int64_zigzag/2,_))).

test(zigzag_e3,
     [ condition(gmp)
       % fixme('gets representation_error')
     ]) :-
    test_value(max_unsigned64_plus1, V),
    check_exception(protobufs:int64_zigzag(_, V),
                    % domain_error(uint64_t,V),context(protobufs:int64_zigzag/2,_)))
                    error(representation_error(uint64_t(V)),context(protobufs:int64_zigzag/2,_))).

test(zigzag_e4, [error(type_error(integer,'123'),context(protobufs:int64_zigzag/2,_))]) :-
    protobufs:int64_zigzag('123', _).

test(zigzag_e4, [error(type_error(integer,'666'),context(protobufs:int64_zigzag/2,_))]) :-
    protobufs:int64_zigzag(_, '666').

:- end_tests(zigzag).

:- begin_tests(coerce).

round_trip_uint64_int64(Uint64, Int64) :-
    protobufs:uint64_int64(Uint64, ComputedInt64),
    assertion(ComputedInt64 == Int64),
    protobufs:uint64_int64(ComputedUint64, Int64),
    assertion(ComputedUint64 == Uint64).

test(coerce, condition(gmp)) :-
    test_numbers(Numbers),
    round_trip_uint64_int64(0, 0),
    round_trip_uint64_int64(Numbers.max_unsigned64, -1),
    round_trip_uint64_int64(Numbers.max_signed64, Numbers.max_signed64),
    round_trip_uint64_int64(12345, 12345),
    round_trip_uint64_int64(12345678, 12345678),
    round_trip_uint64_int64(18446744073621897295, -87654321). % 0xfffffffffac6804f

test(coerce_e1, [error(instantiation_error,context(protobufs:uint64_int64/2,_))]) :-
    protobufs:uint64_int64(_, _).

test(coerce_e2,
     [ condition(gmp),
       error(domain_error(not_less_than_zero,-1),context(protobufs:uint64_int64/2,_))
     ]) :-
    test_value(min_unsigned64_minus1, V),
    protobufs:uint64_int64(V, _).

test(coerce_e3,
     [ condition(gmp)
       % ,fixme('gets representation_error')
     ]) :-
    test_value(max_unsigned64_plus1, V),
    check_exception(protobufs:uint64_int64(V, _),
                    % error(type_error(uint64_t,V),context(protobufs:uint64_int64/2,_))).
                    error(representation_error(uint64_t(V)),context(protobufs:uint64_int64/2,_))).

test(coerce_e4,
     [ condition(gmp)
       % , fixme('gets representation_error')
     ]) :-
    test_value(max_signed64_plus1, V),
    check_exception(protobufs:uint64_int64(_, V),
                    % error(type_error(int64_t,V),context(protobufs:uint64_int64/2,_))).
                    error(representation_error(int64_t(V)),context(protobufs:uint64_int64/2,_))).

test(coerce_e5,
     [ condition(gmp)
       % , fixme('gets representation_error')
     ]) :-
    test_value(min_signed64_minus1, V),
    check_exception(protobufs:uint64_int64(_, V),
                    % error(type_error(int64_t,V),context(protobufs:uint64_int64/2,_))).
                    error(representation_error(int64_t(V)),context(protobufs:uint64_int64/2,_))).

test(coerce_e6,
     [ condition(gmp)
       % , fixme('gets representation_error')
     ]) :-
    test_value(max_signed64_plus1, V),
    check_exception(protobufs:uint64_int64(_, V),
                    % error(type_error(int64_t,V),context(protobufs:uint64_int64/2,_))).
                    error(representation_error(int64_t(V)),context(protobufs:uint64_int64/2,_))).

test(coerce_e7, [error(type_error(integer,'666'),context(protobufs:uint64_int64/2,_))]) :-
    protobufs:uint64_int64('666', _).

test(coerce_e8, [error(type_error(integer,'999'),context(protobufs:uint64_int64/2,_))]) :-
    protobufs:uint64_int64(_, '999').

:- end_tests(coerce).

:- begin_tests(malformed).

fds_parse(Codes, Term) :-
    protobuf_parse_from_codes(Codes, '.google.protobuf.FileDescriptorSet', Term).

%   empty_fields(+N, -Codes)
%
%   N empty length delimited fields with tag 1.  Each empty field has
%   many interpretations.

empty_fields(N, Codes) :-
    length(L, N),
    maplist(=([10,0]), L),
    append(L, Codes).

%   nested(+N, +Tag, +Inner, -Codes)
%
%   Wrap Inner N times in a length delimited field with Tag.

nested(0, _, Codes, Codes) :- !.
nested(N, Tag, Inner, Codes) :-
    N1 is N-1,
    nested(N1, Tag, Inner, Codes1),
    length(Codes1, Len),
    phrase(protobufs:protobuf_var_int(Len), LenCodes),
    append([Tag|LenCodes], Codes1, Codes).

%   deep_fds(+N, -Codes)
%
%   A FileDescriptorSet with a FileDescriptorProto with a DescriptorProto
%   with N nested DescriptorProto messages (nested_type, tag 3).

deep_fds(N, Codes) :-
    nested(N, 26, [], C0),
    nested(1, 34, C0, C1),
    nested(1, 10, C1, Codes).

test(bad_tail, fail) :-
    empty_fields(40, Codes0),
    append(Codes0, [7], Codes),         % 7: invalid wire type
    fds_parse(Codes, _).
test(huge_length, fail) :-
    fds_parse([10,255,255,255,255,255,255,255,255,1], _).
test(long_varint, fail) :-
    length(L, 1000),
    maplist(=(255), L),
    append([8|L], [1], Codes),
    fds_parse(Codes, _).
test(varint_10, X == 0xffffffffffffffff) :-
    phrase(protobufs:protobuf_var_int(X), [255,255,255,255,255,255,255,255,255,1]).
test(varint_11, fail) :-
    phrase(protobufs:protobuf_var_int(_), [255,255,255,255,255,255,255,255,255,255,1]).
test(varint_10_overflow, fail) :-       % 10th byte may only be 0 or 1
    phrase(protobufs:protobuf_var_int(_), [255,255,255,255,255,255,255,255,255,2]).
test(varint_10_zero, X == 0x7fffffffffffffff) :-
    phrase(protobufs:protobuf_var_int(X), [255,255,255,255,255,255,255,255,255,0]).

% two tests from the protobufs.pl comments.
test(varint_encode_300, S == [172,2]) :-
    phrase(protobufs:protobuf_var_int(300), S).
test(varint_decode_300, A == 300) :-
    phrase(protobufs:protobuf_var_int(A), [172,2]).

test(nested_ok) :-
    deep_fds(98, Codes),
    fds_parse(Codes, _).
test(nested_deep, error(resource_error(protobuf_max_depth(100)))) :-
    deep_fds(99, Codes),
    fds_parse(Codes, _).
test(many_repeated, Len == 20000) :-
    empty_fields(20000, Codes),
    fds_parse(Codes, Term),
    length(Term.file, Len).
test(interleaved_repeated, Deps == ["a","b","c"]) :-
    % FileDescriptorProto: name = 1, dependency = 3 (repeated)
    Codes = [26,1,0'a, 10,1,0'x, 26,1,0'b, 10,1,0'y, 26,1,0'c],
    protobuf_parse_from_codes(Codes, '.google.protobuf.FileDescriptorProto', Term),
    Deps = Term.dependency,
    assertion(Term.name == "y").

:- end_tests(malformed).

:- begin_tests(varint_range).

uo_serialize(Value, Codes) :-
    T = '.google.protobuf.UninterpretedOption',
    protobuf_serialize_to_codes(T{positive_int_value:Value}, T, Codes).

fd_number(Number, Codes) :-
    T = '.google.protobuf.FieldDescriptorProto',
    (   nonvar(Number)
    ->  protobuf_serialize_to_codes(T{number:Number}, T, Codes)
    ;   protobuf_parse_from_codes(Codes, T, Term),
        Number = Term.number
    ).

test(uint64_negative, error(domain_error(nonneg, -5))) :-
    uo_serialize(-5, _).
test(uint64_max, Codes == [32,255,255,255,255,255,255,255,255,255,1]) :-
    uo_serialize(0xffffffffffffffff, Codes).
test(uint64_overflow, error(representation_error(uint64_t(_)))) :-
    uo_serialize(0x10000000000000000, _).
test(template_negative, error(domain_error(nonneg, -3))) :-
    protobuf_message(protobuf([unsigned(1,-3)]), _).
test(int32_negative, Codes == [24,255,255,255,255,255,255,255,255,255,1]) :-
    fd_number(-1, Codes).
test(int32_negative_read, N == -1) :-
    fd_number(N, [24,255,255,255,255,255,255,255,255,255,1]).
test(int32_negative_read_32, N == -1) :-
    fd_number(N, [24,255,255,255,255,15]).
test(int32_overflow, error(representation_error(int(_)))) :-
    fd_number(0x80000000, _).

:- end_tests(varint_range).

:- begin_tests(utf8).

fdp_name(Bytes, Name) :-
    length(Bytes, Len),
    protobuf_parse_from_codes([10,Len|Bytes],
                              '.google.protobuf.FileDescriptorProto', Term),
    Name = Term.name.

invalid_utf8([0xff]).                   % never valid
invalid_utf8([0x80]).                   % stray continuation byte
invalid_utf8([0xc0,0x80]).              % overlong NUL
invalid_utf8([0xe0,0x9f,0xbf]).         % overlong 3-byte
invalid_utf8([0xed,0xa0,0x80]).         % surrogate
invalid_utf8([0xf4,0x90,0x80,0x80]).    % > 0x10ffff
invalid_utf8([0xe2,0x82]).              % truncated
invalid_utf8([0x41,0xc3]).              % truncated at end

test(invalid, [forall(invalid_utf8(Bytes)), error(syntax_error(illegal_utf8_sequence))]) :-
    fdp_name(Bytes, _).
test(valid, Name == "A\u00E9\u20AC\U0001F600\uFFFF") :-
    fdp_name([0x41, 0xc3,0xa9, 0xe2,0x82,0xac, 0xf0,0x9f,0x98,0x80,
              0xef,0xbf,0xbf], Name).
test(roundtrip, Name == "A\u00E9\U0001F600") :-
    T = '.google.protobuf.FileDescriptorProto',
    protobuf_serialize_to_codes(T{name:"A\u00E9\U0001F600"}, T, Codes),
    assertion(Codes == [10,7,0x41,0xc3,0xa9,0xf0,0x9f,0x98,0x80]),
    protobuf_parse_from_codes(Codes, T, Term),
    Name = Term.name.
test(template_invalid, fail) :-
    protobuf_message(protobuf([utf8_codes(1, _)]), [10,2,0xc0,0x80]).
test(template_surrogate, error(type_error(character_code, 0xd800))) :-
    protobuf_message(protobuf([utf8_codes(1, [0xd800])]), _).

:- end_tests(utf8).

:- begin_tests(unknown_fields).

%   FileDescriptorProto has no field 99

fdp(Codes, Term) :-
    protobuf_parse_from_codes(Codes,
                              '.google.protobuf.FileDescriptorProto', Term).

test(varint, [blocked('awaiting change to unknown fields handling'), Name == "a"]) :-
    fdp([152,6,5, 10,1,0'a], Term),
    Name = Term.name.
test(fixed_and_length_delimited, [blocked('awaiting change to unknown fields handling'), Name == "a"]) :-
    fdp([10,1,0'a, 153,6,1,2,3,4,5,6,7,8, 157,6,1,2,3,4, 154,6,2,0'h,0'i],
        Term),
    Name = Term.name.
test(nested, [blocked('awaiting change to unknown fields handling'), Name == "M"]) :-
    fdp([34,6, 10,1,0'M, 152,6,5], Term),
    [Message] = Term.message_type,
    Name = Message.name.
test(field_number_zero, [blocked('awaiting change to unknown fields handling'), error(representation_error(_))]) :-
    fdp([0,0], _).
test(unknown_message_type, [blocked('awaiting change to unknown fields handling'), error(representation_error(_))]) :-
    protobuf_parse_from_codes([8,1], '.no.such.Message', _).

:- end_tests(unknown_fields).

:- begin_tests(packed_wire_format).

public_dependency(Codes, Values) :-
    protobuf_parse_from_codes(Codes,
                              '.google.protobuf.FileDescriptorProto', Term),
    Values = Term.public_dependency.

location_path(Codes, Values) :-
    protobuf_parse_from_codes(Codes,
                              '.google.protobuf.SourceCodeInfo.Location', Term),
    Values = Term.path.

test(unpacked_as_declared, Values == [1,2]) :-
    public_dependency([80,1,80,2], Values).
test(packed_into_unpacked, Values == [1,2]) :-
    public_dependency([82,2,1,2], Values).
test(mixed_into_unpacked, Values == [1,2,3,4]) :-
    public_dependency([80,1,82,2,2,3,80,4], Values).
test(packed_as_declared, Values == [1,2]) :-
    location_path([10,2,1,2], Values).
test(unpacked_into_packed, Values == [1,2]) :-
    location_path([8,1,8,2], Values).
test(mixed_into_packed, Values == [1,2,3,4]) :-
    location_path([8,1,10,2,2,3,8,4], Values).

:- end_tests(packed_wire_format).

%%% Varint encoding vectors (originally generated by Gemini) %%%
%   There may be some duplication with other tests above.

:- begin_tests(protobuf_varint).

varint(N, Codes) :-
    phrase(protobufs:protobuf_var_int(N), Codes).

% --- 1. Unsigned Boundary Vectors ---

uvarint_vector(0,                    [0x00]).
uvarint_vector(1,                    [0x01]).
uvarint_vector(127,                  [0x7F]).
uvarint_vector(128,                  [0x80, 0x01]).
uvarint_vector(150,                  [0x96, 0x01]).
uvarint_vector(16383,                [0xFF, 0x7F]).
uvarint_vector(16384,                [0x80, 0x80, 0x01]).
uvarint_vector(2147483647,           [0xFF, 0xFF, 0xFF, 0xFF, 0x07]).
uvarint_vector(4294967295,           [0xFF, 0xFF, 0xFF, 0xFF, 0x0F]).
uvarint_vector(9223372036854775807,  [0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
                                      0xFF, 0xFF, 0xFF, 0x7F]).
uvarint_vector(18446744073709551615, [0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
                                      0xFF, 0xFF, 0xFF, 0xFF, 0x01]).

test(uvarint_encode, [forall(uvarint_vector(N, Expected)), Codes == Expected]) :-
    varint(N, Codes).
test(uvarint_decode, [forall(uvarint_vector(Expected, Codes)), N == Expected]) :-
    varint(N, Codes).

% --- 2. Stream Remainder Handling ---

test(uvarint_trailing_bytes_preserved, [N, Rest] == [150, [0xAA, 0xBB]]) :-
    phrase(protobufs:protobuf_var_int(N), [0x96, 0x01, 0xAA, 0xBB], Rest).

% --- 3. Signed Two's Complement & ZigZag Vectors ---

svarint_vector(-1,          [0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
                             0xFF, 0xFF, 0xFF, 0xFF, 0x01]).
svarint_vector(-2147483648, [0x80, 0x80, 0x80, 0x80, 0xF8,
                             0xFF, 0xFF, 0xFF, 0xFF, 0x01]).

test(svarint_encode, [forall(svarint_vector(N, Expected)),
                      Codes == [0x08|Expected]]) :-
    protobuf_message(protobuf([signed64(1, N)]), Codes).
test(svarint_decode, [forall(svarint_vector(Expected, Codes)), N == Expected]) :-
    protobuf_message(protobuf([signed64(1, N)]), [0x08|Codes]).

zigzag_vector(0, 0).
zigzag_vector(-1, 1).
zigzag_vector(1, 2).
zigzag_vector(-2, 3).
zigzag_vector(-2147483648, 4294967295).

test(zigzag_encode, [forall(zigzag_vector(N, Expected)), Z == Expected]) :-
    protobufs:int64_zigzag(N, Z).
test(zigzag_decode, [forall(zigzag_vector(Expected, Z)), N == Expected]) :-
    protobufs:int64_zigzag(N, Z).

% --- 4. Malformed Inputs & Edge Cases ---

test(error_empty_input, fail) :-
    varint(_, []).
test(error_truncated_continuation, fail) :-
    varint(_, [0x80, 0x80]).
test(error_exceeds_10_bytes, fail) :-
    varint(_, [0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x01]).
test(error_10th_byte_upper_bits_set, fail) :-
    varint(_, [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x02]).
test(non_canonical_overlong_zero, N == 0) :-
    % Standard Protobuf accepts overlong encodings unless strict mode is enforced
    varint(N, [0x80, 0x00]).
test(error_encode_negative, error(domain_error(nonneg, -1))) :-
    varint(-1, _).
test(error_encode_too_large, error(representation_error(uint64_t(N)))) :-
    N is 1<<64,
    varint(N, _).

:- end_tests(protobuf_varint).

end_of_file.
