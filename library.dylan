Module: dylan-user
Synopsis: Regular expressions with RE2 semantics: linear-time matching, no backtracking.
Copyright: See LICENSE file in this distribution.

define library re2
  use common-dylan;
  export
    re2,
    re2-impl;
end library;

// The public API.
define module re2
  create
    <regex-error>,
    regex-error-pattern,
    regex-error-position;
end module;

// The implementation. Exported so that tests (and the curious) can get at
// the parser, compiler and VM.
define module re2-impl
  use common-dylan;
  use re2;
  use simple-format;
  export
    // Character classes
    <char-class>,
    make-char-class,
    char-class-from-bounds,
    class-contains?,
    class-pairs,
    negate-char-class,
    union-char-classes,
    fold-char-class,
    $max-code-point,

    // Parser
    <node>,
    parse-regex,
    node-to-string,
    $flag-case-insensitive,
    $flag-multiline,
    $flag-dot-all,
    $flag-ungreedy,
    $flag-literal,

    // Compiler and VM
    <program>,
    compile-program,
    program-to-string,
    program-anchored?,
    program-first-class,
    pike-vm-search;
end module;
