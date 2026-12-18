Module: re2-test-suite
Synopsis: Tests for the compiler.

define function compile-to-string (pattern :: <string>) => (s :: <string>)
  program-to-string(regex-program(compile-regex(pattern)))
end function;

define test test-compile-program ()
  assert-equal("0. save 0\n1. char a\n2. save 1\n3. match\n",
               compile-to-string("a"));
  assert-equal("0. save 0\n1. split 2, 4\n2. char a\n3. jmp 1\n4. save 1\n5. match\n",
               compile-to-string("a*"));
  assert-equal("0. save 0\n1. split 4, 2\n2. char a\n3. jmp 1\n4. save 1\n5. match\n",
               compile-to-string("a*?"));
  assert-equal("0. save 0\n1. split 2, 4\n2. char a\n3. jmp 5\n4. char b\n5. save 1\n6. match\n",
               compile-to-string("a|b"));
end test;

define test test-program-anchored? ()
  assert-true(program-anchored?(regex-program(compile-regex("^abc"))));
  assert-true(program-anchored?(regex-program(compile-regex("\\Aabc|^d"))));
  assert-false(program-anchored?(regex-program(compile-regex("(?m)^abc"))));
  assert-false(program-anchored?(regex-program(compile-regex("^a|b"))));
end test;

define test test-program-first-class ()
  let fc = program-first-class(regex-program(compile-regex("abc|d+|[xy]z")));
  assert-true(fc);
  assert-true(class-contains?(fc, as(<integer>, 'a')));
  assert-true(class-contains?(fc, as(<integer>, 'd')));
  assert-true(class-contains?(fc, as(<integer>, 'y')));
  assert-false(class-contains?(fc, as(<integer>, 'b')));
  assert-false(program-first-class(regex-program(compile-regex("a*"))));
  assert-false(program-first-class(regex-program(compile-regex("(?s).b"))));
  assert-false(program-first-class(regex-program(compile-regex("\\bx"))));
end test;
