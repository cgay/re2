Module: re2-impl
Synopsis: Compile a syntax tree into a program for the Pike VM.
Copyright: See LICENSE file in this distribution.

// Opcodes. Instructions other than split, jmp and fail continue at pc + 1.
define constant $op-char   = 0;  // match code point inst-x
define constant $op-class  = 1;  // match a code point in inst-data (a <char-class>)
define constant $op-any    = 2;  // match any code point
define constant $op-split  = 3;  // fork: continue at inst-x (preferred) and inst-y
define constant $op-jmp    = 4;  // continue at inst-x
define constant $op-save   = 5;  // record the current position in capture slot inst-x
define constant $op-assert = 6;  // continue only if assertion inst-x holds here
define constant $op-match  = 7;  // success
define constant $op-fail   = 8;  // this thread dies

// Programs larger than this are rejected, bounding memory use per match.
define constant $max-program-size = 200000;

define sealed class <inst> (<object>)
  constant slot inst-op :: <integer>, required-init-keyword: op:;
  slot inst-x :: <integer> = 0, init-keyword: x:;
  slot inst-y :: <integer> = 0, init-keyword: y:;
  constant slot inst-data = #f, init-keyword: data:;
end class;

define sealed class <program> (<object>)
  constant slot program-insts :: <simple-object-vector>,
    required-init-keyword: insts:;
  // Number of capture slots: 2 * (number of groups + 1).
  constant slot program-slot-count :: <integer>,
    required-init-keyword: slot-count:;
  // True if every match must begin at the start of the text (pattern starts
  // with ^ or \A outside of multi-line mode).
  constant slot program-anchored? :: <boolean>,
    required-init-keyword: anchored?:;
  // If not #f, a <char-class> containing every code point that can start a
  // match. Used to skip quickly over text that can't match.
  constant slot program-first-class :: false-or(<char-class>),
    required-init-keyword: first-class:;
end class;

define sealed class <compiler> (<object>)
  constant slot compiler-pattern :: <string>, required-init-keyword: pattern:;
  constant slot compiler-insts :: <stretchy-vector> = make(<stretchy-vector>);
end class;

define function emit
    (c :: <compiler>, op :: <integer>, #key x :: <integer> = 0, y :: <integer> = 0, data = #f)
 => (pc :: <integer>)
  let insts = c.compiler-insts;
  let pc = insts.size;
  if (pc >= $max-program-size)
    regex-error(c.compiler-pattern, #f, "pattern too large: compiled program exceeds %d instructions",
                $max-program-size);
  end;
  add!(insts, make(<inst>, op: op, x: x, y: y, data: data));
  pc
end function;

define inline function current-pc (c :: <compiler>) => (pc :: <integer>)
  c.compiler-insts.size
end function;

// Emit a split whose preferred branch is the next instruction if greedy?, and
// whose other branch is patched later with patch-split-exit.
define function emit-split (c :: <compiler>, greedy? :: <boolean>) => (pc :: <integer>)
  let pc = emit(c, $op-split);
  patch-split-body(c, pc, pc + 1, greedy?);
  pc
end function;

define function patch-split-body
    (c :: <compiler>, pc :: <integer>, target :: <integer>, greedy? :: <boolean>) => ()
  let inst :: <inst> = c.compiler-insts[pc];
  if (greedy?) inst.inst-x := target else inst.inst-y := target end;
end function;

define function patch-split-exit
    (c :: <compiler>, pc :: <integer>, target :: <integer>, greedy? :: <boolean>) => ()
  let inst :: <inst> = c.compiler-insts[pc];
  if (greedy?) inst.inst-y := target else inst.inst-x := target end;
end function;

define generic compile-node (c :: <compiler>, node :: <node>) => ();

define method compile-node (c :: <compiler>, node :: <literal-node>) => ()
  emit(c, $op-char, x: node.literal-code);
end method;

define method compile-node (c :: <compiler>, node :: <class-node>) => ()
  let cc = node.node-class;
  let code = class-singleton(cc);
  case
    class-full?(cc) => emit(c, $op-any);
    class-empty?(cc) => emit(c, $op-fail);
    code => emit(c, $op-char, x: code);
    otherwise => emit(c, $op-class, data: cc);
  end;
end method;

define method compile-node (c :: <compiler>, node :: <assert-node>) => ()
  emit(c, $op-assert, x: node.assert-kind);
end method;

define method compile-node (c :: <compiler>, node :: <empty-node>) => ()
end method;

define method compile-node (c :: <compiler>, node :: <capture-node>) => ()
  emit(c, $op-save, x: 2 * node.capture-index);
  compile-node(c, node.capture-sub);
  emit(c, $op-save, x: 2 * node.capture-index + 1);
end method;

define method compile-node (c :: <compiler>, node :: <concat-node>) => ()
  for (sub in node.node-subs)
    compile-node(c, sub);
  end;
end method;

//     split L1, L2
// L1: <sub 1>
//     jmp END
// L2: split L3, L4
// L3: <sub 2>
//     jmp END
// L4: <sub 3>
// END:
define method compile-node (c :: <compiler>, node :: <alternate-node>) => ()
  let subs = node.node-subs;
  let jumps = make(<stretchy-vector>);
  for (i from 0 below subs.size - 1)
    let split = emit-split(c, #t);
    compile-node(c, subs[i]);
    add!(jumps, emit(c, $op-jmp));
    patch-split-exit(c, split, current-pc(c), #t);
  end;
  compile-node(c, subs[subs.size - 1]);
  let end-pc = current-pc(c);
  for (pc in jumps)
    c.compiler-insts[pc].inst-x := end-pc;
  end;
end method;

// x{n,m} is expanded into n copies of x followed by m - n nested optional
// copies: x{2,4} => xx(x(x)?)?. x{n,} is expanded to n - 1 copies of x
// followed by x+ (or just x* when n = 0).
define method compile-node (c :: <compiler>, node :: <repeat-node>) => ()
  let sub = node.repeat-sub;
  let lo = node.repeat-min;
  let hi = node.repeat-max;
  let greedy? = node.repeat-greedy?;
  if (~hi)
    if (lo = 0 & node-nullable?(sub))
      // As in RE2, compile x* as (x+)? when x can match the empty string;
      // a single loop doesn't give the right priorities to the empty
      // iterations, which affects submatch positions. E.g. (a*)* on "b"
      // must set group 1 to "".
      let split = emit-split(c, greedy?);
      compile-plus(c, sub, greedy?);
      patch-split-exit(c, split, current-pc(c), greedy?);
    elseif (lo = 0)
      // L1: split L2, L3
      // L2: <sub>
      //     jmp L1
      // L3:
      let split = emit-split(c, greedy?);
      compile-node(c, sub);
      emit(c, $op-jmp, x: split);
      patch-split-exit(c, split, current-pc(c), greedy?);
    else
      for (i from 0 below lo - 1)
        compile-node(c, sub);
      end;
      compile-plus(c, sub, greedy?);
    end;
  else
    for (i from 0 below lo)
      compile-node(c, sub);
    end;
    let splits = make(<stretchy-vector>);
    for (i from lo below hi)
      add!(splits, emit-split(c, greedy?));
      compile-node(c, sub);
    end;
    let end-pc = current-pc(c);
    for (pc in splits)
      patch-split-exit(c, pc, end-pc, greedy?);
    end;
  end;
end method;

// L1: <sub>
//     split L1, L2
// L2:
define function compile-plus (c :: <compiler>, sub :: <node>, greedy? :: <boolean>) => ()
  let body = current-pc(c);
  compile-node(c, sub);
  let split = emit(c, $op-split);
  patch-split-body(c, split, body, greedy?);
  patch-split-exit(c, split, split + 1, greedy?);
end function;

// True if node can match the empty string.
define function node-nullable? (node :: <node>) => (nullable? :: <boolean>)
  select (node by instance?)
    <literal-node>, <class-node> => #f;
    <assert-node>, <empty-node> => #t;
    <capture-node> => node-nullable?(node.capture-sub);
    <concat-node> => every?(node-nullable?, node.node-subs);
    <alternate-node> => any?(node-nullable?, node.node-subs);
    <repeat-node> => node.repeat-min = 0 | node-nullable?(node.repeat-sub);
  end
end function;

// Compile a syntax tree into a program. The program is wrapped in
// save 0 ... save 1, match so that slots 0 and 1 hold the overall match.
define function compile-program
    (pattern :: <string>, node :: <node>, group-count :: <integer>)
 => (program :: <program>)
  let c = make(<compiler>, pattern: pattern);
  emit(c, $op-save, x: 0);
  compile-node(c, node);
  emit(c, $op-save, x: 1);
  emit(c, $op-match);
  let insts = as(<simple-object-vector>, c.compiler-insts);
  make(<program>,
       insts: insts,
       slot-count: 2 * (group-count + 1),
       anchored?: node-anchored?(node),
       first-class: compute-first-class(insts))
end function;

// True if every match of node must start at the beginning of the text.
define function node-anchored? (node :: <node>) => (anchored? :: <boolean>)
  select (node by instance?)
    <assert-node> => node.assert-kind = $assert-begin-text;
    <concat-node> => node.node-subs.size > 0 & node-anchored?(node.node-subs[0]);
    <capture-node> => node-anchored?(node.capture-sub);
    <alternate-node> => every?(node-anchored?, node.node-subs);
    <repeat-node> => node.repeat-min > 0 & node-anchored?(node.repeat-sub);
    otherwise => #f;
  end
end function;

// Compute the set of code points that can begin a match, by following empty
// transitions from the start of the program. Returns #f if the program can
// reach an assertion or a match without consuming input, or if any code point
// can start a match, because then the set is of no use for skipping input.
define function compute-first-class
    (insts :: <simple-object-vector>) => (cc :: false-or(<char-class>))
  let visited = make(<simple-object-vector>, size: insts.size, fill: #f);
  let pairs = make(<stretchy-vector>);
  block (return)
    local method walk (pc :: <integer>)
            unless (visited[pc])
              visited[pc] := #t;
              let inst :: <inst> = insts[pc];
              select (inst.inst-op)
                $op-char =>
                  add!(pairs, pair(inst.inst-x, inst.inst-x));
                $op-class =>
                  for (r in class-pairs(inst.inst-data)) add!(pairs, r) end;
                $op-any, $op-assert, $op-match =>
                  return(#f);
                $op-split =>
                  walk(inst.inst-x);
                  walk(inst.inst-y);
                $op-jmp =>
                  walk(inst.inst-x);
                $op-save =>
                  walk(pc + 1);
                $op-fail =>
                  #f;
              end select;
            end unless;
          end method;
    walk(0);
    let cc = make-char-class(pairs);
    if (class-full?(cc)) #f else cc end
  end block
end function;

// Return a human readable listing of a program, for debugging and tests.
define function program-to-string (program :: <program>) => (s :: <string>)
  let lines = make(<stretchy-vector>);
  for (inst :: <inst> in program.program-insts, pc from 0)
    add!(lines,
         format-to-string("%d. %s\n", pc,
                          select (inst.inst-op)
                            $op-char => format-to-string("char %s", code-to-string(inst.inst-x));
                            $op-class =>
                              format-to-string("class %s",
                                               node-to-string(make(<class-node>, class: inst.inst-data)));
                            $op-any => "any";
                            $op-split => format-to-string("split %d, %d", inst.inst-x, inst.inst-y);
                            $op-jmp => format-to-string("jmp %d", inst.inst-x);
                            $op-save => format-to-string("save %d", inst.inst-x);
                            $op-assert => format-to-string("assert %d", inst.inst-x);
                            $op-match => "match";
                            $op-fail => "fail";
                          end));
  end;
  join-strings(lines)
end function;
