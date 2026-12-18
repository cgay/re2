Module: re2-impl
Synopsis: A Pike VM: simulates the program's NFA in time linear in the input.
Copyright: See LICENSE file in this distribution.

// The VM keeps an ordered list of threads, highest priority first. Each step
// consumes one character, advancing every thread in lockstep, so matching is
// O(size of program * size of input) with no backtracking. Thread order
// encodes leftmost-first (Perl-like) preference: when a thread reaches a match
// instruction, all lower priority threads are dropped.

// A sparse set of program counters, with the capture slots of each thread.
// Membership testing, insertion and clearing are all O(1).
define sealed class <thread-list> (<object>)
  constant slot list-sparse :: <simple-object-vector>, required-init-keyword: sparse:;
  constant slot list-pcs :: <simple-object-vector>, required-init-keyword: pcs:;
  constant slot list-caps :: <simple-object-vector>, required-init-keyword: caps:;
  slot list-size :: <integer> = 0;
end class;

define function make-thread-list (n :: <integer>) => (list :: <thread-list>)
  make(<thread-list>,
       sparse: make(<simple-object-vector>, size: n, fill: 0),
       pcs: make(<simple-object-vector>, size: n, fill: 0),
       caps: make(<simple-object-vector>, size: n, fill: #f))
end function;

define inline function list-contains?
    (list :: <thread-list>, pc :: <integer>) => (member? :: <boolean>)
  let i :: <integer> = list.list-sparse[pc];
  i < list.list-size & list.list-pcs[i] == pc
end function;

define inline function list-add!
    (list :: <thread-list>, pc :: <integer>) => (index :: <integer>)
  let i :: <integer> = list.list-size;
  list.list-sparse[pc] := i;
  list.list-pcs[i] := pc;
  list.list-size := i + 1;
  i
end function;

define sealed class <vm> (<object>)
  constant slot vm-insts :: <simple-object-vector>, required-init-keyword: insts:;
  constant slot vm-text :: <string>, required-init-keyword: text:;
  constant slot vm-end :: <integer>, required-init-keyword: end:;
end class;

define inline function code-at (text :: <string>, i :: <integer>) => (code :: <integer>)
  as(<integer>, text[i])
end function;

define function assertion-holds?
    (vm :: <vm>, kind :: <integer>, pos :: <integer>) => (holds? :: <boolean>)
  let text = vm.vm-text;
  let epos = vm.vm-end;
  local method word-at? (i :: <integer>) => (word? :: <boolean>)
          i >= 0 & i < epos & word-code?(code-at(text, i))
        end;
  select (kind)
    $assert-begin-text => pos = 0;
    $assert-end-text => pos = epos;
    $assert-begin-line => pos = 0 | code-at(text, pos - 1) = 10;
    $assert-end-line => pos = epos | code-at(text, pos) = 10;
    $assert-word-boundary => word-at?(pos - 1) ~= word-at?(pos);
    $assert-not-word-boundary => word-at?(pos - 1) = word-at?(pos);
  end
end function;

// Add the thread at `pc` to `list`, following empty transitions. Following
// them in order (split's preferred branch first) keeps `list` in priority
// order.
define function add-thread
    (vm :: <vm>, list :: <thread-list>, pc :: <integer>, pos :: <integer>,
     caps :: <simple-object-vector>)
 => ()
  unless (list-contains?(list, pc))
    let i = list-add!(list, pc);
    let inst :: <inst> = vm.vm-insts[pc];
    select (inst.inst-op)
      $op-jmp =>
        add-thread(vm, list, inst.inst-x, pos, caps);
      $op-split =>
        add-thread(vm, list, inst.inst-x, pos, caps);
        add-thread(vm, list, inst.inst-y, pos, caps);
      $op-save =>
        let slot :: <integer> = inst.inst-x;
        if (slot < caps.size)
          let new-caps :: <simple-object-vector> = copy-sequence(caps);
          new-caps[slot] := pos;
          add-thread(vm, list, pc + 1, pos, new-caps);
        else
          add-thread(vm, list, pc + 1, pos, caps);
        end;
      $op-assert =>
        if (assertion-holds?(vm, inst.inst-x, pos))
          add-thread(vm, list, pc + 1, pos, caps);
        end;
      otherwise =>
        // char, class, any, match: wait here for the next step.
        list.list-caps[i] := caps;
    end select;
  end unless;
end function;

// Search `text` between `start` and `epos` for the leftmost-first match of
// `program`. Returns a vector of `slot-count` capture positions (#f for groups
// that didn't participate), or #f if there's no match. Pass a slot-count of 0
// when only a yes/no answer is needed; this avoids all capture bookkeeping and
// the result is then an empty vector. If anchor-start? the match must begin at
// `start`; if anchor-end? it must end at `epos`.
define function pike-vm-search
    (program :: <program>, text :: <string>, start :: <integer>, epos :: <integer>,
     #key anchor-start? :: <boolean>, anchor-end? :: <boolean>,
          slot-count :: <integer> = program.program-slot-count)
 => (caps :: false-or(<simple-object-vector>))
  let insts :: <simple-object-vector> = program.program-insts;
  let vm = make(<vm>, insts: insts, text: text, end: epos);
  let clist = make-thread-list(insts.size);
  let nlist = make-thread-list(insts.size);
  let anchored? = anchor-start? | (program.program-anchored? & start = 0);
  if (program.program-anchored? & start > 0)
    // ^ and \A can only match at position 0.
    #f
  else
    let first-class = program.program-first-class;
    let initial-caps = make(<simple-object-vector>, size: slot-count, fill: #f);
    let matched = #f;
    let pos :: <integer> = start;
    block (done)
      while (#t)
        if (clist.list-size = 0)
          if (matched | (anchored? & pos > start))
            done();
          end;
          if (first-class & ~anchored?)
            // No threads are running; skip text that can't start a match.
            while (pos < epos & ~class-contains?(first-class, code-at(text, pos)))
              pos := pos + 1;
            end;
            if (pos >= epos)
              // first-class is only computed when the empty string can't match.
              done();
            end;
          end;
        end;
        if (~matched & (~anchored? | pos = start))
          // Start a new thread at this position, with lowest priority.
          add-thread(vm, clist, 0, pos, initial-caps);
        end;
        let code :: <integer> = if (pos < epos) code-at(text, pos) else -1 end;
        nlist.list-size := 0;
        block (cut)
          for (i from 0 below clist.list-size)
            let pc :: <integer> = clist.list-pcs[i];
            let inst :: <inst> = insts[pc];
            select (inst.inst-op)
              $op-char =>
                if (code = inst.inst-x)
                  add-thread(vm, nlist, pc + 1, pos + 1, clist.list-caps[i]);
                end;
              $op-class =>
                if (code >= 0 & class-contains?(inst.inst-data, code))
                  add-thread(vm, nlist, pc + 1, pos + 1, clist.list-caps[i]);
                end;
              $op-any =>
                if (code >= 0)
                  add-thread(vm, nlist, pc + 1, pos + 1, clist.list-caps[i]);
                end;
              $op-match =>
                if (~anchor-end? | pos = epos)
                  matched := clist.list-caps[i];
                  // Leftmost-first: lower priority threads can't win.
                  cut();
                end;
              otherwise =>
                #f;
            end select;
          end for;
        end block;
        if (pos >= epos)
          done();
        end;
        let tmp = clist;
        clist := nlist;
        nlist := tmp;
        pos := pos + 1;
      end while;
    end block;
    matched
  end if
end function;
