  (func $int (param $v (ref eq)) (result i32)
    (i31.get_s (ref.cast (ref i31) (local.get $v))))

  (func $string (param $v (ref eq)) (result (ref $bytes))
    (ref.cast (ref $bytes) (local.get $v)))
  (func $field (param $block (ref eq)) (param $i i32) (result (ref eq))
    (array.get $block (ref.cast (ref $block) (local.get $block))
      (i32.add (local.get $i) (i32.const 1))))

  (func $set_field (param $block (ref eq)) (param $i i32) (param $v (ref eq))
    (array.set $block (ref.cast (ref $block) (local.get $block))
      (i32.add (local.get $i) (i32.const 1)) (local.get $v)))

  (func $int_field (param $block (ref eq)) (param $i i32) (result i32)
    (return_call $int (call $field (local.get $block) (local.get $i))))

  (func $set_int_field (param $block (ref eq)) (param $i i32) (param $v i32)
    (call $set_field (local.get $block) (local.get $i)
      (ref.i31 (local.get $v))))

  (func $short (param $table (ref eq)) (param $n i32) (result i32)
    (local $s (ref $bytes))
    (local.set $s (call $string (local.get $table)))
    (local.set $n (i32.shl (local.get $n) (i32.const 1)))
    (i32.or (array.get_u $bytes (local.get $s) (local.get $n))
      (i32.shl
        (array.get_s $bytes (local.get $s)
          (i32.add (local.get $n) (i32.const 1)))
        (i32.const 8))))

  (func $lex_lookup (param $tables (ref eq)) (param $table i32) (param $n i32)
    (result i32)
    (return_call $short (call $field (local.get $tables) (local.get $table))
      (local.get $n)))

  (func $lex_lookup_code (param $tables (ref eq)) (param $table i32) (param $n i32)
    (result i32)
    (i32.and
      (call $lex_lookup (local.get $tables) (local.get $table) (local.get $n))
      (i32.const 0xffff)))

  (func $run_code (param $code (ref eq)) (param $pc i32) (param $mem (ref eq))
    (param $pos i32)
    (local $s (ref $bytes)) (local $dst i32) (local $src i32)
    (local.set $s (call $string (local.get $code)))
    (loop $next
      (local.set $dst (array.get_u $bytes (local.get $s) (local.get $pc)))
      (if (i32.eq (local.get $dst) (i32.const 255)) (then (return)))
      (local.set $src
        (array.get_u $bytes (local.get $s)
          (i32.add (local.get $pc) (i32.const 1))))
      (call $set_field (local.get $mem) (local.get $dst)
        (if (result (ref eq)) (i32.eq (local.get $src) (i32.const 255))
          (then (ref.i31 (local.get $pos)))
          (else (call $field (local.get $mem) (local.get $src)))))
      (local.set $pc (i32.add (local.get $pc) (i32.const 2)))
      (br $next)))

  (func $lex_engine (param $tables (ref eq)) (param $start (ref eq))
    (param $lexbuf (ref eq)) (param $with_mem i32) (result (ref eq))
    (local $state i32) (local $previous i32) (local $base i32)
    (local $action i32) (local $c i32) (local $pc i32)
    (local.set $state (call $int (local.get $start)))
    (if (i32.ge_s (local.get $state) (i32.const 0))
      (then
        (call $set_field (local.get $lexbuf) (i32.const 4)
          (call $field (local.get $lexbuf) (i32.const 5)))
        (call $set_field (local.get $lexbuf) (i32.const 6)
          (call $field (local.get $lexbuf) (i32.const 5)))
        (call $set_int_field (local.get $lexbuf) (i32.const 7)
          (i32.const -1)))
      (else
        (local.set $state (i32.sub (i32.const -1) (local.get $state)))))
    (loop $next
      (local.set $base
        (call $lex_lookup (local.get $tables) (i32.const 0) (local.get $state)))
      (if (i32.lt_s (local.get $base) (i32.const 0))
        (then
          (if (local.get $with_mem)
            (then
              (call $run_code (call $field (local.get $tables) (i32.const 10))
                (call $lex_lookup_code (local.get $tables) (i32.const 5)
                  (local.get $state))
                (call $field (local.get $lexbuf) (i32.const 9))
                (i32.const -1))))
          (return (ref.i31 (i32.sub (i32.const -1) (local.get $base))))))
      (local.set $action
        (call $lex_lookup (local.get $tables) (i32.const 1) (local.get $state)))
      (if (i32.ge_s (local.get $action) (i32.const 0))
        (then
          (if (local.get $with_mem)
            (then
              (call $run_code (call $field (local.get $tables) (i32.const 10))
                (call $lex_lookup_code (local.get $tables) (i32.const 6)
                  (local.get $state))
                (call $field (local.get $lexbuf) (i32.const 9))
                (i32.const -1))))
          (call $set_field (local.get $lexbuf) (i32.const 6)
            (call $field (local.get $lexbuf) (i32.const 5)))
          (call $set_int_field (local.get $lexbuf) (i32.const 7)
            (local.get $action))))
      (if
        (i32.ge_s (call $int_field (local.get $lexbuf) (i32.const 5))
          (call $int_field (local.get $lexbuf) (i32.const 2)))
        (then
          (if (i32.eqz (call $int_field (local.get $lexbuf) (i32.const 8)))
            (then
              (return
                (ref.i31 (i32.sub (i32.const -1) (local.get $state))))))
          (local.set $c (i32.const 256)))
        (else
          (local.set $c
            (array.get_u $bytes
              (call $string (call $field (local.get $lexbuf) (i32.const 1)))
              (call $int_field (local.get $lexbuf) (i32.const 5))))
          (call $set_int_field (local.get $lexbuf) (i32.const 5)
            (i32.add (call $int_field (local.get $lexbuf) (i32.const 5))
              (i32.const 1)))))
      (local.set $previous (local.get $state))
      (if
        (i32.eq
          (call $lex_lookup (local.get $tables) (i32.const 4)
            (i32.add (local.get $base) (local.get $c)))
          (local.get $state))
        (then
          (local.set $state
            (call $lex_lookup (local.get $tables) (i32.const 3)
              (i32.add (local.get $base) (local.get $c)))))
        (else
          (local.set $state
            (call $lex_lookup (local.get $tables) (i32.const 2)
              (local.get $state)))))
      (if (i32.lt_s (local.get $state) (i32.const 0))
        (then
          (call $set_field (local.get $lexbuf) (i32.const 5)
            (call $field (local.get $lexbuf) (i32.const 6)))
          (if
            (i32.eq (call $int_field (local.get $lexbuf) (i32.const 7))
              (i32.const -1))
            (then
              (throw $exception (call $exception_value (global.get $Failure) (global.get $empty_token)))))
          (return_call $field (local.get $lexbuf) (i32.const 7))))
      (if (local.get $with_mem)
        (then
          (local.set $base
            (call $lex_lookup_code (local.get $tables) (i32.const 5)
              (local.get $previous)))
          (if
            (i32.eq
              (call $lex_lookup (local.get $tables) (i32.const 9)
                (i32.add (local.get $base) (local.get $c)))
              (local.get $previous))
            (then
              (local.set $pc
                (call $lex_lookup_code (local.get $tables) (i32.const 8)
                  (i32.add (local.get $base) (local.get $c)))))
            (else
              (local.set $pc
                (call $lex_lookup_code (local.get $tables) (i32.const 7)
                  (local.get $previous)))))
          (if (i32.gt_s (local.get $pc) (i32.const 0))
            (then
              (call $run_code (call $field (local.get $tables) (i32.const 10))
                (local.get $pc)
                (call $field (local.get $lexbuf) (i32.const 9))
                (call $int_field (local.get $lexbuf) (i32.const 5)))))))
      (if (i32.eq (local.get $c) (i32.const 256))
        (then
          (call $set_int_field (local.get $lexbuf) (i32.const 8)
            (i32.const 0))))
      (br $next))
    (unreachable))

  (func (export "caml_lex_engine") (param $tables (ref eq))
    (param $start (ref eq)) (param $lexbuf (ref eq)) (result (ref eq))
    (return_call $lex_engine (local.get $tables) (local.get $start)
      (local.get $lexbuf) (i32.const 0)))

  (func (export "caml_new_lex_engine") (param $tables (ref eq))
    (param $start (ref eq)) (param $lexbuf (ref eq)) (result (ref eq))
    (return_call $lex_engine (local.get $tables) (local.get $start)
      (local.get $lexbuf) (i32.const 1)))

  (func (export "caml_set_parser_trace") (param $trace (ref eq))
    (result (ref eq))
    (if (call $int (local.get $trace)) (then (call $invalid (global.get $parser_trace))))
    (ref.i31 (i32.const 0)))

  (func $find_action (param $tables (ref eq)) (param $table i32) (param $n i32)
    (param $key i32) (result i32)
    (local $base i32) (local $i i32)
    (local.set $base
      (call $lex_lookup (local.get $tables) (local.get $table) (local.get $n)))
    (local.set $i (i32.add (local.get $base) (local.get $key)))
    (if
      (i32.or (i32.eqz (local.get $base))
        (i32.or (i32.lt_s (local.get $i) (i32.const 0))
          (i32.gt_s (local.get $i)
            (call $int_field (local.get $tables) (i32.const 10)))))
      (then (return (i32.const -1))))
    (select (local.get $i) (i32.const -1)
      (i32.eq
        (call $lex_lookup (local.get $tables) (i32.const 12) (local.get $i))
        (local.get $key))))

  (func (export "caml_parse_engine") (param $tables (ref eq))
    (param $env (ref eq)) (param $cmd (ref eq)) (param $arg (ref eq))
    (result (ref eq))
    (local $state i32) (local $sp i32) (local $errflag i32) (local $n i32)
    (local $m i32) (local $index i32) (local $answer i32) (local $asp i32)
    (local.set $sp (call $int_field (local.get $env) (i32.const 13)))
    (if (call $int (local.get $cmd))
      (then
        (local.set $state (call $int_field (local.get $env) (i32.const 14)))
        (local.set $errflag
          (call $int_field (local.get $env) (i32.const 15)))))
    (block $save
      (block $error
        (block $semantic_action
          (loop $start
            (block $shifted
              (block $reduce
                (block $push
                  (block $shift_recover
                    (block $shift
                      (block $recover
                        (block $test_shift
                          (block $loop
                            (block $semantic_action_computed
                              (block $token_read
                                (br_table $loop $token_read $push
                                  $semantic_action $semantic_action_computed
                                  $recover
                                  (call $int (local.get $cmd))))
                              (if (ref.test (ref i31) (local.get $arg))
                                (then
                                  (call $set_field (local.get $env)
                                    (i32.const 6)
                                    (call $field
                                      (call $field (local.get $tables)
                                        (i32.const 1))
                                      (call $int (local.get $arg))))
                                  (call $set_int_field (local.get $env)
                                    (i32.const 7) (i32.const 0)))
                                (else
                                  (call $set_field (local.get $env)
                                    (i32.const 6)
                                    (call $field
                                      (call $field (local.get $tables)
                                        (i32.const 2))
                                      (call $get_tag (local.get $arg))))
                                  (call $set_field (local.get $env)
                                    (i32.const 7)
                                    (call $field (local.get $arg)
                                      (i32.const 0)))))
                              (br $test_shift))
                            (call $set_field
                              (call $field (local.get $env) (i32.const 0))
                              (local.get $sp) (ref.i31 (local.get $state)))
                            (call $set_field
                              (call $field (local.get $env) (i32.const 1))
                              (local.get $sp) (local.get $arg))
                            (local.set $asp
                              (call $int_field (local.get $env)
                                (i32.const 10)))
                            (call $set_field
                              (call $field (local.get $env) (i32.const 3))
                              (local.get $sp)
                              (call $field
                                (call $field (local.get $env) (i32.const 3))
                                (local.get $asp)))
                            (if (i32.gt_s (local.get $sp) (local.get $asp))
                              (then
                                (call $set_field
                                  (call $field (local.get $env) (i32.const 2))
                                  (local.get $sp)
                                  (call $field
                                    (call $field (local.get $env)
                                      (i32.const 3))
                                    (local.get $asp))))))
                          (local.set $n
                            (call $lex_lookup (local.get $tables) (i32.const 5)
                              (local.get $state)))
                          (br_if $reduce (local.get $n))
                          (br_if $test_shift
                            (i32.ge_s
                              (call $int_field (local.get $env) (i32.const 6))
                              (i32.const 0)))
                          (local.set $answer (i32.const 0))
                          (br $save))
                        (local.set $index
                          (call $find_action (local.get $tables) (i32.const 7)
                            (local.get $state)
                            (call $int_field (local.get $env) (i32.const 6))))
                        (br_if $shift
                          (i32.ge_s (local.get $index) (i32.const 0)))
                        (local.set $index
                          (call $find_action (local.get $tables) (i32.const 8)
                            (local.get $state)
                            (call $int_field (local.get $env) (i32.const 6))))
                        (if (i32.ge_s (local.get $index) (i32.const 0))
                          (then
                            (local.set $n
                              (call $lex_lookup (local.get $tables) (i32.const 11)
                                (local.get $index)))
                            (br $reduce)))
                        (br_if $recover
                          (i32.gt_s (local.get $errflag) (i32.const 0)))
                        (local.set $answer (i32.const 5))
                        (br $save))
                      (if (i32.lt_s (local.get $errflag) (i32.const 3))
                        (then
                          (local.set $errflag (i32.const 3))
                          (loop $discard
                            (local.set $index
                              (call $find_action (local.get $tables)
                                (i32.const 7)
                                (call $int
                                  (call $field
                                    (call $field (local.get $env)
                                      (i32.const 0))
                                    (local.get $sp)))
                                (i32.const 256)))
                            (br_if $shift_recover
                              (i32.ge_s (local.get $index) (i32.const 0)))
                            (br_if $error
                              (i32.le_s (local.get $sp)
                                (call $int_field (local.get $env)
                                  (i32.const 5))))
                            (local.set $sp
                              (i32.sub (local.get $sp) (i32.const 1)))
                            (br $discard))))
                      (br_if $error
                        (i32.eqz
                          (call $int_field (local.get $env) (i32.const 6))))
                      (call $set_int_field (local.get $env) (i32.const 6)
                        (i32.const -1))
                      (br $shifted))
                    (call $set_int_field (local.get $env) (i32.const 6)
                      (i32.const -1))
                    (if (i32.gt_s (local.get $errflag) (i32.const 0))
                      (then
                        (local.set $errflag
                          (i32.sub (local.get $errflag) (i32.const 1))))))
                  (local.set $state
                    (call $lex_lookup (local.get $tables) (i32.const 11)
                      (local.get $index)))
                  (local.set $sp (i32.add (local.get $sp) (i32.const 1)))
                  (br_if $push
                    (i32.lt_s (local.get $sp)
                      (call $int_field (local.get $env) (i32.const 4))))
                  (local.set $answer (i32.const 2))
                  (br $save))
                (call $set_field
                  (call $field (local.get $env) (i32.const 0))
                  (local.get $sp) (ref.i31 (local.get $state)))
                (call $set_field
                  (call $field (local.get $env) (i32.const 1))
                  (local.get $sp) (call $field (local.get $env) (i32.const 7)))
                (call $set_field
                  (call $field (local.get $env) (i32.const 2))
                  (local.get $sp) (call $field (local.get $env) (i32.const 8)))
                (call $set_field
                  (call $field (local.get $env) (i32.const 3))
                  (local.get $sp) (call $field (local.get $env) (i32.const 9)))
                (br $shifted))
              (local.set $m
                (call $lex_lookup (local.get $tables) (i32.const 4)
                  (local.get $n)))
              (call $set_int_field (local.get $env) (i32.const 10)
                (local.get $sp))
              (call $set_int_field (local.get $env) (i32.const 12)
                (local.get $n))
              (call $set_int_field (local.get $env) (i32.const 11)
                (local.get $m))
              (local.set $sp
                (i32.add (i32.sub (local.get $sp) (local.get $m))
                  (i32.const 1)))
              (local.set $m
                (call $lex_lookup (local.get $tables) (i32.const 3)
                  (local.get $n)))
              (local.set $index
                (call $find_action (local.get $tables) (i32.const 9)
                  (local.get $m)
                  (call $int
                    (call $field
                      (call $field (local.get $env) (i32.const 0))
                      (i32.sub (local.get $sp) (i32.const 1))))))
              (if (i32.ge_s (local.get $index) (i32.const 0))
                (then
                  (local.set $state
                    (call $lex_lookup (local.get $tables) (i32.const 11)
                      (local.get $index))))
                (else
                  (local.set $state
                    (call $lex_lookup (local.get $tables) (i32.const 6)
                      (local.get $m)))))
              (br_if $semantic_action
                (i32.lt_s (local.get $sp)
                  (call $int_field (local.get $env) (i32.const 4))))
              (local.set $answer (i32.const 3))
              (br $save))
            (local.set $cmd (ref.i31 (i32.const 0)))
            (br $start)))
        (local.set $answer (i32.const 4))
        (br $save))
      (return (ref.i31 (i32.const 1))))
    (call $set_int_field (local.get $env) (i32.const 13) (local.get $sp))
    (call $set_int_field (local.get $env) (i32.const 14) (local.get $state))
    (call $set_int_field (local.get $env) (i32.const 15) (local.get $errflag))
    (ref.i31 (local.get $answer)))
