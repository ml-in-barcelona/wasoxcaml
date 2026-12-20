let binary = ref None

module Backend = struct
  let backend = Compile_common.Native
  let supports_metaprogramming = false
  let ext_asm = ".wat"
  let ext_obj = ".o"
  let ext_lib = ".a"
  let ext_flambda_obj = ".cmx"
  let ext_flambda_lib = ".cmxa"
  let default_executable_name = "a.wasm"
  let link _ _ _ ~cached_genfns_imports:_ ~genfns:_ ~units_tolink:_ ~uses_eval:_
      ~quoted_cmi:_ ~quoted_cmx:_ ~ppf_dump:_ = failwith "link"
  let link_shared _ _ ~genfns:_ ~units_tolink:_ ~ppf_dump:_ = failwith "link_shared"
  let emit = None
  let link_partial _ _ = failwith "link_partial"
  let create_archive _ _ = failwith "archive"
  let support_files_for_eval () = []
  let set_load_path_for_eval () = ()
  let compile_implementation ~keep_symbol_tables:_ ~sourcefile:_ ~prefixname
      ~ppf_dump program =
    let r =
      Flambda2.lambda_to_flambda ~ppf_dump ~prefixname
        ~machine_width:Target_system.Machine_width.Sixty_four program
    in
    if Sys.getenv_opt "WASOX_DUMP" <> None then
      Format.printf "%a@." Flambda2_terms.Flambda_unit.print r.Flambda2.flambda;
    Wasox_emit.unit ?binary:!binary ~output:(prefixname ^ ".wat") ~layouts:(prefixname ^ ".wasox")
      ~code:r.Flambda2.all_code ~reachable:r.Flambda2.reachable_names r.Flambda2.flambda
end

module C = Optcompile.Make (Backend)

let () =
  Clflags.set_target Native; Clflags.nopervasives := true; Clflags.no_std_include := true;
  Clflags.Opt_flag_handler.set Oxcaml_flags.opt_flag_handler;
  Clflags.set_o3 ();
  let rec parse = function
    | "-link" :: size :: keep ->
      (try print_string (Wasox_link.link ~size:(int_of_string size) keep (In_channel.input_all stdin))
       with Invalid_argument message -> prerr_endline message; exit 2);
      exit 0
    | "-o" :: path :: args -> binary := Some path; parse args
    | ["-env"] -> print_string (Wasox_runtime.environment ()); exit 0
    | ["-runtime"] -> Wasox_runtime.emit (); exit 0
    | "-registrations" :: names ->
      List.iter (fun name ->
          match Wasox_runtime.operation name with
          | Copy -> print_endline "register_copy"
          | Arity -> print_endline "register_arity"
          | Inline | Compare | Raising | External -> ()) names;
      exit 0
    | ["-opaque"; src; out] -> Clflags.opaque := true; src, out
    | [src; out] -> src, out
    | _ -> prerr_endline "usage: wasox.exe [-o WASM] [-opaque] SRC OUTPUT_PREFIX | wasox.exe -runtime"; exit 2
  in
  let src, output_prefix = parse (List.tl (Array.to_list Sys.argv)) in
  Clflags.no_cwd := true;
  Clflags.include_dirs := [{ path = Filename.dirname output_prefix; cmx_guaranteed = false }];
  try C.implementation ~start_from:Clflags.Compiler_pass.Parsing ~source_file:src
    ~output_prefix ~keep_symbol_tables:false
  with e -> Location.report_exception Format.err_formatter e; exit 2
