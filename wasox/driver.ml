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
    Wasox_emit.unit ?binary:!binary ~library:!Clflags.nopervasives
      ~output:(prefixname ^ ".wat") ~layouts:(prefixname ^ ".wasox")
      ~code:r.Flambda2.all_code ~reachable:r.Flambda2.reachable_names r.Flambda2.flambda
end

module C = Optcompile.Make (Backend)

let () =
  Clflags.set_target Native; Clflags.no_std_include := true;
  Clflags.Opt_flag_handler.set Oxcaml_flags.opt_flag_handler;
  Clflags.set_o3 ();
  Oxcaml_flags.Flambda2.function_result_types := Set All_functions;
  let link ~wasi runtime report args =
    let rec read inputs = function
      | "--" :: keep -> Wasox_link.link ~runtime ~wasi keep (List.rev inputs)
      | file :: size :: len :: rest ->
        let bytes = really_input_string stdin (int_of_string len) in
        read ((file,int_of_string size,bytes) :: inputs) rest
      | _ -> invalid_arg "invalid link inputs"
    in
    (try
       let bytes,names = read [] args in
       Out_channel.with_open_bin report (fun oc ->
           List.iter (fun name -> Printf.fprintf oc "%s\n" name) names);
       print_string bytes
     with Invalid_argument message | Sys_error message -> prerr_endline message; exit 2);
    exit 0
  in
  let rec parse = function
    | "-link" :: "--wasi" :: runtime :: report :: args -> link ~wasi:true runtime report args
    | "-link" :: runtime :: report :: args -> link ~wasi:false runtime report args
    | "-o" :: path :: args -> binary := Some path; parse args
    | ["-assemble"; path] ->
      let text = In_channel.with_open_bin path In_channel.input_all in
      print_string (Wasox_wasm.encode_unit (Wasox_wat.read text)); exit 0
    | ["-env"] -> print_string (Wasox_runtime.environment ()); exit 0
    | ["-runtime"] -> Wasox_runtime.emit (); exit 0
    | ["-stdlib-unit"; src; out] ->
      Clflags.nopervasives := true;
      Clflags.no_alias_deps := true;
      Clflags.cmi_file := Some (out ^ ".cmi");
      src, out
    | ["-opaque"; src; out] -> Clflags.opaque := true; src, out
    | [src; out] -> src, out
    | _ -> prerr_endline "usage: wasox.exe [-o WASM] [-opaque] SRC OUTPUT_PREFIX | wasox.exe -runtime"; exit 2
  in
  let src, output_prefix = parse (List.tl (Array.to_list Sys.argv)) in
  Clflags.no_cwd := true;
  let dirs =
    if !Clflags.nopervasives then []
    else [Filename.concat (Filename.dirname Sys.executable_name) "runtime/_build/stdlib"]
  in
  Clflags.include_dirs := List.map (fun path -> { Clflags.path; cmx_guaranteed = false })
      (Filename.dirname output_prefix :: dirs);
  try C.implementation ~start_from:Clflags.Compiler_pass.Parsing ~source_file:src
    ~output_prefix ~keep_symbol_tables:false
  with e -> Location.report_exception Format.err_formatter e; exit 2
