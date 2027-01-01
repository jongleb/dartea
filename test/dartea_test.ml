open OUnit2

let suite =
  "Dartea_test"
  >::: [
         "test_decls" >::: Dartea_test_decl.suite;
         (* "test_exprs" >::: Dartea_test_decl_expr.suite; *)
         "test_type_aliases" >::: Dartea_test_type_alias.suite;
         "test_types" >::: Dartea_test_type.suite;
         "test_type_system" >::: Dartea_test_type_system.suite;
         "test_indent" >::: Dartea_test_indent.suite;
         "test_layout_laws" >::: Dartea_test_layout_laws.suite;
         "test_region_laws" >::: Dartea_test_region_laws.suite;
         "test_reports" >::: Dartea_test_reports.suite;
         "test_codegen" >::: Dartea_test_codegen.suite;
         "test_emitted" >::: Dartea_test_emitted.suite;
         "test_reachable" >::: Dartea_test_reachable.suite;
         "test_parity" >::: Dartea_test_parity.suite;
         "test_packages" >::: Dartea_test_packages.suite;
         "test_registry" >::: Dartea_test_registry.suite;
         "test_project" >::: Dartea_test_project.suite;
         "test_delivery" >::: Dartea_test_delivery.suite;
         "test_minify" >::: Dartea_test_minify.suite;
         "test_dead_code" >::: Dartea_test_dead_code.suite;
         "test_exhaustive" >::: Dartea_test_exhaustive.suite;
         "test_frontend_module" >::: Dartea_test_frontend_module.suite;
         "test_canonical_module" >::: Dartea_test_canonical_module.suite;
         "test_scope" >::: Dartea_test_scope.suite;
         "test_declaration_graph" >::: Dartea_test_declaration_graph.suite;
         "test_resolve_names" >::: Dartea_test_resolve_names.suite;
         "test_interface" >::: Dartea_test_interface.suite;
         "test_crossmod" >::: Dartea_test_crossmod.suite;
         "test_c_runtime" >::: Dartea_test_c_runtime.suite;
         "test_ir" >::: Dartea_test_ir.suite;
         "test_dependency_sort" >::: Dartea_test_dependency_sort.suite;
         "test_infer_laws" >::: Dartea_test_infer_laws.suite;
         "test_mutation" >::: Dartea_test_mutation.suite;
         "test_blocks" >::: Dartea_test_blocks.suite;
         "test_block_laws" >::: Dartea_test_block_laws.suite;
         "test_arithmetic_laws" >::: Dartea_test_arithmetic_laws.suite;
         "test_port_laws" >::: Dartea_test_port_laws.suite;
         "test_program_laws" >::: Dartea_test_program_laws.suite;
         "test_library_laws" >::: Dartea_test_library_laws.suite;
         "test_codec_laws" >::: Dartea_test_codec_laws.suite;
         "test_js_laws" >::: Dartea_test_js_laws.suite;
         "test_frontend_laws" >::: Dartea_test_frontend_laws.suite;
         "test_runtime_laws" >::: Dartea_test_runtime_laws.suite;
         "test_package_laws" >::: Dartea_test_package_laws.suite;
         "test_http_laws" >::: Dartea_test_http_laws.suite;
         "test_row_laws" >::: Dartea_test_row_laws.suite;
         "test_fact_laws" >::: Dartea_test_fact_laws.suite;
         "test_read_laws" >::: Dartea_test_read_laws.suite;
         "test_wrapper_laws" >::: Dartea_test_wrapper_laws.suite;
         "test_wide_laws" >::: Dartea_test_wide_laws.suite;
         "test_share_laws" >::: Dartea_test_share_laws.suite;
         "test_scale_laws" >::: Dartea_test_scale_laws.suite;
         "test_coder_laws" >::: Dartea_test_coder_laws.suite;
         "test_elm_laws" >::: Dartea_test_elm_laws.suite;
         "test_page_laws" >::: Dartea_test_page_laws.suite;
         "test_webgl_laws" >::: Dartea_test_webgl_laws.suite;
         "test_effect_laws" >::: Dartea_test_effect_laws.suite;
         "test_catalogue_laws" >::: Dartea_test_catalogue_laws.suite;
         "test_corpus_laws" >::: Dartea_test_corpus_laws.suite;
         "test_blame_laws" >::: Dartea_test_blame_laws.suite;
         "test_time_laws" >::: Dartea_test_time_laws.suite;
         "test_transport_laws" >::: Dartea_test_transport_laws.suite;
         "test_form_laws" >::: Dartea_test_form_laws.suite;
         "test_worker_laws" >::: Dartea_test_worker_laws.suite;
         "test_tracker_laws" >::: Dartea_test_tracker_laws.suite;
         "test_process_laws" >::: Dartea_test_process_laws.suite;
         "test_browser_laws" >::: Dartea_test_browser_laws.suite;
         "test_body_laws" >::: Dartea_test_body_laws.suite;
         "test_markdown_laws" >::: Dartea_test_markdown_laws.suite;
         "test_rewrite_laws" >::: Dartea_test_rewrite_laws.suite;
         "test_signature_laws" >::: Dartea_test_signature_laws.suite;
         "test_glsl" >::: Dartea_test_glsl.suite;
         "test_glsl_api" >::: Dartea_test_glsl_api.suite;
         (* "test_infer" >::: Dartea_infer_test.suite; *)
       ]

let () = run_test_tt_main suite
