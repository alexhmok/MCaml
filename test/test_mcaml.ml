let () =
  Alcotest.run "mcaml"
    (Test_const_fold.suite @ Test_codegen_helpers.suite
    @ Test_codegen_cfg.suite @ Test_deadval.suite
    @ Test_dominators.suite @ Test_liveness.suite
    @ Test_source_include.suite @ Test_parser_g4b.suite
    @ Test_partial_app.suite @ Test_srcloc.suite @ Test_tick_split.suite
    @ Test_regalloc.suite @ Test_m3a.suite @ Test_unroll.suite
    @ Test_sroa.suite @ Test_strength_reduce.suite
    @ Test_closure_spec.suite @ Test_fmt.suite @ Test_cli.suite
    @ Test_tick_budget.suite @ Test_call_windows.suite @ Test_yield_unwind.suite
    @ Test_cost.suite @ Test_rewrites.suite
    @ Test_cell_share.suite @ Test_string_rt.suite @ Test_str_op.suite
    @ Test_storage.suite @ Test_short_circuit.suite)
