# macrox MCP Agent Interface

## Tools
- `initialize_session(file_path)` → `mx_profile(file_path)`
- `test_parameters(file, page, area, method, header_rows)` → `test_extraction(...)`
- `lock_macro(sess, name, path)` → `save_macro(...)`

## Agent feedback loop
`test_extraction()` returns `status`, `metrics`, `guidance`, `preview`.
Loop until `status == "success"` then `save_macro()`.

`method` is one of `bbox`, `lattice`, `stream`, `local_model` or `llm`. `local_model` runs a small
CPU table-structure model (needs `setup_local_model()` once) and ignores `area` and `header_rows`.
