test_pybench_staging_capability_v2_contract <- function() {
  identity_con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(try(DBI::dbDisconnect(identity_con), silent = TRUE), add = TRUE)
  DBI::dbExecute(identity_con, paste0(
    "CREATE TABLE numeric_rows(output_id TEXT,text_value TEXT,real_value REAL,",
    "int_value INTEGER,null_value TEXT,blob_value BLOB);"
  ))
  DBI::dbExecute(identity_con, paste0(
    "INSERT INTO numeric_rows VALUES",
    "('out_a','quote '' snowman ☃' || char(10) || 'line',0.1,9007199254740991,NULL,X'00FF'),",
    "('out_a','tiny',1.2345678901234567,-7,NULL,X'616263'),",
    "('out_b','other',-98765.43210987654,42,NULL,X'');"
  ))
  identity_snapshot <- .wb_pybench_db_snapshot(identity_con)
  identity_descriptor <- function(output_id) list(
    table = "numeric_rows", key_scope = list(column = "output_id", values = list(output_id))
  )
  stopifnot(
    identical(.wb_pybench_rows_sha256(.wb_pybench_scope_rows(
      identity_snapshot, identity_descriptor("out_a"), canonical = TRUE
    )), "d3a0ff82b436b6e208f53cfb77ba390ea1eb02abd4ca7e289419681b86fe7d9a"),
    identical(.wb_pybench_rows_sha256(.wb_pybench_scope_rows(
      identity_snapshot, identity_descriptor("out_b"), canonical = TRUE
    )), "d7f3b14cb6ddc68826f833b5975ba6af640003dd923f0f3539465424908569d1")
  )

  valid_dir <- file.path("inst", "protocol", "fixtures", "valid")
  invalid_dir <- file.path("inst", "protocol", "fixtures", "invalid")
  for (path in list.files(valid_dir, full.names = TRUE)) {
    x <- jsonlite::read_json(path, simplifyVector = FALSE)
    if (identical(x$message_type, "request")) .wb_pyproto_validate_request(x) else .wb_pyproto_validate_receipt(x)
  }
  for (path in list.files(invalid_dir, full.names = TRUE)) {
    x <- jsonlite::read_json(path, simplifyVector = FALSE)
    stopifnot(inherits(try(.wb_pyproto_validate_request(x), silent = TRUE), "try-error"))
  }
  fixture_request <- jsonlite::read_json(file.path(valid_dir, "staging_write_request.json"), simplifyVector = FALSE)
  fixture_receipt <- jsonlite::read_json(file.path(valid_dir, "staging_write_receipt.json"), simplifyVector = FALSE)
  .wb_pyproto_validate_receipt(fixture_receipt, fixture_request)
  receipt_bad <- function(edit, pattern) {
    x <- unserialize(serialize(fixture_receipt, NULL)); x <- edit(x)
    err <- try(.wb_pyproto_validate_receipt(x, fixture_request), silent = TRUE)
    stopifnot(inherits(err, "try-error"), grepl(pattern, as.character(err), fixed = TRUE))
  }
  receipt_bad(function(x) { x$capability_echo$capability_id <- "cap_tampered"; x }, "PYBENCH_CAPABILITY_MISMATCH")
  receipt_bad(function(x) { x$capability_echo$session_id <- "session_tampered"; x }, "PYBENCH_CAPABILITY_MISMATCH")
  receipt_bad(function(x) { x$run_id <- "run_tampered"; x }, "PYBENCH_RECEIPT_MISMATCH")
  receipt_bad(function(x) { x$capability_echo$source_attestation$content_sha256 <- paste(rep("4", 64), collapse = ""); x }, "PYBENCH_CAPABILITY_MISMATCH")
  receipt_bad(function(x) { x$capability_echo$staging_identity$root_sha256 <- paste(rep("5", 64), collapse = ""); x }, "PYBENCH_CAPABILITY_MISMATCH")
  receipt_bad(function(x) { x$outputs$labels$artifact_id <- "artifact_tampered"; x }, "artifact_id mismatch")
  receipt_bad(function(x) { x$outputs$labels$type <- "obs_table"; x }, "type mismatch")
  receipt_bad(function(x) { x$write_manifest[[1]]$table <- "artifact_tables"; x }, "PYBENCH_RECEIPT_MISMATCH")
  receipt_bad(function(x) { x$write_manifest[[1]]$key_scope$values <- list("sibling"); x }, "PYBENCH_RECEIPT_MISMATCH")
  receipt_bad(function(x) { x$write_manifest[[1]]$row_count <- -1L; x }, "row_count")
  receipt_bad(function(x) { x$write_manifest[[1]]$content_sha256 <- "bad"; x }, "SHA-256")
  observed_fixture <- fixture_receipt$write_manifest
  altered_count <- unserialize(serialize(observed_fixture, NULL)); altered_count[[1]]$row_count <- 3L
  stopifnot(inherits(try(.wb_pybench_verify_receipt_audit(fixture_receipt, altered_count), silent = TRUE), "try-error"))

  bundle_dir <- tempfile("scwb_pybench_v2_source_")
  workspace <- tempfile("scwb_pybench_v2_sessions_")
  b <- wb_init_bundle(bundle_dir, overwrite = TRUE)
  on.exit({
    try(wb_close_bundle(b), silent = TRUE)
    unlink(bundle_dir, recursive = TRUE, force = TRUE)
    unlink(workspace, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  wb_define_cells(b, c("c1", "c2"))

  committed <- file.path(b$dir, "artifact_models", "committed.bin")
  dir.create(dirname(committed), showWarnings = FALSE)
  writeLines("original", committed)
  read_module <- tempfile("scwb_read_only_module_")
  dir.create(read_module, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(read_module, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines(c(
    "import argparse,json,os,pathlib,sqlite3",
    "p=argparse.ArgumentParser();p.add_argument('--request');p.add_argument('--receipt');a=p.parse_args();q=json.load(open(a.request));root=pathlib.Path(q['bundle_dir'])",
    "db=json.load(open(root/'manifest.json'))['storage']['sqlite']['path'];con=sqlite3.connect('file:'+str(root/db)+'?mode=ro',uri=True);con.execute('PRAGMA query_only=ON');assert con.execute('select count(*) from cells').fetchone()[0]==2;con.close()",
    "import subprocess,sys",
    "assert not (root/'artifact_models'/'committed.bin').exists()",
    "if 'PROBE' in os.environ:",
    " code='import sys;open(sys.argv[1], \"wb\").write(b\"wrong\")'",
    " child=subprocess.run([sys.executable,'-c',code,os.environ['PROBE']],capture_output=True)",
    " assert child.returncode != 0 and b'PermissionError' in child.stderr",
    "if os.environ.get('MOCK_READ_MUTATE'): (root/'forbidden.cache').write_text('x')",
    "r={'message_type':'receipt','protocol_version':'pybench-op-v2','status':'ok','op_name':q['op_name'],'run_id':q['run']['run_id'],'capability_echo':q['execution_capability'],'outputs':{},'write_manifest':[]};json.dump(r,open(a.receipt,'w'))"
  ), file.path(read_module, "mock_read.py"))
  read_req <- .wb_pybench_build_request(b, "mock_read", "read_contract", mode = "read_only")
  source_read_before <- list(db = .wb_pybench_db_snapshot(b$con), payload = .wb_pybench_payload_snapshot(b$dir))
  read_ok <- .wb_pybench_run_module("mock_read", read_req, bundle = b, python_bin = Sys.which("python3"),
                                    env = c(paste0("PYTHONPATH=", read_module), paste0("PROBE=", committed)))
  stopifnot(identical(readLines(committed), "original"))
  stopifnot(read_ok$status == 0L, identical(source_read_before$db, .wb_pybench_db_snapshot(b$con)),
            identical(source_read_before$payload, .wb_pybench_payload_snapshot(b$dir)),
            !file.exists(file.path(b$dir, "forbidden.cache")))
  read_bad <- try(.wb_pybench_run_module("mock_read", read_req, bundle = b, python_bin = Sys.which("python3"),
                                         env = c(paste0("PYTHONPATH=", read_module), "MOCK_READ_MUTATE=1")), silent = TRUE)
  stopifnot(inherits(read_bad, "try-error"), grepl("PYBENCH_SOURCE_WRITE_ATTEMPT", as.character(read_bad), fixed = TRUE),
            !file.exists(file.path(b$dir, "forbidden.cache")))

  source_before <- .wb_pybench_db_snapshot(b$con)
  direct <- try(.wb_pybench_build_request(
    b, "py_protocol_hello", run_id = "run_direct",
    outputs = list(vector = list(artifact_id = "a_direct", type = "cell_vector"))
  ), silent = TRUE)
  stopifnot(inherits(direct, "try-error"), grepl("PYBENCH_SOURCE_WRITE_ATTEMPT", as.character(direct), fixed = TRUE),
            identical(source_before, .wb_pybench_db_snapshot(b$con)))

  s <- wb_session_create(b, workspace, session_id = "capability_contract")
  stage <- wb_session_view(s)
  stage$pybench_session_binding <- list(
    session_id = s$session_id,
    source_attestation = list(scheme = "scworkbench-scientific-state-v1",
                              content_sha256 = s$durable$source_identity$scientific_state_fingerprint),
    checkpoint_generation = s$durable$checkpoint_generation,
    root_sha256 = .wb_prov_sha256_object(list(session_id = s$session_id,
                                              stage_root = normalizePath(stage$dir, winslash = "/")))
  )

  .wb_with_mutation_context(bundle = stage, route = "session_execution", run_id = "run_planned", op_name = "py_protocol_hello", code = {
    run <- wb_new_run("py_protocol_hello", inputs = list(cell_set = "all"), outputs = list())
    outputs <- .wb_pybench_preregister_outputs(stage, run, list(
      vector = list(type = "cell_vector"), sibling = list(type = "cell_vector")
    ))
    req <- .wb_pybench_build_request(stage, "py_protocol_hello", "run_planned", outputs = outputs["vector"])
    stopifnot(req$protocol_version == "pybench-op-v2", req$run$run_id == "run_planned",
              req$run$session_id == s$session_id)

    mutate_bad <- function(edit, pattern) {
      x <- unserialize(serialize(req, NULL)); x <- edit(x)
      err <- try(.wb_pyproto_validate_request(x), silent = TRUE)
      stopifnot(inherits(err, "try-error"), grepl(pattern, as.character(err), fixed = TRUE))
    }
    mutate_bad(function(x) { x$run$session_id <- "other"; x }, "PYBENCH_CAPABILITY_MISMATCH")
    mutate_bad(function(x) { x$run$run_id <- "other"; x }, "PYBENCH_CAPABILITY_MISMATCH")
    mutate_bad(function(x) { x$execution_capability$source_attestation$content_sha256 <- "bad"; x }, "SHA-256")
    mutate_bad(function(x) { x$execution_capability$staging_identity$root_sha256 <- "bad"; x }, "SHA-256")
    mutate_bad(function(x) { x$execution_capability$write_allowlist[[1]]$output_id <- "sibling"; x }, "PYBENCH_CAPABILITY_MISMATCH")
    mutate_bad(function(x) { x$execution_capability$write_allowlist[[1]]$output_kind <- "obs_table"; x }, "PYBENCH_CAPABILITY_MISMATCH")
    mutate_bad(function(x) { x$execution_capability$write_allowlist[[1]]$key_scope$values <- list("sibling"); x }, "PYBENCH_CAPABILITY_MISMATCH")

    pre_db <- .wb_pybench_db_snapshot(stage$con)
    pre_payload <- .wb_pybench_payload_snapshot(stage$dir)
    clone <- .wb_pybench_clone_bundle(stage)
    on.exit({ try(wb_close_bundle(clone$bundle), silent = TRUE); unlink(clone$root, recursive = TRUE, force = TRUE) }, add = TRUE)
    clone_pre_payload <- .wb_pybench_payload_snapshot(clone$root)
    DBI::dbExecute(clone$bundle$con,
      "INSERT INTO artifact_labels(artifact_id,cell_id,label,value_type,value_num) VALUES (?,?,?,?,?);",
      params = list(outputs$vector$artifact_id, "c1", "ok", "categorical", NA_real_))
    post_db <- .wb_pybench_db_snapshot(clone$bundle$con)
    observed <- .wb_pybench_audit_mutations(pre_db, post_db, clone_pre_payload,
                                             .wb_pybench_payload_snapshot(clone$root), req)
    stopifnot(length(observed) == 1L, observed[[1]]$row_count == 1L,
              grepl("^[a-f0-9]{64}$", observed[[1]]$content_sha256))

    # An undeclared sibling row and schema mutation are rejected in the clone;
    # the visible stage remains byte/content equivalent and can be retried.
    bad_row <- .wb_pybench_clone_bundle(stage)
    bad_row_pre_payload <- .wb_pybench_payload_snapshot(bad_row$root)
    DBI::dbExecute(bad_row$bundle$con,
      "INSERT INTO artifact_labels(artifact_id,cell_id,label,value_type,value_num) VALUES (?,?,?,?,?);",
      params = list(outputs$sibling$artifact_id, "c1", "bad", "categorical", NA_real_))
    rejected <- try(.wb_pybench_audit_mutations(pre_db, .wb_pybench_db_snapshot(bad_row$bundle$con), bad_row_pre_payload,
                                                 .wb_pybench_payload_snapshot(bad_row$root), req), silent = TRUE)
    wb_close_bundle(bad_row$bundle); unlink(bad_row$root, recursive = TRUE, force = TRUE)
    stopifnot(inherits(rejected, "try-error"), grepl("PYBENCH_OUT_OF_SCOPE_MUTATION", as.character(rejected), fixed = TRUE),
              identical(pre_db, .wb_pybench_db_snapshot(stage$con)), identical(pre_payload, .wb_pybench_payload_snapshot(stage$dir)))

    bad_schema <- .wb_pybench_clone_bundle(stage)
    bad_schema_pre_payload <- .wb_pybench_payload_snapshot(bad_schema$root)
    DBI::dbExecute(bad_schema$bundle$con, "CREATE TABLE pybench_escape(x TEXT);")
    rejected <- try(.wb_pybench_audit_mutations(pre_db, .wb_pybench_db_snapshot(bad_schema$bundle$con), bad_schema_pre_payload,
                                                 .wb_pybench_payload_snapshot(bad_schema$root), req), silent = TRUE)
    wb_close_bundle(bad_schema$bundle); unlink(bad_schema$root, recursive = TRUE, force = TRUE)
    stopifnot(inherits(rejected, "try-error"), grepl("SQLite schema changed", as.character(rejected), fixed = TRUE),
              identical(pre_db, .wb_pybench_db_snapshot(stage$con)))

    # A stdlib-only subprocess exercises the real clone/marker/receipt/audit
    # boundary. It mocks computation only; R still owns every lifecycle step.
    module_dir <- tempfile("scwb_mock_v2_module_")
    dir.create(module_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(module_dir, recursive = TRUE, force = TRUE), add = TRUE)
    writeLines(c(
      "import argparse, copy, hashlib, json, os, pathlib, sqlite3",
      "p=argparse.ArgumentParser(); p.add_argument('--request'); p.add_argument('--receipt'); a=p.parse_args()",
      "q=json.load(open(a.request)); root=pathlib.Path(q['bundle_dir'])",
      "m=json.load(open(root/'.scworkbench-pybench-stage.json')); c=q['execution_capability']",
      "assert m['schema']=='scworkbench.pybench.stage.v2' and m['protocol_version']==q['protocol_version']",
      "for k in ('capability_id','session_id','run_id','source_attestation','staging_identity'): assert m[k]==c[k]",
      "spec=q['outputs']['model']; rel='artifact_models/'+spec['artifact_id']+'.bin'; dst=root/rel; dst.parent.mkdir(parents=True,exist_ok=True)",
      "dst.write_bytes(b'isolated-v2-payload')",
      "if os.environ.get('MOCK_SIBLING_PAYLOAD'): (dst.parent/(spec['artifact_id']+'_evil.bin')).write_bytes(b'undeclared')",
      "if os.environ.get('MOCK_EXTRA_SQL'):",
      " dbrel=json.load(open(root/'manifest.json'))['storage']['sqlite']['path']; con=sqlite3.connect(root/dbrel); con.execute('CREATE TABLE undeclared_v2(x TEXT)'); con.commit(); con.close()",
      "d=copy.deepcopy(next(x for x in c['write_allowlist'] if x['mutation_class']=='payload_tree')); d['path']=rel; d['row_count']=0; d['content_sha256']=hashlib.sha256(dst.read_bytes()).hexdigest()",
      "if os.environ.get('MOCK_SYMLINK'): dst.unlink(); dst.symlink_to(pathlib.Path('/etc/hosts'))",
      "r={'message_type':'receipt','protocol_version':'pybench-op-v2','status':'ok','op_name':q['op_name'],'run_id':q['run']['run_id'],'capability_echo':c,'outputs':{'model':spec},'write_manifest':[d]}",
      "json.dump(r,open(a.receipt,'w'))"
    ), file.path(module_dir, "mock_v2.py"))
    model_outputs <- .wb_pybench_preregister_outputs(stage, run, list(model = list(type = "model_ref")))
    model_req <- .wb_pybench_build_request(stage, "mock_v2", "run_planned", outputs = model_outputs)
    source_identity_before <- .wb_pybench_source_snapshot(stage)
    bridge <- .wb_pybench_run_module("mock_v2", model_req, bundle = stage,
                                     python_bin = Sys.which("python3"), env = paste0("PYTHONPATH=", module_dir))
    model_payload <- file.path(stage$dir, "artifact_models", paste0(model_outputs$model$artifact_id, ".bin"))
    stopifnot(bridge$status == 0L, file.exists(model_payload),
              identical(source_identity_before, .wb_pybench_source_snapshot(stage)),
              length(bridge$observed_write_manifest) == 1L)

    fault_outputs <- .wb_pybench_preregister_outputs(stage, run, list(model = list(type = "model_ref")))
    fault_req <- .wb_pybench_build_request(stage, "mock_v2", "run_planned", outputs = fault_outputs)
    before_fault <- .wb_pybench_db_snapshot(stage$con)
    options(scworkbench.pybench_transition_fault_hook = function(boundary) {
      if (identical(boundary, "after_receipt_before_publication")) stop("injected post-receipt fault")
    })
    fault <- try(.wb_pybench_run_module("mock_v2", fault_req, bundle = stage,
                                        python_bin = Sys.which("python3"), env = paste0("PYTHONPATH=", module_dir)), silent = TRUE)
    options(scworkbench.pybench_transition_fault_hook = NULL)
    stopifnot(inherits(fault, "try-error"), grepl("injected post-receipt fault", as.character(fault), fixed = TRUE),
              identical(before_fault, .wb_pybench_db_snapshot(stage$con)),
              !file.exists(file.path(stage$dir, "artifact_models", paste0(fault_outputs$model$artifact_id, ".bin"))))

    extra_outputs <- .wb_pybench_preregister_outputs(stage, run, list(model = list(type = "model_ref")))
    extra_req <- .wb_pybench_build_request(stage, "mock_v2", "run_planned", outputs = extra_outputs)
    before_extra <- .wb_pybench_db_snapshot(stage$con)
    extra <- try(.wb_pybench_run_module("mock_v2", extra_req, bundle = stage,
                                        python_bin = Sys.which("python3"),
                                        env = c(paste0("PYTHONPATH=", module_dir), "MOCK_EXTRA_SQL=1")), silent = TRUE)
    stopifnot(inherits(extra, "try-error"), grepl("PYBENCH_OUT_OF_SCOPE_MUTATION", as.character(extra), fixed = TRUE),
              identical(before_extra, .wb_pybench_db_snapshot(stage$con)),
              !file.exists(file.path(stage$dir, "artifact_models", paste0(extra_outputs$model$artifact_id, ".bin"))))

    sibling_outputs <- .wb_pybench_preregister_outputs(stage, run, list(model = list(type = "model_ref")))
    sibling_req <- .wb_pybench_build_request(stage, "mock_v2", "run_planned", outputs = sibling_outputs)
    sibling <- try(.wb_pybench_run_module("mock_v2", sibling_req, bundle = stage,
                                          python_bin = Sys.which("python3"),
                                          env = c(paste0("PYTHONPATH=", module_dir), "MOCK_SIBLING_PAYLOAD=1")), silent = TRUE)
    stopifnot(inherits(sibling, "try-error"), grepl("PYBENCH_OUT_OF_SCOPE_MUTATION", as.character(sibling), fixed = TRUE),
              !file.exists(file.path(stage$dir, "artifact_models", paste0(sibling_outputs$model$artifact_id, ".bin"))),
              !file.exists(file.path(stage$dir, "artifact_models", paste0(sibling_outputs$model$artifact_id, "_evil.bin"))))

    link_outputs <- .wb_pybench_preregister_outputs(stage, run, list(model = list(type = "model_ref")))
    link_req <- .wb_pybench_build_request(stage, "mock_v2", "run_planned", outputs = link_outputs)
    link <- try(.wb_pybench_run_module("mock_v2", link_req, bundle = stage,
                                       python_bin = Sys.which("python3"),
                                       env = c(paste0("PYTHONPATH=", module_dir), "MOCK_SYMLINK=1")), silent = TRUE)
    stopifnot(inherits(link, "try-error"), grepl("symlink payload mutation", as.character(link), fixed = TRUE),
              !file.exists(file.path(stage$dir, "artifact_models", paste0(link_outputs$model$artifact_id, ".bin"))))
  })
  wb_session_discard(s)
  TRUE
}
