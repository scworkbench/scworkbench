test_guarded_model_worker_contract <- function() {
  dirs <- vapply(1:4, function(i) tempfile("model-bound-"), "")
  for (dir in dirs) stopifnot(dir.create(dir, mode = "0700"))
  on.exit(unlink(dirs, recursive = TRUE))
  stage <- dirs[1]; control <- dirs[2]; stream <- dirs[3]; model <- dirs[4]
  payload <- file.path(model, "model.pt")
  writeLines("original", payload)
  entries <- list(list(path = "model.pt", size = 9L,
    sha256 = digest::digest(file = payload, algo = "sha256")))
  gpu <- identical(Sys.getenv("SCWB_TEST_WORKER_CUDA"), "1")
  probe <- file.path(stage, "probe.py")
  writeLines(c(
    "import os, sys, json, hashlib",
    "from pathlib import Path",
    "root = Path(os.environ['SCWB_WORKER_MODEL'])",
    "payload = root / 'model.pt'",
    "assert payload.read_text().strip() == 'original'",
    "assert json.loads(os.environ['SCWB_WORKER_MODEL_ENTRIES']) == [dict(",
    "    path='model.pt',size=9,sha256=hashlib.sha256(payload.read_bytes()).hexdigest())]",
    "assert sys.stdin.readline().strip() == 'first-matrix-digest'",
    if (gpu) c("import torch", "assert torch.ones(1, device='cuda').item() == 1.0"),
    "for op in (lambda: payload.write_bytes(b'changed'), payload.unlink,",
    "           lambda: (root / 'extra').touch(), lambda: os.truncate(payload, 0)):",
    "    try: op()",
    "    except PermissionError: pass",
    "    else: raise AssertionError('model is writable')",
    "Path(sys.argv[-1], 'inode').write_text(str(payload.stat().st_ino))"
  ), probe)
  python <- Sys.getenv("PYBENCH_PARITY_PYTHON", "python3")
  bad <- try(.wb_start_bound_model_worker(python, probe, model, control, stream, model, entries),
    silent = TRUE)
  stopifnot(inherits(bad, "try-error"))
  child <- .wb_start_bound_model_worker(python, probe, stage, control, stream, model, entries)
  on.exit(if (child$is_alive()) child$kill(), add = TRUE, after = FALSE)
  child$write_input("first-matrix-digest\n")
  child$wait(if (gpu) 90000L else 10000L)
  stopifnot(identical(child$get_exit_status(), 0L),
    readLines(payload) == "original", identical(list.files(model), "model.pt"),
    identical(readLines(file.path(stage, "inode"), warn = FALSE),
      system2("stat", c("-c", "%i", shQuote(payload)), stdout = TRUE)))
  TRUE
}
