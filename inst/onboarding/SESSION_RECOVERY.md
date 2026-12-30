# Recover work without repeating a fit

[Start here](START_HERE.md) · Next [check and save results](RESULTS.md)

When an operation fails in an open client, read the last line of the error.
If it confirms that the previous checkpoint was restored, correct the call
and continue using your existing references. The client verifies that the
checkpoint is unchanged and never repeats the failed operation. If execution
remains paused or saving was interrupted, check the session and retained
results before trying again.

## 1. Is another process working?

One session at a time may write to a bundle. Keep independent calculations
in the same session. If you see `SESSION_WRITER_RESERVED`, inspect committed
results with a local read-only client or wait for the other analyst to finish.
A separate workspace directory does not grant another writer.

Retain completed work before switching analyses. To pause a durable session,
record its workspace path and call `wb$close()`. Core callers can close
`wb_session_view(s)` with `wb_close_bundle()`. Resume only if the committed
source is unchanged. Several checkpoints can be saved, but after one publishes,
earlier checkpoints can become stale. An active checkpoint on disk does not
by itself prove that its writer is still running.

For long operations scwbClient 0.2.4 prints the operation, phase and elapsed
time to standard error every 30 seconds. Graph steps report measured rows or bytes. Retention also
counts runs processed, including dependencies. These counters describe
individual steps. Wait for the receipt before treating results as committed.
If a counter repeats with the same timestamp, the worker is alive but has
reported no new units.
Use `scwb_open(path, interval = 10)` to change the interval or `progress = FALSE`
to disable the observer. An unchanged phase during training gives no estimate
of the remaining epochs. If your launcher buffers output, check status separately.

In a second R process, inspect status before opening the database. Use the same path and any custom `workspace_root` as the original process.

```r
path <- "labels.bundle"
print(scwbClient::scwb_status(path))
```

Check `owner_status`, `phase`, `elapsed_seconds` and `last_activity`. A live operation progresses through execution, validation and checkpointing. The timestamp records a phase change or checkpoint. It can remain unchanged during a long fit. On supported Linux filesystems the writer holds a kernel lock visible across local container PID namespaces. An unverifiable worker can still be active.

Match the operation and session to the job you launched. For a live operation use `scwbClient::scwb_wait(path, session_id = id, timeout = 600)` with the reported ID. A timeout, WAL file, lock warning or unknown remote owner leaves the outcome unresolved. Leave the locks alone. Check the original process and logs. A missing operation marker alone cannot establish that a result was saved.

To export committed results while another process computes, use
`scwbClient::scwb_open(path, read_only = TRUE)` on local Linux storage
with the same updated core in each process. SQLite may create or use WAL
and SHM files. An exclusive publication blocks new readers. Retry once
it finishes. Close readers promptly to avoid delaying publication.
The equivalent core call is `wb_open_bundle(path, read_only = TRUE, immutable = FALSE)`.

Use `scwbClient::scwb_open(path, read_only = TRUE, immutable = TRUE)` for
a finalized recipient copy that will not change. If a recipient open
reports unresolved WAL sidecars, leave the sidecars
in place. Once all writers have finished, close other connections. On a
complete writable copy open a core bundle handle `b`, check
`scworkbench::wb_finalize_recipient_bundle(b)$ready` and close it with
`scworkbench::wb_close_bundle(b)`. Retry the read-only open only after
finalization succeeds. See the [transfer instructions](PLAYBOOK.md).

## 2. Did the result survive?

After the writer exits, [inspect results, history and sessions](CONTINUE_ANALYSIS.md). If the result is retained, retrieve its key and retry only the failed step. If a session contains unfinished work, preserve its workspace beside the working bundle, including link targets.

### Restart from a retained fit

If the fit is your checkpoint, retain all its outputs together and save their named keys. Continue using the original variables. When you close with work still staged, copy the workspace path in the reminder. In a fresh client use `wb$resume(workspace)` for that checkpoint. Use saved keys directly for published results. For example, after a fit that produces a space in `example.bundle` use the following in the original process.

```r
saved <- fit$keep()
saveRDS(wb$keys(saved), "fit_keys.rds")
wb$close()
```

Suppose a table join fails because the export script used the wrong column name. Leave the fit script alone. Run this in the reporting process to recover the exact space and inspect its cell identifiers. The keys file holds a named character vector. Use `keys[["space"]]` for one key.

```r
wb <- scwbClient::scwb_open("example.bundle")
keys <- readRDS("fit_keys.rds")
refs <- wb$reopen(keys)
ids <- refs$space$cells()
stopifnot(length(ids) > 0L, !anyNA(ids), !anyDuplicated(ids))
print(wb$history(refs$space))
print(head(ids))
print(refs$space$next_ops(limit = 5L))
wb$close()
```

Correct the join using the full cell IDs and rerun the report. If the underlying calculation needs to change, start from the last result that still meets the scientific requirements. For example, a different plot colour leaves the fit usable. A different population for fitting requires a new fit. Record what changed and keep both versions.

A latent matrix uses row names for cell IDs. A 2D coordinate table can carry a `cell_id` column. Without a keys file, inspect `wb$results()` and `wb$history()` to identify the intended fit, then use `wb$get(key)` on its exact retained key.

## 3. Resume a known checkpoint

On a writable copy with the original packs available, inspect `wb$sessions()`. A promoted session already saved its results. Once every output is published, the session keeps its run history and receipt and releases the temporary stage. Reopen retained results from the bundle with `wb$reopen()`. After a partial save, resume the checkpoint to continue working with the remaining outputs. Check `wb$staged()` before saving again.

This example assumes exactly one active checkpoint and a confirmed exit of its writer. If several are active, match the session ID to the original job and select its full workspace path. If none are active, inspect the reported states and the recovery playbook. Keep custom workspace roots and mounted paths consistent.

```r
wb <- scwbClient::scwb_open("labels.bundle")
sessions <- wb$sessions()
print(sessions)
active <- sessions$workspace[sessions$state == "active"]
stopifnot(length(active) == 1L)
wb$resume(active[[1]])
print(wb$staged())
wb$close()
```

If a local reader blocked publication, close that reader first. Check for an existing receipt and retained output. If the result is still staged, resume the workspace identified by the error and retry publication of that output. For example, after `wb$resume(workspace)` and before closing, inspect `st <- wb$staged()`, select the intended row by run and output, then pass its exact key to `wb$get()`. A completed staged calculation can be kept without executing it again.

This inspection closes without keeping. To continue, retrieve the desired staged reference with `wb$get(key)` while the resumed client is open. Verify the output, then use `saved <- wb$keep(result = ref)`, inspect `wb$receipt()` and record `saved$result$key`. If a client reports a paused checkpoint, resolve the reported error before using `wb$resume()` to revalidate it. See [recovery details](PLAYBOOK.md).

## If a process dies during retention

Confirm the writer has stopped. If a lock remains, inspect it with
`scworkbench::wb_bundle_writer_lock_info(path)`. For a confirmed dead
writer, see `?scworkbench::wb_recover_bundle_writer_lock`.
Reopen writable. If you see “Interrupted save preserved”, the bundle has
moved an unfinished private copy aside under `provenance/.interrupted-*`.
Check committed results first. Resume the durable session and retry
`keep()` on the staged outputs if they are still awaiting retention.
Leave the internal files alone. An unknown workspace or an interruption
during payload moves may still require inspection.
