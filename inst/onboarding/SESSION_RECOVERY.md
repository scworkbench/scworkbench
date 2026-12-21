# Recover work without repeating a fit

[Start here](START_HERE.md) · Next [check and save results](RESULTS.md)

## 1. Is another process working?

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
path <- "example.bundle"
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

## 3. Resume a known checkpoint

On a writable copy with the original packs available, inspect `wb$sessions()`. A promoted session already saved its results. This example assumes exactly one active checkpoint and a confirmed exit of its writer. If several are active, match the session ID to the original job and select its full workspace path. If none are active, inspect the reported states and the recovery playbook. Keep custom workspace roots and mounted paths consistent.

```r
wb <- scwbClient::scwb_open("example.bundle", packs = "scwbRepresentation")
sessions <- wb$sessions()
print(sessions)
active <- sessions$workspace[sessions$state == "active"]
stopifnot(length(active) == 1L)
wb$resume(active[[1]])
print(wb$staged())
wb$close()
```

This inspection closes without keeping. To continue, retrieve the desired staged reference with `wb$get(key)` while the resumed client is open. Verify the output, then use `saved <- wb$keep(result = ref)`, inspect `wb$receipt()` and record `saved$result$key`. If a client reports a paused checkpoint, resolve the reported error before using `wb$resume()` to revalidate it. See [recovery details](PLAYBOOK.md).
