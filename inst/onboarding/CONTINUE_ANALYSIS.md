# Continue an existing analysis

[Start here](START_HERE.md) · Next [read results](RESULTS.md)

If a job might still be running, [check its status first](SESSION_RECOVERY.md). For a quiet bundle, start with the directory you received. No operation packs are required for the initial inventory.

```r
path <- "example.bundle"
wb <- scwbClient::scwb_open(path, read_only = TRUE)
print(wb$summary())
print(wb$results())
print(wb$history())
print(wb$sessions())
wb$close()
```

**Found a retained result?** Match its full key and run history to the question. Check the original cell population, matrix scale, dimensions, parameters and seed. [Retrieve it](RESULTS.md) on the client you intend to use.

**Expected a result that is absent?** The previous analyst may have closed a session before keeping the output. [Look for the checkpoint](SESSION_RECOVERY.md). Ask for the working bundle and workspace together if the checkpoint was left behind.

**Ready to change something?** Use a writable copy with its dependencies available. Reopen with the appropriate trusted packs and retrieve the original inputs again by key. Give the alternative distinct output IDs. [Compare the saved branches](SCIENTIFIC_RECORD.md) before updating any interpretation.
