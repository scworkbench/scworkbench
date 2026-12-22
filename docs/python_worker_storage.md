# Worker storage boundaries

The legacy PyBench v2 bridge creates a private database via the SQLite backup
API and copies the manifest. Existing payload directories provide only empty
output roots. No inherited tree enters the worker diff. Only newly created
payload paths can be published from this bridge. Explicit collision checks
protect existing physical roots. The original receipt, typed table, source
and rollback checks still apply.

For legacy getters the supervisor passes a transient dictionary of exact
read bindings for declared single-directory BPCells inputs and file-backed
dense spaces. It binds the private worker path and the registry-relative
path to a resolved file or directory. The descriptor contains no matrix
values. Regular writer and bundle path resolution remain local. Legacy model
paths and fragmented or otherwise unsupported formats require migration
to authenticated readers. They must never trigger an implicit tree copy.

The private latent pack obtains ordered chunks through core readers. The
worker may read one temporary matrix chunk at a time and acknowledges it
before R verifies and removes the file. The assembled in-memory training
matrix remains necessary. The pack reads a verified G1 model tree in place.
Core still creates a private copy of that selected model for its R reader.
Removing this remaining copy requires a capability which does not return
writable durable paths to the R pack. Stage creation and model projection
are separate measurements.

## Platform requirements and limitations

Both launchers use the installed scwb_worker.py bootstrap before loading
the target Python module. Linux Landlock ABI 3 or higher on x86-64 or
AArch64 is required. Filesystem write, directory mutation and truncation
rights are limited to private scratch and worker output. Approved device
nodes can be opened for CUDA and null output. Unsupported kernels fail at
worker launch. Check the real target container and GPU devices before release.

This protects scientific files against ordinary write attempts by the
worker and its descendants. It does not isolate arbitrary malicious code.
Filesystem reads, permission changes, networking and inherited environment
variables are outside this policy. Only use trusted packs and runtimes.
Applications requiring stricter control must isolate the worker at the
runtime boundary. This change does not convert other SDK launchers into
isolated processes.
