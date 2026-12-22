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
values. Regular writer and bundle path resolution remain local. A serialized
model requires its own role, one exact registered relative artifact path, a
verified producer and provenance-bound deserialization trust. The supervisor
rechecks the model bytes against that producer. Python checks the role, worker,
request path and physical type. Arbitrary paths, ambiguous registrations,
unverified legacy models and fragmented matrix formats remain unsupported.
No failure triggers a recursive copy.

## Matrix-trained model projection

The private latent pack obtains ordered chunks through core readers. The
worker may read one temporary matrix chunk at a time and acknowledges it
before R verifies and removes the file. The assembled in-memory training
matrix remains necessary.

For authenticated matrix-trained trees, the runtime reader offers
`start_model_worker()`. This launches the installed guard with disjoint
control, input and output directories. Only after applying write restrictions
does the guard consume the private model binding from stdin. The original model
path stays out of the public grant, operation request and command arguments.
PeakVI and scVI compare the complete ordered list of relative paths, lengths
and SHA-256 digests again after streaming, before loading the model. The pack's
explicit pickle trust requirement still applies. Core revalidates the tree
before publication. The worker never writes to the model's owner.

Session creation, model transport and new model publication are separate
measurements. The current matrix-trained Python projection requires no
additional model tree. A caller explicitly requesting `runtime_private_path()`
still gets a private copy on first use, with the original integrity checks.
Other model families and historical payloads retain their existing private
transport where required. Independent Python SDK protocols that consume
private tree grants are unchanged. The worker capability is issued to the
current R adapter, not to a serialized SDK request.

## Platform requirements and limitations

Both launchers use the installed scwb_worker.py bootstrap before loading
the target Python module. Linux Landlock ABI 3 or higher on x86-64 or
AArch64 is required. Filesystem write, directory mutation and truncation
rights are limited to private scratch and worker output. Approved device
nodes can be opened for CUDA and null output. When /dev/nvidiactl is present,
the worker also permits writing and truncating existing entries under its own
/proc/self/task directory. CUDA names newly created threads through their
comm files. This permission covers the task subtree, including other writable
task controls. It grants no directory mutation rights there.
Unsupported kernels fail at
worker launch. Check the real target container and GPU devices before release.

This protects scientific files against ordinary write attempts by the
worker and its descendants. It does not isolate arbitrary malicious code.
Filesystem reads, permission changes, networking and inherited environment
variables are outside this policy. Only use trusted packs and runtimes.
Applications requiring stricter control must isolate the worker at the
runtime boundary. This change does not convert other SDK launchers into
isolated processes.
