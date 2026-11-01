# Same owning package staged graph conformance

This is an isolated extension of the accepted native-mixed-owners fixture:
package scwbNativeMixedOwners, namespace nativemixed, same entry point. All six
existing operation objects and selected ABI3/4/5/7 routes remain unchanged. The
matrix.R, vector.R and graph.R callback files are byte-identical to that fixture.
The original entry point adds native8 methods from staged_graph.R.

Public cases compose unchanged native5 matrix -> unchanged4 graph -> native8
graph transform -> native8 table before graph promotion. A second chain uses
unchanged3 vector output as a real retained cell axis for staged bound graph
transformation. No graph promotion is required as an input workaround.
