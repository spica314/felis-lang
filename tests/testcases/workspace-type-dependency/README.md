# workspace-type-dependency

This fixture captures workspace lowering for types declared in another member
package. The app constructs a plain `#type` value and consumes a recursive `List`
declared with ordinary `#type` in `workspace-lib`. Both types explicitly expose
their constructors with `#pub`; the library helpers construct and match them.
