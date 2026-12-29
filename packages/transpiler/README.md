# @abaplint/transpiler

Transpiler

The transpiler emits shared factory functions for repeated composite
structure, table-row, and data-reference constructors within each generated module.
Each call creates a fresh runtime value.

Unsupported object types are skipped with one warning per type and the number of
objects skipped. Set `errorOnUnsupportedObjectType: true` in
`ITranspilerOptions` to fail when any unsupported object type is present.
