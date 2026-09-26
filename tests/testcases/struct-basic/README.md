# struct-basic

Source fixture package for struct values and field access:

1. `struct-declaration.fe` checks plain struct declarations.
2. `struct-field-access.fe` checks named struct construction and `x.field`
   access for a plain product type.
3. `struct-nested-field-access.fe` checks a struct with struct-typed fields
   and chained `x.field.field` access.
4. `struct-rc-field-access.fe` is a historical filename; it checks ordinary
   owned struct field access. The automatic `rc` modifier was removed.
