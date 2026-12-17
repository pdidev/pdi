# Datatypes {#Spectree_types_ref}

A %PDI **datatype** describes the layout of data in a memory buffer that can be shared in the \ref Data_store "data store", and its *interpretation*.
A %PDI datatype can be **scalar** or not.
A *scalar* datatype represents atomic data, and its *interpretation* describes how to read its bit pattern (as an integer, a floating-point value, etc.).
A non-scalar datatype, on the other hand, aggregates or references other datatypes, and its *interpretation* describes how to access its sub-elements (by name, by index, etc.).

\anchor spectree_dense
A %PDI datatype can be **dense** or not.
A *dense* datatype has no unused space beyond the minimum padding required for alignment, so no other data can lie within its buffer.
A buffer holding dense data can be written in a single operation, with no risk of overwriting anything else.
Otherwise, the datatype is not dense, as is a selection of some of the elements of an array or of a structure.
In that case, care must be taken, when writing to the buffer, not to overwrite the elements that are not part of the datatype.

In addition, a %PDI datatype can be **simple** or not.
A *simple* datatype is one whose data can be copied or deallocated without any further action.
Otherwise, the datatype is not simple: it needs a copy operation of its own, or a cleanup action before deallocation.
The specification tree can, for now, only describe simple C and Fortran datatypes (Python types need no description in the tree).

A datatype can appear in many places in the specification tree, including in the configuration of plugins.
This page documents each of its keys, named after the path leading to it from the datatype itself, *e.g.* `@array.size` is the `size` key of a
datatype whose `type` is `array`, wherever that datatype appears.
The conventions for these paths are those of the \ref Specification_tree_ref "Specification tree reference".

## `@datatype` {#spectree_datatype}

A datatype is described in the specification tree either by:
* a YAML scalar: the name of a type, a shortcut for a mapping with a single \ref spectree_datatype_type key whose value is that scalar,
* a mapping whose \ref spectree_datatype_type key identifies the type, and whose other keys depend on that type.

\warning
The word "scalar" has two completely different meanings here.
In YAML, a scalar is a node that is neither a mapping (`{key: value}`) nor a sequence (`[a, sequence]`), but a single value, such as `3`, `3.14`, `true`, `my_text`, ``'a quoted string'`` or `"a double-quoted string"`.
YAML scalars such as `int` or `struct` appear in the tree to describe %PDI datatypes.
%PDI datatypes themselves can be scalar or not: `{type: integer, kind: 4}` is a YAML mapping that describes a %PDI scalar datatype, while the YAML scalar `struct` appears in the description of a non-scalar %PDI datatype.

The paths of the keys that only some types accept start with `@` followed by the name of the type:
`@array.size` is the `size` key of a datatype whose `type` is `array`.
You can use it in \ref spectree_pdi_types_type_name, \ref spectree_pdi_metadata_data_name, \ref spectree_pdi_data_data_name, \ref spectree_array_subtype,
\ref spectree_pointer_subtype, \ref spectree_record_members_member_name, \ref spectree_struct_members_item_member_name and
\ref spectree_tuple_elements_item, as well as in the configuration of plugins.

**Example:**

```yaml
data:
  iter: int                       # <- a datatype in its scalar form...
  field:                          # <- ... and in its mapping form
    type: array
    subtype: double
    size: [64, 64]
```

`iter: int` is a shortcut for `iter: {type: int}`.


### `@datatype.type` {#spectree_datatype_type}

*Required.*
A scalar.
Use `type` to name the type of the datatype.

It can be the name of a user-defined datatype (see \ref spectree_pdi_types_type_name), of a type that a plugin makes available, or one of the following.

|`type`                                     |represents                                                        |other keys                                    |
|:------------------------------------------|:-----------------------------------------------------------------|:---------------------------------------------|
|`array`                                    |a potentially multi-dimensional array                             |see \ref spectree_array                       |
|`pointer`                                  |a memory address where data is actually stored                    |see \ref spectree_pointer                     |
|`record`                                   |a structure whose members are placed explicitly                   |see \ref spectree_record                      |
|`struct`                                   |a C `struct` or C++ `class` using the default C memory layout     |see \ref spectree_struct                      |
|`tuple`                                    |a sequence of unnamed elements                                    |see \ref spectree_tuple                       |
|`byte`                                     |the C++ `std::byte` type                                          |                                              |
|`char`                                     |the C `char` type                                                 |                                              |
|`short`                                    |the C `short` type                                                |                                              |
|`int`                                      |the C `int` type                                                  |                                              |
|`long`                                     |the C `long` type                                                 |                                              |
|`long long`                                |the C `long long` type                                            |                                              |
|`unsigned short`                           |the C `unsigned short` type                                       |                                              |
|`unsigned long`                            |the C `unsigned long` type                                        |                                              |
|`unsigned long long`                       |the C `unsigned long long` type                                   |                                              |
|`float`                                    |the C `float` type                                                |                                              |
|`double`                                   |the C `double` type                                               |                                              |
|`int8`, `int16`, `int32`, `int64`          |the C `int8_t`, `int16_t`, `int32_t`, `int64_t` types             |                                              |
|`uint8`, `uint16`, `uint32`, `uint64`      |the C `uint8_t`, `uint16_t`, `uint32_t`, `uint64_t` types         |                                              |
|`int_least8`, ..., `int_least64`           |the C `int_least8_t`, ..., `int_least64_t` types                  |                                              |
|`uint_least8`, ..., `uint_least64`         |the C `uint_least8_t`, ..., `uint_least64_t` types                |                                              |
|`int_fast8`, ..., `int_fast64`             |the C `int_fast8_t`, ..., `int_fast64_t` types                    |                                              |
|`uint_fast8`, ..., `uint_fast64`           |the C `uint_fast8_t`, ..., `uint_fast64_t` types                  |                                              |
|`intmax`, `uintmax`                        |the C `intmax_t` and `uintmax_t` types                            |                                              |
|`intptr`, `uintptr`                        |the C `intptr_t` and `uintptr_t` types                            |                                              |
|`ptrdiff`                                  |the C `ptrdiff_t` type                                            |                                              |
|`size_t`                                   |the C `size_t` type                                               |                                              |
|`character`                                |the Fortran `character` type                                      |see \ref spectree_fortran                     |
|`integer`                                  |the Fortran `integer` type                                        |see \ref spectree_fortran                     |
|`logical`                                  |the Fortran `logical` type                                        |see \ref spectree_fortran                     |
|`real`                                     |the Fortran `real` type                                           |see \ref spectree_fortran                     |

The C types of the `<stdint.h>` and `<stddef.h>` headers can also be written with their `_t` suffix (`int32_t`, `int_fast8_t`, `ptrdiff_t`...),
except `size_t`, which only exists in that form.

The Fortran types are only available when %PDI is built with Fortran support.

**Example:**

```yaml
type: int64               # <- a 64-bit signed integer
```


### `@datatype.+<attribute_name>` {#spectree_datatype_attribute_name}

*Optional.*
Anything (**scalar**, **sequence** or **mapping**).
Use `+<attribute_name>` to give the datatype an attribute named `<attribute_name>`, with this value.

Attributes can be added to any datatype given as a mapping.
They are not interpreted by %PDI, but plugins can read them.

**Example:**

```yaml
type: array
subtype: double
size: [64, 64]
+decl_hdf5.chunking: [16, 64]   # <- an attribute, read by the Decl'HDF5 plugin
```


## `@fortran` {#spectree_fortran}

A \ref spectree_datatype whose \ref spectree_datatype_type is one of the Fortran intrinsic types: `character`, `integer`, `logical` or `real`.
The Fortran types are only available when %PDI is built with Fortran support.

**Example:**

```yaml
data:
  temperature: {type: real, kind: 8}            # <- a real(kind=8)
  flags:
    type: array
    subtype: {type: logical, kind: 1}           # <- a logical(kind=1)
    size: 10
```


### `@fortran.kind` {#spectree_fortran_kind}

*Optional.*
A literal integer.
Use `kind` to set the Fortran *kind* parameter of the type, *e.g.* `integer(kind=...)`.
It is not a \ref spectree_expression, so a `$` reference in it is not evaluated.
If it is missing, 0, or anything other than an integer, the default kind of the Fortran implementation is used; a negative kind is an error.

**Example:**

```yaml
type: integer
kind: 8                   # <- an integer(kind=8)
```


## `@array` {#spectree_array}

A \ref spectree_datatype whose \ref spectree_datatype_type is `array`, a potentially multi-dimensional array.

**Example:**

```yaml
data:
  field:                  # <- an array
    type: array
    subtype: double
    size: [$height, $width]
```


### `@array.size` {#spectree_array_size}

*Required.*
Either a single integer-valued \ref spectree_expression, for a one-dimensional array, or a sequence of them.
Use `size` to set the size of the array in each dimension (C order).

**Example:**

```yaml
type: array
subtype: double
size: [$height, $width]   # <- two dimensions, from metadata
```

A single value, `size: 10`, makes a one-dimensional array.


### `@array.subtype` {#spectree_array_subtype}

*Required.*
A \ref spectree_datatype.
Use `subtype` to set the type of the elements of the array.

**Example:**

```yaml
type: array
size: 10
subtype:                  # <- an array of 10 vectors of 3 doubles
  type: array
  size: 3
  subtype: double
```


### `@array.subsize` {#spectree_array_subsize}

*Optional, deprecated.*
Either a single integer-valued \ref spectree_expression or a sequence of them.
Use `subsize` to set the number of elements to actually use in each dimension (slicing).
If specified, it **must** have the same number of elements as \ref spectree_array_size.
It defaults to the full array size in each dimension.

**Example:**

```yaml
type: array
subtype: double
size: [12, 12]
subsize: [10, 10]         # <- only the 10x10 interior...
start: [1, 1]             #    ... after the first row and column
```


### `@array.start` {#spectree_array_start}

*Optional, deprecated.*
Either a single integer-valued \ref spectree_expression or a sequence of them.
Use `start` to set the index of the first element to actually use in each dimension (slicing).
If specified, it **must** have the same number of elements as \ref spectree_array_size, and \ref spectree_array_subsize **must** be specified too.
It defaults to 0, the first element, in each dimension.

**Example:**

```yaml
type: array
subtype: double
size: [12, 12]
subsize: [10, 10]
start: [1, 1]             # <- the interior starts at the second row and column
```


### `@array.order` {#spectree_array_order}

*Optional, deprecated.*
A scalar.
Use `order` to set the order of the dimensions:

|`order`        |the order                             |
|:--------------|:-------------------------------------|
|`C` or `c`     |row-major, the last dimension varies fastest |
Only the C order is supported, and specifying it is deprecated.

**Example:**

```yaml
type: array
subtype: double
size: [12, 12]
order: C                  # <- the only value, and the default
```


## `@pointer` {#spectree_pointer}

A \ref spectree_datatype whose \ref spectree_datatype_type is `pointer`, a memory address where data is actually stored.

**Example:**

```yaml
data:
  buffer:                 # <- a pointer to a double
    type: pointer
    subtype: double
```


### `@pointer.subtype` {#spectree_pointer_subtype}

*Required.*
A \ref spectree_datatype.
Use `subtype` to set the type of the referenced elements.

**Example:**

```yaml
type: pointer
subtype: {type: array, subtype: char, size: 256}   # <- a pointer to a string of 256 characters
```


## `@record` {#spectree_record}

A \ref spectree_datatype whose \ref spectree_datatype_type is `record`, a structure whose members are placed explicitly.
It may have no members.

**Example:**

```yaml
data:
  particle:               # <- a record of two members, with explicit offsets
    type: record
    buffersize: 16
    members:
      position: {disp: 0, type: double}
      id: {disp: 8, type: int64}
```


### `@record.buffersize` {#spectree_record_buffersize}

*Required.*
An integer-valued \ref spectree_expression.
Use `buffersize` to set the overall size of the record in bytes, including potential padding.

**Example:**

```yaml
type: record
buffersize: 16            # <- 16 bytes, padding included
members:
  value: {disp: 0, type: double}
  count: {disp: 8, type: int32}
```


### `@record.members.<member_name>` {#spectree_record_members_member_name}

A \ref spectree_datatype given as a mapping with an additional \ref spectree_record_members_member_name_disp key.
Use `members.<member_name>` to define a member named `<member_name>`, of this type.

**Example:**

```yaml
type: record
buffersize: 16
members:
  value: {disp: 0, type: double}   # <- a member named value
  count: {disp: 8, type: int64}
```


### `@record.members.<member_name>.disp` {#spectree_record_members_member_name_disp}

*Required.*
An integer-valued \ref spectree_expression.
Use `disp` to place the member at this offset in bytes from the base address of the record.

**Example:**

```yaml
type: record
buffersize: 16
members:
  value: {disp: 0, type: double}
  count: {disp: 8, type: int64}    # <- 8 bytes after the start of the record
```


## `@struct` {#spectree_struct}

A \ref spectree_datatype whose \ref spectree_datatype_type is `struct`, a C `struct` or C++ `class` using the default C memory layout.

**Example:**

```yaml
data:
  particle:               # <- a struct, laid out as C does
    type: struct
    members:
      - position: double
      - id: int64
```

It matches:

```c
struct {
  double position;
  int64_t id;
};
```


### `@struct.members` {#spectree_struct_members}

*Optional.*
An ordered mapping, *i.e.* a sequence of mappings with a single key each.
Use `members` to define the members of the struct, in order.

**Example:**

```yaml
type: struct
members:                  # <- the members, in order
  - x: double
  - y: double
```


### `@struct.members[*].<member_name>` {#spectree_struct_members_item_member_name}

A \ref spectree_datatype.
Use `<member_name>` to define a member named `<member_name>`, of this type.

**Example:**

```yaml
type: struct
members:
  - x: double
  - neighbors: {type: array, subtype: int, size: 4}   # <- a member named neighbors, of an array type
```


## `@tuple` {#spectree_tuple}

A \ref spectree_datatype whose \ref spectree_datatype_type is `tuple`, a sequence of unnamed elements.

**Example:**

```yaml
data:
  pair:                   # <- a tuple of an int32 and a double
    type: tuple
    elements: [int32, double]
```


### `@tuple.buffersize` {#spectree_tuple_buffersize}

*Optional.*
An integer-valued \ref spectree_expression.
Use `buffersize` to set the overall size of the tuple in bytes, including potential padding.
It **must** be specified if and only if the elements have a \ref spectree_tuple_elements_item_disp.
If omitted, the size is that of the equivalent C `struct`, including the padding that aligns its end.

**Example:**

```yaml
type: tuple
buffersize: 16            # <- required with explicit displacements
elements:
  - {disp: 0, type: int32}
  - {disp: 8, type: double}
```


### `@tuple.elements` {#spectree_tuple_elements}

*Required.*
A sequence.
Use `elements` to define the elements of the tuple, in order.

**Example:**

```yaml
type: tuple
elements: [int32, double] # <- the elements, in order
```


### `@tuple.elements[*]` {#spectree_tuple_elements_item}

A \ref spectree_datatype, with an optional additional \ref spectree_tuple_elements_item_disp key when it is given as a mapping.
Use each element of `elements` to define an element of the tuple, of this type.

**Example:**

```yaml
type: tuple
elements:
  - int32
  - {type: array, subtype: double, size: 3}   # <- an element of an array type
```


### `@tuple.elements[*].disp` {#spectree_tuple_elements_item_disp}

*Optional.*
An integer-valued \ref spectree_expression.
Use `disp` to place the element at this offset in bytes from the base address of the tuple.
Either all elements **must** have a `disp` key, or none of them.
If none has one, the elements are laid out as the members of a C `struct`: each at the first offset after the previous one that matches its
alignment.

**Example:**

```yaml
type: tuple
buffersize: 16
elements:
  - {disp: 0, type: int32}
  - {disp: 8, type: double}   # <- 8 bytes after the start of the tuple
```


