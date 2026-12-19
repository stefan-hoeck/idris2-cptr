# idris2-cptr: Fun with C-Pointers

A small library for working with raw C pointers, unboxed C arrays, and C
structs in Idris2. It provides a dependently typed interface to native memory,
with support for locally scoped mutation using linear state tokens as well as
explicit memory management in `IO`.

## Features

- Typed, length-indexed arrays backed by contiguous C memory.
- Constant-time element access using `Fin`, `Ix`, or natural numbers with
  proofs of their bounds.
- Mutable arrays in linear computations and effectful programs.
- Temporary immutable array views, with folds and conversion to vectors.
- Ordinary and zero-initialized allocation, with scoped allocation helpers.
- Array variants that overwrite their contents before releasing memory.
- Specialized byte arrays using Chez Scheme's foreign-memory primitives.
- Type-directed pointer reads, writes, and size calculations.
- Build-time generation of platform-specific C and POSIX integer types.
- Typed wrappers for C structs and a utility for generating struct bindings.

## Installation

The easiest way to install the library is with [pack](https://github.com/stefan-hoeck/idris2-pack):

```sh
pack install cptr
```

Add `cptr` to the dependencies in your application's `.ipkg` file:

```idris
depends = base
        , cptr
```

For direct use of the linear mutable references in the examples below,
include `ref1` in your application's dependencies as well.

The library builds native support code, so Bash, Make, a C compiler, and the
appropriate system headers are required. Pack might ask for permission to run
the package's custom build hooks.

For a local build:

```sh
git clone https://github.com/stefan-hoeck/idris2-cptr.git
cd idris2-cptr
pack build cptr.ipkg
```

## Motivation

When interfacing with C libraries, we often need to allocate memory, pass a
pointer to a foreign function, and read the resulting values. Working directly
with `AnyPtr` leaves much of the bookkeeping to the programmer: the type of
an object, the number of allocated elements, and the validity of an index are
not reflected in the type of the pointer.

This library adds a thin abstraction over these operations. Array lengths and
element types are represented in Idris types, while the data itself remains
in native memory. Linear state tokens allow us to sequence mutations without
requiring an `IO` action for every local computation.

The intent is not to hide the foreign memory model, but to make working with
it more convenient and to express useful invariants in the type system.

## Architecture

```mermaid
flowchart TD
    User[Idris2 application]
    Ptr[Data.C.Ptr]
    Array[Data.C.Array]
    Byte[Data.C.Array8]
    Struct[Data.C.Struct]
    Deref[Data.C.Deref]
    Size[Data.C.SizeOf]
    Integer[Data.C.Integer]
    C[Native support library: cptr-idris]
    Chez[Chez Scheme foreign primitives]
    Mem[(Native memory)]

    User --> Ptr
    User --> Byte
    Ptr --> Array
    Ptr --> Struct
    Ptr --> Deref
    Ptr --> Size
    Ptr --> Integer
    Array --> Deref
    Array --> Size
    Array --> Struct
    Struct --> Size
    Size --> Integer
    Array --> C
    Array --> Chez
    Struct --> C
    Struct --> Chez
    Deref --> C
    Deref --> Chez
    Byte --> Chez
    Byte --> C
    C --> Mem
    Chez --> Mem
```

`Data.C.Ptr` is the main entry point for the generic API. The specialized
byte-array API is imported separately from `Data.C.Array8`.

The native support library supplies allocation, deallocation, pointer
arithmetic, memory copying, scrubbing, and primitive pointer access. Several
operations also have direct Chez Scheme implementations.

## C arrays

### Representation

Generic mutable arrays are represented by `PrimCArray s b n a`. The indices
of this type describe different aspects of the array:

| Parameter | Meaning |
| --- | --- |
| `s` | State associated with the mutable computation. |
| `b` | Cleanup policy: ordinary or scrub-before-free. |
| `n` | Number of elements. |
| `a` | Type of each element. |

The following aliases are available:

| Type | Description |
| --- | --- |
| `CArray s n a` | Mutable array with ordinary cleanup. |
| `CArrayS s n a` | Mutable array with scrubbing cleanup. |
| `CArrayIO n a` | Ordinary mutable array in `World`. |
| `CArrayIOS n a` | Scrubbing mutable array in `World`. |
| `CIArray n a` | Immutable view of a C array. |
| `Box s a` | Ordinary mutable array of length one. |
| `IOBox a` | Ordinary single-element array in `World`. |

The wrapper holds a pointer, not an Idris collection of boxed elements. For
example, an array of four `Bits32` values has a 16-byte payload:

```mermaid
flowchart LR
    A["CArray s 4 Bits32"] --> P[AnyPtr]
    P --> E0["0: 4 bytes"]
    E0 --- E1["1: 4 bytes"]
    E1 --- E2["2: 4 bytes"]
    E2 --- E3["3: 4 bytes"]
```

Element `i` is located at the base address plus `i * sizeof a` bytes. There
is no traversal of the preceding elements when reading or writing an entry.

### Working with mutable arrays

For local computations, use `withCArray`. It allocates an array, passes it to
a linear computation, and frees the memory when that computation returns.

```idris
import Data.C.Ptr
import Data.Linear.Ref1
import Syntax.T1

example : Bits32
example =
  withCArray 4 $ \r => T1.do
    set r FZ 42
    get r FZ
```

The result is `42`. Although the computation allocates and mutates foreign
memory, the mutation is local to the computation and the result is an ordinary
Idris value.

`T1.do` provides syntax for sequencing functions over a linear state token.
Without this syntax, the same computation can be written explicitly:

```idris
exampleToken : Bits32
exampleToken =
  withCArray 4 $ \r => \t =>
    let () # t := set r FZ 42 t
        v  # t := get r FZ t
     in v # t
```

For an introduction to this programming style, see
[idris2-ref1](https://github.com/stefan-hoeck/idris2-ref1) and
[idris2-elin](https://github.com/stefan-hoeck/idris2-elin).

### Indexing

The array length is part of its type. There are three ways to express a valid
index, corresponding to the following groups of operations:

| Immutable | Mutable read | Mutable write | Index |
| --- | --- | --- | --- |
| `at` | `get` | `set` | `Fin n` |
| `ix` | `getIx` | `setIx` | Literal with `Ix` evidence |
| `atNat` | `getNat` | `setNat` | `Nat` with `LT` evidence |

```idris
second : Bits32
second =
  withCArray 4 $ \r => T1.do
    set r (FS FZ) 20
    get r (FS FZ)
```

A `Fin 4` can only describe indices zero through three. In contrast to a raw
pointer offset, an out-of-range index cannot be supplied through this API
without circumventing the type system.

The bounds are relative to the declared array length. They do not establish
that an arbitrary foreign pointer actually refers to that much memory.

### Allocation and initialization

`malloc1` and `calloc1` allocate arrays in a linear computation. Their lifted
counterparts, `malloc` and `calloc`, work in a context implementing `Lift1`.

Memory allocated using `malloc1`, `malloc`, or `withCArray` is not generally
initialized. Write values before reading them. Use `calloc1` or `calloc` when
zero-initialized storage is required. An all-zero byte representation need
not be a meaningful initialized value for every foreign type.

The `b` index selects the appropriate cleanup interface, it does not change
the allocation layout. The allocation functions are polymorphic in `b`.

### Immutable array views

Sometimes we only need to read values from an array. Instead of sequencing
individual `get` operations, we can temporarily expose an immutable view
through `withIArray` and use ordinary pure functions on it.

```idris
import Data.Vect

values : Vect 4 Bits32
values =
  withCArray 4 $ \r => T1.do
    writeVect r [10, 20, 30, 40]
    withIArray r toVect

sumValues : Bits32
sumValues =
  withCArray 4 $ \r => T1.do
    writeVect r [10, 20, 30, 40]
    withIArray r (Data.C.Array.foldl (+) 0)
```

The first computation returns a vector, while the second returns `100`.
`withIArray` does not copy the native storage. It passes a read-only wrapper
around the same pointer to the supplied function. `toVect`, on the other hand,
reads the elements into an Idris vector.

```mermaid
flowchart TD
    A[Allocate mutable CArray] --> B[Initialize elements]
    B --> C[withIArray]
    C --> D[Temporary CIArray view]
    D --> E[Fold or copy values]
    E --> F[Return ordinary Idris value]
    F --> G[Release native memory]
```

A `CIArray` is not a persistent immutable snapshot. Do not return or retain
this wrapper beyond the lifetime of the underlying memory, or use it while
another alias is modifying the array. Return copied values instead.

### Working in IO

Arrays can also be allocated in an effectful context. The `World` aliases are
useful when integrating with other foreign functions.

```idris
ioExample : IO Bits32
ioExample = do
  r <- the (IO (CArrayIO 1 Bits32)) (calloc Bits32 1)
  runIO (set r FZ 42)
  v <- runIO (get r FZ)
  free r
  pure v
```

Here `runIO` executes the linear operations in `IO`. Unlike `withCArray`,
manual allocation requires the caller to arrange cleanup. Where appropriate,
use the `Resource` instances with an effect context supporting `ELift1`.

### Scrubbing arrays

For buffers containing sensitive data, it can be desirable to overwrite the
native allocation before returning it to the allocator. `CArrayS` and
`CArrayIOS` identify arrays intended for this cleanup policy.

```idris
scrubbedExample : Bits8
scrubbedExample =
  withCArrayS 3 $ \r => T1.do
    writeVect r [10, 20, 30]
    get r FZ
```

`withCArrayS` uses `frees1` instead of `free1`. For explicitly managed
arrays, use `frees1` or its lifted counterpart `frees`.

```mermaid
flowchart TD
    A[Allocate array] --> B[Use array]
    B --> C{Cleanup policy}
    C -->|Ordinary| D[free1]
    C -->|Scrubbing| E[frees1]
    E --> F[Overwrite allocation with zero bytes]
    F --> G[Free native memory]
    D --> G
```

The C scrubbing routine writes zero bytes through a volatile pointer. This
is intended to prevent the compiler from eliminating the overwrite as a
redundant store.

Scrubbing applies only to the underlying allocation. It does not erase
copies in Idris values, other native allocations, registers, or memory managed
by another library. It is not a complete secret-management mechanism.

## Specialized byte arrays

`Data.C.Array8` provides a separate API for arrays of `Bits8`. The layout is
one byte per element, and indexed reads and writes use Chez Scheme's
`foreign-ref` and `foreign-set!` directly.

| Generic | Byte-specialized |
| --- | --- |
| `PrimCArray s b n a` | `PrimCArray8 s b n` |
| `CArray s n a` | `CArray8 s n` |
| `CArrayS s n a` | `CArray8S s n` |
| `CArrayIO n a` | `CArray8IO n` |
| `CArrayIOS n a` | `CArray8IOS n` |
| `CIArray n a` | `CIArray8 n` |

The allocation, indexing, folding, and cleanup operations largely mirror the
generic API, but allocation does not need an element-type argument.

```idris
import Data.C.Array8 as A8
import Data.Vect
import Syntax.T1

bytes : Vect 4 Bits8
bytes =
  A8.withCArray 4 $ \r => T1.do
    A8.writeVect r [1, 2, 3, 4]
    A8.withIArray r A8.toVect
```

This module is particularly useful for native byte buffers when targeting
Chez Scheme. Its byte-access primitives currently have Chez-specific foreign
definitions, so do not assume this specialized API works on every code
generator. The generic `CArray s n Bits8` is an alternative to consider.

## Working with raw pointers

`Data.C.Deref` defines two interfaces for reading and writing C objects:

- `Deref a`, whose `deref` operation reads an `a` from an `AnyPtr` in `IO`.
- `SetPtr a`, whose `setPtr` operation writes an `a` to an `AnyPtr` in `IO`.

Instances are provided for signed and unsigned 8-, 16-, 32-, and 64-bit
integers, `String`, `Maybe String`, and `AnyPtr`.

`Data.C.SizeOf` defines `SizeOf`, which describes the storage size of an
object in bytes. Use `sizeof` with an explicit type argument:

```idris
wordSize : Bits32
wordSize = sizeof Bits32

pointerSize : Bits32
pointerSize = sizeof AnyPtr
```

For strings and pointer-valued elements, the size describes the pointer slot,
not the size of the pointed-to object. A `Maybe String` uses a null string
pointer to represent `Nothing`.

For temporary raw allocations, `withPtr` takes a byte count and a callback:

```idris
rawExample : IO Bits32
rawExample =
  withPtr (sizeof Bits32) $ \p => do
    setPtr p (the Bits32 123)
    deref p
```

`withPtr` frees its allocation after the callback returns normally. It is not
an exception-safe bracket for arbitrary runtime failures.

### Interoperating with external libraries

`unsafeWrap` and `unsafeUnwrap` provide conversions between raw pointers and
ordinary mutable array wrappers. These are useful when a C API expects an
existing array or returns a pointer to native storage.

Wrapping a pointer does not allocate, copy, validate, or transfer ownership of
its memory. Similarly, unwrapping a pointer does not extend its lifetime.
Ensure that the foreign allocation has the appropriate size, alignment, and
element representation before constructing an array wrapper.

## C structs

The `Struct` interface in `Data.C.Struct` abstracts over state-indexed
wrappers around native structs. Its operations `swrap` and `sunwrap` convert
between a raw pointer and a wrapper. `WrappedPtr` supplies the corresponding
`wrap` and `unwrap` interface for ordinary pointer wrappers.

A minimal wrapper for a C struct containing one `uint32_t` might look like
this, assuming its size has been verified against the target C ABI:

```idris
record Counter (s : Type) where
  constructor MkCounter
  ptr : AnyPtr

Struct Counter where
  swrap = MkCounter
  sunwrap = ptr

SizeOf (Counter s) where
  sizeof_ = 4
```

For actual bindings, obtain the structure size using the C compiler rather
than assuming a layout. Padding and alignment can vary by platform.

| Operation | Description |
| --- | --- |
| `allocStruct1` / `allocStruct` | Allocate uninitialized storage. |
| `callocStruct1` / `callocStruct` | Allocate zero-initialized storage. |
| `freeStruct1` / `freeStruct` | Release the allocation. |
| `getStruct` | Obtain a wrapper for a struct inside an array. |
| `getStructIx` / `getStructNat` | Alternative indexed struct access. |

`getStruct` points into the original allocation. It does not allocate a new
struct or copy the existing one. Do not independently free a pointer into an
array or retain the wrapper beyond the lifetime of the parent allocation.

### Generating struct bindings

The repository includes an experimental `struct-gen` application for reducing
the boilerplate involved in writing bindings to C structs.

```sh
pack install-app struct-gen
```

Its input consists of four header lines followed by comma-separated field
descriptions. For example, a description of `struct timespec` could be stored
in `timespec.txt`:

```text
timespec
Timespec
TS
cptr-idris
time_t,tv_sec,seconds,TimeT
long,tv_nsec,nanoseconds,NsecT
```

The header lines specify the C struct name, Idris record name, constructor,
and native library name. Each subsequent line specifies the C field type,
C field name, Idris accessor name, and Idris field type.

```sh
struct-gen -c timespec.txt
struct-gen -i timespec.txt
```

Use `-C` and `-I` to omit setters from the C and Idris output respectively.
The generated C fragments include size reporting and field-access functions,
the Idris fragments include foreign declarations and pointer wrappers.

The output is a starting point, not a complete standalone binding. In
particular, the current generator emits wrapper definitions using the older
`Struct` interface and must be adapted to the state-indexed interface above.
Supply the necessary headers, imports, target-specific sizes, and native
build integration before compiling the generated fragments.

## Platform-specific types

C types such as `long` and `size_t` are not necessarily represented by the same
Idris primitive on every target. `Data.C.Integer` is generated during the
build to reflect the host C environment.

It provides aliases including `CInt`, `UInt`, `Long`, `ULong`, `SizeT`,
`SsizeT`, `TimeT`, `OffT`, and other system types, along with size constants
such as `AnyPtrSize` and `TimespecSize`.

```mermaid
flowchart TD
    A[Build cptr.ipkg] --> B[gencode.sh]
    B --> C[Compile codegen utilities]
    B --> D[Build native support library]
    C --> E[Run integer_gen]
    E --> F[Generate Data.C.Integer]
    F --> G[Compile Idris modules]
    D --> H[Install native support library]
```

The checked-in `Data.C.Integer` serves as a placeholder for development tools.
The build replaces it with definitions generated on the build machine. When
cross-compiling, ensure that the generated definitions match the target ABI.

## API overview

### Modules

| Module | Description |
| --- | --- |
| `Data.C.Ptr` | Re-exports the generic pointer and array API. |
| `Data.C.Array` | Generic mutable arrays and immutable views. |
| `Data.C.Array8` | Specialized byte-array API for Chez Scheme. |
| `Data.C.Deref` | Type-directed pointer reads and writes. |
| `Data.C.SizeOf` | Type-directed C object sizes. |
| `Data.C.Integer` | Generated C and POSIX type aliases. |
| `Data.C.Struct` | Pointer wrappers and struct allocation. |

### Array operations

The following names are shared by the generic and specialized array APIs
unless otherwise indicated.

| Operation | Description |
| --- | --- |
| `malloc1`, `malloc` | Allocate uninitialized native storage. |
| `calloc1`, `calloc` | Allocate zero-initialized native storage. |
| `withCArray` | Scope an ordinary allocation to a computation. |
| `withCArrayS` | Scope an allocation with scrubbing cleanup. |
| `withPrimCArray` | Scope generic allocation with supplied cleanup. |
| `withPrimCArray8` | Byte-array equivalent of `withPrimCArray`. |
| `free1`, `free` | Release ordinary array storage. |
| `frees1`, `frees` | Scrub and release array storage. |
| `get`, `set` | Read or write a mutable element. |
| `getIx`, `setIx` | Access using `Ix` evidence. |
| `getNat`, `setNat` | Access using a natural number and proof. |
| `writeVect`, `writeList` | Write a length-matched collection. |
| `fromList` | Allocate and initialize an array from a list. |
| `withIArray` | Temporarily expose an immutable view. |
| `at`, `ix`, `atNat` | Read an immutable element. |
| `toVect` | Read elements into an Idris vector. |
| `foldl`, `foldr` | Fold over the elements. |
| `foldlKV`, `foldrKV` | Fold over elements and their indices. |
| `unsafeWrap`, `unsafeUnwrap` | Convert to or from a raw pointer. |
| `unbox` (generic) | Read the first element of a nonempty array. |

### Complexity

For an array of `n` fixed-size primitive elements, excluding allocator and
foreign-runtime overhead:

| Operation | Time complexity |
| --- | --- |
| Indexed read or write | O(1) |
| Creating an immutable view | O(1) |
| Writing a vector or list | O(n) |
| Converting to a vector | O(n) |
| Folding over an array | O(n) |
| Zero-initialization or scrubbing | O(n) |

The native payload occupies `n * sizeof a` bytes for a generic array, or `n`
bytes for a specialized byte array. The Idris pointer wrapper and any copied
Idris values have their own storage costs.

## Memory management and limitations

The dependent types and linear APIs help with indexing and sequencing, but
native memory is still subject to the usual C lifetime and ownership rules.

- Prefer `withCArray` and `withCArrayS` for local computations.
- Release owned allocations once, using their matching cleanup operation.
- Never free borrowed pointers, interior pointers, or memory owned by another
  library unless that library explicitly transfers ownership.
- Initialize storage before reading it and avoid concurrent unsynchronized
  reads and writes through aliases.
- Do not let native pointers or temporary immutable views escape their valid
  lifetime. State tokens do not make the raw pointer itself linear.
- Keep allocation sizes within the range of the `Bits32` size calculations.
  The array allocation API does not return a checked allocation error, nor
  does it detect overflow of the size calculation.
- The scoped helpers sequence cleanup on normal completion. They do not
  promise cleanup after arbitrary native faults or runtime exceptions.
- For pointer-valued elements, freeing the array does not recursively free
  or scrub the pointed-to allocations. Respect their separate ownership.

## Testing

The repository includes a Hedgehog test suite, which can be run using Pack:

```sh
pack test cptr
```

The tests cover pointer write/read round trips for signed and unsigned
integer types, strings and optional strings, list round trips, and direct
verification that the native scrubbing operation overwrites the allocation
before it is freed. Both ordinary and scrubbing generic arrays are exercised
by the round-trip properties.

## Profiling

The `profile/` directory contains a pack project for profiling
against the [array](https://github.com/stefan-hoeck/idris2-array) library.
