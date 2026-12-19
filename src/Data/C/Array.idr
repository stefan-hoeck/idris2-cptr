module Data.C.Array

import Control.Monad.Resource
import Data.Buffer
import Data.C.Deref
import Data.C.Integer
import Data.C.SizeOf
import Data.Linear.ELift1
import Data.Vect

import public Data.Fin
import public Data.Linear.Token
import public Data.Array.Index
import public Data.C.Struct

import Syntax.T1

%default total

--------------------------------------------------------------------------------
-- FFI
--------------------------------------------------------------------------------

export %foreign "C__collect_safe:cptr_copy, cptr-idris"
prim__copy_pp : AnyPtr -> AnyPtr -> Bits32 -> PrimIO ()

export %foreign "C:cptr_copy, cptr-idris"
prim__copy_pb : AnyPtr -> Buffer -> Bits32 -> PrimIO ()

export %foreign "C:cptr_copy, cptr-idris"
prim__copy_bp : Buffer -> AnyPtr -> Bits32 -> PrimIO ()

export %foreign "C:cptr_inc_ptr, cptr-idris"
                "scheme,chez:(lambda (p x y) (+ p (* x y)))"
prim__inc_ptr : AnyPtr -> Bits32 -> Bits32 -> AnyPtr

export %foreign "C:cptr_scrub, cptr-idris"
prim__scrub : AnyPtr -> Bits32 -> PrimIO ()

--------------------------------------------------------------------------------
-- Immutable API
--------------------------------------------------------------------------------

||| A wrapped pointer to a C-array holding `n` values of (C-primitive)
||| type `a`.
|||
||| Reading from such an array is O(1) and can be done in pure functions.
|||
||| See `CArrayIO` for a version of mutable C arrays running in `IO`.
||| See `CArray` for an mutable wrapper to be used in pure (linear) code.
|||
||| Note : In general, this type is not for prolonged storage in an Idris data
|||        structure (although this is still possible), because it needs to be
|||        eventually freed. A typical use case is to make use of this for
|||        its pure and clean API, but to do so from within `IO` or `F1` by
|||        using `withIArray`.
export
record CIArray (n : Nat) (a : Type) where
  constructor IA
  ptr : AnyPtr

parameters {0 a      : Type}
           {0 n      : Nat}
           {auto so  : SizeOf a}
           {auto dr  : Deref a}

  export %inline
  at : CIArray n a -> Fin n -> a
  at r x =
    let MkIORes v _ := toPrim (deref $ prim__inc_ptr r.ptr (sizeof a) (cast $ finToNat x)) %MkWorld
     in v

  export %inline
  ix : CIArray n a -> (0 m : Nat) -> (x : Ix (S m) n) => a
  ix r m = at r (ixToFin x)

  export %inline
  atNat : CIArray n a -> (m : Nat) -> (0 lt : LT m n) => a
  atNat r m = at r (natToFinLT m)

  foldrI : (m : Nat) -> (0 _ : LTE m n) => (a -> b -> b) -> b -> CIArray n a -> b
  foldrI 0     _ x r = x
  foldrI (S k) f x r = foldrI k f (f (atNat r k) x) r

  foldrKV_ :
       (m : Nat)
    -> {auto 0 prf : LTE m n}
    -> (Fin n -> a -> b -> b)
    -> b
    -> CIArray n a
    -> b
  foldrKV_ 0     _ x r = x
  foldrKV_ (S k) f x r =
    let fin := natToFinLT k @{prf} in foldrKV_ k f (f fin (at r fin) x) r

  foldlI : (m : Nat) -> (x : Ix m n) => (b -> a -> b) -> b -> CIArray n a -> b
  foldlI 0     _ v r = v
  foldlI (S k) f v r = foldlI k f (f v (ix r k)) r

  foldlKV_ :
       (m : Nat)
    -> {auto x : Ix m n}
    -> (Fin n -> b -> a -> b)
    -> b
    -> CIArray n a
    -> b
  foldlKV_ 0     _ v r = v
  foldlKV_ (S k) f v r =
    let fin := ixToFin x in foldlKV_ k f (f fin v (at r fin)) r

  ontoVect :
       (r : CIArray n a)
    -> Vect m a
    -> (k : Nat)
    -> {auto 0 lt : LTE k n}
    -> Vect (m+k) a
  ontoVect r vs 0     = rewrite plusCommutative m 0 in vs
  ontoVect r vs (S x) =
    let v := atNat r x {lt}
     in rewrite sym (plusSuccRightSucc m x) in ontoVect r (v::vs) x

parameters {n : Nat}
           {auto sz : SizeOf a}
           {auto de : Deref a}

  ||| Reads the values from a C pointer into a vector.
  export %inline
  toVect : (r : CIArray n a) -> Vect n a
  toVect r = ontoVect r [] n

  ||| Right fold over the values of an array plus their indices.
  export %inline
  foldrKV : (Fin n -> a -> b -> b) -> b -> CIArray n a -> b
  foldrKV = foldrKV_ n

  ||| Right fold over the values of an array
  export %inline
  foldr : (a -> b -> b) -> b -> CIArray n a -> b
  foldr = foldrI n

  ||| Left fold over the values of an array plus their indices.
  export %inline
  foldlKV : (Fin n -> b -> a -> b) -> b -> CIArray n a -> b
  foldlKV = foldlKV_ n

  ||| Left fold over the values of an array
  export %inline
  foldl : (b -> a -> b) -> b -> CIArray n a -> b
  foldl = foldlI n

--------------------------------------------------------------------------------
-- Mutable C Arrays
--------------------------------------------------------------------------------

||| Allocates a pointer of the given size and uses it for running
||| the given computation. The pointer is freed afterwards.
export %inline
withPtr : HasIO io => Bits32 -> (AnyPtr -> io a) -> io a
withPtr sz f = Prelude.do
  ptr <- pure $ prim__malloc sz
  res <- f ptr
  primIO $ prim__free ptr
  pure res

||| A wrapped pointer to a C-array holding `n` values of (C-primitive)
||| type `a`.
|||
||| Reading from and writing to such an array is O(1) and runs in `IO`.
|||
||| See `CArray` for a pure version of mutable C arrays using linear types.
||| See `CArrayS` for a pure versoin of mutable C arrays using linear types (overwritting/scrubbing before freeing).
||| See `CArrayIO` for a version of mutable C arrays usable in IO.
||| See `CArrayIOS` for a version of the mutable C arrays usuable in IO (overwritting/scrubbing before freeing)
|||
||| Note : In typical use cases, the memory allocated for a C array must
|||        be manually released with a call to `free` unless it is part
|||        of a larger structure `Struct` or managed by an external library.
export
record PrimCArray (s : Type) (b : Bool) (n : Nat) (a : Type) where
  constructor PCA
  ptr : AnyPtr

||| Convenience alias for `PrimCArray s False n a`
public export
0 CArray : (s : Type) -> (n : Nat) -> (a : Type) -> Type
CArray s n a = PrimCArray s False n a

||| Convenience alias for `PrimCArray s True n a`
public export
0 CArrayS : (s : Type) -> (n : Nat) -> (a : Type) -> Type
CArrayS s n a = PrimCArray s True n a

||| Convenience alias for `PrimCArray World False n a`
public export
0 CArrayIO : (n : Nat) -> (a : Type) -> Type
CArrayIO n a = PrimCArray World False n a

||| Convenience alias for `PrimCArray World True n a`
public export
0 CArrayIOS : (n : Nat) -> (a : Type) -> Type
CArrayIOS n a = PrimCArray World True n a

public export %inline
{n : Nat} -> SizeOf a => SizeOf (CArray s n a) where
  sizeof_ = cast n * sizeof a

export %inline
unsafeUnwrap : PrimCArray s b n a -> AnyPtr
unsafeUnwrap = ptr

export %inline
unsafeWrap : AnyPtr -> PrimCArray s b n a
unsafeWrap = PCA

public export
0 IOBox : Type -> Type
IOBox = CArrayIO 1

public export
0 Box : Type -> Type -> Type
Box s = CArray s 1

--------------------------------------------------------------------------------
-- Linear API
--------------------------------------------------------------------------------

||| Allocates a new C-pointer of `sizeof a * n` bytes.
export %inline
malloc1 :
     (0 a : Type)
  -> {auto so : SizeOf a}
  -> (n : Nat)
  -> F1 s (PrimCArray s b n a)
malloc1 a n t =
  let p := prim__malloc (cast n * sizeof a)
   in PCA p # t

||| Like `malloc1` but resets all allocated bytes to zero.
export %inline
calloc1 :
     (0 a : Type)
  -> {auto so : SizeOf a}
  -> (n : Nat)
  -> F1 s (PrimCArray s b n a)
calloc1 a n t =
  let p := prim__calloc (cast n) (sizeof a)
   in PCA p # t

||| Frees the memory allocated for a C array without
||| overwriting its contents.
export %inline
free1 : (r : CArray s n a) -> F1' s
free1 r = ffi (prim__free r.ptr)

||| Overwrites the contents of a C array before freeing
||| the underlying memory.
export %inline
frees1 : {0 a : Type} -> {auto so : SizeOf a} -> {n : Nat} -> (r : CArrayS s n a) -> F1' s
frees1 r t =
  let () # t := ffi (prim__scrub r.ptr (cast n * sizeof a)) t
   in ffi (prim__free r.ptr) t

||| Extracts the first value stored in a C pointer.
export %inline
unbox : Deref a => (r : PrimCArray s b (S n) a) -> F1 s a
unbox r = ffi $ toPrim (deref r.ptr)

parameters {0 f      : Type -> Type}
           {0 n      : Nat}
           {0 s      : Type}
           {auto sr  : Struct f}
           {auto so  : SizeOf (f s)}
           (r        : PrimCArray s b n (f s))

  ||| Reads a struct from a C-pointer at the given position.
  export %inline
  getStruct : Fin n -> F1 s (f s)
  getStruct x t =
    let ptr := prim__inc_ptr r.ptr (cast $ finToNat x) (sizeof $ f s)
     in swrap ptr # t

  ||| Reads a struct from a C-pointer at the given position.
  export %inline
  getStructIx : (0 m : Nat) -> (x : Ix (S m) n) => F1 s (f s)
  getStructIx m = getStruct (ixToFin x)

  ||| Reads a struct from a C-pointer at the given position.
  export %inline
  getStructNat : (m : Nat) -> (0 lt : LT m n) => F1 s (f s)
  getStructNat m = getStruct (natToFinLT m)

parameters {0 a      : Type}
           {0 n      : Nat}
           {auto so  : SizeOf a}
           (r        : PrimCArray s b n a)

  ||| Reads a value from a C-pointer at the given position.
  export %inline
  get : Deref a => Fin n -> F1 s a
  get x = ffi $ toPrim (deref $ prim__inc_ptr r.ptr (cast $ finToNat x) (sizeof a))

  ||| Reads a value from a C-pointer at the given position.
  export %inline
  getIx : Deref a => (0 m : Nat) -> (x : Ix (S m) n) => F1 s a
  getIx m = get (ixToFin x)

  ||| Reads a value from a C-pointer at the given position.
  export %inline
  getNat : Deref a => (m : Nat) -> (0 lt : LT m n) => F1 s a
  getNat m = get (natToFinLT m)

  ||| Writes a value to a C pointer at the given position.
  export %inline
  set : SetPtr a => Fin n -> a -> F1' s
  set x v = ffi $ toPrim (setPtr (prim__inc_ptr r.ptr (cast $ finToNat x) (sizeof a)) v)

  ||| Writes a value to a C pointer at the given position.
  export %inline
  setIx : SetPtr a => (0 m : Nat) -> (x : Ix (S m) n) => a -> F1' s
  setIx m = set (ixToFin x)

  ||| Writes a value to a C pointer at the given position.
  export %inline
  setNat : SetPtr a => (m : Nat) -> (0 lt : LT m n) => a -> F1' s
  setNat m = set (natToFinLT m)

  writeVect1 : SetPtr a => Vect k a -> Ix k n => F1' s
  writeVect1           []        t = () # t
  writeVect1 {k = S m} (x :: xs) t =
    let _ # t := setIx m x t
     in writeVect1 xs t

  ||| Writes the values from a vector to a C pointer
  export %inline
  writeVect : SetPtr a => Vect n a -> F1' s
  writeVect as = writeVect1 as

  ||| Temporarily wraps the mutable array in an immutable wrapper and
  ||| run a computation with that.
  |||
  ||| This is safe, because the pure function cannot possibly share the
  ||| immutable array by storing it in a mutable reference. It is
  ||| referentially transparent, because we call it from a linear context.
  export %inline
  withIArray : (CIArray n a -> c) -> F1 s c
  withIArray f t = f (IA r.ptr) # t

||| Writes the values from a list to a C pointer
export %inline
writeList :
     {auto so  : SizeOf a}
  -> {auto sp  : SetPtr a}
  -> (as       : List a)
  -> (r        : PrimCArray s b (length as) a)
  -> F1' s
writeList as r = writeVect r (fromList as)

||| Allocates a C array, runs a computation, and releases
||| the array using the supplied cleanup operation.
|||
||| The Boolean index is erased because cleanup behavior
||| is supplied explicitly rather than selected by inspecting b.
export
withPrimCArray :
     SizeOf a
  => {0 b : Bool}
  -> (n : Nat)
  -> (release : forall s . PrimCArray s b n a -> F1' s)
  -> (f : forall s . PrimCArray s b n a -> F1 s c)
  -> c
withPrimCArray n release f =
  run1 $ \t =>
    let r  # t := malloc1 a n t
        v  # t := f r t
        () # t := release r t
     in v # t

||| Allocates a C array, runs a computation, and frees
||| the underlying memory afterward.
export
withCArray :
     SizeOf a
  => (n : Nat)
  -> (f : forall s . CArray s n a -> F1 s b)
  -> b
withCArray n f =
  withPrimCArray n free1 f

||| Allocates a C array, runs a computation, and securely
||| scrubs the underlying memory before freeing it.
export
withCArrayS :
     SizeOf a
  => (n : Nat)
  -> (f : forall s . CArrayS s n a -> F1 s b)
  -> b
withCArrayS n f =
  withPrimCArray n frees1 f

--------------------------------------------------------------------------------
-- Lift1 API
--------------------------------------------------------------------------------

parameters {auto has : Lift1 s f}

  ||| Allocates a new C-pointer of `sizeof a * n` bytes.
  export %inline
  malloc : (0 a : Type) -> SizeOf a => (n : Nat) -> f (PrimCArray s b n a)
  malloc a n = lift1 (malloc1 a n)

  ||| Like `malloc` but resets all allocated bytes to zero.
  export %inline
  calloc : (0 a : Type) -> SizeOf a => (n : Nat) -> f (PrimCArray s b n a)
  calloc a n = lift1 (calloc1 a n)

  ||| Frees a C array without scrubbing its contents.
  |||
  ||| Note: Only call this if the C array is no longer used and has been
  |||       allocated via a call to `malloc` or `alloc` (either in C land
  |||       or in Idris). Afterwards, it is no longer safe to use the array
  |||       for reading or writing, nor is it safe to call `free` on it again.
  |||
  |||       For safe resource management, use the linear version of
  |||       C arrays if possible. Otherwise, consider using a safer monad
  |||       than `IO` if possible.
  export %inline
  free : CArray s n a -> f ()
  free arr = lift1 (free1 arr)

  ||| Scrubs and frees a C array.
  |||
  ||| Note: Only call this if the C array is no longer used and has been
  |||       allocated via a call to `malloc` or `alloc` (either in C land
  |||       or in Idris). Afterwards, it is no longer safe to use the array
  |||       for reading or writing, nor is it safe to call `free` on it again.
  |||
  |||       For safe resource management, use the linear version of
  |||       C arrays if possible. Otherwise, consider using a safer monad
  |||       than `IO` if possible.
  export %inline
  frees : {n : Nat} -> SizeOf a => CArrayS s n a -> f ()
  frees arr = lift1 (frees1 arr)

  export %inline
  fromList : SizeOf a => SetPtr a => (as : List a) -> f (PrimCArray s b (length as) a)
  fromList as = Prelude.do
    arr <- malloc a (length as)
    lift1 $ writeList as arr
    pure arr

--------------------------------------------------------------------------------
-- Resource
--------------------------------------------------------------------------------

export %inline
ELift1 s f => Resource f (CArray s n a) where
  cleanup arr = lift1 (free1 arr)

export %inline
{n : Nat} -> ELift1 s f => SizeOf a => Resource f (CArrayS s n a) where
  cleanup arr = lift1 (frees1 arr)
