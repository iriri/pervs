// Basically F#+ but worse. Also inspired by cannorin's prelude. Very impure,
// and in practice used to write the moral equivalent of bad GC'd Rust
module Pervs

#if !FABLE_COMPILER
type private Ascii               = System.Text.Ascii
#endif
type private CollectionsMarshal  = System.Runtime.InteropServices.CollectionsMarshal
#if !FABLE_COMPILER
type private MemoryExtensions    = System.MemoryExtensions
type private MemoryMarshal       = System.Runtime.InteropServices.MemoryMarshal
#endif
type private MethodImplAttribute = System.Runtime.CompilerServices.MethodImplAttribute
type private MethodImplOptions   = System.Runtime.CompilerServices.MethodImplOptions

type Reference<'a when 'a : not struct and 'a : not null> = 'a

type u8    = uint8
type u16   = uint16
type u32   = uint32
type u64   = uint64
type usize = unativeint
type i8    = int8
type i16   = int16
type i32   = int32
type i64   = int64
type isize = nativeint
type f32   = single
type f64   = double

type VOption<'a> = ValueOption<'a>

type [<Struct; RequireQualifiedAccess>] ROption<'a when Reference<'a>> =
   | __ of ('a | null)

   member inline this.IsSome =
      match this with
      | __ null -> false
      | __ _    -> true

   member inline this.IsNone =
      match this with
      | __ null -> true
      | __ _    -> false

   member inline this.Value =
      let (__ x) = this
      match x with
      | null -> invalidOp "ROption.Value"
      | x    -> x

type IEnumerator<'a>                         = System.Collections.Generic.IEnumerator<'a>
type Seq<'a>                                 = seq<'a>
type VSeq<'a, 'e when 'e :> IEnumerator<'a>> = abstract member GetEnumerator : unit -> 'e
type Span<'a>                                = System.ReadOnlySpan<'a>
type MSpan<'a>                               = System.Span<'a>
type Array<'a>                               = 'a[]

#if !FABLE_COMPILER
type [<Struct; RequireQualifiedAccess; CustomEquality; CustomComparison>] Vec<'a> =
   | __ of System.Collections.Immutable.ImmutableList<'a>

   member inline this.Item with get i =
      let (__ xs) = this
      xs[i]

   override this.Equals r =
      (this :> System.Collections.IStructuralEquatable).Equals (
         r, LanguagePrimitives.GenericEqualityERComparer)

   override this.GetHashCode () =
      (this :> System.Collections.IStructuralEquatable).GetHashCode (
         LanguagePrimitives.GenericEqualityComparer)

   interface System.IEquatable<Vec<'a>> with
      member this.Equals r =
         (this :> System.Collections.IStructuralEquatable).Equals (
            r, LanguagePrimitives.GenericEqualityERComparer)

#nowarn 1204
   interface System.Collections.IStructuralEquatable with
      member this.Equals (r, cmp) =
         let (__ l) = this
         match r with
         | :? Vec<'a> as (__ r) ->
            let mutable ok = true
            use mutable l  = l.GetEnumerator ()
            use mutable r  = r.GetEnumerator ()
            while ok && l.MoveNext () do
               if not (r.MoveNext ()) ||
                  not (LanguagePrimitives.HashCompare.GenericEqualityWithComparerIntrinsic
                     cmp l.Current r.Current)
               then ok <- false
            ok && not (r.MoveNext ())
         | _ -> false

      member this.GetHashCode cmp =
         let         (__ xs) = this
         let         mix x y = (x <<< 1) + y + 631
         let mutable res     = 0
         for x in xs do
            let h = LanguagePrimitives.HashCompare.GenericHashWithComparerIntrinsic cmp x
            res <- mix res h
         res
#warnon 1204

   interface System.IComparable with
      member this.CompareTo r =
         (this :> System.Collections.IStructuralComparable).CompareTo (
            r, LanguagePrimitives.GenericComparer)

   interface System.IComparable<Vec<'a>> with
      member this.CompareTo r =
         (this :> System.Collections.IStructuralComparable).CompareTo (
            r, LanguagePrimitives.GenericComparer)

#nowarn 1204
   interface System.Collections.IStructuralComparable with
      member this.CompareTo (r, cmp) =
         let (__ l) = this
         match r with
         | :? Vec<'a> as (__ r) ->
            let mutable c = 0
            use mutable l = l.GetEnumerator ()
            use mutable r = r.GetEnumerator ()
            while c = 0 && l.MoveNext () do
               if r.MoveNext () then
                  c <- LanguagePrimitives.HashCompare.GenericComparisonWithComparerIntrinsic
                     cmp l.Current r.Current
               else c <- 1
            if c = 0 && r.MoveNext () then -1 else c
         | _ -> invalidArg "that" "Cannot compare values of different types"
#warnon 1204

   interface System.Collections.IEnumerable with
      member this.GetEnumerator () =
         let (__ xs) = this
         (xs :> System.Collections.IEnumerable).GetEnumerator ()

   interface Seq<'a> with
      member this.GetEnumerator () =
         let (__ xs) = this
         (xs :> Seq<_>).GetEnumerator ()

   interface System.Collections.Immutable.IImmutableList<'a> with
      member this.Add x =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).Add x

      member this.AddRange ys =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).AddRange ys

      member this.Clear () =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).Clear ()

      member this.IndexOf (x, i, n, c) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).IndexOf (x, i, n, c)

      member this.Insert (i, x) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).Insert (i, x)

      member this.InsertRange (i, ys) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).InsertRange (i, ys)

      member this.LastIndexOf (x, i, n, c) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).LastIndexOf (x, i, n, c)

      member this.Remove (x, c) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).Remove (x, c)

      member this.RemoveAll p =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).RemoveAll p

      member this.RemoveAt i =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).RemoveAt i

      member this.RemoveRange (ys : Seq<_>, c) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).RemoveRange (ys, c)

      member this.RemoveRange (i : int, j) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).RemoveRange (i, j)

      member this.Replace (x, y, c) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).Replace (x, y, c)

      member this.SetItem (i, x) =
         let (__ xs) = this
         (xs :> System.Collections.Immutable.IImmutableList<_>).SetItem (i, x)

      member this.Item with get i =
         let (__ xs) = this
         (xs :> System.Collections.Generic.IReadOnlyList<_>)[i]

      member this.Count =
         let (__ xs) = this
         (xs :> System.Collections.Generic.IReadOnlyCollection<_>).Count

   interface System.Collections.Generic.IList<'a> with
      member this.Item
         with get i =
            let (__ xs) = this
            (xs :> System.Collections.Generic.IList<_>)[i]
         and set i x =
            let (__ xs) = this
            (xs :> System.Collections.Generic.IList<_>)[i] <- x

      member this.IndexOf x =
         let (__ xs) = this
         (xs :> System.Collections.Generic.IList<_>).IndexOf x

      member this.Insert (i, x) =
         let (__ xs) = this
         (xs :> System.Collections.Generic.IList<_>).Insert (i, x)

      member this.RemoveAt i =
         let (__ xs) = this
         (xs :> System.Collections.Generic.IList<_>).RemoveAt i

      member this.Add x =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).Add x

      member this.Clear () =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).Clear ()

      member this.Contains x =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).Contains x

      member this.CopyTo (ys, i) =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).CopyTo (ys, i)

      member this.Remove x =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).Remove x

      member this.Count =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).Count

      member this.IsReadOnly =
         let (__ xs) = this
         (xs :> System.Collections.Generic.ICollection<_>).IsReadOnly

   interface System.Collections.IList with
      member this.IsFixedSize =
         let (__ xs) = this
         (xs :> System.Collections.IList).IsFixedSize

      member this.IsReadOnly =
         let (__ xs) = this
         (xs :> System.Collections.IList).IsReadOnly

      member this.Item
         with get i =
            let (__ xs) = this
            (xs :> System.Collections.IList)[i]
         and set i x =
            let (__ xs) = this
            (xs :> System.Collections.IList)[i] <- x

      member this.Add x =
         let (__ xs) = this
         (xs :> System.Collections.IList).Add x

      member this.Clear () =
         let (__ xs) = this
         (xs :> System.Collections.IList).Clear ()

      member this.Contains x =
         let (__ xs) = this
         (xs :> System.Collections.IList).Contains x

      member this.IndexOf x =
         let (__ xs) = this
         (xs :> System.Collections.IList).IndexOf x

      member this.Insert (i, x) =
         let (__ xs) = this
         (xs :> System.Collections.IList).Insert (i, x)

      member this.Remove x =
         let (__ xs) = this
         (xs :> System.Collections.IList).Remove x

      member this.RemoveAt i =
         let (__ xs) = this
         (xs :> System.Collections.IList).RemoveAt i

      member this.Count =
         let (__ xs) = this
         (xs :> System.Collections.ICollection).Count

      member this.IsSynchronized =
         let (__ xs) = this
         (xs :> System.Collections.ICollection).IsSynchronized

      member this.SyncRoot =
         let (__ xs) = this
         (xs :> System.Collections.ICollection).SyncRoot

      member this.CopyTo (ys, i) =
         let (__ xs) = this
         (xs :> System.Collections.ICollection).CopyTo (ys, i)
#endif

type MVec<'a>                           = ResizeArray<'a>
type KeyValuePair<'k, 'v>               = System.Collections.Generic.KeyValuePair<'k, 'v>
type HashSet<'k>                        = System.Collections.Generic.HashSet<'k>
type HashMap<'k, 'v when 'k : not null> = System.Collections.Generic.Dictionary<'k, 'v>
type String                             = string

#if !FABLE_COMPILER
type [<Struct; CustomEquality; CustomComparison>] Bytes =
   val _data : byte[]
   val _off  : int
   val _len  : int

   new (data)           = {_data = data; _off = 0; _len = data.Length}
   new (data, off, len) = {_data = data; _off = off; _len = len}

   static member inline Empty = Bytes (Array.empty, 0, 0)

   static member inline op_Implicit data = Bytes data

   member inline this.Length = this._len

   member inline this.Span =
      let p = &MemoryMarshal.GetArrayDataReference this._data
      let p = &System.Runtime.CompilerServices.Unsafe.Add (&p, this._off)
      MemoryMarshal.CreateReadOnlySpan (&p, this._len)

   static member inline op_Implicit (this : Bytes) = this.Span

   member inline this.Item with get i =
      if uint32 i >= uint32 this._len then
         invalidArg "index" (sprintf "Index %d is outside of the bounds of the byte string" i)
      this._data[this._off + i]

   member inline this.Slice off =
      if uint32 off > uint32 this._len then
         invalidArg "start" (sprintf "Index %d is outside of the bounds of the byte string" off)
      if off = this._len then Bytes.Empty
      else                    Bytes (this._data, this._off + off, this._len - off)

   member inline this.Slice (off, n) =
      if uint32 off > uint32 this._len then
         invalidArg "start" (sprintf "Index %d is outside of the bounds of the byte string" off)
      if uint32 n > uint32 (this._len - off) then
         invalidArg "count" (sprintf "Count %d is outside of the bounds of the byte string" n)
      Bytes (this._data, this._off + off, n)

   member inline this.GetSlice (off, end') =
      match off, end' with
      | None, None          -> this
      | Some off, None      -> this.Slice off
      | None, Some end'     -> this.Slice (0, end' + 1)
      | Some off, Some end' -> this.Slice (off, end' - off + 1)

   override this.ToString () = System.Text.Encoding.UTF8.GetString this.Span

   override this.Equals r =
      match r with
      | :? Bytes as r -> (this :> System.IEquatable<_>).Equals r
      | _             -> false

   override this.GetHashCode () =
      let mutable h = System.HashCode ()
      h.AddBytes this.Span
      h.ToHashCode ()

   interface System.IEquatable<Bytes> with
      member this.Equals r = MemoryExtensions.SequenceEqual (this.Span, r.Span)

   interface System.IComparable with
      member this.CompareTo r =
         match r with
         | :? Bytes as r -> (this :> System.IComparable<Bytes>).CompareTo r
         | _             -> invalidArg "obj" "Cannot compare values of different types"

   interface System.IComparable<Bytes> with
      member this.CompareTo r = MemoryExtensions.SequenceCompareTo (this.Span, r.Span)

   interface System.Collections.IEnumerable with
      member this.GetEnumerator () = new BytesEnumerator (this)

   interface Seq<byte> with
      member this.GetEnumerator () = new BytesEnumerator (this)

and [<Struct>] BytesEnumerator =
   val mutable _i  : int
   val         _bs : Bytes

   internal new bs = {_i = -1; _bs = bs}

   member inline this.Current = this._bs[this._i]

   member inline this.MoveNext () =
      if this._i >= this._bs.Length - 1 then false else
         this._i <- this._i + 1
         true

   interface IEnumerator<byte> with
      member this.Current     = this._bs[this._i]
      member this.Current     = box this._bs[this._i]
      member this.MoveNext () = this.MoveNext ()
      member _.Reset ()       = invalidOp "Reset is not supported"
      member _.Dispose ()     = ()

type [<Struct>] BytesBuilder =
   val _wr : System.Buffers.ArrayBufferWriter<byte>

   new (n) = {_wr = System.Buffers.ArrayBufferWriter<byte> n}

   member inline this.Count = this._wr.WrittenCount
   member inline this.Span  = this._wr.WrittenSpan

   member inline this.Add b =
      (this._wr.GetSpan (1))[0] <- b
      this._wr.Advance 1

   member inline this.Add (cs : Span<char>) =
      let n = System.Text.Encoding.UTF8.GetByteCount cs
      let _ = System.Text.Encoding.UTF8.GetBytes (cs, this._wr.GetSpan n)
      this._wr.Advance n

   member inline this.Add (c : char) = this.Add (Span &c)

   member inline this.Add (bs : Span<byte>) =
      bs.CopyTo (this._wr.GetSpan bs.Length)
      this._wr.Advance bs.Length

   member inline this.Add (x : #System.IUtf8SpanFormattable) =
      let mutable buf = this._wr.GetSpan ()
      let mutable n   = buf.Length
      let mutable m   = Unchecked.defaultof<_>
      while not (x.TryFormat (buf, &m, Span (), null)) do
         n   <- n * 2
         buf <- this._wr.GetSpan n
      this._wr.Advance m

   member inline this.Reset () = this._wr.ResetWrittenCount ()

   member inline this.Snapshot () = Bytes (this._wr.WrittenSpan.ToArray ())

   member inline this.Build () =
      let mutable bs = Unchecked.defaultof<_>
      if MemoryMarshal.TryGetArray (this._wr.WrittenMemory, &bs) then
         match bs.Array with
         | null -> this.Snapshot ()
         | data -> Bytes (data, bs.Offset, bs.Count)
      else this.Snapshot ()
#endif

#if FABLE_COMPILER
[<Fable.Core.Erase>]
#endif
type [<AbstractClass>] Priority1 = class end

#if FABLE_COMPILER
[<Fable.Core.Erase>]
#endif
type [<AbstractClass>] Priority0 =
   inherit Priority1

type Workaround (_x : unit) =
   member _.Workaround = ()

type Workaround<'a> (_x : unit) =
   member _.Workaround = ()

module Lazy =
   let inline force (x : Lazy<_>) = x.Force ()

   let inline ofThunk f = Lazy.Create f
   let inline toThunk x = fun () -> force x
   let inline ofAsync x = lazy (Async.RunSynchronously x)
   let inline toAsync x = x |> toThunk >> async.Return |> async.Delay

   let inline map ([<InlineIfLambda>] f) x  = lazy (x |> force |> f)
   let inline zip x y                       = lazy (force x, force y)
   let inline vzip x y                      = lazy struct(force x, force y)
   let inline apply f x                     = lazy (force f (force x))
   let inline flatten x                     = lazy (x |> force |> force)
   let inline bind ([<InlineIfLambda>] f) x = lazy (x |> force |> f |> force)

module Async =
   type Handle = System.Threading.CancellationTokenSource
   type Leash  = System.Threading.CancellationToken

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] OfTask =
      static member inline OfTask (x : System.Threading.Tasks.Task)    = Async.AwaitTask x
      static member inline OfTask (x : System.Threading.Tasks.Task<_>) = Async.AwaitTask x

      static member inline OfTask (x : Workaround) = x

      static member inline Invoke (x : ^a) = ((^a or OfTask) : (static member OfTask : _ -> _) x)

   let inline map ([<InlineIfLambda>] f) x = async.Bind (x, f >> async.Return)

   let inline never ()  = Async.Sleep -1 |> map (fun _ -> Unchecked.defaultof<_>)
   let        ofValue   = async.Return
   let inline ofThunk f = f >> async.Return |> async.Delay
   let inline toThunk x = fun () -> Async.RunSynchronously x
   let        ofLazy    = Lazy.toAsync
#if !FABLE_COMPILER
   let        toLazy    = Lazy.ofAsync
#endif
   let inline ofTask x  = OfTask.Invoke x

   let inline wait x     = Async.RunSynchronously x
   let inline run ct x   = Async.RunSynchronously (x, cancellationToken = ct)
   let inline fire x     = Async.Start x
   let inline start ct x = Async.Start (x, ct)

   let leash = Async.CancellationToken

   let inline alt x y = [|map Some x; map Some y|] |> Async.Choice |> map Option.get

   let inline zip (x : Async<^a>) (y : Async<^b>) : Async<^a * ^b> =
      [|map box x; map box y|] |> Async.Parallel |> map (fun xy ->
         Unchecked.unbox xy[0], Unchecked.unbox xy[1])

   let inline vzip (x : Async<^a>) (y : Async<^b>) : Async<struct(^a * ^b)> =
      [|map box x; map box y|] |> Async.Parallel |> map (fun xy ->
         struct(Unchecked.unbox xy[0], Unchecked.unbox xy[1]))

   let inline apply f x                     = vzip f x |> map (fun struct(f, x) -> f x)
   let inline flatten x                     = async.Bind (x, id)
   let inline bind ([<InlineIfLambda>] f) x = async.Bind (x, f)

type AsyncBuilder with
   member inline _.MergeSources (x, y) = Async.zip x y

module Option =
   let inline wrap x = Some x

   let inline ofBool x  = if x then Some () else None
   let        ofVOption = Option.ofValueOption
   let        toVOption = Option.toValueOption

   let inline ofROption (ROption.__ x) =
      match x with
      | null -> None
      | x    -> Some x

   let inline toROption (x : Option<^a>) =
      match x with
      | Some x -> ROption<^a>.__ x
      | None   -> ROption.__ null

   let inline ofChoice x =
      match x with
      | Choice1Of2 a -> Some a
      | Choice2Of2 _ -> None

   let inline toChoice x =
      match x with
      | Some x -> Choice1Of2 x
      | None   -> Choice2Of2 ()

   let inline ofResult x =
      match x with
      | Ok a    -> Some a
      | Error _ -> None

   let inline toResult x =
      match x with
      | Some x -> Ok x
      | None   -> Error ()

   let inline ofTuple x =
      match x with
      | true, b  -> Some b
      | false, _ -> None

   let inline toTuple x =
      match x with
      | Some x -> true, x
      | None   -> false, Unchecked.defaultof<_>

   let inline ofVTuple x =
      match x with
      | struct(true, b)  -> Some b
      | struct(false, _) -> None

   let inline toVTuple x =
      match x with
      | Some x -> struct(true, x)
      | None   -> struct(false, Unchecked.defaultof<_>)

   let inline alt x y =
      match x with
      | Some _ -> x
      | None   -> y

   let inline zip x y =
      match x, y with
      | Some x, Some y -> Some (x, y)
      | _              -> None

   let inline unzip x =
      match x with
      | Some (a, b) -> Some a, Some b
      | _           -> None, None

   let inline vzip x y =
      match x, y with
      | Some x, Some y -> Some struct(x, y)
      | _              -> None

   let inline vunzip x =
      match x with
      | Some struct(a, b) -> struct(Some a, Some b)
      | _                 -> struct(None, None)

   let inline apply f x =
      match f, x with
      | Some f, Some x -> Some (f x)
      | _              -> None

module VOption =
   let inline ofBool x = if x then ValueSome () else ValueNone

   let ofOption = Option.toValueOption
   let toOption = Option.ofValueOption

   let inline ofROption (ROption.__ x) =
      match x with
      | null -> ValueNone
      | x    -> ValueSome x

   let inline toROption (x : VOption<^a>) =
      match x with
      | ValueSome x -> ROption<^a>.__ x
      | ValueNone   -> ROption.__ null

   let inline ofChoice x =
      match x with
      | Choice1Of2 a -> ValueSome a
      | Choice2Of2 _ -> ValueNone

   let inline toChoice x =
      match x with
      | ValueSome x -> Choice1Of2 x
      | ValueNone   -> Choice2Of2 ()

   let inline ofResult x =
      match x with
      | Ok a    -> ValueSome a
      | Error _ -> ValueNone

   let inline toResult x =
      match x with
      | ValueSome x -> Ok x
      | ValueNone   -> Error ()

   let inline ofTuple x =
      match x with
      | true, b  -> ValueSome b
      | false, _ -> ValueNone

   let inline toTuple x =
      match x with
      | ValueSome x -> true, x
      | ValueNone   -> false, Unchecked.defaultof<_>

   let inline ofVTuple x =
      match x with
      | struct(true, b)  -> ValueSome b
      | struct(false, _) -> ValueNone

   let inline toVTuple x =
      match x with
      | ValueSome x -> struct(true, x)
      | ValueNone   -> struct(false, Unchecked.defaultof<_>)

   let ofNullable = ValueOption.ofNullable
   let toNullable = ValueOption.toNullable
   let toList     = ValueOption.toList
   let toArray    = ValueOption.toArray

   let isSome   = ValueOption.isSome
   let isNone   = ValueOption.isNone
   let get      = ValueOption.get
   let contains = ValueOption.contains

   let inline alt x y =
      match x with
      | ValueSome _ -> x
      | ValueNone   -> y

   let map  = ValueOption.map
   let iter = ValueOption.iter
   let map2 = ValueOption.map2
   let map3 = ValueOption.map3

   let inline zip x y =
      match x, y with
      | ValueSome x, ValueSome y -> ValueSome (x, y)
      | _                        -> ValueNone

   let inline unzip x =
      match x with
      | ValueSome (a, b) -> ValueSome a, ValueSome b
      | _                -> ValueNone, ValueNone

   let inline vzip x y =
      match x, y with
      | ValueSome x, ValueSome y -> ValueSome struct(x, y)
      | _                        -> ValueNone

   let inline vunzip x =
      match x with
      | ValueSome struct(a, b) -> struct(ValueSome a, ValueSome b)
      | _                      -> struct(ValueNone, ValueNone)

   let inline apply f x =
      match f, x with
      | ValueSome f, ValueSome x -> ValueSome (f x)
      | _                        -> ValueNone

   let flatten      = ValueOption.flatten
   let bind         = ValueOption.bind
   let defaultValue = ValueOption.defaultValue
   let defaultWith  = ValueOption.defaultWith
   let orElse       = ValueOption.orElse
   let orElseWith   = ValueOption.orElseWith
   let filter       = ValueOption.filter
   let fold         = ValueOption.fold
   let foldBack     = ValueOption.foldBack
   let forall       = ValueOption.forall
   let exists       = ValueOption.exists

module ROption =
   let inline wrap (x : ^a) = ROption<^a>.__ x

   let inline ofClass x =
      match x with
      | null -> ROption.__ null
      | x    -> ROption.__ x

   let ofOption  = Option.toROption
   let toOption  = Option.ofROption
   let ofVOption = VOption.toROption
   let toVOption = VOption.ofROption

   let inline ofChoice (x : Choice<^a, _>) =
      match x with
      | Choice1Of2 x -> ROption<^a>.__ x
      | Choice2Of2 _ -> ROption.__ null

   let inline toChoice (ROption.__ x) =
      match x with
      | null -> Choice2Of2 ()
      | x    -> Choice1Of2 x

   let inline ofResult (x : Result<^a, _>) =
      match x with
      | Ok x    -> ROption<^a>.__ x
      | Error _ -> ROption.__ null

   let inline toResult (ROption.__ x) =
      match x with
      | null -> Error ()
      | x    -> Ok x

   let inline ofTuple (x : _ * ^a) =
      match x with
      | true, b  -> ROption<^a>.__ b
      | false, _ -> ROption.__ null

   let inline toTuple (ROption.__ x) =
      match x with
      | null -> false, Unchecked.defaultof<_>
      | x    -> true, x

   let inline ofVTuple (x : struct(_ * ^a)) =
      match x with
      | struct(true, b)  -> ROption<^a>.__ b
      | struct(false, _) -> ROption.__ null

   let inline toVTuple (ROption.__ x) =
      match x with
      | null -> struct(false, Unchecked.defaultof<_>)
      | x    -> struct(true, x)

   let inline toList (ROption.__ x) =
      match x with
      | null -> []
      | x    -> [x]

   let inline toArray (ROption.__ x) =
      match x with
      | null -> [||]
      | x    -> [|x|]

   let inline isSome (x : ROption<_>) = x.IsSome
   let inline isNone (x : ROption<_>) = x.IsNone
   let inline get (x : ROption<^a>)   = x.Value

   let inline contains a (ROption.__ x) =
      match x with
      | null -> false
      | x    -> a = x

   let inline alt (x : ROption<^a>) y =
      let (ROption.__ x) = x
      match x with
      | null -> y
      | x    -> ROption<^a>.__ x

   let inline map ([<InlineIfLambda>] f) (ROption.__ x) =
      match x with
      | null -> ROption.__ null
      | x    -> ROption.__ (f x)

   let inline iter ([<InlineIfLambda>] f) (ROption.__ x) =
      match x with
      | null -> ()
      | x    -> f x

   let inline map2 ([<InlineIfLambda>] f) (ROption.__ x) (ROption.__ y) =
      match x, y with
      | null, _ | _, null -> ROption.__ null
      | x, y              -> ROption.__ (f x y)

   let inline map3 ([<InlineIfLambda>] f) (ROption.__ x) (ROption.__ y) (ROption.__ z) =
      match x, y, z with
      | null, _, _ | _, null, _ | _, _, null -> ROption.__ null
      | x, y, z                              -> ROption.__ (f x y z)

   let inline zip (ROption.__ x) (ROption.__ y) =
      match x, y with
      | null, _ | _, null -> ROption.__ null
      | x, y              -> ROption.__ (x, y)

   let inline unzip (ROption.__ x) =
      match x with
      | null -> ROption.__ null, ROption.__ null
      | a, b -> ROption.__ a, ROption.__ b

   let inline apply (ROption.__ f) (ROption.__ x) =
      match f, x with
      | null, _ | _, null -> ROption.__ null
      | f, x              -> ROption.__ (f x)

   let inline bind ([<InlineIfLambda>] f) (ROption.__ x) =
      match x with
      | null -> ROption.__ null
      | x    -> f x

   let inline defaultValue a (ROption.__ x) =
      match x with
      | null -> a
      | x    -> x

   let inline defaultWith ([<InlineIfLambda>] f) (ROption.__ x) =
      match x with
      | null -> f ()
      | x    -> x

   let inline orElse y (x : ROption<^a>) =
      let (ROption.__ x) = x
      match x with
      | null -> y
      | x    -> ROption<^a>.__ x

   let inline orElseWith ([<InlineIfLambda>] f) (x : ROption<^a>) =
      let (ROption.__ x) = x
      match x with
      | null -> f ()
      | x    -> ROption<^a>.__ x

   let inline filter ([<InlineIfLambda>] p) (x : ROption<^a>) =
      let (ROption.__ x) = x
      match x with
      | null -> ROption.__ null
      | x    -> if p x then ROption<^a>.__ x else ROption.__ null

   let inline fold ([<InlineIfLambda>] f) acc (ROption.__ x) =
      match x with
      | null -> acc
      | x    -> f acc x

   let inline foldBack ([<InlineIfLambda>] f) (ROption.__ x) acc =
      match x with
      | null -> acc
      | x    -> f x acc

   let inline forall ([<InlineIfLambda>] p) (ROption.__ x) =
      match x with
      | null -> true
      | x    -> p x

   let inline exists ([<InlineIfLambda>] p) (ROption.__ x) =
      match x with
      | null -> false
      | x    -> p x

module Choice =
   let inline ofBool x  = if x then Choice1Of2 () else Choice2Of2 ()
   let        ofOption  = Option.toChoice
   let        toOption  = Option.ofChoice
   let        ofVOption = VOption.toChoice
   let        toVOption = VOption.ofChoice
   let        ofROption = ROption.toChoice
   let        toROption = ROption.ofChoice

   let inline get x =
      match x with
      | Choice1Of2 a -> a
      | Choice2Of2 b -> invalidArg "source" (sprintf "Value passed in was Choice2Of2: %O" b)

   let inline ofResult x =
      match x with
      | Ok a    -> Choice1Of2 a
      | Error e -> Choice2Of2 e

   let inline toResult x =
      match x with
      | Choice1Of2 a -> Ok a
      | Choice2Of2 b -> Error b

   let inline isChoice1Of2 (x : Choice<_, _>) = x.IsChoice1Of2
   let inline isChoice2Of2 (x : Choice<_, _>) = x.IsChoice2Of2

   let inline defaultValue b x =
      match x with
      | Choice1Of2 a -> a
      | Choice2Of2 _ -> b

   let inline defaultWith ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 a -> a
      | Choice2Of2 _ -> f ()

   let inline either ([<InlineIfLambda>] f) ([<InlineIfLambda>] g) x =
      match x with
      | Choice1Of2 a -> f a
      | Choice2Of2 b -> g b

   let inline map ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 a -> Choice1Of2 (f a)
      | Choice2Of2 b -> Choice2Of2 b

   let inline iter ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 a -> f a
      | Choice2Of2 _ -> ()

   let inline zip x y =
      match x, y with
      | Choice1Of2 a, Choice1Of2 c        -> Choice1Of2 (a, c)
      | Choice2Of2 b, _ | _, Choice2Of2 b -> Choice2Of2 b

   let inline unzip x =
      match x with
      | Choice1Of2 (a, c) -> Choice1Of2 a, Choice1Of2 c
      | Choice2Of2 b      -> Choice2Of2 b, Choice2Of2 b

   let inline vzip x y =
      match x, y with
      | Choice1Of2 a, Choice1Of2 c        -> Choice1Of2 struct(a, c)
      | Choice2Of2 b, _ | _, Choice2Of2 b -> Choice2Of2 b

   let inline vunzip x =
      match x with
      | Choice1Of2 struct(a, c) -> struct(Choice1Of2 a, Choice1Of2 c)
      | Choice2Of2 b            -> struct(Choice2Of2 b, Choice2Of2 b)

   let inline apply f x =
      match f, x with
      | Choice1Of2 f, Choice1Of2 a        -> Choice1Of2 (f a)
      | Choice2Of2 b, _ | _, Choice2Of2 b -> Choice2Of2 b

   let inline flatten x =
      match x with
      | Choice1Of2 a -> a
      | Choice2Of2 b -> Choice2Of2 b

   let inline bind ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 a -> f a
      | Choice2Of2 b -> Choice2Of2 b

   let inline map2Of2 ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 a -> Choice1Of2 a
      | Choice2Of2 b -> Choice2Of2 (f b)

   let inline iter2Of2 ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 _ -> ()
      | Choice2Of2 b -> f b

   let inline bimap ([<InlineIfLambda>] f) ([<InlineIfLambda>] g) x =
      match x with
      | Choice1Of2 a -> Choice1Of2 (f a)
      | Choice2Of2 b -> Choice2Of2 (g b)

   let inline bind2Of2 ([<InlineIfLambda>] f) x =
      match x with
      | Choice1Of2 a -> Choice1Of2 a
      | Choice2Of2 b -> f b

   let inline fold ([<InlineIfLambda>] f) acc x =
      match x with
      | Choice1Of2 a -> f acc a
      | Choice2Of2 _ -> acc

   let inline foldBack ([<InlineIfLambda>] f) x acc =
      match x with
      | Choice1Of2 a -> f a acc
      | Choice2Of2 _ -> acc

   let inline forall ([<InlineIfLambda>] p) x =
      match x with
      | Choice1Of2 a -> p a
      | Choice2Of2 _ -> true

   let inline exists ([<InlineIfLambda>] p) x =
      match x with
      | Choice1Of2 a -> p a
      | Choice2Of2 _ -> false

module Result =
   let inline ofBool x  = if x then Ok () else Error ()
   let        ofOption  = Option.toResult
   let        toOption  = Option.ofResult
   let        ofVOption = VOption.toResult
   let        toVOption = VOption.ofResult
   let        ofROption = ROption.toResult
   let        toROption = ROption.ofResult
   let        ofChoice  = Choice.toResult
   let        toChoice  = Choice.ofResult

   let inline get x =
      match x with
      | Ok a    -> a
      | Error e -> invalidArg "source" (sprintf "Value passed in was Error: %O" e)

   let inline defaultWith ([<InlineIfLambda>] f) x =
      match x with
      | Ok a    -> a
      | Error _ -> f ()

   let inline either ([<InlineIfLambda>] f) ([<InlineIfLambda>] g) x =
      match x with
      | Ok a    -> f a
      | Error e -> g e

   let inline iter ([<InlineIfLambda>] f) x =
      match x with
      | Ok a    -> f a
      | Error _ -> ()

   let inline zip x y =
      match x, y with
      | Ok a, Ok b              -> Ok (a, b)
      | Error e, _ | _, Error e -> Error e

   let inline unzip x =
      match x with
      | Ok (a, b) -> Ok a, Ok b
      | Error e   -> Error e, Error e

   let inline vzip x y =
      match x, y with
      | Ok a, Ok b              -> Ok struct(a, b)
      | Error e, _ | _, Error e -> Error e

   let inline vunzip x =
      match x with
      | Ok struct(a, b) -> struct(Ok a, Ok b)
      | Error e         -> struct(Error e, Error e)

   let inline apply f x =
      match f, x with
      | Ok f, Ok a              -> Ok (f a)
      | Error e, _ | _, Error e -> Error e

   let inline flatten x =
      match x with
      | Ok a    -> a
      | Error e -> Error e

   let inline iterError ([<InlineIfLambda>] f) x =
      match x with
      | Ok  _   -> ()
      | Error e -> f e

   let inline bimap ([<InlineIfLambda>] f) ([<InlineIfLambda>] g) x =
      match x with
      | Ok a    -> Ok (f a)
      | Error e -> Error (g e)

   let inline bindError ([<InlineIfLambda>] f) x =
      match x with
      | Ok a    -> Ok a
      | Error e -> f e

   let inline fold ([<InlineIfLambda>] f) acc x =
      match x with
      | Ok a    -> f acc a
      | Error _ -> acc

   let inline foldBack ([<InlineIfLambda>] f) x acc =
      match x with
      | Ok a    -> f a acc
      | Error _ -> acc

   let inline forall ([<InlineIfLambda>] p) x =
      match x with
      | Ok a    -> p a
      | Error _ -> true

   let inline exists ([<InlineIfLambda>] p) x =
      match x with
      | Ok a    -> p a
      | Error _ -> false

module Typeclasses' =
#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Tuple =
      static member inline Tup (a, b, _ : (_ * _))                 = a, b
      static member inline Tup (a, b, _ : (struct(_ * _)))         = struct(a, b)
      static member inline Tup (k, v, _ : KeyValuePair<_, _>)      = KeyValuePair (k, v)
      static member inline Tup3 (a, b, c, _ : (_ * _ * _))         = a, b, c
      static member inline Tup3 (a, b, c, _ : (struct(_ * _ * _))) = struct(a, b, c)

      static member inline InvokeTup a b : ^a =
         ((^a or Tuple) : (static member Tup : _ * _ * _ -> _) a, b, Unchecked.defaultof<^a>)

      static member inline InvokeTup3 a b c : ^a =
         ((^a or Tuple) : (static member Tup3 : _ * _ * _ * _ -> _)
            a, b, c, Unchecked.defaultof<^a>)

      static member inline Fst ((a, _))                 = a
      static member inline Fst struct(a, _)             = a
      static member inline Fst ((a, _, _))              = a
      static member inline Fst struct(a, _, _)          = a
      static member inline Fst (x : KeyValuePair<_, _>) = x.Key
      static member inline Snd ((_, b))                 = b
      static member inline Snd struct(_, b)             = b
      static member inline Snd ((_, b, _))              = b
      static member inline Snd struct(_, b, _)          = b
      static member inline Snd (x : KeyValuePair<_, _>) = x.Value
      static member inline Trd ((_, _, c))              = c
      static member inline Trd struct(_, _, c)          = c

      static member inline InvokeFst (x : ^a) = ((^a or Tuple) : (static member Fst : _ -> _) x)
      static member inline InvokeSnd (x : ^a) = ((^a or Tuple) : (static member Snd : _ -> _) x)
      static member inline InvokeTrd (x : ^a) = ((^a or Tuple) : (static member Trd : _ -> _) x)

module VSeq' =
   type [<Struct>] OfSeq<'a> (xs : Seq<'a>) =
      interface VSeq<'a, IEnumerator<'a>> with
         member _.GetEnumerator () = xs.GetEnumerator ()

   type [<Struct>] ListEnumerator<'a> =
      val mutable _x  : 'a
      val mutable _xs : List<'a>

      internal new xs = {_x = Unchecked.defaultof<_>; _xs = xs}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         match this._xs with
         | []      -> false
         | x :: xs ->
            this._x  <- x
            this._xs <- xs
            true

      interface IEnumerator<'a> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] OfList<'a> (xs : List<'a>) =
      interface VSeq<'a, ListEnumerator<'a>> with
         member _.GetEnumerator () = new ListEnumerator<_> (xs)

   type [<Struct>] ArrayEnumerator<'a> =
      val mutable _i  : int
      val         _xs : 'a[]

      internal new xs = {_i = -1; _xs = xs}

      member inline this.Current = this._xs[this._i]

      member inline this.MoveNext () =
         if this._i >= this._xs.Length - 1 then false else
            this._i <- this._i + 1
            true

      interface IEnumerator<'a> with
         member this.Current     = this._xs[this._i]
         member this.Current     = box this._xs[this._i]
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] OfArray<'a> (xs : 'a[]) =
      interface VSeq<'a, ArrayEnumerator<'a>> with
         member _.GetEnumerator () = new ArrayEnumerator<_> (xs)

#if !FABLE_COMPILER
   type [<Struct>] OfVec<'a> (xs : Vec<'a>) =
      interface VSeq<'a, System.Collections.Immutable.ImmutableList<'a>.Enumerator> with
         member _.GetEnumerator () =
            let (Vec.__ xs) = xs
            xs.GetEnumerator ()
#endif

   type [<Struct>] MVecEnumerator<'a> =
      val mutable _i  : int
      val         _xs : MVec<'a>

      internal new xs = {_i = -1; _xs = xs}

      member inline this.Current = this._xs[this._i]

      member inline this.MoveNext () =
         if this._i >= this._xs.Count - 1 then false else
            this._i <- this._i + 1
            true

      interface IEnumerator<'a> with
         member this.Current     = this._xs[this._i]
         member this.Current     = box this._xs[this._i]
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] OfMVec<'a> (xs : MVec<'a>) =
      interface VSeq<'a, MVecEnumerator<'a>> with
         member _.GetEnumerator () = new MVecEnumerator<_> (xs)

   type [<Struct>] OfSet<'a when 'a : comparison> (xs : Set<'a>) =
      interface VSeq<'a, IEnumerator<'a>> with
         member _.GetEnumerator () = (xs :> Seq<_>).GetEnumerator ()

   type [<Struct>] OfMap<'k, 'v when 'k : comparison> (xs : Map<'k, 'v>) =
      interface VSeq<KeyValuePair<'k, 'v>, IEnumerator<KeyValuePair<'k, 'v>>> with
         member _.GetEnumerator () = (xs :> Seq<_>).GetEnumerator ()

   type [<Struct>] OfHashSet<'a> (xs : HashSet<'a>) =
      interface VSeq<'a, HashSet<'a>.Enumerator> with
         member _.GetEnumerator () = xs.GetEnumerator ()

   type [<Struct>] OfHashMap<'k, 'v when 'k : not null> (xs : HashMap<'k, 'v>) =
      interface VSeq<KeyValuePair<'k, 'v>, HashMap<'k, 'v>.Enumerator> with
         member _.GetEnumerator () = xs.GetEnumerator ()

   type [<Struct>] StringEnumerator =
      val mutable _i : int
      val         _s : String

      internal new s = {_i = -1; _s = s}

      member inline this.Current = this._s[this._i]

      member inline this.MoveNext () =
         if this._i >= this._s.Length - 1 then false else
            this._i <- this._i + 1
            true

      interface IEnumerator<char> with
         member this.Current     = this._s[this._i]
         member this.Current     = box this._s[this._i]
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] OfString (s : String) =
      interface VSeq<char, StringEnumerator> with
         member _.GetEnumerator () = new StringEnumerator (s)

#if !FABLE_COMPILER
   type [<Struct>] OfBytes (bs : Bytes) =
      interface VSeq<byte, BytesEnumerator> with
         member _.GetEnumerator () = new BytesEnumerator (bs)
#endif

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] ToVSeq =
      static member inline ToVSeq xs                 = OfSeq xs
      static member inline ToVSeq (xs : #VSeq<_, _>) = xs
      static member inline ToVSeq xs                 = OfList xs
      static member inline ToVSeq xs                 = OfArray xs
#if !FABLE_COMPILER
      static member inline ToVSeq xs                 = OfVec xs
#endif
      static member inline ToVSeq xs                 = OfMVec xs
      static member inline ToVSeq xs                 = OfSet xs
      static member inline ToVSeq xs                 = OfMap xs
      static member inline ToVSeq xs                 = OfHashSet xs
      static member inline ToVSeq xs                 = OfHashMap xs
      static member inline ToVSeq s                  = OfString s
#if !FABLE_COMPILER
      static member inline ToVSeq bs                 = OfBytes bs
#endif

      static member inline ToVSeq (x : Workaround)       = x
      static member inline ToVSeq (x : Workaround<unit>) = x

      static member inline Invoke (x : ^a) : #VSeq<_, _> =
         ((^a or ToVSeq) : (static member ToVSeq : _ -> _) x)

   type [<Struct>] EmptyEnumerator<'a> =
      member inline _.Current : 'a  = invalidOp "Enumeration has not started; call MoveNext"
      member inline _.MoveNext()    = false

      interface IEnumerator<'a> with
         member _.Current : 'a  = invalidOp "Enumeration has not started; call MoveNext"
         member _.Current : obj = invalidOp "Enumeration has not started; call MoveNext"
         member _.MoveNext ()   = false
         member _.Reset ()      = invalidOp "Reset is not supported"
         member _.Dispose ()    = ()

   type [<Struct>] Empty<'a> =
      interface VSeq<'a, EmptyEnumerator<'a>> with
         member _.GetEnumerator () = new EmptyEnumerator<_> ()

   type [<Struct>] SingletonEnumerator<'a> =
      val mutable _x     : 'a
      val mutable _done' : bool

      internal new x = {_x = x; _done' = false}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         if this._done' then false else
            this._done' <- true
            true

      interface IEnumerator<'a> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] Singleton<'a> (x : 'a) =
      interface VSeq<'a, SingletonEnumerator<'a>> with
         member _.GetEnumerator () = new SingletonEnumerator<_> (x)

   type [<Struct>] UnfoldEnumerator<'a, 'b> =
      val         _f     : 'a -> VOption<struct('b * 'a)>
      val mutable _state : 'a
      val mutable _x     : 'b

      internal new (f, init) = {_f = f; _state = init; _x = Unchecked.defaultof<_>}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         match this._f this._state with
         | ValueSome (x, s) ->
            this._x     <- x
            this._state <- s
            true
         | ValueNone -> false

      interface IEnumerator<'b> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] Unfold<'a, 'b> (f : 'a -> VOption<struct('b * 'a)>, init : 'a) =
      interface VSeq<'b, UnfoldEnumerator<'a, 'b>> with
         member _.GetEnumerator () = new UnfoldEnumerator<_, _> (f, init)

   type [<Struct>] AscendingEnumerator =
      val mutable _m : int

      internal new n = {_m = n - 1}

      member inline this.Current = this._m

      member inline this.MoveNext () =
         this._m <- this._m + 1
         true

      interface IEnumerator<int> with
         member this.Current     = this._m
         member this.Current     = box this._m
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] Ascending (n : int) =
      interface VSeq<int, AscendingEnumerator> with
         member _.GetEnumerator () = new AscendingEnumerator (n)

   type [<Struct>] TakeEnumerator<'a, 'e when 'e :> IEnumerator<'a>> =
      val mutable _n : int
      val mutable _e : 'e

      internal new (n, e) = {_n = n; _e = e}

      member inline this.Current = this._e.Current

      member inline this.MoveNext () =
         if this._n <= 0 then false else
            this._n <- this._n - 1
            this._e.MoveNext ()

      interface IEnumerator<'a> with
         member this.Current     = this._e.Current
         member this.Current     = box this._e.Current
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] Take<'a, 's, 'e when
      's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (n : int, xs: 's) =
         interface VSeq<'a, TakeEnumerator<'a, 'e>> with
            member _.GetEnumerator () = new TakeEnumerator<_, _> (n, xs.GetEnumerator ())

   type [<Struct>] TakeWhileEnumerator<'a, 'e when 'e :> IEnumerator<'a>> =
      val mutable _done' : bool
      val mutable _e     : 'e
      val         _p     : 'a -> bool

      internal new (e, p) = {_done' = false; _e = e; _p = p}

      member inline this.Current = this._e.Current

      member inline this.MoveNext () =
         if   this._done'                                    then false
         elif this._e.MoveNext () && this._p this._e.Current then true else
            this._done' <- true
            false

      interface IEnumerator<'a> with
         member this.Current     = this._e.Current
         member this.Current     = box this._e.Current
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] TakeWhile<'a, 's, 'e when
      's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (xs: 's, p: 'a -> bool) =
         interface VSeq<'a, TakeWhileEnumerator<'a, 'e>> with
            member _.GetEnumerator () = new TakeWhileEnumerator<_, _> (xs.GetEnumerator (), p)

   type [<Struct>] SkipEnumerator<'a, 'e when 'e :> IEnumerator<'a>> =
      val mutable _n : int
      val mutable _e : 'e

      internal new (n, e) = {_n = max n 0; _e = e}

      member inline this.Current = this._e.Current

      member inline this.MoveNext () =
         while this._n > 0 && this._e.MoveNext () do
            this._n <- this._n - 1
         if this._n = 0 then this._e.MoveNext () else false

      interface IEnumerator<'a> with
         member this.Current     = this._e.Current
         member this.Current     = box this._e.Current
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] Skip<'a, 's, 'e when
      's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (n : int, xs: 's) =
         interface VSeq<'a, SkipEnumerator<'a, 'e>> with
            member _.GetEnumerator () = new SkipEnumerator<_, _> (n, xs.GetEnumerator ())

   type [<Struct>] SkipWhileEnumerator<'a, 'e when 'e :> IEnumerator<'a>> =
      val mutable _done' : bool
      val mutable _e     : 'e
      val         _p     : 'a -> bool

      internal new (e, p) = {_done' = false; _e = e; _p = p}

      member inline this.Current = this._e.Current

      member inline this.MoveNext () =
         if this._done' then this._e.MoveNext () else
            let mutable ok = true
            while not this._done' do
               if not (this._e.MoveNext ()) then
                  ok          <- false
                  this._done' <- true
               elif not (this._p this._e.Current) then this._done' <- true
            ok

      interface IEnumerator<'a> with
         member this.Current     = this._e.Current
         member this.Current     = box this._e.Current
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] SkipWhile<'a, 's, 'e when
      's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (xs: 's, p: 'a -> bool) =
         interface VSeq<'a, SkipWhileEnumerator<'a, 'e>> with
            member _.GetEnumerator () = new SkipWhileEnumerator<_, _> (xs.GetEnumerator (), p)

   type [<Struct>] AppendEnumerator<'a, 'e, 'f when
      'e :> IEnumerator<'a> and 'f :> IEnumerator<'a>> =
         val mutable _e     : 'e
         val mutable _e1    : 'f
         val mutable _eDone : bool

         internal new (e, e1) = {_e = e; _e1 = e1; _eDone = false}

         member inline this.Current = if not this._eDone then this._e.Current else this._e1.Current

         member inline this.MoveNext () =
            if not this._eDone then
               if this._e.MoveNext () then true else
                  this._eDone <- true
                  this._e1.MoveNext ()
            else this._e1.MoveNext ()

         interface IEnumerator<'a> with
            member this.Current     = if not this._eDone then this._e.Current else this._e1.Current
            member this.Current     = box this.Current
            member this.MoveNext () = this.MoveNext ()
            member _.Reset ()       = invalidOp "Reset is not supported"

            member this.Dispose () =
               this._e.Dispose ()
               this._e1.Dispose ()

   type [<Struct>] Append<'a, 's, 't, 'e, 'f when
      's :> VSeq<'a, 'e> and
      't :> VSeq<'a, 'f> and
      'e :> IEnumerator<'a> and
      'f :> IEnumerator<'a>> (xs : 's, ys : 't) =
         interface VSeq<'a, AppendEnumerator<'a, 'e, 'f>> with
            member _.GetEnumerator () =
               new AppendEnumerator<_, _, _> (xs.GetEnumerator (), ys.GetEnumerator ())

   type [<Struct>] MapEnumerator<'a, 'b, 'e when 'e :> IEnumerator<'a>> =
      val mutable _e : 'e
      val mutable _x : 'b
      val         _f : 'a -> 'b

      internal new (e, f) = {_e = e; _x = Unchecked.defaultof<_>; _f = f}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         if this._e.MoveNext () then
            this._x <- this._f this._e.Current
            true
         else false

      interface IEnumerator<'b> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] Map<'a, 'b, 's, 'e when
      's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (xs : 's, f : 'a -> 'b) =
         interface VSeq<'b, MapEnumerator<'a, 'b, 'e>> with
            member _.GetEnumerator () = new MapEnumerator<_, _, _> (xs.GetEnumerator (), f)

   type [<Struct>] ZipEnumerator<'a, 'b, 'e, 'f when
      'e :> IEnumerator<'a> and 'f :> IEnumerator<'b>> =
         val mutable _e : 'e
         val mutable _f : 'f
         val mutable _x : 'a * 'b

         internal new (e, f) = {_e = e; _f = f; _x = Unchecked.defaultof<_>}

         member inline this.Current = this._x

         member inline this.MoveNext () =
            if this._e.MoveNext () && this._f.MoveNext () then
               this._x <- this._e.Current, this._f.Current
               true
            else false

         interface IEnumerator<'a * 'b> with
            member this.Current     = this._x
            member this.Current     = box this._x
            member this.MoveNext () = this.MoveNext ()
            member _.Reset ()       = invalidOp "Reset is not supported"

            member this.Dispose () =
               this._e.Dispose ()
               this._f.Dispose ()

   type [<Struct>] Zip<'a, 'b, 's, 't, 'e, 'f when
      's :> VSeq<'a, 'e> and
      't :> VSeq<'b, 'f> and
      'e :> IEnumerator<'a> and
      'f :> IEnumerator<'b>> (xs : 's, ys : 't) =
         interface VSeq<'a * 'b, ZipEnumerator<'a, 'b, 'e, 'f>> with
            member _.GetEnumerator () =
               new ZipEnumerator<_, _, _, _> (xs.GetEnumerator (), ys.GetEnumerator ())

   type [<Struct>] VZipEnumerator<'a, 'b, 'e, 'f when
      'e :> IEnumerator<'a> and 'f :> IEnumerator<'b>> =
         val mutable _e : 'e
         val mutable _f : 'f
         val mutable _x : struct('a * 'b)

         internal new (e, f) = {_e = e; _f = f; _x = Unchecked.defaultof<_>}

         member inline this.Current = this._x

         member inline this.MoveNext () =
            if this._e.MoveNext () && this._f.MoveNext () then
               this._x <- struct(this._e.Current, this._f.Current)
               true
            else false

         interface IEnumerator<struct('a * 'b)> with
            member this.Current     = this._x
            member this.Current     = box this._x
            member this.MoveNext () = this.MoveNext ()
            member _.Reset ()       = invalidOp "Reset is not supported"

            member this.Dispose () =
               this._e.Dispose ()
               this._f.Dispose ()

   type [<Struct>] VZip<'a, 'b, 's, 't, 'e, 'f when
      's :> VSeq<'a, 'e> and
      't :> VSeq<'b, 'f> and
      'e :> IEnumerator<'a> and
      'f :> IEnumerator<'b>> (xs : 's, ys : 't) =
         interface VSeq<struct('a * 'b), VZipEnumerator<'a, 'b, 'e, 'f>> with
            member _.GetEnumerator () =
               new VZipEnumerator<_, _, _, _> (xs.GetEnumerator (), ys.GetEnumerator ())

   type [<Struct>] CollectEnumerator<'a, 'b, 'c, 'd, 'e, 'f when
      'c :> VSeq<'d, 'f> and 'e :> IEnumerator<'a> and 'f :> IEnumerator<'d>> =
         val mutable _e       : 'e
         val mutable _e1      : 'f
         val mutable _e1Valid : bool
         val         _f       : 'a -> 'b
         val         _toVSeq  : 'b -> 'c

         internal new (e, f, toVSeq) =
            {_e = e; _e1 = Unchecked.defaultof<_>; _e1Valid = false; _f = f; _toVSeq = toVSeq}

         member inline this.Current = this._e1.Current

         member inline this.MoveNext () =
            let mutable ok, again = false, true
            while again do
               if this._e1Valid then
                  if this._e1.MoveNext () then
                     ok    <- true
                     again <- false
                  else
                     this._e1Valid <- false
                     this._e1.Dispose ()
               elif this._e.MoveNext () then
                  this._e1      <- (this._toVSeq (this._f this._e.Current)).GetEnumerator ()
                  this._e1Valid <- true
               else again <- false
            ok

         interface IEnumerator<'d> with
            member this.Current     = this._e1.Current
            member this.Current     = box this._e1.Current
            member this.MoveNext () = this.MoveNext ()
            member _.Reset ()       = invalidOp "Reset is not supported"

            member this.Dispose () =
               this._e.Dispose ()
               if this._e1Valid then this._e1.Dispose ()

   type [<Struct>] Collect<'a, 'b, 'c, 'd, 's, 'e, 'f when
      'c :> VSeq<'d, 'f> and
      's :> VSeq<'a, 'e> and
      'e :> IEnumerator<'a> and
      'f :> IEnumerator<'d>> (xs : 's, f : 'a -> 'b, toVSeq : 'b -> 'c) =
         interface VSeq<'d, CollectEnumerator<'a, 'b, 'c, 'd, 'e, 'f>> with
            member _.GetEnumerator () =
               new CollectEnumerator<_, _, _, _, _, _> (xs.GetEnumerator (), f, toVSeq)

   type [<Struct>] FilterEnumerator<'a, 'e when 'e :> IEnumerator<'a>> =
      val mutable _e : 'e
      val         _p : 'a -> bool

      internal new (e, p) = {_e = e; _p = p}

      member inline this.Current = this._e.Current

      member inline this.MoveNext () =
         let mutable ok = this._e.MoveNext ()
         while ok && not (this._p this._e.Current) do
            ok <- this._e.MoveNext ()
         ok

      interface IEnumerator<'a> with
         member this.Current     = this._e.Current
         member this.Current     = box this._e.Current
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] Filter<'a, 's, 'e when 's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (
      xs : 's, p: 'a -> bool) =
         interface VSeq<'a, FilterEnumerator<'a, 'e>> with
            member _.GetEnumerator () = new FilterEnumerator<_, _> (xs.GetEnumerator (), p)

   type [<Struct>] ChooseEnumerator<'a, 'b, 'e when 'e :> IEnumerator<'a>> =
      val mutable _e : 'e
      val mutable _x : 'b
      val         _f : 'a -> Option<'b>

      internal new (e, f) = {_e = e; _x = Unchecked.defaultof<_>; _f = f}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         let mutable ok, again = this._e.MoveNext (), true
         while ok && again do
            match this._f this._e.Current with
            | Some x ->
               this._x <- x
               again   <- false
            | None -> ok <- this._e.MoveNext ()
         ok

      interface IEnumerator<'b> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] Choose<'a, 'b, 's, 'e when 's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (
      xs : 's, f: 'a -> Option<'b>) =
         interface VSeq<'b, ChooseEnumerator<'a, 'b, 'e>> with
            member _.GetEnumerator () = new ChooseEnumerator<_, _, _> (xs.GetEnumerator (), f)

   type [<Struct>] VChooseEnumerator<'a, 'b, 'e when 'e :> IEnumerator<'a>> =
      val mutable _e : 'e
      val mutable _x : 'b
      val         _f : 'a -> VOption<'b>

      internal new (e, f) = {_e = e; _x = Unchecked.defaultof<_>; _f = f}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         let mutable ok, again = this._e.MoveNext (), true
         while ok && again do
            match this._f this._e.Current with
            | ValueSome x ->
               this._x <- x
               again   <- false
            | ValueNone -> ok <- this._e.MoveNext ()
         ok

      interface IEnumerator<'b> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] VChoose<'a, 'b, 's, 'e when 's :> VSeq<'a, 'e> and 'e :> IEnumerator<'a>> (
      xs : 's, f: 'a -> VOption<'b>) =
         interface VSeq<'b, VChooseEnumerator<'a, 'b, 'e>> with
            member _.GetEnumerator () = new VChooseEnumerator<_, _, _> (xs.GetEnumerator (), f)

   type [<Struct>] RChooseEnumerator<'a, 'b, 'e when Reference<'b> and 'e :> IEnumerator<'a>> =
      val mutable _e : 'e
      val mutable _x : 'b
      val         _f : 'a -> ROption<'b>

      internal new (e, f) = {_e = e; _x = Unchecked.defaultof<_>; _f = f}

      member inline this.Current = this._x

      member inline this.MoveNext () =
         let mutable ok, again = this._e.MoveNext (), true
         while ok && again do
            let (ROption.__ x) = this._f this._e.Current
            match x with
            | null -> ok <- this._e.MoveNext ()
            | x    ->
               this._x <- x
               again   <- false
         ok

      interface IEnumerator<'b> with
         member this.Current     = this._x
         member this.Current     = box this._x
         member this.MoveNext () = this.MoveNext ()
         member _   .Reset ()    = invalidOp "Reset is not supported"
         member this.Dispose ()  = this._e.Dispose ()

   type [<Struct>] RChoose<'a, 'b, 's, 'e when
      's :> VSeq<'a, 'e> and Reference<'b> and 'e :> IEnumerator<'a>> (
         xs : 's, f: 'a -> ROption<'b>) =
            interface VSeq<'b, RChooseEnumerator<'a, 'b, 'e>> with
               member _.GetEnumerator () = new RChooseEnumerator<_, _, _> (xs.GetEnumerator (), f)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Choose' =
      static member inline Choose' (xs, f : _ -> Option<_>)  = Choose (xs, f)
      static member inline Choose' (xs, f : _ -> VOption<_>) = VChoose (xs, f)
      static member inline Choose' (xs, f : _ -> ROption<_>) = RChoose (xs, f)

      static member inline Invoke xs (f : _ -> ^a) =
         ((^a or Choose') : (static member Choose' : _ * _ -> _) xs, f)

   let inline eq<^a, ^e, ^f, ^s, ^t when
      ^a : equality and
      ^e :> IEnumerator<^a> and
      ^f :> IEnumerator<^a> and
      ^s :> VSeq<^a, ^e> and
      ^t :> VSeq<^a, ^f>> (xs : ^s) (ys : ^t) =
         let mutable ok = true
         use mutable e  = xs.GetEnumerator ()
         use mutable f  = ys.GetEnumerator ()
         while ok && e.MoveNext () do
            if not (f.MoveNext ()) || e.Current <> f.Current then ok <- false
         ok && not (f.MoveNext ())

   let inline take n xs =
      if n < 0 then invalidArg "count" "Cannot take a negative number of items"
      Take (n, xs)

   let inline takeWhile p xs = TakeWhile (xs, p)
   let inline skip n xs      = Skip (n, xs)
   let inline skipWhile p xs = SkipWhile (xs, p)

#nowarn 1204
   let inline head (xs : #VSeq<_, _>) =
      use mutable e = xs.GetEnumerator ()
      if e.MoveNext () then e.Current else
         invalidArg "source" FSharp.Core.LanguagePrimitives.ErrorStrings.InputSequenceEmptyString
#warnon 1204

   let inline tryHead (xs : #VSeq<_, _>) =
      use mutable e = xs.GetEnumerator ()
      if e.MoveNext () then Some e.Current else None

   let inline tryVHead (xs : #VSeq<_, _>) =
      use mutable e = xs.GetEnumerator ()
      if e.MoveNext () then ValueSome e.Current else ValueNone

   let inline tryRHead<^a, ^e, ^s
      when Reference<^a> and ^e :> IEnumerator<^a> and ^s :> VSeq<^a, ^e>> (xs : ^s) =
         use mutable e = xs.GetEnumerator ()
         if e.MoveNext () then ROption<^a>.__ e.Current else ROption.__ null

   let inline tail xs = skip 1 xs

   let inline append xs ys = Append (xs, ys)
   let inline map f xs     = Map<_, _, _, _> (xs, f)
   let inline zip xs ys    = Zip (xs, ys)
   let inline vzip xs ys   = VZip (xs, ys)
   let inline indexed xs   = Zip (Ascending 0, xs)
   let inline concat xs    = Collect (xs, id, ToVSeq.Invoke)
   let inline collect f xs = Collect (xs, f, ToVSeq.Invoke)
   let inline apply fs xs  = fs |> collect (fun f -> map f xs)
   let inline filter p xs  = Filter (xs, p)
   let inline choose f xs  = Choose'.Invoke xs f

   let inline length (xs : #VSeq<_, _>) =
      let mutable n = 0
      use mutable e = xs.GetEnumerator ()
      while e.MoveNext () do n <- n + 1
      n

   let inline iter f (xs : #VSeq<_, _>) =
      use mutable e = xs.GetEnumerator ()
      while e.MoveNext () do f e.Current

   let inline fold f acc (xs : #VSeq<_, _>) =
      let         f   = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc = acc
      use mutable e   = xs.GetEnumerator ()
      while e.MoveNext () do acc <- f.Invoke (acc, e.Current)
      acc

   let inline loop (f : ^a -> _ -> _) (acc : ^a) (xs : #VSeq<_, _>) =
      let         f          = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc, again = acc, true
      use mutable e          = xs.GetEnumerator ()
      while again && e.MoveNext () do
         let r = f.Invoke (acc, e.Current)
         acc   <- Typeclasses'.Tuple.InvokeFst r
         again <- Typeclasses'.Tuple.InvokeSnd r
      acc

   let inline forall p (xs : #VSeq<_, _>) =
      let mutable ok = true
      use mutable e  = xs.GetEnumerator ()
      while ok && e.MoveNext () do
         ok <- p e.Current
      ok

   let inline exists p (xs : #VSeq<_, _>) =
      let mutable ok = false
      use mutable e  = xs.GetEnumerator ()
      while not ok && e.MoveNext () do
         ok <- p e.Current
      ok

module Seq =
#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Choose =
      static member inline Choose (f : _ -> Option<_>, xs)  = Seq.choose f xs
      static member inline Choose (f : _ -> VOption<_>, xs) = Seq.choose (f >> Option.ofVOption) xs
      static member inline Choose (f : _ -> ROption<_>, xs) = Seq.choose (f >> Option.ofROption) xs

      static member inline Invoke (f : _ -> ^a) xs =
         ((^a or Choose) : (static member Choose : _ * _ -> _) f, xs)

   let inline ascending n = Seq.initInfinite (fun i -> n + i)

   let inline ofVSeq xs = { new Seq<^a> with
      member _.GetEnumerator () : IEnumerator<^a> = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()

      member _.GetEnumerator () : System.Collections.IEnumerator =
         (VSeq'.ToVSeq.Invoke xs).GetEnumerator () }

   let inline toVSeq xs = VSeq'.OfSeq xs

#if !FABLE_COMPILER
   let inline eq xs ys = System.Linq.Enumerable.SequenceEqual (xs, ys)
#endif

   let inline tryVItem i xs = VOption.ofOption (Seq.tryItem i xs)
   let inline tryRItem i xs = ROption.ofOption (Seq.tryItem i xs)
   let inline tryVHead xs   = VOption.ofOption (Seq.tryHead xs)
   let inline tryRHead xs   = ROption.ofOption (Seq.tryHead xs)
   let inline tryVLast xs   = VOption.ofOption (Seq.tryLast xs)
   let inline tryRLast xs   = ROption.ofOption (Seq.tryLast xs)

   let inline vzip xs ys  = Seq.map2 (fun x y -> struct(x, y)) xs ys
   let inline apply fs xs = fs |> Seq.collect (fun f -> Seq.map f xs)

   let inline choose f xs = Choose.Invoke f xs

   let inline loop (f : ^a -> _ -> _) (acc : ^a) (xs : #Seq<_>) =
      let         f          = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc, again = acc, true
      use mutable e          = xs.GetEnumerator ()
      while again && e.MoveNext () do
         let r = f.Invoke (acc, e.Current)
         acc   <- Typeclasses'.Tuple.InvokeFst r
         again <- Typeclasses'.Tuple.InvokeSnd r
      acc

   let inline loopBack (f : _ -> ^a -> ^b) xs (acc : ^a) =
      let         f          = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc, again = acc, true
      let         xs         = Array.ofSeq xs
      let mutable i          = xs.Length - 1
      while again && i >= 0 do
         let r = f.Invoke (xs[i], acc)
         acc   <- Typeclasses'.Tuple.InvokeFst r
         again <- Typeclasses'.Tuple.InvokeSnd r
         i     <- i - 1
      acc

module List =
#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Choose =
      static member inline Choose (f : _ -> Option<_>, xs)  = List.choose f xs

      static member inline Choose (f : _ -> VOption<_>, xs) =
         List.choose (f >> Option.ofVOption) xs

      static member inline Choose (f : _ -> ROption<_>, xs) =
         List.choose (f >> Option.ofROption) xs

      static member inline Invoke (f : _ -> ^a) (xs : List<_>) =
         ((^a or Choose) : (static member Choose : _ * _ -> _) f, xs)

   let inline ofVSeq xs =
      let mutable ys = []
      use mutable e  = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do ys <- e.Current :: ys
      List.rev ys

   let inline toVSeq xs = VSeq'.OfList xs

   let inline tryVItem i xs = VOption.ofOption (List.tryItem i xs)
   let inline tryRItem i xs = ROption.ofOption (List.tryItem i xs)
   let inline tryVHead xs   = VOption.ofOption (List.tryHead xs)
   let inline tryRHead xs   = ROption.ofOption (List.tryHead xs)

   let inline add x xs = x :: xs

   let inline vzip xs ys =
      let rec loop xs ys acc =
         match xs, ys with
         | [], [] -> List.rev acc
         | x :: xs, y :: ys -> loop xs ys (struct(x, y) :: acc)
         | _ -> invalidArg "list1" "Lists have different lengths"
      loop xs ys []

   let inline vunzip xs =
      let rec loop xs acc acc1 =
         match xs with
         | [] -> struct(List.rev acc, List.rev acc1)
         | struct(x, y) :: xs -> loop xs (x :: acc) (y :: acc1)
      loop xs [] []

   let inline apply fs xs = fs |> List.collect (fun f -> List.map f xs)
   let inline choose f xs = Choose.Invoke f xs

   let inline loop (f : ^a -> _ -> _) (acc : ^a) xs =
      let f            = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let rec loop acc = function
         | []      -> acc
         | x :: xs ->
            let r = f.Invoke (acc, x)
            if Typeclasses'.Tuple.InvokeSnd r then loop (Typeclasses'.Tuple.InvokeFst r) xs
            else                                   Typeclasses'.Tuple.InvokeFst r
      loop acc xs

   let inline loopBack f (xs : List<_>) acc = Seq.loopBack f xs acc

module Span =
   let empty = Span ()

   let inline ofArray (xs : _[])      = Span xs
   let inline toArray (xs : Span<_>)  = xs.ToArray ()
   let inline ofMSpan (xs : MSpan<_>) = MSpan.op_Implicit xs

#if !FABLE_COMPILER
   let inline eq (xs : Span<_>) ys  = MemoryExtensions.SequenceEqual (xs, ys)
   let inline cmp (xs : Span<_>) ys = MemoryExtensions.SequenceCompareTo (xs, ys)
#endif
   let inline length (xs : Span<_>) = xs.Length
   let inline isEmpty xs            = length xs = 0
   let inline item i (xs : Span<_>) = xs[i]
   let inline tryItem i xs          = if uint32 i < uint32 (length xs) then Some xs[i] else None

   let inline tryVItem i xs = if uint32 i < uint32 (length xs) then ValueSome xs[i] else ValueNone

   let inline tryRItem i (xs : Span<^a>) =
      if uint32 i < uint32 xs.Length then ROption<^a>.__ xs[i] else ROption.__ null

   let inline head (xs : Span<_>) = xs[0]
   let inline tryHead xs          = if isEmpty xs then None else Some xs[0]
   let inline tryVHead xs         = if isEmpty xs then ValueNone else ValueSome xs[0]

   let inline tryRHead (xs : Span<^a>) =
      if xs.IsEmpty then ROption.__ null else ROption<^a>.__ xs[0]

   let inline tail (xs : Span<_>) = xs.Slice 1
   let inline last (xs : Span<_>) = xs[length xs - 1]

   let inline tryLast xs =
      match length xs with
      | 0 -> None
      | n -> Some xs[n - 1]

   let inline tryVLast xs =
      match length xs with
      | 0 -> ValueNone
      | n -> ValueSome xs[n - 1]

   let inline tryRLast (xs : Span<^a>) =
      match xs.Length with
      | 0 -> ROption.__ null
      | n -> ROption<^a>.__ xs[n - 1]

   let inline sliceRange (r : System.Range) (xs : Span<_>) =
      let n = xs.Length
      let i = r.Start.GetOffset n
      xs.Slice (i, r.End.GetOffset n - i)

#if !FABLE_COMPILER
   let inline contains x (xs : Span<_>)                = MemoryExtensions.Contains (xs, x)
   let inline overlaps (xs : Span<_>) ys               = MemoryExtensions.Overlaps (xs, ys)
   let inline startsWith (ys : Span<_>) (xs : Span<_>) = MemoryExtensions.StartsWith (xs, ys)
   let inline endsWith (ys : Span<_>) (xs : Span<_>)   = MemoryExtensions.EndsWith (xs, ys)
   let inline indexOf (x : ^a) (xs : Span<^a>)         = MemoryExtensions.IndexOf (xs, x)
   let inline lastIndexOf (x : ^a) (xs : Span<^a>)     = MemoryExtensions.LastIndexOf (xs, x)
   let inline indexOfAny (ys : Span<_>) (xs : Span<_>) = MemoryExtensions.IndexOfAny (xs, ys)

   let inline lastIndexOfAny (ys : Span<_>) (xs : Span<_>) =
      MemoryExtensions.LastIndexOfAny (xs, ys)

   let inline indexOfAnyExcept (ys : Span<_>) (xs : Span<_>) =
      MemoryExtensions.IndexOfAnyExcept (xs, ys)

   let inline lastIndexOfAnyExcept (ys : Span<_>) (xs : Span<_>) =
      MemoryExtensions.LastIndexOfAnyExcept (xs, ys)

   let inline indexOfSpan (ys : Span<_>) (xs : Span<_>)     = MemoryExtensions.IndexOf (xs, ys)
   let inline lastIndexOfSpan (ys : Span<_>) (xs : Span<_>) = MemoryExtensions.LastIndexOf (xs, ys)
#endif

   let inline append xs ys =
      let n  = length xs
      let a  = System.GC.AllocateUninitializedArray (n + length ys)
      let a' = MSpan a
      xs.CopyTo a'
      ys.CopyTo (a'.Slice n)
      a

   let inline map ([<InlineIfLambda>] f) xs =
      let ys = System.GC.AllocateUninitializedArray (length xs)
      for i = 0 to xs.Length - 1 do ys[i] <- f xs[i]
      ys

   let inline iter ([<InlineIfLambda>] f) (xs : Span<_>) = for i = 0 to xs.Length - 1 do f xs[i]

   let inline filter ([<InlineIfLambda>] p) (xs : Span<_>) =
      let xs' = MVec ()
      for i = 0 to xs.Length - 1 do
         let x = xs[i]
         if p x then xs'.Add x
      xs'.ToArray ()

   let inline fold f acc (xs : Span<_>) =
      let         f   = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc = acc
      for i = 0 to xs.Length - 1 do acc <- f.Invoke (acc, xs[i])
      acc

   let inline foldBack f xs acc =
      let         f   = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc = acc
      for i = length xs - 1 downto 0 do acc <- f.Invoke (xs[i], acc)
      acc

   let inline loop f acc (xs : Span<_>) =
      let         f          = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc, again = acc, true
      let mutable i          = 0
      while again && i < length xs do
         let r = f.Invoke (acc, xs[i])
         acc   <- Typeclasses'.Tuple.InvokeFst r
         again <- Typeclasses'.Tuple.InvokeSnd r
         i     <- i + 1
      acc

   let inline loopBack f (xs : Span<_>) acc =
      let         f          = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc, again = acc, true
      let mutable i          = length xs - 1
      while again && i >= 0 do
         let r = f.Invoke (xs[i], acc)
         acc   <- Typeclasses'.Tuple.InvokeFst r
         again <- Typeclasses'.Tuple.InvokeSnd r
         i     <- i - 1
      acc

   let inline forall ([<InlineIfLambda>] p) xs =
      let mutable ok = true
      let mutable i  = 0
      while ok && i < length xs do
         ok <- p xs[i]
         i  <- i + 1
      ok

   let inline exists ([<InlineIfLambda>] p) xs =
      let mutable ok = false
      let mutable i  = 0
      while not ok && i < length xs do
         ok <- p xs[i]
         i  <- i + 1
      ok

type System.ReadOnlySpan<'a> with
   member inline this.GetSlice (off, end') =
      match off, end' with
      | None, None          -> this
      | Some off, None      -> this.Slice off
      | None, Some end'     -> this.Slice (0, end' + 1)
      | Some off, Some end' -> this.Slice (off, end' - off + 1)

module MSpan =
   let empty = MSpan ()

   let inline ofArray (xs : _[])      = MSpan xs
   let inline toArray (xs : MSpan<_>) = xs.ToArray ()
   let inline toSpan xs               = Span.ofMSpan xs

#if !FABLE_COMPILER
   let inline eq (xs : MSpan<_>) ys  = MemoryExtensions.SequenceEqual (xs, ys)
   let inline cmp (xs : MSpan<_>) ys = MemoryExtensions.SequenceCompareTo (xs, ys)
#endif
   let inline length (xs : MSpan<_>) = xs.Length
   let inline isEmpty xs             = length xs = 0
   let inline item i (xs : MSpan<_>) = xs[i]
   let inline tryItem i xs           = if uint32 i < uint32 (length xs) then Some xs[i] else None

   let inline tryVItem i xs = if uint32 i < uint32 (length xs) then ValueSome xs[i] else ValueNone

   let inline tryRItem i (xs : MSpan<^a>) =
      if uint32 i < uint32 xs.Length then ROption<^a>.__ xs[i] else ROption.__ null

   let inline head (xs : MSpan<_>) = xs[0]
   let inline tryHead xs           = if isEmpty xs then None else Some xs[0]
   let inline tryVHead xs          = if isEmpty xs then ValueNone else ValueSome xs[0]

   let inline tryRHead (xs : MSpan<^a>) =
      if xs.IsEmpty then ROption.__ null else ROption<^a>.__ xs[0]

   let inline tail (xs : MSpan<_>) = xs.Slice 1
   let inline last (xs : MSpan<_>) = xs[length xs - 1]
   let inline tryLast xs           = Span.tryLast (Span.ofMSpan xs)
   let inline tryVLast xs          = Span.tryVLast (Span.ofMSpan xs)
   let inline tryRLast xs          = Span.tryRLast (Span.ofMSpan xs)

   let inline sliceRange (r : System.Range) (xs : MSpan<_>) =
      let n = xs.Length
      let i = r.Start.GetOffset n
      xs.Slice (i, r.End.GetOffset n - i)

#if !FABLE_COMPILER
   let inline contains x (xs : MSpan<_>)                = MemoryExtensions.Contains (xs, x)
   let inline overlaps (xs : MSpan<_>) ys               = MemoryExtensions.Overlaps (xs, ys)
   let inline startsWith (ys : Span<_>) (xs : MSpan<_>) = MemoryExtensions.StartsWith (xs, ys)
   let inline endsWith (ys : Span<_>) (xs : MSpan<_>)   = MemoryExtensions.EndsWith (xs, ys)
   let inline indexOf (x : ^a) (xs : MSpan<^a>)         = MemoryExtensions.IndexOf (xs, x)
   let inline lastIndexOf (x : ^a) (xs : MSpan<^a>)     = MemoryExtensions.LastIndexOf (xs, x)
   let inline indexOfAny (ys : Span<_>) (xs : MSpan<_>) = MemoryExtensions.IndexOfAny (xs, ys)

   let inline lastIndexOfAny (ys : Span<_>) (xs : MSpan<_>) =
      MemoryExtensions.LastIndexOfAny (xs, ys)

   let inline indexOfAnyExcept (ys : Span<_>) (xs : MSpan<_>) =
      MemoryExtensions.IndexOfAnyExcept (xs, ys)

   let inline lastIndexOfAnyExcept (ys : Span<_>) (xs : MSpan<_>) =
      MemoryExtensions.LastIndexOfAnyExcept (xs, ys)

   let inline indexOfSpan (ys : Span<_>) (xs : MSpan<_>) = MemoryExtensions.IndexOf (xs, ys)

   let inline lastIndexOfSpan (ys : Span<_>) (xs : MSpan<_>) =
      MemoryExtensions.LastIndexOf (xs, ys)
#endif

   let inline fill x (xs : MSpan<_>)             = xs.Fill x
#if !FABLE_COMPILER
   let inline rev xs =
      MemoryExtensions.Reverse xs
      xs

   let inline sort xs =
      MemoryExtensions.Sort xs
      xs
#endif
   let inline copyTo (src : ^a) (dst : MSpan<_>) = (^a : (member CopyTo : _ -> _) src, dst)

   let inline append xs ys = Span.append (MSpan.op_Implicit xs) (MSpan.op_Implicit ys)

   let inline map ([<InlineIfLambda>] f) xs    = Span.map f (MSpan.op_Implicit xs)
   let inline iter ([<InlineIfLambda>] f) xs   = Span.iter f (MSpan.op_Implicit xs)
   let inline filter ([<InlineIfLambda>] p) xs = Span.filter p (MSpan.op_Implicit xs)
   let inline fold f acc xs                    = Span.fold f acc (MSpan.op_Implicit xs)
   let inline foldBack f xs acc                = Span.foldBack f (MSpan.op_Implicit xs) acc
   let inline loop f acc xs                    = Span.loop f acc (MSpan.op_Implicit xs)
   let inline loopBack f xs acc                = Span.loopBack f (MSpan.op_Implicit xs) acc
   let inline forall p xs                      = Span.forall p (MSpan.op_Implicit xs)
   let inline exists p xs                      = Span.exists p (MSpan.op_Implicit xs)

   let inline transform ([<InlineIfLambda>] f) (xs : MSpan<_>) =
      for i = 0 to xs.Length - 1 do xs[i] <- f xs[i]

type System.Span<'a> with
   member inline this.GetSlice (off, end') =
      match off, end' with
      | None, None          -> this
      | Some off, None      -> this.Slice off
      | None, Some end'     -> this.Slice (0, end' + 1)
      | Some off, Some end' -> this.Slice (off, end' - off + 1)

#if !FABLE_COMPILER
module ByteSpan =
   let inline toString (bs : Span<byte>) = System.Text.Encoding.UTF8.GetString bs

   let inline isAscii (bs : Span<byte>) = Ascii.IsValid bs
   let inline isUtf8 bs                 = System.Text.Unicode.Utf8.IsValid bs

   let inline trimAscii (bs : Span<byte>)      = Span.sliceRange (Ascii.Trim bs) bs
   let inline trimAsciiStart (bs : Span<byte>) = Span.sliceRange (Ascii.TrimStart bs) bs
   let inline trimAsciiEnd (bs : Span<byte>)   = Span.sliceRange (Ascii.TrimEnd bs) bs

   let inline writeAsciiLower (src : Span<byte>) (dst : MSpan<byte>) =
      let mutable n = 0
      if Ascii.ToLower (src, dst, &n) <> System.Buffers.OperationStatus.Done then
         invalidArg "source" "Source contains non-ASCII bytes"

   let inline toAsciiLower (bs : MSpan<byte>) =
      let mutable n = 0
      if Ascii.ToLowerInPlace (bs, &n) <> System.Buffers.OperationStatus.Done then
         invalidArg "source" "Source contains non-ASCII bytes"

   let inline writeAsciiUpper (src : Span<byte>) (dst : MSpan<byte>) =
      let mutable n = 0
      if Ascii.ToUpper (src, dst, &n) <> System.Buffers.OperationStatus.Done then
         invalidArg "source" "Source contains non-ASCII bytes"

   let inline toAsciiUpper (bs : MSpan<byte>) =
      let mutable n = 0
      if Ascii.ToUpperInPlace (bs, &n) <> System.Buffers.OperationStatus.Done then
         invalidArg "source" "Source contains non-ASCII bytes"

   let inline decodeRune bs =
      let mutable c = Unchecked.defaultof<_>
      let mutable n = 0
      if System.Text.Rune.DecodeFromUtf8 (bs, &c, &n) = System.Buffers.OperationStatus.Done then
         struct(c, n)
      else invalidArg "source" "Source does not begin with a valid UTF-8 rune"

   let inline iterRunes f bs =
      let mutable bs = bs
      while not (Span.isEmpty bs) do
         let struct(c, n) = decodeRune bs
         f c
         bs <- bs.Slice n

   let inline iterSplit (f : System.Action<Span<byte>>) b bs =
      let mutable bs    = bs
      let mutable done' = false
      while not done' do
         match Span.indexOf b bs with
         | -1 ->
            f.Invoke bs
            done' <- true
         | i ->
            f.Invoke (bs.Slice (0, i))
            bs <- bs.Slice (i + 1)

   let inline iterSplitAny (f : System.Action<Span<byte>>) seps bs =
      let mutable bs    = bs
      let mutable done' = false
      while not done' do
         match Span.indexOfAny seps bs with
         | -1 ->
            f.Invoke bs
            done' <- true
         | i ->
            f.Invoke (bs.Slice (0, i))
            bs <- bs.Slice (i + 1)

   let inline iterSplitSpan (f : System.Action<Span<byte>>) sep bs =
      if Span.isEmpty sep then invalidArg "sep" "Separator is empty"
      let mutable bs    = bs
      let mutable done' = false
      while not done' do
         match Span.indexOfSpan sep bs with
         | -1 ->
            f.Invoke bs
            done' <- true
         | i ->
            f.Invoke (bs.Slice (0, i))
            bs <- bs.Slice (i + sep.Length)
#endif

module Array =
#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Choose =
      static member inline Choose (f : _ -> Option<_>, xs)  = Array.choose f xs

      static member inline Choose (f : _ -> VOption<_>, xs) =
         Array.choose (f >> Option.ofVOption) xs

      static member inline Choose (f : _ -> ROption<_>, xs) =
         Array.choose (f >> Option.ofROption) xs

      static member inline Invoke (f : _ -> ^a) (xs : _[]) =
         ((^a or Choose) : (static member Choose : _ * _ -> _) f, xs)

#nowarn 42
   [<NoCompilerInlining; MethodImpl(MethodImplOptions.AggressiveInlining)>]
   let zeroCreateUnchecked<'a> (n : int) : 'a[] = (# "newarr !0" n : 'a[] #)
#warnon 42

   let inline ofVSeq xs =
      let ys        = MVec ()
      use mutable e = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do
         ys.Add e.Current
      ys.ToArray ()

   let inline toVSeq xs  = VSeq'.OfArray xs
   let inline ofSpan xs  = Span.toArray xs
   let inline toSpan xs  = Span.ofArray xs
   let inline ofMSpan xs = MSpan.toArray xs
   let inline toMSpan xs = MSpan.ofArray xs

   let inline length (xs : _[]) = xs.Length
   let inline isEmpty xs        = length xs = 0

   let inline tryVItem i xs = if uint32 i < uint32 (length xs) then ValueSome xs[i] else ValueNone

   let inline tryRItem i (xs : ^a[]) =
      if uint32 i < uint32 xs.Length then ROption<^a>.__ xs[i] else ROption.__ null

   let inline tryVHead xs = if isEmpty xs then ValueNone else ValueSome xs[0]

   let inline tryRHead (xs : ^a[]) =
      if xs.Length = 0 then ROption.__ null else ROption<^a>.__ xs[0]

   let inline tryVLast xs = Span.tryVLast (Span.ofArray xs)
   let inline tryRLast xs = Span.tryRLast (Span.ofArray xs)

   let inline vzip xs ys =
      let n = length xs
      if n <> length ys then
         invalidArg "array1" (sprintf "Arrays have different lengths: %d, %d" n ys.Length)
      let zs = System.GC.AllocateUninitializedArray n
      for i = 0 to xs.Length - 1 do zs[i] <- struct(xs[i], ys[i])
      zs

   let inline vunzip xs =
      let n      = length xs
      let ys, zs = System.GC.AllocateUninitializedArray n, System.GC.AllocateUninitializedArray n
      for i = 0 to xs.Length - 1 do
         let struct(y, z) = xs[i]
         ys[i] <- y
         zs[i] <- z
      struct(ys, zs)

   let inline apply fs xs       = fs |> Array.collect (fun f -> Array.map f xs)
   let inline choose f xs       = Choose.Invoke f xs
   let inline loop f acc xs     = Span.loop f acc (Span.ofArray xs)
   let inline loopBack f xs acc = Span.loopBack f (Span.ofArray xs) acc

   let inline transform ([<InlineIfLambda>] f) (xs : _[]) =
      for i = 0 to xs.Length - 1 do xs[i] <- f xs[i]

#if !FABLE_COMPILER
module Vec =
   let inline empty<^a>          = Vec.__ System.Collections.Immutable.ImmutableList<^a>.Empty
   let inline singleton (x : ^a) = Vec.__ (System.Collections.Immutable.ImmutableList.Create x)

   let inline ofSeq xs = Vec.__ (System.Collections.Immutable.ImmutableList.CreateRange xs)

   let inline toSeq (xs : Vec<_>) = xs :> Seq<_>

   let inline ofVSeq xs =
      let b         = System.Collections.Immutable.ImmutableList.CreateBuilder ()
      use mutable e = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do b.Add e.Current
      Vec.__ (b.ToImmutable ())

   let inline toVSeq xs             = VSeq'.OfVec xs
   let inline ofList (xs : List<_>) = ofSeq xs
   let inline toList (xs : Vec<_>)  = List.ofSeq xs

   let inline ofArray (xs : ^a[]) =
      Vec.__ (System.Collections.Immutable.ImmutableList.Create<^a> xs)

   let inline toArray (Vec.__ xs) = System.Linq.Enumerable.ToArray xs

   let inline length (Vec.__ xs)  = xs.Count
   let inline isEmpty (Vec.__ xs) = xs.IsEmpty
   let inline item i (Vec.__ xs)  = xs[i]
   let inline tryItem i xs        = if uint32 i < uint32 (length xs) then Some xs[i] else None

   let inline tryVItem i xs = if uint32 i < uint32 (length xs) then ValueSome xs[i] else ValueNone

   let inline tryRItem<^a when Reference<^a>> i (xs : Vec<^a>) =
      let (Vec.__ xs) = xs
      if uint32 i < uint32 xs.Count then ROption<^a>.__ xs[i] else ROption.__ null

   let inline head (Vec.__ xs) = xs[0]
   let inline tryHead xs       = if isEmpty xs then None else Some xs[0]
   let inline tryVHead xs      = if isEmpty xs then ValueNone else ValueSome xs[0]

   let inline tryRHead (xs : Vec<^a>) =
      let (Vec.__ xs) = xs
      if xs.Count = 0 then ROption.__ null else ROption<^a>.__ xs[0]

   let inline tail (Vec.__ xs) = Vec.__ (xs.RemoveAt 0)

   let inline last (Vec.__ xs) = xs[xs.Count - 1]

   let inline tryLast xs =
      match length xs with
      | 0 -> None
      | n -> Some xs[n - 1]

   let inline tryVLast xs =
      match length xs with
      | 0 -> ValueNone
      | n -> ValueSome xs[n - 1]

   let inline tryRLast (xs : Vec<^a>) =
      let (Vec.__ xs) = xs
      match xs.Count with
      | 0 -> ROption.__ null
      | n -> ROption<^a>.__ xs[n - 1]

   let inline front (Vec.__ xs) = Vec.__ (xs.RemoveAt (xs.Count - 1))

   let inline add x (Vec.__ xs)              = Vec.__ (xs.Add x)
   let inline append (Vec.__ xs) (Vec.__ ys) = Vec.__ (xs.AddRange ys)
   let inline updateAt i x (Vec.__ xs)       = Vec.__ (xs.SetItem (i, x))

   let inline map ([<InlineIfLambda>] f) (Vec.__ xs) =
      let b         = System.Collections.Immutable.ImmutableList.CreateBuilder ()
      let mutable e = xs.GetEnumerator ()
      while e.MoveNext () do b.Add (f e.Current)
      Vec.__ (b.ToImmutable ())

   let inline iter ([<InlineIfLambda>] f) (Vec.__ xs) =
      let mutable e = xs.GetEnumerator ()
      while e.MoveNext () do f e.Current

   let inline filter ([<InlineIfLambda>] p) (Vec.__ xs) =
      let b         = System.Collections.Immutable.ImmutableList.CreateBuilder ()
      let mutable e = xs.GetEnumerator ()
      while e.MoveNext () do
         let x = e.Current
         if p x then b.Add x
      Vec.__ (b.ToImmutable ())

   let inline fold f acc (Vec.__ xs) =
      let         f   = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc = acc
      let mutable e   = xs.GetEnumerator ()
      while e.MoveNext () do acc <- f.Invoke (acc, e.Current)
      acc

   let inline foldBack f (Vec.__ xs) acc = Seq.foldBack f xs acc
   let inline loop f acc xs              = VSeq'.loop f acc (VSeq'.OfVec xs)
   let inline loopBack f (Vec.__ xs) acc = Seq.loopBack f xs acc
   let inline forall p xs                = VSeq'.forall p (VSeq'.OfVec xs)
   let inline exists p xs                = VSeq'.exists p (VSeq'.OfVec xs)
#endif

module MVec =
   let inline empty<^a> : MVec<^a> = MVec ()

   let inline singleton x =
      let xs = MVec 1
      xs.Add x
      xs

   let inline ofSeq (xs : Seq<_>)    = MVec xs
   let inline toSeq (xs : MVec<_>)   = xs :> Seq<_>

   let inline ofVSeq xs =
      let ys = MVec ()
      xs |> VSeq'.ToVSeq.Invoke |> VSeq'.iter (fun x -> ys.Add x)
      ys

   let inline toVSeq xs              = VSeq'.OfMVec xs
   let inline ofList (xs : List<_>)  = MVec xs
   let inline toList  (xs : MVec<_>) = Seq.toList xs
   let inline ofArray (xs : _[])     = MVec xs
   let inline toArray (xs : MVec<_>) = xs.ToArray ()

   let inline ofSpan xs =
      let ys = MVec (Span.length xs)
      System.Collections.Generic.CollectionExtensions.AddRange (ys, xs)
      ys

   let inline toSpan xs  = MSpan.op_Implicit (CollectionsMarshal.AsSpan xs)
   let inline ofMSpan xs = ofSpan (MSpan.op_Implicit xs)
#if !FABLE_COMPILER
   let        toMSpan    = CollectionsMarshal.AsSpan
#else
   let inline toMSpan xs = CollectionsMarshal.AsSpan xs
#endif

   let inline length (xs : MVec<_>) = xs.Count
   let inline isEmpty xs            = length xs = 0
   let inline item i (xs : MVec<_>) = xs[i]
   let inline tryItem i xs          = if uint32 i < uint32 (length xs) then Some xs[i] else None

   let inline tryVItem i xs = if uint32 i < uint32 (length xs) then ValueSome xs[i] else ValueNone

   let inline tryRItem i (xs : MVec<^a>) =
      if uint32 i < uint32 xs.Count then ROption<^a>.__ xs[i] else ROption.__ null

   let inline head (xs : MVec<_>)   = xs[0]
   let inline tryHead xs            = if isEmpty xs then None else Some xs[0]
   let inline tryVHead xs           = if isEmpty xs then ValueNone else ValueSome xs[0]

   let inline tryRHead (xs : MVec<^a>) =
      if xs.Count = 0 then ROption.__ null else ROption<^a>.__ xs[0]

   let inline last (xs : MVec<_>)   = xs[length xs - 1]
   let inline tryLast xs            = Span.tryLast (toSpan xs)
   let inline tryVLast xs           = Span.tryVLast (toSpan xs)
   let inline tryRLast xs           = Span.tryRLast (toSpan xs)

   let inline add x (xs : MVec<_>) =
      xs.Add x
      xs

   let inline rev (xs : MVec<_>) =
      xs.Reverse ()
      xs

   let inline sort (xs : MVec<_>) =
      xs.Sort ()
      xs

   let inline append (xs : MVec<_>) (ys : MVec<_>) =
      let zs = MVec (xs.Count + ys.Count)
      zs.AddRange xs
      zs.AddRange ys
      zs

   let inline map ([<InlineIfLambda>] f) xs =
      let xs = toSpan xs
      let ys = MVec xs.Length
      for i = 0 to xs.Length - 1 do ys.Add (f xs[i])
      ys

   let inline iter ([<InlineIfLambda>] f) xs = Span.iter f (toSpan xs)

   let inline filter ([<InlineIfLambda>] p) xs =
      let xs  = toSpan xs
      let xs' = MVec ()
      for i = 0 to xs.Length - 1 do
         let x = xs[i]
         if p x then xs'.Add x
      xs'

   let inline fold f acc xs                    = Span.fold f acc (toSpan xs)
   let inline foldBack f xs acc                = Span.foldBack f (toSpan xs) acc
   let inline loop f acc xs                    = Span.loop f acc (toSpan xs)
   let inline loopBack f xs acc                = Span.loopBack f (toSpan xs) acc
   let inline forall ([<InlineIfLambda>] p) xs = Span.forall p (toSpan xs)
   let inline exists ([<InlineIfLambda>] p) xs = Span.exists p (toSpan xs)

   let inline transform ([<InlineIfLambda>] f) xs =
      MSpan.transform f (CollectionsMarshal.AsSpan xs)

type System.Collections.Generic.List<'a> with
   member inline this.Push x = this.Add x

   member inline this.TryPeek (x: _ outref) =
      match this.Count with
      | 0 -> false
      | n ->
         x <- this[n - 1]
         true

   member inline this.TryPop (x: _ outref) =
      match this.Count with
      | 0 -> false
      | n ->
         x <- this[n - 1]
         this.RemoveAt (n - 1)
         true

module Set =
   let inline ofVSeq xs =
      let mutable ys = Set.empty
      use mutable e  = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do ys <- Set.add e.Current ys
      ys

   let inline toVSeq xs = VSeq'.OfSet xs

   let        head        = Set.minElement
   let inline tryHead xs  = if Set.isEmpty xs then None else Some (Set.minElement xs)
   let inline tryVHead xs = if Set.isEmpty xs then ValueNone else ValueSome (Set.minElement xs)

   let inline tryRHead (xs : Set<^a>) =
      if Set.isEmpty xs then ROption.__ null else ROption<^a>.__ (Set.minElement xs)

   let        last        = Set.maxElement
   let inline tryLast xs  = if Set.isEmpty xs then None else Some (Set.maxElement xs)
   let inline tryVLast xs = if Set.isEmpty xs then ValueNone else ValueSome (Set.maxElement xs)

   let inline tryRLast (xs : Set<^a>) =
      if Set.isEmpty xs then ROption.__ null else ROption<^a>.__ (Set.maxElement xs)

module Map =
   let inline ofVSeq xs =
      let mutable ys = Map.empty
      use mutable e  = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do
         let kv : KeyValuePair<_, _> = e.Current
         ys <- Map.add kv.Key kv.Value ys
      ys

   let inline toVSeq xs = VSeq'.OfMap xs

   let        head        = Map.minKeyValue
   let inline tryHead xs  = if Map.isEmpty xs then None else Some (Map.minKeyValue xs)
   let inline tryVHead xs = if Map.isEmpty xs then ValueNone else ValueSome (Map.minKeyValue xs)

   let inline tryRHead xs =
      if Map.isEmpty xs then ROption.__ null else ROption.__ (Map.minKeyValue xs)

   let        last        = Map.maxKeyValue
   let inline tryLast xs  = if Map.isEmpty xs then None else Some (Map.maxKeyValue xs)
   let inline tryVLast xs = if Map.isEmpty xs then ValueNone else ValueSome (Map.maxKeyValue xs)

   let inline tryRLast xs =
      if Map.isEmpty xs then ROption.__ null else ROption.__ (Map.maxKeyValue xs)

   let inline tryVFind k (xs : Map<_, _>) =
      match xs.TryGetValue k with
      | true, x -> ValueSome x
      | _       -> ValueNone

   let inline tryRFind k (xs : Map<_, 'v>) =
      match xs.TryGetValue k with
      | true, x -> ROption<'v>.__ x
      | _       -> ROption.__ null

module HashSet =
   let inline empty<^a> : HashSet<^a> = HashSet ()

   let inline singleton x =
      let xs = HashSet ()
      let _  = xs.Add x
      xs

   let ofSeq (xs : Seq<_>)     = HashSet xs
   let toSeq (xs : HashSet<_>) = xs :> Seq<_>

   let inline ofVSeq xs =
      let ys        = HashSet ()
      use mutable e = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do ys.Add e.Current |> ignore
      ys

   let inline toVSeq xs = VSeq'.OfHashSet xs

   let inline contains x (xs : HashSet<_>) = xs.Contains x

   let inline add x (xs : HashSet<_>) =
      let _ = xs.Add x
      xs

module HashMap =
   let inline empty<^k, ^v when ^k : not null and ^k : equality> : HashMap<^k, ^v> = HashMap ()

   let ofSeq (xs : Seq<_>)        = HashMap xs
   let toSeq (xs : HashMap<_, _>) = xs :> Seq<_>

   let inline ofVSeq xs =
      let ys        = HashMap ()
      use mutable e = (VSeq'.ToVSeq.Invoke xs).GetEnumerator ()
      while e.MoveNext () do
         let kv : KeyValuePair<_, _> = e.Current
         ys[kv.Key] <- kv.Value
      ys

   let inline toVSeq xs = VSeq'.OfHashMap xs

   let inline find k (xs : HashMap<_, _>) =
      match xs.TryGetValue k with
      | true, x -> x
      | _       -> raise (System.Collections.Generic.KeyNotFoundException ())

   let inline tryFind k (xs : HashMap<_, _>) =
      match xs.TryGetValue k with
      | true, x -> Some x
      | _       -> None

   let inline tryVFind k (xs : HashMap<_, _>) =
      match xs.TryGetValue k with
      | true, x -> ValueSome x
      | _       -> ValueNone

   let inline tryRFind k (xs : HashMap<_, 'v>) =
      match xs.TryGetValue k with
      | true, x -> ROption<'v>.__ x
      | _       -> ROption.__ null

   let inline add k v (xs : HashMap<_, _>) =
      xs[k] <- v
      xs

module String =
   let inline ofSeq xs                     = String (Array.ofSeq xs)
   let inline toSeq (s : String)           = s :> Seq<_>
   let inline ofVSeq xs                    = String (Array.ofVSeq (VSeq'.ToVSeq.Invoke xs))
   let inline toVSeq s                     = VSeq'.OfString s
   let inline ofArray (cs : char[])        = String cs
   let inline toArray (s : String)         = s.ToCharArray ()
   let inline ofSpan (cs : Span<char>)     = cs.ToString ()
#if !FABLE_COMPILER
   let inline toSpan s                     = MemoryExtensions.AsSpan s
#endif
   let inline ofMSpan (cs : MSpan<char>)   = cs.ToString ()
   let inline ofByteSpan (bs : Span<byte>) = System.Text.Encoding.UTF8.GetString bs
#if !FABLE_COMPILER
   let inline ofBytes (bs : Bytes)         = System.Text.Encoding.UTF8.GetString bs.Span

   let inline toBytes (s : String) =
      let bb = BytesBuilder (System.Text.Encoding.UTF8.GetByteCount s)
      bb.Add s
      bb.Build ()
#endif

   let inline length (s : String) = s.Length
   let inline isEmpty s           = length s = 0
   let inline item i (s : String) = s[i]
   let inline tryItem i s         = if uint32 i < uint32 (length s) then Some s[i] else None

   let inline tryVItem i s = if uint32 i < uint32 (length s) then ValueSome s[i] else ValueNone

   let inline head (s : String) = s[0]
   let inline tryHead s         = if isEmpty s then None else Some (s[0])
   let inline tryVHead s        = if isEmpty s then ValueNone else ValueSome (s[0])
   let inline last (s : String) = s[s.Length - 1]
#if !FABLE_COMPILER
   let inline tryLast s         = Span.tryLast (MemoryExtensions.AsSpan s)
   let inline tryVLast s        = Span.tryVLast (MemoryExtensions.AsSpan s)
#endif

   let inline append (s : String) t = s + t

   let inline fold f acc (s : String) =
      let         f   = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc = acc
      for i = 0 to s.Length - 1 do acc <- f.Invoke (acc, s[i])
      acc

   let inline foldBack f (s : String) acc =
      let         f   = OptimizedClosures.FSharpFunc<_, _, _>.Adapt f
      let mutable acc = acc
      for i = s.Length - 1 downto 0 do acc <- f.Invoke (s[i], acc)
      acc

   let inline loop f acc s                = VSeq'.loop f acc (VSeq'.OfString s)
   let inline loopBack f (s : String) acc = Seq.loopBack f s acc

#if !FABLE_COMPILER
   let inline forall p s = Span.forall p (MemoryExtensions.AsSpan s)
   let inline exists p s = Span.exists p (MemoryExtensions.AsSpan s)

module Bytes =
   let        empty                    = Bytes.Empty
   let inline ofArray (bs : byte[])    = Bytes bs
   let inline toArray (bs : Bytes)     = bs.Span.ToArray ()
   let inline ofSeq xs                 = ofArray (Array.ofSeq xs)
   let inline toSeq (bs : Bytes)       = bs :> Seq<_>
   let inline ofVSeq xs                = Bytes (Array.ofVSeq (VSeq'.ToVSeq.Invoke xs))
   let inline toVSeq bs                = VSeq'.OfBytes bs
   let inline ofSpan (bs : Span<byte>) = ofArray (bs.ToArray ())
   let inline toSpan (bs : Bytes)      = bs.Span
   let inline ofMSpan xs               = ofSpan (MSpan.op_Implicit xs)
   let        ofString                 = String.toBytes
   let        toString                 = String.ofBytes

   let inline isAscii bs = Ascii.IsValid (toSpan bs)
   let inline isUtf8 bs  = System.Text.Unicode.Utf8.IsValid (toSpan bs)

   let inline length (bs : Bytes) = bs.Length
   let inline isEmpty bs          = length bs = 0
   let inline item i (bs : Bytes) = bs[i]
   let inline tryItem i bs        = if uint32 i < uint32 (length bs) then Some bs[i] else None

   let inline tryVItem i bs = if uint32 i < uint32 (length bs) then ValueSome bs[i] else ValueNone

   let inline head (bs : Bytes)   = bs[0]
   let inline tryHead bs          = if isEmpty bs then None else Some (bs[0])
   let inline tryVHead bs         = if isEmpty bs then ValueNone else ValueSome (bs[0])
   let inline tail (bs : Bytes)   = bs.Slice 1
   let inline last (bs : Bytes)   = bs[bs.Length - 1]
   let inline tryLast bs          = Span.tryLast (toSpan bs)
   let inline tryVLast bs         = Span.tryVLast (toSpan bs)

   let inline sliceRange (r : System.Range) (bs : Bytes) =
      let n = bs.Length
      let i = r.Start.GetOffset n
      bs.Slice (i, r.End.GetOffset n - i)

   let inline contains b bs                    = MemoryExtensions.Contains ((toSpan bs), b)
   let inline overlaps bs cs                   = MemoryExtensions.Overlaps ((toSpan bs), cs)
   let inline startsWith (cs : Span<_>) bs     = MemoryExtensions.StartsWith ((toSpan bs), cs)
   let inline endsWith (cs : Span<_>) bs       = MemoryExtensions.EndsWith ((toSpan bs), cs)
   let inline indexOf (b : byte) bs            = MemoryExtensions.IndexOf ((toSpan bs), b)
   let inline lastIndexOf (b : byte) bs        = MemoryExtensions.LastIndexOf ((toSpan bs), b)
   let inline indexOfAny (cs : Span<_>) bs     = MemoryExtensions.IndexOfAny ((toSpan bs), cs)
   let inline lastIndexOfAny (cs : Span<_>) bs = MemoryExtensions.LastIndexOfAny ((toSpan bs), cs)

   let inline indexOfAnyExcept (cs : Span<_>) bs =
      MemoryExtensions.IndexOfAnyExcept ((toSpan bs), cs)

   let inline lastIndexOfAnyExcept (cs : Span<_>) bs =
      MemoryExtensions.LastIndexOfAnyExcept ((toSpan bs), cs)

   let inline indexOfSpan (cs : Span<_>) bs     = MemoryExtensions.IndexOf ((toSpan bs), cs)
   let inline lastIndexOfSpan (cs : Span<_>) bs = MemoryExtensions.LastIndexOf ((toSpan bs), cs)

   let inline trimAscii bs      = sliceRange (Ascii.Trim (toSpan bs)) bs
   let inline trimAsciiStart bs = sliceRange (Ascii.TrimStart (toSpan bs)) bs
   let inline trimAsciiEnd bs   = sliceRange (Ascii.TrimEnd (toSpan bs)) bs

   let inline decodeRune bs =
      let         bs' = toSpan bs
      let mutable c   = Unchecked.defaultof<_>
      let mutable n   = 0
      if System.Text.Rune.DecodeFromUtf8 (bs', &c, &n) = System.Buffers.OperationStatus.Done then
         struct(c, bs.Slice n)
      else invalidArg "source" "Source does not begin with a valid UTF-8 rune"

   let inline iterRunes f bs = ByteSpan.iterRunes f (toSpan bs)

   let inline append bs cs =
      let n = length bs
      if n = 0 then cs else
         let m = length cs
         if m = 0 then bs else
            let a  = System.GC.AllocateUninitializedArray (n + m)
            let a' = MSpan a
            bs.Span.CopyTo a'
            cs.Span.CopyTo (a'.Slice n)
            Bytes a

   let inline map ([<InlineIfLambda>] f : _ -> byte) bs = ofArray (Span.map f (toSpan bs))
   let inline iter ([<InlineIfLambda>] f) bs            = Span.iter f (toSpan bs)
   let inline filter ([<InlineIfLambda>] p) bs          = ofArray (Span.filter p (toSpan bs))
   let inline fold f acc bs                             = Span.fold f acc (toSpan bs)
   let inline foldBack f bs acc                         = Span.foldBack f (toSpan bs) acc
   let inline loop f acc bs                             = Span.loop f acc (toSpan bs)
   let inline loopBack f bs acc                         = Span.loopBack f (toSpan bs) acc
   let inline forall p bs                               = Span.forall p (toSpan bs)
   let inline exists p bs                               = Span.exists p (toSpan bs)

   type [<Struct>] SplitBytesEnumerator =
      val mutable _i    : int
      val mutable _curr : Bytes
      val         _bs   : Bytes
      val         _sep  : Bytes

      internal new (b, sep) = {_i = 0; _curr = empty; _bs = b; _sep = sep}

      member inline this.Current = this._curr

      member inline this.MoveNext () =
         if this._i > this._bs.Length then false
         else
            let i = indexOfSpan this._sep.Span (this._bs.Slice this._i)
            if i < 0 then
               this._curr <- this._bs.Slice this._i
               this._i    <- this._bs.Length + 1
            else
               this._curr <- this._bs.Slice (this._i, i)
               this._i    <- this._i + i + this._sep.Length
            true

      interface IEnumerator<Bytes> with
         member this.Current     = this._curr
         member this.Current     = box this._curr
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] SplitBytesVSeq (bs : Bytes, sep : Bytes) =
      interface VSeq<Bytes, SplitBytesEnumerator> with
         member _.GetEnumerator () = new SplitBytesEnumerator (bs, sep)

   type [<Struct>] SplitAnyEnumerator =
      val mutable _i    : int
      val mutable _curr : Bytes
      val         _bs   : Bytes
      val         _seps : Bytes

      internal new (b, seps) = {_i = 0; _curr = empty; _bs = b; _seps = seps}

      member inline this.Current = this._curr

      member inline this.MoveNext () =
         if this._i > this._bs.Length then false
         else
            let i = indexOfAny this._seps.Span (this._bs.Slice this._i)
            if i < 0 then
               this._curr <- this._bs.Slice this._i
               this._i    <- this._bs.Length + 1
            else
               this._curr <- this._bs.Slice (this._i, i)
               this._i    <- this._i + i + 1
            true

      interface IEnumerator<Bytes> with
         member this.Current     = this._curr
         member this.Current     = box this._curr
         member this.MoveNext () = this.MoveNext ()
         member _.Reset ()       = invalidOp "Reset is not supported"
         member _.Dispose ()     = ()

   type [<Struct>] SplitAnySeq (bs : Bytes, cs : Bytes) =
      interface VSeq<Bytes, SplitAnyEnumerator> with
         member _.GetEnumerator () = new SplitAnyEnumerator (bs, cs)

   let inline splitBytes sep bs =
      if isEmpty sep then invalidArg "sep" "Separator is empty"
      SplitBytesVSeq (bs, sep)

   let inline split b bs       = SplitBytesVSeq (bs, ofArray [|b|])
   let inline splitAny seps bs = SplitAnySeq (bs, seps)
#endif

module Typeclasses =
   type Tuple = Typeclasses'.Tuple

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Thunk =
      static member inline Force ([<InlineIfLambda>] f) = f ()
      static member inline Force x                      = Lazy.force x
      static member inline Force x                      = Async.wait x

      static member inline Invoke x =
         let inline call (x : ^a) (_ : ^w) = ((^a or ^w) : (static member Force : _ -> _) x)
         call x Unchecked.defaultof<Thunk>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Monoid =
      static member inline Zero (_ : Async<_>)    = Async.never ()
      static member inline Zero (_ : Option<_>)   = None
      static member inline Zero (_ : VOption<_>)  = ValueNone
      static member inline Zero (_ : ROption<_>)  = ROption.__ null
      static member inline Zero (_ : Seq<_>)      = Seq.empty
      static member inline Zero (_ : #VSeq<_, _>) = VSeq'.Empty<_> ()
      static member inline Zero (_ : List<_>)     = List.empty
      static member inline Zero (_ : _[])         = Array.empty
#if !FABLE_COMPILER
      static member inline Zero (_ : Vec<_>)      = Vec.empty
#endif
      static member inline Zero (_ : MVec<_>)     = MVec ()
      static member inline Zero (_ : Span<_>)     = Span ()
      static member inline Zero (_ : MSpan<_>)    = MSpan ()
      static member inline Zero (_ : Set<_>)      = Set.empty
      static member inline Zero (_ : String)      = ""
#if !FABLE_COMPILER
      static member inline Zero (_ : Bytes)       = Bytes.empty
#endif

      static member inline InvokeZero () : ^a =
         ((^a or Monoid) : (static member Zero : _ -> _) Unchecked.defaultof<^a>)

#if !FABLE_COMPILER
      static member inline Combine (x, y)   = Async.alt x y
#endif
      static member inline Combine (x, y)   = Option.alt x y
      static member inline Combine (x, y)   = VOption.alt x y
      static member inline Combine (x, y)   = ROption.alt x y
      static member inline Combine (xs, ys) = Seq.append xs ys
      static member inline Combine (xs, ys) = VSeq'.append xs ys
      static member inline Combine (xs, ys) = List.append xs ys
      static member inline Combine (xs, ys) = Array.append xs ys
#if !FABLE_COMPILER
      static member inline Combine (xs, ys) = Vec.append xs ys
#endif
      static member inline Combine (xs, ys) = MVec.append xs ys
      static member inline Combine (xs, ys) = Span.append xs ys
      static member inline Combine (xs, ys) = MSpan.append xs ys
      static member inline Combine (xs, ys) = Set.union xs ys
      static member inline Combine (s, t)   = String.append s t
#if !FABLE_COMPILER
      static member inline Combine (bs, cs) = Bytes.append bs cs
#endif

      static member inline InvokeCombine (x : ^a) (y : ^b) =
         ((^a or ^b or Monoid) : (static member Combine : _ * _ -> _) x, y)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Functor =
      static member inline Map ([<InlineIfLambda>] f, (a, b))       = f a, b
      static member inline Map ([<InlineIfLambda>] f, struct(a, b)) = struct(f a, b)

      static member inline Map ([<InlineIfLambda>] f, x : KeyValuePair<_, _>) =
         KeyValuePair (f x.Key, x.Value)

      static member inline Map (f, g)                     = g >> f
      static member inline Map ([<InlineIfLambda>] f, x)  = Lazy.map f x
      static member inline Map ([<InlineIfLambda>] f, x)  = Async.map f x
      static member inline Map ([<InlineIfLambda>] f, x)  = Option.map f x
      static member inline Map ([<InlineIfLambda>] f, x)  = VOption.map f x
      static member inline Map ([<InlineIfLambda>] f, x)  = ROption.map f x
      static member inline Map ([<InlineIfLambda>] f, x)  = Choice.map f x
      static member inline Map ([<InlineIfLambda>] f, x)  = Result.map f x
      static member inline Map ([<InlineIfLambda>] f, xs) = Seq.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = VSeq'.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = List.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = Array.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = Array2D.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = Array3D.map f xs
#if !FABLE_COMPILER
      static member inline Map ([<InlineIfLambda>] f, xs) = Vec.map f xs
#endif
      static member inline Map ([<InlineIfLambda>] f, xs) = MVec.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = Span.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = MSpan.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = Set.map f xs
      static member inline Map ([<InlineIfLambda>] f, xs) = xs |> Map.map (fun _ v -> f v)
      static member inline Map ([<InlineIfLambda>] f, s)  = String.map f s
#if !FABLE_COMPILER
      static member inline Map ([<InlineIfLambda>] f, bs) = Bytes.map f bs
#endif

      static member inline InvokeMap ([<InlineIfLambda>] f : _ -> _) (x : ^a) : ^b =
         ((^a or ^b or Functor) : (static member Map : _ * _ -> _) f, x)

      static member inline Iter ([<InlineIfLambda>] f, (a, _)) : unit                 = f a
      static member inline Iter ([<InlineIfLambda>] f, struct(a, _)) : unit           = f a
      static member inline Iter ([<InlineIfLambda>] f, x : KeyValuePair<_, _>) : unit = f x.Key

      static member inline Iter ([<InlineIfLambda>] f, x)  = x |> Lazy.force |> f
      static member inline Iter ([<InlineIfLambda>] f, x)  = Option.iter f x
      static member inline Iter ([<InlineIfLambda>] f, x)  = VOption.iter f x
      static member inline Iter ([<InlineIfLambda>] f, x)  = ROption.iter f x
      static member inline Iter ([<InlineIfLambda>] f, x)  = Choice.iter f x
      static member inline Iter ([<InlineIfLambda>] f, x)  = Result.iter f x
      static member inline Iter ([<InlineIfLambda>] f, xs) = Seq.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = VSeq'.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = List.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = Array.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = Array2D.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = Array3D.iter f xs
#if !FABLE_COMPILER
      static member inline Iter ([<InlineIfLambda>] f, xs) = Vec.iter f xs
#endif
      static member inline Iter ([<InlineIfLambda>] f, xs) = MVec.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = Span.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = MSpan.iter f xs
      static member inline Iter ([<InlineIfLambda>] f, xs) = Set.iter f xs

      static member inline Iter ([<InlineIfLambda>] f, xs) = xs |> Map.iter (fun _ v -> f v)
      static member inline Iter ([<InlineIfLambda>] f, s)  = String.iter f s
#if !FABLE_COMPILER
      static member inline Iter ([<InlineIfLambda>] f, bs) = Bytes.iter f bs
#endif

      static member inline InvokeIter ([<InlineIfLambda>] f : _ -> unit) (x : ^a) : unit =
         ((^a or Functor) : (static member Iter : _ * _ -> _) f, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Zipable =
      inherit Priority0

      static member inline Zip (x, y)   = Lazy.zip x y
      static member inline Zip (x, y)   = Async.zip x y
      static member inline Zip (x, y)   = Option.zip x y
      static member inline Zip (x, y)   = VOption.zip x y
      static member inline Zip (x, y)   = ROption.zip x y
      static member inline Zip (x, y)   = Choice.zip x y
      static member inline Zip (x, y)   = Result.zip x y
      static member inline Zip (xs, ys) = Seq.zip xs ys
      static member inline Zip (xs, ys) = VSeq'.zip xs ys
      static member inline Zip (xs, ys) = List.zip xs ys
      static member inline Zip (xs, ys) = Array.zip xs ys

      static member inline InvokeZip (x : ^a) (y : ^b) =
         ((^a or ^b or Zipable) : (static member Zip : _ * _ -> _) x, y)

      static member inline VZip (x, y)   = Lazy.vzip x y
      static member inline VZip (x, y)   = Async.vzip x y
      static member inline VZip (x, y)   = Option.vzip x y
      static member inline VZip (x, y)   = VOption.vzip x y
      static member inline VZip (x, y)   = Choice.vzip x y
      static member inline VZip (x, y)   = Result.vzip x y
      static member inline VZip (xs, ys) = Seq.vzip xs ys
      static member inline VZip (xs, ys) = VSeq'.vzip xs ys
      static member inline VZip (xs, ys) = List.vzip xs ys
      static member inline VZip (xs, ys) = Array.vzip xs ys

      static member inline InvokeVZip (x : ^a) (y : ^b) =
         ((^a or ^b or Zipable) : (static member VZip : _ * _ -> _) x, y)

      static member inline Unzip (x, _ : Zipable)  = Option.unzip x
      static member inline Unzip (x, _ : Zipable)  = Option.vunzip x
      static member inline Unzip (x, _ : Zipable)  = VOption.unzip x
      static member inline Unzip (x, _ : Zipable)  = VOption.vunzip x
      static member inline Unzip (x, _ : Zipable)  = ROption.unzip x
      static member inline Unzip (x, _ : Zipable)  = Choice.unzip x
      static member inline Unzip (x, _ : Zipable)  = Choice.vunzip x
      static member inline Unzip (x, _ : Zipable)  = Result.unzip x
      static member inline Unzip (x, _ : Zipable)  = Result.vunzip x
      static member inline Unzip (xs, _ : Zipable) = List.unzip xs
      static member inline Unzip (xs, _ : Zipable) = List.vunzip xs
      static member inline Unzip (xs, _ : Zipable) = Array.unzip xs
      static member inline Unzip (xs, _ : Zipable) = Array.vunzip xs

      static member inline Unzip (x, _ : Priority0) =
         struct(Functor.InvokeMap Tuple.InvokeFst x, Functor.InvokeMap Tuple.InvokeSnd x)

      static member inline InvokeUnzip x =
         let inline call (x : ^a) (w : ^w) = ((^a or ^w) : (static member Unzip : _ * _ -> _) x, w)
         call x Unchecked.defaultof<Zipable>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Applicative =
      inherit Priority0

      static member inline Wrap (x, _ : Lazy<_>)            = lazy x
      static member inline Wrap (x, _ : Async<_>)           = Async.ofValue x
      static member inline Wrap (x, _ : Option<_>)          = Some x
      static member inline Wrap (x, _ : VOption<_>)         = ValueSome x
      static member inline Wrap (x, _ : ROption<_>)         = ROption.__ x
      static member inline Wrap (x, _ : Choice<_, _>)       = Choice1Of2 x
      static member inline Wrap (x, _ : Result<_, _>)       = Ok x
      static member inline Wrap (x, _ : Seq<_>)             = Seq.singleton x
      static member inline Wrap (x, _ : VSeq'.Singleton<_>) = VSeq'.Singleton x
      static member inline Wrap (x, _ : List<_>)            = [x]
      static member inline Wrap (x, _ : _[])                = [|x|]
#if !FABLE_COMPILER
      static member inline Wrap (x, _ : Vec<_>)             = Vec.singleton x
#endif
      static member inline Wrap (x, _ : MVec<_>)            = MVec.singleton x

      static member inline InvokeWrap x : ^a =
         ((^a or Applicative) : (static member Wrap : _ * _ -> _) x, Unchecked.defaultof<^a>)

      static member inline Apply (f, x)   = Lazy.apply f x
      static member inline Apply (f, x)   = Async.apply f x
      static member inline Apply (f, x)   = Option.apply f x
      static member inline Apply (f, x)   = VOption.apply f x
      static member inline Apply (f, x)   = ROption.apply f x
      static member inline Apply (f, x)   = Choice.apply f x
      static member inline Apply (f, x)   = Result.apply f x
      static member inline Apply (fs, xs) = Seq.apply fs xs
      static member inline Apply (fs, xs) = VSeq'.apply fs xs
      static member inline Apply (fs, xs) = List.apply fs xs
      static member inline Apply (fs, xs) = Array.apply fs xs

      static member inline InvokeApply (f : ^a) (x : ^b) =
         ((^a or ^b or Applicative) : (static member Apply : _ * _ -> _) f, x)

      static member inline Lift2 (([<InlineIfLambda>] f), x, y, _ : Applicative) =
         Option.map2 f x y

      static member inline Lift2 (([<InlineIfLambda>] f), x, y, _ : Applicative) =
         VOption.map2 f x y

      static member inline Lift2 (([<InlineIfLambda>] f), x, y, _ : Applicative) =
         ROption.map2 f x y

      static member inline Lift2 (f, x, y, _ : Priority0) =
         Applicative.InvokeApply (Functor.InvokeMap f x) y

      static member inline InvokeLift2 ([<InlineIfLambda>] f : _ -> _ -> _) x y =
         let inline call f (x : ^a) (y : ^b) (w : ^w) =
            ((^a or ^b or ^w) : (static member Lift2 : _ * _ * _ * _ -> _) f, x, y, w)
         call f x y Unchecked.defaultof<Applicative>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Monad =
      static member inline Join x              = Lazy.flatten x
      static member inline Join x              = Async.flatten x
      static member inline Join x              = Option.flatten x
      static member inline Join x              = VOption.flatten x
      static member inline Join x              = Choice.flatten x
      static member inline Join x              = Result.flatten x
      static member inline Join xs             = Seq.concat xs
      static member inline Join xs             = VSeq'.concat xs
      static member inline Join (xs : List<_>) = List.concat xs
      static member inline Join (xs : _[])     = Array.concat xs

      static member inline InvokeJoin (x : ^a) = ((^a or Monad) : (static member Join : _ -> _) x)

      static member inline Bind ([<InlineIfLambda>] f, x)  = Lazy.bind f x
      static member inline Bind ([<InlineIfLambda>] f, x)  = Async.bind f x
      static member inline Bind ([<InlineIfLambda>] f, x)  = Option.bind f x
      static member inline Bind ([<InlineIfLambda>] f, x)  = VOption.bind f x
      static member inline Bind ([<InlineIfLambda>] f, x)  = ROption.bind f x
      static member inline Bind ([<InlineIfLambda>] f, x)  = Choice.bind f x
      static member inline Bind ([<InlineIfLambda>] f, x)  = Result.bind f x
      static member inline Bind ([<InlineIfLambda>] f, xs) = Seq.collect f xs
      static member inline Bind ([<InlineIfLambda>] f, xs) = VSeq'.collect f xs
      static member inline Bind ([<InlineIfLambda>] f, xs) = List.collect f xs
      static member inline Bind ([<InlineIfLambda>] f, xs) = Array.collect f xs
      static member inline Bind ([<InlineIfLambda>] f, s)  = String.collect f s

      static member inline Bind (_ : Workaround -> Workaround, x : Workaround) = x

      static member inline InvokeBind ([<InlineIfLambda>] f : _ -> ^a) (x : ^b) =
         ((^a or ^b or Monad) : (static member Bind : _ * _ -> _) f, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Bifunctor =
      static member inline MapSnd ([<InlineIfLambda>] f, (a, b))       = a, f b
      static member inline MapSnd ([<InlineIfLambda>] f, struct(a, b)) = struct(a, f b)

      static member inline MapSnd ([<InlineIfLambda>] f, x : KeyValuePair<_, _>) =
         KeyValuePair (x.Key, f x.Value)

      static member inline MapSnd ([<InlineIfLambda>] f, x) = Choice.map2Of2 f x
      static member inline MapSnd ([<InlineIfLambda>] f, x) = Result.mapError f x

      static member inline InvokeMapSnd ([<InlineIfLambda>] f : _ -> _) (x : ^a) : ^b =
         ((^a or ^b or Bifunctor) : (static member MapSnd : _ * _ -> _) f, x)

      static member inline IterSnd ([<InlineIfLambda>] f, (_, b)) : unit       = f b
      static member inline IterSnd ([<InlineIfLambda>] f, struct(_, b)) : unit = f b

      static member inline IterSnd ([<InlineIfLambda>] f, x : KeyValuePair<_, _>) : unit =
         f x.Value

      static member inline IterSnd ([<InlineIfLambda>] f, x) = Choice.iter2Of2 f x
      static member inline IterSnd ([<InlineIfLambda>] f, x) = Result.iterError f x

      static member inline InvokeIterSnd ([<InlineIfLambda>] f : _ -> unit) (x : ^a) : unit =
         ((^a or Bifunctor) : (static member IterSnd : _ * _ -> _) f, x)

      static member inline Bimap ([<InlineIfLambda>] f, [<InlineIfLambda>] g, (a, b)) = f a, g b

      static member inline Bimap ([<InlineIfLambda>] f, [<InlineIfLambda>] g, struct(a, b)) =
         struct(f a, g b)

      static member inline Bimap (
         [<InlineIfLambda>] f, [<InlineIfLambda>] g, x : KeyValuePair<_, _>) =
            KeyValuePair (f x.Key, g x.Value)

      static member inline Bimap ([<InlineIfLambda>] f, [<InlineIfLambda>] g, x) =
         Choice.bimap f g x

      static member inline Bimap ([<InlineIfLambda>] f, [<InlineIfLambda>] g, x) =
         Result.bimap f g x

      static member inline InvokeBimap (
         [<InlineIfLambda>] f : _ -> _) ([<InlineIfLambda>] g : _ -> _) (x : ^a) : ^b =
            ((^a or ^b or Bifunctor) : (static member Bimap : _ * _ * _ -> _) f, g, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] BindSnd =
      static member inline BindSnd ([<InlineIfLambda>] f, x) = Choice.bind2Of2 f x
      static member inline BindSnd ([<InlineIfLambda>] f, x) = Result.bindError f x

      static member inline Invoke ([<InlineIfLambda>] f : _ -> ^a) (x : ^b) : ^a =
         ((^a or ^b or BindSnd) : (static member BindSnd : _ * _ -> _) f, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Validation =
      static member inline ZipV (x, y) =
         match x, y with
         | Choice1Of2 a, Choice1Of2 c        -> Choice1Of2 (a, c)
         | Choice2Of2 b, Choice2Of2 d        -> Choice2Of2 (Monoid.InvokeCombine b d)
         | Choice2Of2 b, _ | _, Choice2Of2 b -> Choice2Of2 b

      static member inline ZipV (x, y) =
         match x, y with
         | Ok a, Ok c              -> Ok (a, c)
         | Error b, Error d        -> Error (Monoid.InvokeCombine b d)
         | Error b, _ | _, Error b -> Error b

      static member inline InvokeZipV (x : ^a) (y : ^b) =
         ((^a or ^b or Validation) : (static member ZipV : _ * _ -> _) x, y)

      static member inline VZipV (x, y) =
         match x, y with
         | Choice1Of2 a, Choice1Of2 c        -> Choice1Of2 struct(a, c)
         | Choice2Of2 b, Choice2Of2 d        -> Choice2Of2 (Monoid.InvokeCombine b d)
         | Choice2Of2 b, _ | _, Choice2Of2 b -> Choice2Of2 b

      static member inline VZipV (x, y) =
         match x, y with
         | Ok a, Ok c              -> Ok struct(a, c)
         | Error b, Error d        -> Error (Monoid.InvokeCombine b d)
         | Error b, _ | _, Error b -> Error b

      static member inline InvokeVZipV (x : ^a) (y : ^b) =
         ((^a or ^b or Validation) : (static member VZipV : _ * _ -> _) x, y)

      static member inline ApplyV (f, x) =
         match f, x with
         | Choice1Of2 f, Choice1Of2 a        -> Choice1Of2 (f a)
         | Choice2Of2 b, Choice2Of2 c        -> Choice2Of2 (Monoid.InvokeCombine b c)
         | Choice2Of2 b, _ | _, Choice2Of2 b -> Choice2Of2 b

      static member inline ApplyV (f, x) =
         match f, x with
         | Ok f, Ok a              -> Ok (f a)
         | Error b, Error c        -> Error (Monoid.InvokeCombine b c)
         | Error b, _ | _, Error b -> Error b

      static member inline InvokeApplyV (f : ^a) (x : ^b) =
         ((^a or ^b or Validation) : (static member ApplyV : _ * _ -> _) f, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] ValueOr =
      static member inline ValueOr (v, x) = Option.defaultValue v x
      static member inline ValueOr (v, x) = VOption.defaultValue v x
      static member inline ValueOr (v, x) = ROption.defaultValue v x
      static member inline ValueOr (v, x) = Choice.defaultValue v x
      static member inline ValueOr (v, x) = Result.defaultValue v x

      static member inline InvokeValueOr (a : ^a) (x : ^b) : ^a =
         ((^b or ValueOr) : (static member ValueOr : _ * _ -> _) a, x)

      static member inline ValueOrElse ([<InlineIfLambda>] f, x) = Option.defaultWith f x
      static member inline ValueOrElse ([<InlineIfLambda>] f, x) = VOption.defaultWith f x
      static member inline ValueOrElse ([<InlineIfLambda>] f, x) = ROption.defaultWith f x
      static member inline ValueOrElse ([<InlineIfLambda>] f, x) = Choice.defaultWith f x
      static member inline ValueOrElse ([<InlineIfLambda>] f, x) = Result.defaultWith f x

      static member inline ValueOrElse (v, x) =
         match x with
         | Some a -> a
         | None   -> Lazy.force v

      static member inline ValueOrElse (v, x) =
         match x with
         | ValueSome a -> a
         | ValueNone   -> Lazy.force v

      static member inline ValueOrElse (v, x) =
         match x with
         | Choice1Of2 a -> a
         | Choice2Of2 _ -> Lazy.force v

      static member inline ValueOrElse (v, x) =
         match x with
         | Ok a    -> a
         | Error _ -> Lazy.force v

      static member inline InvokeValueOrElse a (x : ^a) =
         ((^a or ValueOr) : (static member ValueOrElse : _ * _ -> _) a, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] OrError =
      static member inline OrError (e : 'e when 'e : struct, x) =
         match x with
         | Some x -> Ok x
         | None   -> Error e

      static member inline OrError (e : 'e when 'e : struct, x) =
         match x with
         | ValueSome x -> Ok x
         | ValueNone   -> Error e

      static member inline OrError (e : 'e when 'e : struct, (ROption.__ x)) =
         match x with
         | null -> Error e
         | x    -> Ok x

      static member inline OrError (e : 'e when 'e : struct, x) =
         match x with
         | Choice1Of2 a -> Ok a
         | Choice2Of2 _ -> Error e

      static member inline OrError (e : 'e when 'e : struct, x) =
         match x with
         | Ok a    -> Ok a
         | Error _ -> Error e

      static member inline OrError ((), x) = Result.ofOption x
      static member inline OrError ((), x) = Result.ofVOption x
      static member inline OrError ((), x) = Result.ofROption x
      static member inline OrError ((), x) = x |> Result.ofChoice |> Result.mapError ignore
      static member inline OrError ((), x) = Result.mapError ignore x

      static member inline InvokeOrError e (x : ^a) =
         ((^a or OrError) : (static member OrError : _ * _ -> _) e, x)

      static member inline OrElseError ([<InlineIfLambda>] f, x) =
         match x with
         | Some x -> Ok x
         | None   -> Error (f ())

      static member inline OrElseError ([<InlineIfLambda>] f, x) =
         match x with
         | ValueSome x -> Ok x
         | ValueNone   -> Error (f ())

      static member inline OrElseError ([<InlineIfLambda>] f, (ROption.__ x)) =
         match x with
         | null -> Error (f ())
         | x    -> Ok x

      static member inline OrElseError ([<InlineIfLambda>] f, x) =
         match x with
         | Choice1Of2 a -> Ok a
         | Choice2Of2 _ -> Error (f ())

      static member inline OrElseError ([<InlineIfLambda>] f, x) =
         match x with
         | Ok a    -> Ok a
         | Error _ -> Error (f ())

      static member inline OrElseError (e, x) =
         match x with
         | Some x -> Ok x
         | None   -> Error (Lazy.force e)

      static member inline OrElseError (e, x) =
         match x with
         | ValueSome x -> Ok x
         | ValueNone   -> Error (Lazy.force e)

      static member inline OrElseError (e, (ROption.__ x)) =
         match x with
         | null -> Error (Lazy.force e)
         | x    -> Ok x

      static member inline OrElseError (e, x) =
         match x with
         | Choice1Of2 a -> Ok a
         | Choice2Of2 _ -> Error (Lazy.force e)

      static member inline OrElseError (e, x) =
         match x with
         | Ok a    -> Ok a
         | Error _ -> Error (Lazy.force e)

      static member inline InvokeOrElseError e (x : ^a) =
         ((^a or OrError) : (static member OrElseError : _ * _ -> _) e, x)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Filter =
      inherit Priority0

      static member inline Filter ([<InlineIfLambda>] f, x)  = Option.filter f x
      static member inline Filter ([<InlineIfLambda>] f, x)  = VOption.filter f x
      static member inline Filter ([<InlineIfLambda>] f, x)  = ROption.filter f x
      static member inline Filter ([<InlineIfLambda>] f, xs) = Seq.filter f xs
      static member inline Filter ([<InlineIfLambda>] f, xs) = VSeq'.filter f xs
      static member inline Filter ([<InlineIfLambda>] f, xs) = List.filter f xs
      static member inline Filter ([<InlineIfLambda>] f, xs) = Array.filter f xs
#if !FABLE_COMPILER
      static member inline Filter ([<InlineIfLambda>] f, xs) = Vec.filter f xs
#endif
      static member inline Filter ([<InlineIfLambda>] f, xs) = MVec.filter f xs
      static member inline Filter ([<InlineIfLambda>] f, xs) = Span.filter f xs
      static member inline Filter ([<InlineIfLambda>] f, xs) = MSpan.filter f xs
      static member inline Filter ([<InlineIfLambda>] f, s)  = String.filter f s
#if !FABLE_COMPILER
      static member inline Filter ([<InlineIfLambda>] f, bs) = Bytes.filter f bs
#endif

      static member inline InvokeFilter ([<InlineIfLambda>] f : _ -> bool) (x : ^a) =
         ((^a or Filter) : (static member Filter : _ * _ -> _) f, x)

      static member inline Choose ([<InlineIfLambda>] f, xs, _ : Priority0) = Seq.choose f xs
      static member inline Choose ([<InlineIfLambda>] f, xs, _ : Filter)    = VSeq'.choose f xs
      static member inline Choose ([<InlineIfLambda>] f, xs, _ : Filter)    = List.choose f xs
      static member inline Choose ([<InlineIfLambda>] f, xs, _ : Filter)    = Array.choose f xs

      static member inline Choose (_ : Workaround -> Workaround, x : Workaround<_>, _ : Filter) = x

      static member inline InvokeChoose ([<InlineIfLambda>] f : _ -> _) (x : ^a) =
         ((^a or Filter) : (static member Choose : _ * _ * _ -> _) f, x, Unchecked.defaultof<_>)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Foldable =
      inherit Priority0

      static member inline Fold (([<InlineIfLambda>] f), acc, x) = Option.fold f acc x
      static member inline Fold (([<InlineIfLambda>] f), acc, x) = VOption.fold f acc x
      static member inline Fold (([<InlineIfLambda>] f), acc, x) = ROption.fold f acc x
      static member inline Fold (([<InlineIfLambda>] f), acc, x) = Choice.fold f acc x
      static member inline Fold (([<InlineIfLambda>] f), acc, x) = Result.fold f acc x
      static member inline Fold (f, acc, xs)                     = Seq.fold f acc xs
      static member inline Fold (f, acc, xs)                     = VSeq'.fold f acc xs
      static member inline Fold (f, acc, xs)                     = List.fold f acc xs
      static member inline Fold (f, acc, xs)                     = Array.fold f acc xs
#if !FABLE_COMPILER
      static member inline Fold (f, acc, xs)                     = Vec.fold f acc xs
#endif
      static member inline Fold (f, acc, xs)                     = MVec.fold f acc xs
      static member inline Fold (f, acc, xs)                     = Span.fold f acc xs
      static member inline Fold (f, acc, xs)                     = MSpan.fold f acc xs
      static member inline Fold (f, acc, xs)                     = Set.fold f acc xs

      static member inline Fold (f, acc, xs) =
         Map.fold (fun acc _ x -> f acc x) acc xs

      static member inline Fold (f, acc, s)  = String.fold f acc s
#if !FABLE_COMPILER
      static member inline Fold (f, acc, bs) = Bytes.fold f acc bs
#endif

      static member inline InvokeFold ([<InlineIfLambda>] f : ^a -> _ -> ^a) (acc : ^a) (x : ^b) =
         ((^b or Foldable) : (static member Fold : _ * _ * _ -> _) f, acc, x)

      static member inline FoldBack (f, xs, acc) = Seq.foldBack f xs acc
      static member inline FoldBack (f, xs, acc) = List.foldBack f xs acc
      static member inline FoldBack (f, xs, acc) = Array.foldBack f xs acc
#if !FABLE_COMPILER
      static member inline FoldBack (f, xs, acc) = Vec.foldBack f xs acc
#endif
      static member inline FoldBack (f, xs, acc) = MVec.foldBack f xs acc
      static member inline FoldBack (f, xs, acc) = Span.foldBack f xs acc
      static member inline FoldBack (f, xs, acc) = MSpan.foldBack f xs acc
      static member inline FoldBack (f, xs, acc) = Set.foldBack f xs acc
      static member inline FoldBack (f, xs, acc) = Map.foldBack (fun _ x acc -> f x acc) xs acc
      static member inline FoldBack (f, s, acc)  = String.foldBack f s acc
#if !FABLE_COMPILER
      static member inline FoldBack (f, bs, acc) = Bytes.foldBack f bs acc
#endif

      static member inline InvokeFoldBack (f : _ -> ^a -> ^a) x (acc : ^a) =
         let inline call f (x : ^b) acc (_ : ^w) =
            ((^b or ^w) : (static member FoldBack : _ * _ * _ -> _) f, x, acc)
         call f x acc Unchecked.defaultof<Foldable>

      static member inline Loop (f, acc, xs) = Seq.loop f acc xs
      static member inline Loop (f, acc, xs) = VSeq'.loop f acc xs
      static member inline Loop (f, acc, xs) = List.loop f acc xs
      static member inline Loop (f, acc, xs) = Array.loop f acc xs
#if !FABLE_COMPILER
      static member inline Loop (f, acc, xs) = Vec.loop f acc xs
#endif
      static member inline Loop (f, acc, xs) = MVec.loop f acc xs
      static member inline Loop (f, acc, xs) = Span.loop f acc xs
      static member inline Loop (f, acc, xs) = MSpan.loop f acc xs
      static member inline Loop (f, acc, s)  = String.loop f acc s
#if !FABLE_COMPILER
      static member inline Loop (f, acc, bs) = Bytes.loop f acc bs
#endif

      static member inline InvokeLoop (f : ^a -> _ -> _) (acc : ^a) (x : ^b) =
         ((^b or Foldable) : (static member Loop : _ * _ * _ -> _) f, acc, x)

      static member inline LoopBack (f, xs, acc) = Seq.loopBack f xs acc
      static member inline LoopBack (f, xs, acc) = List.loopBack f xs acc
      static member inline LoopBack (f, xs, acc) = Array.loopBack f xs acc
#if !FABLE_COMPILER
      static member inline LoopBack (f, xs, acc) = Vec.loopBack f xs acc
#endif
      static member inline LoopBack (f, xs, acc) = MVec.loopBack f xs acc
      static member inline LoopBack (f, xs, acc) = Span.loopBack f xs acc
      static member inline LoopBack (f, xs, acc) = MSpan.loopBack f xs acc
      static member inline LoopBack (f, s, acc)  = String.loopBack f s acc
#if !FABLE_COMPILER
      static member inline LoopBack (f, bs, acc) = Bytes.loopBack f bs acc
#endif

      static member inline InvokeLoopBack (f : _ -> ^a -> _) x (acc : ^a) =
         let inline call f (x : ^b) acc (_ : ^w) =
            ((^b or ^w) : (static member LoopBack : _ * _ * _ -> _) f, x, acc)
         call f x acc Unchecked.defaultof<Foldable>

      static member inline FoldWhile (f, acc, x, _ : Priority0) =
         let g acc x =
            let acc = f (Option.get acc) x
            acc, Option.isSome acc
         Foldable.InvokeLoop g (Some acc) x

      static member inline FoldWhile (f, acc, x, _ : Priority0) =
         let g acc x =
            let acc = f (VOption.get acc) x
            acc, VOption.isSome acc
         Foldable.InvokeLoop g (ValueSome acc) x

      static member inline FoldWhile (f, acc, x, _ : Priority0) =
         let g acc x =
            let acc = f (ROption.get acc) x
            acc, ROption.isSome acc
         Foldable.InvokeLoop g (ROption.__ acc) x

      static member inline FoldWhile (f, acc, x, _ : Priority0) =
         let g acc x =
            let acc = f (Choice.get acc) x
            acc, Choice.isChoice1Of2 acc
         Foldable.InvokeLoop g (Choice1Of2 acc) x

      static member inline FoldWhile (f, acc, x, _ : Priority0) =
         let g acc x =
            let acc = f (Result.get acc) x
            acc, Result.isOk acc
         Foldable.InvokeLoop g (Ok acc) x

      static member inline InvokeFoldWhile (f : ^a -> _ -> _ ) (acc : ^a) x =
         let inline call f acc (x : ^b) (w : ^w) =
            ((^b or ^w) : (static member FoldWhile : _ * _ * _ * _ -> _) f, acc, x, w)
         call f acc x Unchecked.defaultof<Foldable>

      static member inline FoldBackWhile (f, x, acc, _ : Priority0) =
         let g x acc =
            let acc = f x (Option.get acc)
            acc, Option.isSome acc
         Foldable.InvokeLoopBack g x (Some acc)

      static member inline FoldBackWhile (f, x, acc, _ : Priority0) =
         let g x acc =
            let acc = f x (VOption.get acc)
            acc, VOption.isSome acc
         Foldable.InvokeLoopBack g x (ValueSome acc)

      static member inline FoldBackWhile (f, x, acc, _ : Priority0) =
         let g x acc =
            let acc = f x (ROption.get acc)
            acc, ROption.isSome acc
         Foldable.InvokeLoopBack g x (ROption.__ acc)

      static member inline FoldBackWhile (f, x, acc, _ : Priority0) =
         let g x acc =
            let acc = f x (Choice.get acc)
            acc, Choice.isChoice1Of2 acc
         Foldable.InvokeLoopBack g x (Choice1Of2 acc)

      static member inline FoldBackWhile (f, x, acc, _ : Priority0) =
         let g x acc =
            let acc = f x (Result.get acc)
            acc, Result.isOk acc
         Foldable.InvokeLoopBack g x (Ok acc)

      static member inline InvokeFoldBackWhile (f : _ -> ^a -> _) x (acc : ^a) =
         let inline call f (x : ^b) acc (w : ^w) =
            ((^b or ^w) : (static member FoldBackWhile : _ * _ * _ * _ -> _) f, x, acc, w)
         call f x acc Unchecked.defaultof<Foldable>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Length =
      inherit Priority0

      static member inline Length (xs, _ : Priority1) = Seq.length xs
      static member inline Length (xs, _ : Length)    = VSeq'.length xs
      static member inline Length (xs, _ : Length)    = List.length xs
      static member inline Length (xs, _ : Length)    = Array.length xs
      static member inline Length (xs, _ : Length)    = Span.length xs
      static member inline Length (xs, _ : Length)    = MSpan.length xs
      static member inline Length (s, _ : Length)     = String.length s
#if !FABLE_COMPILER
      static member inline Length (bs , _ : Length)   = Bytes.length bs
#endif

      static member inline Length (x : ^a, _ : Priority0) = (^a : (member Count : int) x)

      static member inline Length (x : Workaround, _ : Length) = 0

      static member inline Invoke x =
         let inline call (x : ^a) (w : ^w) =
            ((^a or ^w) : (static member Length : _ * _ -> _) x, w)
         call x Unchecked.defaultof<Length>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Item =
      inherit Priority0

      static member inline Item (i, xs, _ : Priority1) = Seq.item i xs
      static member inline Item (i, xs, _ : Item)      = Array.item i xs
      static member inline Item (i, s, _ : Item)       = String.item i s
#if !FABLE_COMPILER
      static member inline Item (i, x , _ : Item)      = Bytes.item i x
#endif

#nowarn 77
      static member inline Item (a, x : ^a, _ : Priority0) = (^a : (member get_Item : _ -> _) x, a)
#warnon 77

      static member inline Item (x : Workaround, _ : Workaround, _ : Item) = x

      static member inline InvokeItem a x =
         let inline call (x : ^a) (w : ^w) =
            ((^a or ^w) : (static member Item : _ * _ * _ -> _) a, x, w)
         call x Unchecked.defaultof<Item>

      static member inline TryItem (i, xs, _ : Priority1) = Seq.tryItem i xs
      static member inline TryItem (i, xs, _ : Item)      = List.tryItem i xs
      static member inline TryItem (i, xs, _ : Item)      = Array.tryItem i xs
#if !FABLE_COMPILER
      static member inline TryItem (i, xs, _ : Item)      = Vec.tryItem i xs
#endif
      static member inline TryItem (i, xs, _ : Item)      = MVec.tryItem i xs
      static member inline TryItem (i, xs, _ : Item)      = Span.tryItem i xs
      static member inline TryItem (i, xs, _ : Item)      = MSpan.tryItem i xs
      static member inline TryItem (k, xs, _ : Item)      = Map.tryFind k xs
      static member inline TryItem (k, xs, _ : Item)      = HashMap.tryFind k xs
      static member inline TryItem (i, s, _ : Item)       = String.tryItem i s
#if !FABLE_COMPILER
      static member inline TryItem (i, bs, _ : Item)      = Bytes.tryItem i bs
#endif

      static member inline TryItem (a, xs, _ : Priority0) =
         try Some (Item.InvokeItem a xs) with _ -> None

      static member inline TryItem (x : Workaround, _ : Workaround, _ : Item) = x

      static member inline InvokeTryItem a x =
         let inline call (x : ^a ) (w : ^w) =
            ((^a or ^w) : (static member TryItem : _ * _ * _ -> _) a, x, w)
         call x Unchecked.defaultof<Item>

      static member inline TryVItem (i, xs, _ : Priority1) = Seq.tryVItem i xs
      static member inline TryVItem (i, xs, _ : Item)      = List.tryVItem i xs
      static member inline TryVItem (i, xs, _ : Item)      = Array.tryVItem i xs
#if !FABLE_COMPILER
      static member inline TryVItem (i, xs, _ : Item)      = Vec.tryVItem i xs
#endif
      static member inline TryVItem (i, xs, _ : Item)      = MVec.tryVItem i xs
      static member inline TryVItem (i, xs, _ : Item)      = Span.tryVItem i xs
      static member inline TryVItem (i, xs, _ : Item)      = MSpan.tryVItem i xs
      static member inline TryVItem (k, xs, _ : Item)      = Map.tryVFind k xs
      static member inline TryVItem (k, xs, _ : Item)      = HashMap.tryVFind k xs
      static member inline TryVItem (i, s, _ : Item)       = String.tryVItem i s
#if !FABLE_COMPILER
      static member inline TryVItem (i, bs, _ : Item)      = Bytes.tryVItem i bs
#endif

      static member inline TryVItem (a, xs, _ : Priority0) =
         try ValueSome (Item.InvokeItem a xs) with _ -> ValueNone

      static member inline TryVItem (x : Workaround, _ : Workaround, _ : Item) = x

      static member inline InvokeTryVItem a x =
         let inline call (x : ^a) (w : ^w) =
            ((^a or ^w) : (static member TryVItem : _ * _ * _ -> _) a, x, w)
         call x Unchecked.defaultof<Item>

      static member inline TryRItem (i, xs, _ : Priority1) = Seq.tryRItem i xs
      static member inline TryRItem (i, xs, _ : Item)      = List.tryRItem i xs
      static member inline TryRItem (i, xs, _ : Item)      = Array.tryRItem i xs
#if !FABLE_COMPILER
      static member inline TryRItem (i, xs, _ : Item)      = Vec.tryRItem i xs
#endif
      static member inline TryRItem (i, xs, _ : Item)      = MVec.tryRItem i xs
      static member inline TryRItem (i, xs, _ : Item)      = Span.tryRItem i xs
      static member inline TryRItem (i, xs, _ : Item)      = MSpan.tryRItem i xs
      static member inline TryRItem (k, xs, _ : Item)      = Map.tryRFind k xs
      static member inline TryRItem (k, xs, _ : Item)      = HashMap.tryRFind k xs

      static member inline TryRItem (a, xs, _ : Priority0) =
         try ROption.__ (Item.InvokeItem a xs) with _ -> ROption.__ null

      static member inline InvokeTryRItem a x =
         let inline call (x : ^a) (w : ^w) =
            ((^a or ^w) : (static member TryRItem : _ * _ * _ -> _) a, x, w)
         call x Unchecked.defaultof<Item>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Head =
      inherit Priority0

      static member inline Head (xs, _ : Priority1) = Seq.head xs
      static member inline Head (xs, _ : Head)      = VSeq'.head xs
      static member inline Head (xs, _ : Head)      = List.head xs
      static member inline Head (xs, _ : Head)      = Array.head xs
#if !FABLE_COMPILER
      static member inline Head (xs, _ : Head)      = Vec.head xs
#endif
      static member inline Head (xs, _ : Head)      = MVec.head xs
      static member inline Head (xs, _ : Head)      = Span.head xs
      static member inline Head (xs, _ : Head)      = MSpan.head xs
      static member inline Head (xs, _ : Head)      = Set.minElement xs
      static member inline Head (xs, _ : Head)      = Map.minKeyValue xs
      static member inline Head (s, _ : Head)       = String.head s
#if !FABLE_COMPILER
      static member inline Head (bs, _ : Head)      = Bytes.head bs
#endif

      static member inline Head (xs, _ : Priority0) = Item.InvokeItem 0 xs

      static member inline InvokeHead (x : ^a) =
         ((^a or Head) : (static member Head : _ * _ -> _) x, Unchecked.defaultof<_>)

      static member inline TryHead (xs, _ : Priority1) = Seq.tryHead xs
      static member inline TryHead (xs, _ : Head)      = VSeq'.tryHead xs
      static member inline TryHead (xs, _ : Head)      = List.tryHead xs
      static member inline TryHead (xs, _ : Head)      = Array.tryHead xs
#if !FABLE_COMPILER
      static member inline TryHead (xs, _ : Head)      = Vec.tryHead xs
#endif
      static member inline TryHead (xs, _ : Head)      = MVec.tryHead xs
      static member inline TryHead (xs, _ : Head)      = Span.tryHead xs
      static member inline TryHead (xs, _ : Head)      = MSpan.tryHead xs
      static member inline TryHead (xs, _ : Head)      = Set.tryHead xs
      static member inline TryHead (xs, _ : Head)      = Map.tryHead xs
      static member inline TryHead (s, _ : Head)       = String.tryHead s
#if !FABLE_COMPILER
      static member inline TryHead (bs, _ : Head)      = Bytes.tryHead bs
#endif

      static member inline TryHead (xs, _ : Priority0) =
         try Some (Item.InvokeItem 0 xs) with _ -> None

      static member inline InvokeTryHead (x : ^a) =
         ((^a or Head) : (static member TryHead : _ * _ -> _) x, Unchecked.defaultof<_>)

      static member inline TryVHead (xs, _ : Priority1) = Seq.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = VSeq'.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = List.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = Array.tryVHead xs
#if !FABLE_COMPILER
      static member inline TryVHead (xs, _ : Head)      = Vec.tryVHead xs
#endif
      static member inline TryVHead (xs, _ : Head)      = MVec.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = Span.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = MSpan.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = Set.tryVHead xs
      static member inline TryVHead (xs, _ : Head)      = Map.tryVHead xs
      static member inline TryVHead (s, _ : Head)       = String.tryVHead s
#if !FABLE_COMPILER
      static member inline TryVHead (bs, _ : Head)      = Bytes.tryVHead bs
#endif

      static member inline TryVHead (xs, _ : Priority0) =
         try ValueSome (Item.InvokeItem 0 xs) with _ -> ValueNone

      static member inline InvokeTryVHead (x : ^a) =
         ((^a or Head) : (static member TryVHead : _ * _ -> _) x, Unchecked.defaultof<_>)

      static member inline TryRHead (xs, _ : Priority1) = Seq.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = VSeq'.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = List.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = Array.tryRHead xs
#if !FABLE_COMPILER
      static member inline TryRHead (xs, _ : Head)      = Vec.tryRHead xs
#endif
      static member inline TryRHead (xs, _ : Head)      = MVec.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = Span.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = MSpan.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = Set.tryRHead xs
      static member inline TryRHead (xs, _ : Head)      = Map.tryRHead xs

      static member inline TryRHead (xs, _ : Priority0) =
         try ROption.__ (Item.InvokeItem 0 xs) with _ -> ROption.__ null

      static member inline InvokeTryRHead (x : ^a) =
         ((^a or Head) : (static member TryRHead : _ * _ -> _) x, Unchecked.defaultof<_>)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Tail =
      inherit Priority0

      static member inline Tail (xs, _ : Priority0) = Seq.tail xs
      static member inline Tail (xs, _ : Tail)      = VSeq'.tail xs
      static member inline Tail (xs, _ : Tail)      = List.tail xs
      static member inline Tail (xs, _ : Tail)      = Span.tail xs
      static member inline Tail (xs, _ : Tail)      = MSpan.tail xs
#if !FABLE_COMPILER
      static member inline Tail (bs, _ : Tail)      = Bytes.tail bs
#endif

      static member inline Tail (x : Workaround, _ : Tail) = x

      static member inline Invoke x =
         let inline call (x : ^a) (w : ^w) = ((^a or ^w) : (static member Tail : _ * _ -> _) x, w)
         call x Unchecked.defaultof<Tail>

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Last =
      inherit Priority0

      static member inline Last (xs, _ : Last) = Array.last xs
#if !FABLE_COMPILER
      static member inline Last (xs, _ : Last) = Vec.last xs
#endif
      static member inline Last (xs, _ : Last) = MVec.last xs
      static member inline Last (xs, _ : Last) = Span.last xs
      static member inline Last (xs, _ : Last) = MSpan.last xs
      static member inline Last (xs, _ : Last) = Set.maxElement xs
      static member inline Last (xs, _ : Last) = Map.maxKeyValue xs
      static member inline Last (s, _ : Last)  = String.last s
#if !FABLE_COMPILER
      static member inline Last (bs, _ : Last) = Bytes.last bs
#endif

      [<System.Obsolete ("Seq.last is O(n)", true)>]
      static member inline Last (_ : #Seq<^a>, _ : Priority0) = Unchecked.defaultof<^a>

      static member inline Last (x : Workaround, _ : Last) = x

      static member inline InvokeLast x =
         let inline call (x : ^a) (w : ^w) =
            ((^a or ^w) : (static member Last : _ * _ -> _) x, w)
         call x Unchecked.defaultof<Last>

      static member inline TryLast (xs, _ : Last) = Array.tryLast xs
#if !FABLE_COMPILER
      static member inline TryLast (xs, _ : Last) = Vec.tryLast xs
#endif
      static member inline TryLast (xs, _ : Last) = MVec.tryLast xs
      static member inline TryLast (xs, _ : Last) = Span.tryLast xs
      static member inline TryLast (xs, _ : Last) = MSpan.tryLast xs
      static member inline TryLast (xs, _ : Last) = Set.tryLast xs
      static member inline TryLast (xs, _ : Last) = Map.tryLast xs
#if !FABLE_COMPILER
      static member inline TryLast (s, _ : Last)  = String.tryLast s
      static member inline TryLast (bs, _ : Last) = Bytes.tryLast bs
#endif

      [<System.Obsolete ("Seq.last is O(n)", true)>]
      static member inline TryLast (_ : #Seq<^a>, _ : Priority0) = Unchecked.defaultof<Option<^a>>

      static member inline TryLast (x : Workaround<_>, _ : Last) = x

      static member inline InvokeTryLast (x : ^a) =
         ((^a or Last) : (static member TryLast : _ * _ -> _) x, Unchecked.defaultof<_>)

      static member inline TryVLast (xs, _ : Last) = Array.tryVLast xs
#if !FABLE_COMPILER
      static member inline TryVLast (xs, _ : Last) = Vec.tryVLast xs
#endif
      static member inline TryVLast (xs, _ : Last) = MVec.tryVLast xs
      static member inline TryVLast (xs, _ : Last) = Span.tryVLast xs
      static member inline TryVLast (xs, _ : Last) = MSpan.tryVLast xs
      static member inline TryVLast (xs, _ : Last) = Set.tryVLast xs
      static member inline TryVLast (xs, _ : Last) = Map.tryVLast xs
#if !FABLE_COMPILER
      static member inline TryVLast (s, _ : Last)  = String.tryVLast s
      static member inline TryVLast (bs, _ : Last) = Bytes.tryVLast bs
#endif

      [<System.Obsolete ("Seq.last is O(n)", true)>]
      static member inline TryVLast (_ : #Seq<^a>, _ : Priority0) =
         Unchecked.defaultof<VOption<^a>>

      static member inline TryVLast (x : Workaround<_>, _ : Last) = x

      static member inline InvokeTryVLast (x : ^a) =
         ((^a or Last) : (static member TryVLast : _ * _ -> _) x, Unchecked.defaultof<_>)

      static member inline TryRLast (xs, _ : Last) = Array.tryRLast xs
#if !FABLE_COMPILER
      static member inline TryRLast (xs, _ : Last) = Vec.tryRLast xs
#endif
      static member inline TryRLast (xs, _ : Last) = MVec.tryRLast xs
      static member inline TryRLast (xs, _ : Last) = Span.tryRLast xs
      static member inline TryRLast (xs, _ : Last) = MSpan.tryRLast xs
      static member inline TryRLast (xs, _ : Last) = Set.tryRLast xs
      static member inline TryRLast (xs, _ : Last) = Map.tryRLast xs

      [<System.Obsolete ("Seq.last is O(n)", true)>]
      static member inline TryRLast (_ : #Seq<^a>, _ : Priority0) =
         Unchecked.defaultof<ROption<^a>>

      static member inline TryRLast (x : Workaround<_>, _ : Last) = x

      static member inline InvokeTryRLast (x : ^a) =
         ((^a or Last) : (static member TryRLast : _ * _ -> _) x, Unchecked.defaultof<_>)

#if FABLE_COMPILER
   [<Fable.Core.Erase>]
#endif
   type [<AbstractClass; Sealed>] Traversable =
      inherit Priority0

      static member inline Traverse ([<InlineIfLambda>] f, x, _ : Priority0) =
         match x with
         | Some x -> x |> f |> Functor.InvokeMap Some
         | None   -> Applicative.InvokeWrap None

      static member inline Traverse ([<InlineIfLambda>] f, x, _ : Priority0) =
         match x with
         | ValueSome x -> x |> f |> Functor.InvokeMap ValueSome
         | ValueNone   -> Applicative.InvokeWrap ValueNone

      static member inline Traverse ([<InlineIfLambda>] f, x, _ : Priority0) =
         match x with
         | Ok a    -> a |> f |> Functor.InvokeMap Ok
         | Error e -> Applicative.InvokeWrap (Error e)

      static member inline Traverse ([<InlineIfLambda>] f, x, _ : Priority0) =
         match x with
         | Choice1Of2 a -> a |> f |> Functor.InvokeMap Choice1Of2
         | Choice2Of2 b -> Applicative.InvokeWrap (Choice2Of2 b)

      static member inline TraverseOnceArray ([<InlineIfLambda>] f : _ -> ^a) xs =
         let mutable ys =
            ((^a or Applicative) : (static member Wrap : _ * _ -> _)
               (System.GC.AllocateUninitializedArray (Array.length xs), Unchecked.defaultof<^a>))
         xs |> Array.iteri (fun i x ->
            ys <- ys |> Monad.InvokeBind (fun (ys : _[]) ->
               x |> f |> Functor.InvokeMap (fun x ->
                  ys[i] <- x
                  ys)))
         ys

      static member inline TraverseOnceMVec ([<InlineIfLambda>] f : _ -> ^a) xs =
         let mutable ys =
            ((^a or Applicative) : (static member Wrap : _ * _ -> _)
               (MVec (), Unchecked.defaultof<^a>))
         xs |> Functor.InvokeIter (fun x ->
            ys <- ys |> Monad.InvokeBind (fun ys ->
               x |> f |> Functor.InvokeMap (fun x -> MVec.add x ys)))
         ys

      static member inline Traverse (f : ^a -> Option<_>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> VOption<_>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> ROption<_>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Result<_, _>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Choice<_, _>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Option<_>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> VOption<_>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> ROption<_>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Result<_, _>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Choice<_, _>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Option<_>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> VOption<_>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> ROption<_>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Result<_, _>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Choice<_, _>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Option<_>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseOnceArray f xs

      static member inline Traverse (f : ^a -> VOption<_>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseOnceArray f xs

      static member inline Traverse (f : ^a -> ROption<_>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseOnceArray f xs

      static member inline Traverse (f : ^a -> Result<_, _>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseOnceArray f xs

      static member inline Traverse (f : ^a -> Choice<_, _>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseOnceArray f xs

#if !FABLE_COMPILER
      static member inline Traverse (f : ^a -> Option<_>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> VOption<_>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> ROption<_>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Result<_, _>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Choice<_, _>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs
#endif

      static member inline Traverse (f : ^a -> Option<_>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> VOption<_>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> ROption<_>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Result<_, _>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f : ^a -> Choice<_, _>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseOnceMVec f xs

      static member inline Traverse (f, xs : List<_>, _ : Priority0) =
         let inline g x acc = acc |> Monad.InvokeBind (fun acc ->
            x |> f |> Functor.InvokeMap (fun x -> x :: acc))
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])

      static member inline Traverse (f, xs : _[], _ : Priority0) =
         let inline g x acc = acc |> Monad.InvokeBind (fun acc ->
            x |> f |> Functor.InvokeMap (fun x -> x :: acc))
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])

      static member inline Traverse (f, xs : Seq<_>, _ : Priority0) =
         let inline g x acc = acc |> Monad.InvokeBind (fun acc ->
            x |> f |> Functor.InvokeMap (fun x -> x :: acc))
         Foldable.InvokeFoldBack g (MVec.ofSeq xs) (Applicative.InvokeWrap [])

      static member inline Traverse (f, xs : #VSeq<_, _>, _ : Priority0) =
         let inline g x acc = acc |> Monad.InvokeBind (fun acc ->
            x |> f |> Functor.InvokeMap (fun x -> x :: acc))
         Foldable.InvokeFoldBack g (MVec.ofVSeq xs) (Applicative.InvokeWrap [])

#if !FABLE_COMPILER
      static member inline Traverse (f, xs : Vec<_>, _ : Priority0) =
         let inline g x acc = acc |> Monad.InvokeBind (fun acc ->
            x |> f |> Functor.InvokeMap (fun x -> x :: acc))
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])
#endif

      static member inline Traverse (f, xs : MVec<_>, _ : Priority0) =
         let inline g x acc = acc |> Monad.InvokeBind (fun acc ->
            x |> f |> Functor.InvokeMap (fun x -> x :: acc))
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])

      static member inline InvokeTraverse ([<InlineIfLambda>] f : _ -> _) (x : ^a) =
         ((^a or Traversable) : (static member Traverse : _ * _ * _ -> _)
            f, x, Unchecked.defaultof<_>)

      static member inline TraverseVOnceArray ([<InlineIfLambda>] f : _ -> ^a) xs =
         let mutable ys =
            ((^a or Applicative) : (static member Wrap : _ * _ -> _)
               (System.GC.AllocateUninitializedArray (Array.length xs), Unchecked.defaultof<^a>))
         for i = xs.Length - 1 downto 0 do
            let x = f xs[i]
            ys <- Validation.InvokeApplyV
               (x |> Functor.InvokeMap (fun x (ys : _[]) ->
                  ys[i] <- x
                  ys))
               ys
         ys

      static member inline TraverseVOnceMVec ([<InlineIfLambda>] f : _ -> ^a) xs =
         let acc =
            ((^a or Applicative) : (static member Wrap : _ * _ -> _)
               (MVec (), Unchecked.defaultof<^a>))
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap MVec.add (f x)) acc
         Functor.InvokeMap MVec.rev (Foldable.InvokeFoldBack g xs acc)

      static member inline TraverseV (f : ^a -> Result<_, _>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f (MVec.ofSeq xs)

      static member inline TraverseV (f : ^a -> Choice<_, _>, xs : Seq<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f (MVec.ofSeq xs)

      static member inline TraverseV (f : ^a -> Result<_, _>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f (MVec.ofVSeq xs)

      static member inline TraverseV (f : ^a -> Choice<_, _>, xs : #VSeq<^a, _>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f (MVec.ofVSeq xs)

      static member inline TraverseV (f : ^a -> Result<_, _>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f xs

      static member inline TraverseV (f : ^a -> Choice<_, _>, xs : List<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f xs

      static member inline TraverseV (f : ^a -> Result<_, _>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseVOnceArray f xs

      static member inline TraverseV (f : ^a -> Choice<_, _>, xs : ^a[], _ : Traversable) =
         Traversable.TraverseVOnceArray f xs

#if !FABLE_COMPILER
      static member inline TraverseV (f : ^a -> Result<_, _>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f xs

      static member inline TraverseV (f : ^a -> Choice<_, _>, xs : Vec<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f xs
#endif

      static member inline TraverseV (f : ^a -> Result<_, _>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f xs

      static member inline TraverseV (f : ^a -> Choice<_, _>, xs : MVec<^a>, _ : Traversable) =
         Traversable.TraverseVOnceMVec f xs

      static member inline TraverseV (f, xs : Seq<_>, _ : Priority0) =
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap List.add (f x)) acc
         Foldable.InvokeFoldBack g (MVec.ofSeq xs) (Applicative.InvokeWrap [])

      static member inline TraverseV (f, xs : #VSeq<_, _>, _ : Priority0) =
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap List.add (f x)) acc
         Foldable.InvokeFoldBack g (MVec.ofVSeq xs) (Applicative.InvokeWrap [])

      static member inline TraverseV (f, xs : List<_>, _ : Priority0) =
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap List.add (f x)) acc
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])

      static member inline TraverseV (f, xs : _[], _ : Priority0) =
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap List.add (f x)) acc
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])

#if !FABLE_COMPILER
      static member inline TraverseV (f, xs : Vec<_>, _ : Priority0) =
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap List.add (f x)) acc
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])
#endif

      static member inline TraverseV (f, xs : MVec<_>, _ : Priority0) =
         let inline g x acc = Validation.InvokeApplyV (Functor.InvokeMap List.add (f x)) acc
         Foldable.InvokeFoldBack g xs (Applicative.InvokeWrap [])

      static member inline InvokeTraverseV ([<InlineIfLambda>] f : _ -> _) (x : ^a) =
         ((^a or Traversable) : (static member TraverseV : _ * _ * _ -> _)
            f, x, Unchecked.defaultof<_>)

module VSeq =
   let inline empty<^a>     = VSeq'.Empty<^a> ()
   let inline singleton x   = VSeq'.Singleton x
   let inline unfold f init = VSeq'.Unfold (f, init)
   let inline ascending n   = VSeq'.Ascending n

   let        ofSeq      = Seq.toVSeq
   let inline toSeq xs   = Seq.ofVSeq xs
   let        ofList     = List.toVSeq
   let inline toList xs  = List.ofVSeq xs
   let        ofArray    = Array.toVSeq
   let inline toArray xs = Array.ofVSeq xs

   let inline take n xs      = VSeq'.take n (VSeq'.ToVSeq.Invoke xs)
   let inline takeWhile f xs = VSeq'.takeWhile f (VSeq'.ToVSeq.Invoke xs)
   let inline skip n xs      = VSeq'.skip n (VSeq'.ToVSeq.Invoke xs)
   let inline skipWhile f xs = VSeq'.skipWhile f (VSeq'.ToVSeq.Invoke xs)

   let inline head xs     = VSeq'.head (VSeq'.ToVSeq.Invoke xs)
   let inline tryHead xs  = VSeq'.tryHead (VSeq'.ToVSeq.Invoke xs)
   let inline tryVHead xs = VSeq'.tryVHead (VSeq'.ToVSeq.Invoke xs)
   let inline tryRHead xs = VSeq'.tryRHead (VSeq'.ToVSeq.Invoke xs)
   let inline tail xs     = VSeq'.tail (VSeq'.ToVSeq.Invoke xs)

   let inline append xs ys = VSeq'.append (VSeq'.ToVSeq.Invoke xs) (VSeq'.ToVSeq.Invoke ys)

   let inline map f xs   = VSeq'.map f (VSeq'.ToVSeq.Invoke xs)
   let inline zip xs ys  = VSeq'.zip (VSeq'.ToVSeq.Invoke xs) (VSeq'.ToVSeq.Invoke ys)
   let inline vzip xs ys = VSeq'.vzip (VSeq'.ToVSeq.Invoke xs) (VSeq'.ToVSeq.Invoke ys)
   let inline indexed xs = VSeq'.indexed (VSeq'.ToVSeq.Invoke xs)

   let inline apply fs xs = VSeq'.apply (VSeq'.ToVSeq.Invoke fs) (VSeq'.ToVSeq.Invoke xs)

   let inline concat xs    = VSeq'.concat (VSeq'.ToVSeq.Invoke xs)
   let inline collect f xs = VSeq'.collect f (VSeq'.ToVSeq.Invoke xs)

   let inline filter p xs = VSeq'.filter p (VSeq'.ToVSeq.Invoke xs)
   let inline choose f xs = VSeq'.choose f (VSeq'.ToVSeq.Invoke xs)

   let inline length xs     = VSeq'.length (VSeq'.ToVSeq.Invoke xs)
   let inline iter f xs     = VSeq'.iter f (VSeq'.ToVSeq.Invoke xs)
   let inline fold f acc xs = VSeq'.fold f acc (VSeq'.ToVSeq.Invoke xs)
   let inline loop f acc xs = VSeq'.loop f acc (VSeq'.ToVSeq.Invoke xs)
   let inline forall p xs   = VSeq'.forall p (VSeq'.ToVSeq.Invoke xs)
   let inline exists p xs   = VSeq'.exists p (VSeq'.ToVSeq.Invoke xs)

module Builders =
   open Typeclasses

   type Applicative () =
      member inline _.Zero ()                              = Applicative.InvokeWrap ()
      member inline _.Return x                             = Applicative.InvokeWrap x
      member inline _.ReturnFrom x                         = x
      member inline _.Yield x                              = Applicative.InvokeWrap x
      member inline _.YieldFrom x                          = x
      member inline _.BindReturn (x, [<InlineIfLambda>] f) = Functor.InvokeMap f x

      member inline _.MergeSources (x, y) = Zipable.InvokeZip x y

      member inline _.Delay ([<InlineIfLambda>] f : unit -> _) = f
      member inline _.Run ([<InlineIfLambda>] f)               = f ()
      member inline _.TryWith ([<InlineIfLambda>] f, h)        = try f () with e -> h e

      member inline _.TryFinally ([<InlineIfLambda>] f, [<InlineIfLambda>] g) =
         try f () finally g ()

      member inline this.Using (d : #System.IDisposable, [<InlineIfLambda>] f) =
         this.TryFinally ((fun _ -> f d), fun _ -> d.Dispose ())

   type Monad () =
      inherit Applicative ()

      member inline _.Bind (x, [<InlineIfLambda>] f) = Monad.InvokeBind f x
      member inline _.Combine (x, y)                 = x |> Monad.InvokeBind (fun _ -> y ())

      member inline _.While (p, [<InlineIfLambda>] f) =
         let rec loop () =
            if p () then Monad.InvokeBind loop (f ()) else Applicative.InvokeWrap ()
         loop ()

      member inline this.For (xs : #Seq<_>, [<InlineIfLambda>] f) =
         this.Using (xs.GetEnumerator (), fun xs -> this.While (xs.MoveNext, f))

   type Validation () =
      inherit Applicative ()

      member inline _.MergeSources (x, y) = Validation.InvokeZipV x y

[<AutoOpen>]
module Operators =
   open Typeclasses

   let inline u8    x = uint8 x
   let inline u16   x = uint16 x
   let inline u32   x = uint32 x
   let inline u64   x = uint64 x
   let inline usize x = unativeint x
   let inline i8    x = int8 x
   let inline i16   x = int16 x
   let inline i32   x = int32 x
   let inline i64   x = int64 x
   let inline isize x = nativeint x
   let inline f32   x = single x
   let inline f64   x = double x

   let VSome = ValueSome
   let VNone = ValueNone

   let inline (|VSome|VNone|) (x : VOption<^a>) =
      match x with
      | ValueSome x -> VSome x
      | ValueNone   -> VNone

   let inline RSome<^a when Reference<^a>> (x : ^a) = ROption<^a>.__ x
   let inline RNone<^a when Reference<^a>>          = ROption<^a>.__ null

   let inline (|RSome|RNone|) (ROption.__ x) =
      match x with
      | null -> RNone
      | x    -> RSome x

   let inline (<=>) l r = compare l r

   let inline (=^) l r   = NonStructuralComparison.(=) l r
   let inline (<>^) l r  = NonStructuralComparison.(<>) l r
   let inline (<^) l r   = NonStructuralComparison.(<) l r
   let inline (<=^) l r  = NonStructuralComparison.(<=) l r
   let inline (>^) l r   = NonStructuralComparison.(>) l r
   let inline (>=^) l r  = NonStructuralComparison.(>=) l r
   let inline (<=>^) l r = NonStructuralComparison.compare l r

   let inline (=&) l r  = obj.ReferenceEquals (l, r)
   let inline (<>&) l r = not (obj.ReferenceEquals (l, r))

#nowarn 1189
   let inline (=%)< ^a when ^a :> System.IEquatable<^a>> (l : ^a) (r : ^a)  = l.Equals r
   let inline (<>%)< ^a when ^a :> System.IEquatable<^a>> (l : ^a) (r : ^a) = not (l.Equals r)
   let inline (<%)< ^a when ^a :> System.IComparable<^a>> (l : ^a) r        = l.CompareTo r < 0
   let inline (<=%)< ^a when ^a :> System.IComparable<^a>> (l : ^a) r       = l.CompareTo r <= 0
   let inline (>%)< ^a when ^a :> System.IComparable<^a>> (l : ^a) r        = l.CompareTo r > 0
   let inline (>=%)< ^a when ^a :> System.IComparable<^a>> (l : ^a) r       = l.CompareTo r >= 0
   let inline (<=>%)< ^a when ^a :> System.IComparable<^a>> (l : ^a) r      = l.CompareTo r
#warnon 1189

   let inline (+?) x y  = Checked.(+) x y
   let inline (-?) x y  = Checked.(-) x y
   let inline ( *?) x y = Checked.(*) x y

   let inline const' x _ = x
   let inline flip f x y = f y x
   let rec    fix f x    = (f (fix f)) x
   let inline negate f   = f >> not

   let inline tap f x =
      f x
      x

   let inline (!) (x : ^a) : ^b = ((^a or ^b) : (static member op_Implicit : ^a -> ^b) x)
   let inline (!!) (x : ^a)     = (^a : (member Value : _) x)

   let inline force x                           = Thunk.Invoke x
   let inline dispose (x : #System.IDisposable) = x.Dispose ()

   let inline tup a b    = Tuple.InvokeTup a b
   let inline tup3 a b c = Tuple.InvokeTup3 a b c
   let inline fst x      = Tuple.InvokeFst x
   let inline snd x      = Tuple.InvokeSnd x
   let inline trd x      = Tuple.InvokeTrd x

   let inline zero<^a when (^a or Monoid) : (static member Zero : ^a -> ^a)> =
      Monoid.InvokeZero<^a> ()

   let inline combine x y = Monoid.InvokeCombine x y
   let inline (++) x y    = Monoid.InvokeCombine x y
   let inline (<|>) x y   = Monoid.InvokeCombine x y

   let inline vseq x = VSeq'.ToVSeq.Invoke x

   let inline map ([<InlineIfLambda>] f) x   = Functor.InvokeMap f x
   let inline iter ([<InlineIfLambda>] f) x  = Functor.InvokeIter f x
   let inline (|>>) x ([<InlineIfLambda>] f) = Functor.InvokeMap f x
   let inline (<<|) ([<InlineIfLambda>] f) x = Functor.InvokeMap f x
   let inline (<!>) ([<InlineIfLambda>] f) x = Functor.InvokeMap f x

   let inline zip x y  = Zipable.InvokeZip x y
   let inline vzip x y = Zipable.InvokeVZip x y
   let inline unzip x  = Zipable.InvokeUnzip x

   let inline apply f x                        = Applicative.InvokeApply f x
   let inline wrap x                           = Applicative.InvokeWrap x
   let inline (<*>) f x                        = Applicative.InvokeApply f x
   let inline lift2 ([<InlineIfLambda>] f) x y = Applicative.InvokeLift2 f x y

   let inline join x                                                = Monad.InvokeJoin x
   let inline bind ([<InlineIfLambda>] f) x                         = Monad.InvokeBind f x
   let inline (>>=) x ([<InlineIfLambda>] f)                        = Monad.InvokeBind f x
   let inline (=<<) ([<InlineIfLambda>] f) x                        = Monad.InvokeBind f x
   let inline (>=>) ([<InlineIfLambda>] f) ([<InlineIfLambda>] g) x = x |> f |> Monad.InvokeBind g
   let inline (<=<) ([<InlineIfLambda>] g) ([<InlineIfLambda>] f) x = x |> f |> Monad.InvokeBind g

   let inline mapSnd ([<InlineIfLambda>] f) x                       = Bifunctor.InvokeMapSnd f x
   let inline iterSnd ([<InlineIfLambda>] f) x                      = Bifunctor.InvokeIterSnd f x
   let inline bimap ([<InlineIfLambda>] f) ([<InlineIfLambda>] g) x = Bifunctor.InvokeBimap f g x
   let inline (|!>) x ([<InlineIfLambda>] f)                        = Bifunctor.InvokeMapSnd f x
   let inline (<!|) ([<InlineIfLambda>] f) x                        = Bifunctor.InvokeMapSnd f x

   let inline bindSnd ([<InlineIfLambda>] f) x = BindSnd.Invoke f x
   let inline (>!=) x ([<InlineIfLambda>] f)   = BindSnd.Invoke f x
   let inline (=!<) ([<InlineIfLambda>] f) x   = BindSnd.Invoke f x

   let inline zipv x y   = Validation.InvokeZipV x y
   let inline vzipv x y  = Validation.InvokeVZipV x y
   let inline applyv f x = Validation.InvokeApplyV f x
   let inline (<*+>) f x = Validation.InvokeApplyV f x

   let inline valueOr a x     = ValueOr.InvokeValueOr a x
   let inline (?|) x a        = ValueOr.InvokeValueOr a x
   let inline valueOrElse a x = ValueOr.InvokeValueOrElse a x
   let inline (?||) x a       = ValueOr.InvokeValueOrElse a x

   let inline orError e x     = OrError.InvokeOrError e x
   let inline (|!) x e        = OrError.InvokeOrError e x
   let inline orElseError e x = OrError.InvokeOrElseError e x
   let inline (||!) x e       = OrError.InvokeOrElseError e x

   let inline filter ([<InlineIfLambda>] p) x = Filter.InvokeFilter p x
   let inline choose ([<InlineIfLambda>] f) x = Filter.InvokeChoose f x

   let inline fold ([<InlineIfLambda>] f) acc x = Foldable.InvokeFold f acc x
   let inline foldBack f x acc                  = Foldable.InvokeFoldBack f x acc
   let inline loop f acc x                      = Foldable.InvokeLoop f acc x
   let inline loopBack f x acc                  = Foldable.InvokeLoopBack f x acc
   let inline foldWhile f acc x                 = Foldable.InvokeFoldWhile f acc x
   let inline foldBackWhile f x acc             = Foldable.InvokeFoldBackWhile f x acc

   let inline length x  = Length.Invoke x
   let inline isEmpty x = Length.Invoke x = 0

   let inline item a x     = Item.InvokeItem a x
   let inline tryItem a x  = Item.InvokeTryItem a x
   let inline tryVItem a x = Item.InvokeTryVItem a x
   let inline tryRItem a x = Item.InvokeTryRItem a x

   let inline head x     = Head.InvokeHead x
   let inline tryHead x  = Head.InvokeTryHead x
   let inline tryVHead x = Head.InvokeTryVHead x
   let inline tryRHead x = Head.InvokeTryRHead x
   let inline tail x     = Tail.Invoke x

   let inline last x     = Last.InvokeLast x
   let inline tryLast x  = Last.InvokeTryLast x
   let inline tryVLast x = Last.InvokeTryVLast x
   let inline tryRLast x = Last.InvokeTryRLast x

   let inline traverse ([<InlineIfLambda>] f) x  = Traversable.InvokeTraverse f x
   let inline sequence x                         = Traversable.InvokeTraverse id x
   let inline traversev ([<InlineIfLambda>] f) x = Traversable.InvokeTraverseV f x
   let inline sequencev x                        = Traversable.InvokeTraverseV id x

   let applicative = Builders.Applicative ()
   let monad       = Builders.Monad ()
   let validation  = Builders.Validation ()
