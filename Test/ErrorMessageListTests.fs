// License: Simplified BSD License. See accompanying documentation.

module FParsec.Test.ErrorMessageListTests

open System
open System.Threading.Tasks
open FParsec
open FParsec.Error
open FParsec.Test.Test

// ErrorMessageList.Equals ignores order and duplicates.
let rec toList (messages: ErrorMessageList) =
    if isNull messages then []
    else messages.Head :: toList messages.Tail

let failing errors : Parser<unit,unit> = fun _ -> Reply(Error, errors)

let testMergeCache() =
    let cache = ErrorMessageList.MergeCache()
    let e i = Expected(string i) :> ErrorMessage
    let a, b = ErrorMessageList(e 1, e 2), ErrorMessageList(e 3, e 4)
    let c = ErrorMessageList(e 4, e 3) // equal to b, in a different order
    cache.Merge(NoErrorMessages, NoErrorMessages) |> ReferenceEqual NoErrorMessages
    cache.Merge(a, NoErrorMessages) |> ReferenceEqual a
    cache.Merge(NoErrorMessages, a) |> ReferenceEqual a
    for _ in 1 .. 2 do
        cache.Merge(a, b) |> toList |> Equal [e 4; e 3; e 1; e 2]
        cache.Merge(a, c) |> toList |> Equal [e 3; e 4; e 1; e 2]
        cache.Merge(b, a) |> toList |> Equal [e 2; e 1; e 3; e 4]
        cache.Merge(a, a) |> toList |> Equal [e 2; e 1; e 1; e 2]

    // A cached result can be an operand in the next merge.
    let p, q = failing a, failing b
    use stream = new CharStream<unit>("", 0, 0)
    for parser in [p <|> q <|> p; choice [p; q; p]] do
        let first = (parser stream).Error
        GC.Collect()
        (parser stream).Error |> ReferenceEqual first

    let cache = ErrorMessageList.MergeCache()
    for i in 1 .. ErrorMessageList.MergeCache.MaxCount + 1 do
        let b = expected (string i)
        let first = cache.Merge(a, b)
        let second = cache.Merge(a, b)
        toList second |> Equal [e i; e 1; e 2]
        Object.ReferenceEquals(first, second) |> Equal (i <= ErrorMessageList.MergeCache.MaxCount)

let testCacheEligibility() =
    let position = Position("", 0L, 1L, 1L)
    let state = obj()
    let a = expected "a"
    let rec messages n =
        if n = 0 then NoErrorMessages
        else ErrorMessageList(a.Head, messages (n - 1))
    let check cacheable b =
        let cache = ErrorMessageList.MergeCache()
        let first = cache.Merge(a, b)
        let second = cache.Merge(a, b)
        toList second |> Equal (toList (mergeErrors a b))
        Object.ReferenceEquals(first, second) |> Equal cacheable
    check true (messages 31)
    check false (messages 32)
    check true (expected (String('x', 1023)))
    check false (expected (String('x', 1024)))
    check true (messageError "message")
    for m in [ NestedError(position, state, a) :> ErrorMessage
               CompoundError("label", position, state, a) :> ErrorMessage
               OtherErrorMessage(state) :> ErrorMessage ] do
        check false (ErrorMessageList(a.Head, m))

let testParallelMerges() =
    let cache = ErrorMessageList.MergeCache()
    let lists = Array.init 20 (fun i -> expected (string i))
    Parallel.For(0, 20000, fun k ->
        let a, b = lists[k%lists.Length], lists[(k/lists.Length)%lists.Length]
        cache.Merge(a, b) |> toList |> Equal [b.Head; a.Head]
    ) |> ignore

let run() =
    testMergeCache()
    testCacheEligibility()
    testParallelMerges()
