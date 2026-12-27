// License: Simplified BSD License. See accompanying documentation.

module FParsec.Test.ErrorMessageListTests

open System.Threading.Tasks

open FParsec
open FParsec.Error
open FParsec.Test.Test

let messageList (messages: ErrorMessage list) =
    List.foldBack (fun (message: ErrorMessage) (tail: ErrorMessageList) -> ErrorMessageList(message, tail)) messages NoErrorMessages

let rec toList (messages: ErrorMessageList) =
    if isNull messages then []
    else messages.Head :: toList messages.Tail

/// The equality comparison for ErrorMessageLists ignores the order of the messages.
let equalInOrder (messages: ErrorMessage list) (list: ErrorMessageList) =
    toList list |> Equal messages

let merge list1 list2 = ErrorMessageList.Merge(list1, list2)

let testMerge() =
    let e i = Expected(string i) :> ErrorMessage
    let list12, list34 = messageList [e 1; e 2], messageList [e 3; e 4]

    merge NoErrorMessages NoErrorMessages |> ReferenceEqual NoErrorMessages
    merge list12 NoErrorMessages |> ReferenceEqual list12
    merge NoErrorMessages list12 |> ReferenceEqual list12

    // The result doesn't depend on whether the lists have been merged before.
    for i in 1 .. 4 do
        merge list12 list34 |> equalInOrder [e 4; e 3; e 1; e 2]
        merge list34 list12 |> equalInOrder [e 2; e 1; e 3; e 4]
        merge list12 list12 |> equalInOrder [e 2; e 1; e 1; e 2]
        merge (merge list12 list34) list12 |> equalInOrder [e 2; e 1; e 4; e 3; e 1; e 2]

    // Lists that are repeatedly merged with each other cache the result.
    merge list12 list34 |> ReferenceEqual (merge list12 list34)

    // Every list only caches a limited number of results.
    let lists = Array.init 40 (fun i -> messageList [e i])
    for n in 1 .. 3 do
        for i in 0 .. lists.Length - 1 do
            for j in 0 .. lists.Length - 1 do
                merge lists[i] lists[j] |> equalInOrder [e j; e i]

let testThatListsWithUserObjectsAreNotCached() =
    let position = Position("", 0L, 1L, 1L)
    let list = expected "1"
    let expected1, expected4 = Expected "1" :> ErrorMessage, Expected "4" :> ErrorMessage
    for message in [ NestedError(position, null, expected "2") :> ErrorMessage
                     CompoundError("2", position, null, expected "3")
                     OtherErrorMessage(obj()) ] do
        let list2 = messageList [message]
        let list3 = messageList [expected4; message]
        for i in 1 .. 4 do
            merge list list2 |> equalInOrder [message; expected1]
            merge list3 list |> equalInOrder [expected1; expected4; message]
        System.Object.ReferenceEquals(merge list list2, merge list list2) |> False
        System.Object.ReferenceEquals(merge list3 list, merge list3 list) |> False
        // lists that were created by merging such a list aren't cached either
        let merged = merge list list2
        merge merged list |> ignore
        System.Object.ReferenceEquals(merge merged list, merge merged list) |> False

let testParallelMerges() =
    let messages = Array.init 20 (fun i -> Expected(string i) :> ErrorMessage)
    let lists = messages |> Array.map (fun message -> messageList [message])
    Parallel.For(0, 20000, fun k ->
        let i, j = k%lists.Length, (k/lists.Length)%lists.Length
        merge lists[i] lists[j] |> equalInOrder [messages[j]; messages[i]]
    ) |> ignore

let run() =
    testMerge()
    testThatListsWithUserObjectsAreNotCached()
    testParallelMerges()
