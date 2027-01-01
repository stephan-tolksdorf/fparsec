// Copyright (c) Stephan Tolksdorf 2010
// License: Simplified BSD License. See accompanying documentation.

using System;
using System.Diagnostics;
using System.Collections.Generic;

namespace FParsec {

[DebuggerDisplay("{ErrorMessageList.GetDebuggerDisplay(this),nq}"),
 DebuggerTypeProxy(typeof(ErrorMessageList.DebugView))]
public sealed class ErrorMessageList : IEquatable<ErrorMessageList> {
    public readonly ErrorMessage Head;
    public readonly ErrorMessageList Tail;

    public ErrorMessageList(ErrorMessage head, ErrorMessageList tail) {
        var throwNullReferenceExceptionIfHeadIsNull = head.Type;
        Head = head;
        Tail = tail;
    }

    public ErrorMessageList(ErrorMessage message) {
        var throwNullReferenceExceptionIfMessageIsNull = message.Type;
        Head = message;
    }

    public ErrorMessageList(ErrorMessage message1, ErrorMessage message2) {
        var throwNullReferenceExceptionIfMessage1IsNull = message1.Type;
        Head = message1;
        Tail = new ErrorMessageList(message2);
    }

    public static ErrorMessageList Merge(ErrorMessageList list1, ErrorMessageList list2) {
        if ((object)list1 == null) return list2;
        return MergeContinue(list1, list2);
    }
    private static ErrorMessageList MergeContinue(ErrorMessageList list1, ErrorMessageList list2) {
        while ((object)list2 != null) {
            list1 = new ErrorMessageList(list2.Head, list1);
            list2 = list2.Tail;
        }
        return list1;
    }

    // Both operands' messages occur in the result. Limit their total size and
    // skip NestedError, CompoundError and Other, which can reference user state.
    private static bool CanCache(ErrorMessageList list) {
        int messagesLeft = 32, charsLeft = 1024;
        for (; (object)list != null; list = list.Tail) {
            var m = list.Head;
            if (--messagesLeft < 0 || m.Type > ErrorMessageType.Message) return false;
            if (m.String != null && (charsLeft -= m.String.Length) < 0) return false;
        }
        return true;
    }

    // Parsers often merge the same two lists when trying alternatives. Keep
    // the cache on the parser, since a cache on an input list could keep an
    // unbounded chain of other lists and their caches alive.
    private sealed class MergeResult {
        internal readonly ErrorMessageList Left, Right, Result;
        internal readonly MergeResult Next;
        internal readonly int Count;

        internal MergeResult(ErrorMessageList a, ErrorMessageList b, ErrorMessageList result, MergeResult next) {
            Left = a;
            Right = b;
            Result = result;
            Next = next;
            Count = (next?.Count ?? 0) + 1;
        }
    }

    internal sealed class MergeCache {
        internal const int MaxCount = 16;

        // Publish immutable entries. Concurrent parsers can lose an insertion,
        // but readers always see the operands and result together.
        private volatile MergeResult First;

        internal ErrorMessageList Merge(ErrorMessageList a, ErrorMessageList b) {
            if ((object)a == null) return b;
            if ((object)b == null) return a;
            var first = First;
            for (var e = first; e != null; e = e.Next) {
                if (ReferenceEquals(e.Left, a) && ReferenceEquals(e.Right, b))
                    return e.Result;
            }
            var result = MergeContinue(a, b);
            if ((first == null || first.Count < MaxCount) && CanCache(result))
                First = new MergeResult(a, b, result, first);
            return result;
        }
    }

    // A choice parser normally merges the same pair at each position.
    // Index the entries by position to avoid scanning the whole cache
    // for each failed alternative.
    internal struct MergeSlot {
        private volatile MergeResult Entry;

        internal ErrorMessageList Merge(ErrorMessageList a, ErrorMessageList b) {
            if ((object)a == null) return b;
            if ((object)b == null) return a;
            var e = Entry;
            if (e != null && ReferenceEquals(e.Left, a) && ReferenceEquals(e.Right, b))
                return e.Result;
            var result = MergeContinue(a, b);
            if (e == null && CanCache(result)) Entry = new MergeResult(a, b, result, null);
            return result;
        }
    }

    public static HashSet<ErrorMessage> ToHashSet(ErrorMessageList messages)  {
        var msgs = messages;
        var set = new HashSet<ErrorMessage>();
        for (; (object)msgs != null; msgs = msgs.Tail) {
            var msg = msgs.Head;
            Debug.Assert(msg.Type >= 0);
            if (msg.Type <= ErrorMessageType.Message && string.IsNullOrEmpty(msg.String)) continue;
            set.Add(msg);
        }
        return set;
    }

    public static ErrorMessage[] ToSortedArray(ErrorMessageList messages) {
        var set = ToHashSet(messages);
        var array = new ErrorMessage[set.Count];
        set.CopyTo(array);
        Array.Sort(array, ErrorMessage.Comparer);
        return array;
    }

    public override bool Equals(object obj) { return Equals(obj as ErrorMessageList); }

    public bool Equals(ErrorMessageList other) {
        return    (object)this == (object)other
               || (   (object)other != null
                   && ToHashSet(this).SetEquals(ToHashSet(other)));
    }

    public static bool operator==(ErrorMessageList left, ErrorMessageList right) {
        return    (object)left == (object)right
               || (   (object)left != null
                   && (object)right != null
                   && ToHashSet(left).SetEquals(ToHashSet(right)));
    }
    public static bool operator!=(ErrorMessageList left, ErrorMessageList right) { return !(left == right); }

    public override int GetHashCode() {
        var set = ToHashSet(this);
        var h = 0;
        foreach (var msg in set)
            h ^= msg.GetHashCode();
        return h;
    }

    internal static string GetDebuggerDisplay(ErrorMessageList list) {
        var es = ErrorMessageList.ToSortedArray(list);
        switch (es.Length) {
        case 0:  return "[]";
        case 1:  return "[" + es[0].GetDebuggerDisplay() + "]";
        case 2:  return "[" + es[0].GetDebuggerDisplay() + "; " + es[1].GetDebuggerDisplay() + "]";
        case 3:  return "[" + es[0].GetDebuggerDisplay() + "; " + es[1].GetDebuggerDisplay() + "; " + es[2].GetDebuggerDisplay() + "]";
        default: return "[" + es[0].GetDebuggerDisplay() + "; " + es[1].GetDebuggerDisplay() + "; " + es[2].GetDebuggerDisplay() + "; ...]";
        }
    }

    internal class DebugView {
        //[DebuggerBrowsable(DebuggerBrowsableState.Never)]
        private ErrorMessageList List;

        public DebugView(ErrorMessageList list) { List = list; }

        [DebuggerBrowsable(DebuggerBrowsableState.RootHidden)]
        public ErrorMessage[] Items { get { return ErrorMessageList.ToSortedArray(List); } }
    }
}

}