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

    /// <summary>The cached results of merges with this list (see the Merge method).
    /// This field is null if the list has not been merged yet.</summary>
    private MergeResult MergeResults;

    public ErrorMessageList(ErrorMessage head, ErrorMessageList tail) {
        // throws a NullReferenceException if head is null
        if (head.Type > ErrorMessageType.Message || ((object)tail != null && tail.MergeResults == MergeResult.NeverCache))
            MergeResults = MergeResult.NeverCache;
        Head = head;
        Tail = tail;
    }

    public ErrorMessageList(ErrorMessage message) : this(message, (ErrorMessageList)null) {}

    public ErrorMessageList(ErrorMessage message1, ErrorMessage message2)
           : this(message1, new ErrorMessageList(message2)) {}

    /// <summary>Returns a list with the messages of both lists.</summary>
    /// <remarks>
    /// Parsers mostly merge the same lists over and over again, because the lists with the messages for
    /// a failed alternative are normally created only once, when the parser is constructed. The merged lists are
    /// almost always thrown away, since the next alternative succeeds. The lists cache the results of their merges,
    /// because the merged lists would otherwise account for most of the memory that a typical grammar allocates.
    /// </remarks>
    public static ErrorMessageList Merge(ErrorMessageList list1, ErrorMessageList list2) {
        if ((object)list1 == null) return list2;
        if ((object)list2 == null) return list1;
        return    MergeResult.Find(list1.MergeResults, list1, list2)
               ?? MergeResult.Find(list2.MergeResults, list1, list2)
               ?? MergeContinue(list1, list2);
    }

    private static ErrorMessageList MergeContinue(ErrorMessageList list1, ErrorMessageList list2) {
        var merged = list1;
        for (var list = list2; (object)list != null; list = list.Tail)
            merged = new ErrorMessageList(list.Head, merged);
        MergeResult.Add(list1, list2, merged);
        return merged;
    }

    /// <summary>An immutable linked list with the results of previous merges. Parsers can be used by multiple threads
    /// at the same time. In the worst case a result that was added by another thread gets lost.</summary>
    private sealed class MergeResult {
        private const int MaxCount = 8;

        /// <summary>Marks lists that have been merged before, i.e. that aren't just temporary lists.</summary>
        private static readonly MergeResult Empty = new MergeResult(null, null, null, null, 0);

        /// <summary>Marks lists with messages that reference a user state or another user defined object.
        /// Caching these lists would extend the lifetime of the referenced objects.</summary>
        internal static readonly MergeResult NeverCache = new MergeResult(null, null, null, null, 0);

        private readonly ErrorMessageList List1;
        private readonly ErrorMessageList List2;
        private readonly ErrorMessageList Merged;
        private readonly MergeResult Next;
        private readonly int Count;

        private MergeResult(ErrorMessageList list1, ErrorMessageList list2, ErrorMessageList merged, MergeResult next, int count) {
            List1 = list1;
            List2 = list2;
            Merged = merged;
            Next = next;
            Count = count;
        }

        internal static ErrorMessageList Find(MergeResult results, ErrorMessageList list1, ErrorMessageList list2) {
            for (var r = results; r != null; r = r.Next)
                if ((object)r.List1 == (object)list1 && (object)r.List2 == (object)list2) return r.Merged;
            return null;
        }

        internal static void Add(ErrorMessageList list1, ErrorMessageList list2, ErrorMessageList merged) {
            var results1 = list1.MergeResults;
            var results2 = list2.MergeResults;
            if (results1 == null) list1.MergeResults = Empty;
            if (results2 == null) list2.MergeResults = Empty;
            if (results1 == null || results2 == null || results1 == NeverCache || results2 == NeverCache) return;
            // The messages of e.g. a whitespace parser get merged with those of many other parsers,
            // so the result is stored in the list that hasn't been merged with so many different lists.
            if (results1.Count <= results2.Count) {
                if (results1.Count < MaxCount)
                    list1.MergeResults = new MergeResult(list1, list2, merged, results1, results1.Count + 1);
            } else if (results2.Count < MaxCount) {
                list2.MergeResults = new MergeResult(list1, list2, merged, results2, results2.Count + 1);
            }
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