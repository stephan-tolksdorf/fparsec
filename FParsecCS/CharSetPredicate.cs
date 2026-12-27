// License: Simplified BSD License. See accompanying documentation.

using System;
using System.Buffers;
using Microsoft.FSharp.Core;

namespace FParsec {

/// <summary>The type of the predicate functions returned by isAnyOf and isNoneOf. If the CharStream methods
/// that skip or read chars while a predicate is satisfied encounter this type of predicate, they search for
/// the end of the char sequence with the vectorized methods of the .NET library.</summary>
internal sealed class CharSetPredicate : FSharpFunc<char, bool> {
    private readonly CharSet Set;
    private readonly bool IsNoneOf;

    public CharSetPredicate(string chars, bool isNoneOf) {
        Set = new CharSet(chars);
        IsNoneOf = isNoneOf;
    #if NET8_0_OR_GREATER
        AcceptsNewlines = Set.Contains('\n') != isNoneOf;
        // The stream methods normalize newlines before they call a predicate.
        chars = chars.Replace("\r", "");
        SearchValues = System.Buffers.SearchValues.Create(Set.Contains('\n') ? chars + "\r" : chars);
    #endif
    }

    public override bool Invoke(char c) { return Set.Contains(c) != IsNoneOf; }

    public FSharpFunc<char, bool> AsFSharpFunc { get { return this; } }

#if NET8_0_OR_GREATER
    private readonly SearchValues<char> SearchValues;

    public readonly bool AcceptsNewlines;

    /// <summary>Returns the number of chars before the first char that isn't accepted. All newline chars are treated like '\n'.</summary>
    public int CountAcceptedChars(ReadOnlySpan<char> chars) {
        int i = IsNoneOf ? chars.IndexOfAny(SearchValues) : chars.IndexOfAnyExcept(SearchValues);
        return i >= 0 ? i : chars.Length;
    }
#endif
}

}