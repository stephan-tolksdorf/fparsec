// License: Simplified BSD License. See accompanying documentation.

using System;
using System.Buffers;
using System.Runtime.CompilerServices;

namespace FParsec {

/// <summary>Collects the chars of a string whose length isn't known in advance. The chars are stored in the
/// buffer passed to the constructor, which is normally allocated on the stack. If this buffer becomes too small,
/// the chars are moved to a pooled array.</summary>
internal ref struct CharCollector {
    public const int StackBufferLength = 64;

    private Span<char> Buffer;
    private char[] PooledArray;
    private int Count;

    public CharCollector(Span<char> buffer) {
        Buffer = buffer;
        PooledArray = null;
        Count = 0;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public void Add(char c) {
        int n = Count;
        if (n == Buffer.Length) Grow(n + 1);
        Buffer[n] = c;
        Count = n + 1;
    }

    public void Add(string str) {
        int newCount = Count + str.Length;
        if (newCount > Buffer.Length) Grow(newCount);
        str.AsSpan().CopyTo(Buffer.Slice(Count));
        Count = newCount;
    }

    private void Grow(int minLength) {
        char[] array = ArrayPool<char>.Shared.Rent(Math.Max(minLength, Math.Max(2*Buffer.Length, 4*StackBufferLength)));
        Buffer.CopyTo(array);
        ReleaseBuffer();
        Buffer = array;
        PooledArray = array;
    }

    /// <summary>Returns the pooled array, if there is one. The collector must not be used afterwards.</summary>
    public void ReleaseBuffer() {
        if (PooledArray != null) ArrayPool<char>.Shared.Return(PooledArray);
    }

    /// <summary>Returns the collected chars as a string. The collector must not be used afterwards.</summary>
    public string ToStringAndReleaseBuffer() {
        string str = Buffer.Slice(0, Count).ToString();
        ReleaseBuffer();
        return str;
    }
}

}