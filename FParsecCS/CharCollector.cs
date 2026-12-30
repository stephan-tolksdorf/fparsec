// License: Simplified BSD License. See accompanying documentation.

using System;
using System.Buffers;
using System.Diagnostics;
using System.Runtime.CompilerServices;

namespace FParsec {

/// <summary>Collects the chars of a string whose length isn't known in advance. The chars are stored in the
/// buffer passed to the constructor, which is normally allocated on the stack. If this buffer becomes too small,
/// the chars are moved to a pooled array.</summary>
internal ref struct CharCollector {
    public const int StackBufferLength = 64;
    private const int MinArrayLength = 4*StackBufferLength;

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

    /// <summary>Adds the first four strings to a default-initialized collector
    /// and reserves space for the next string.</summary>
    public void AddInitial(string s1, string s2, string s3, string s4, int minExtraCapacity) {
        Debug.Assert(Count == 0 && Buffer.IsEmpty);
        Debug.Assert(minExtraCapacity >= 0);

        long offset3 = (long)s1.Length + s2.Length;
        long offset4 = offset3 + s3.Length;
        long count = offset4 + s4.Length;
        long minLength = count + minExtraCapacity;
        if (minLength == 0) return;

        int arrayLength = checked((int)minLength);
        PooledArray = ArrayPool<char>.Shared.Rent(Math.Max(arrayLength, MinArrayLength));
        Buffer = PooledArray;
        s1.AsSpan().CopyTo(Buffer);
        s2.AsSpan().CopyTo(Buffer.Slice(s1.Length));
        s3.AsSpan().CopyTo(Buffer.Slice((int)offset3));
        s4.AsSpan().CopyTo(Buffer.Slice((int)offset4));
        Count = (int)count;
    }

    public void Add(string str) {
        int newCount = Count + str.Length;
        var chars = str.AsSpan();
        if (!chars.TryCopyTo(Buffer.Slice(Count))) {
            Grow(newCount);
            chars.CopyTo(Buffer.Slice(Count));
        }
        Count = newCount;
    }

    private void Grow(int minLength) {
        uint length = Math.Max((uint)minLength, Math.Max(2u*(uint)Buffer.Length, MinArrayLength));
        // The checked cast also catches a negative minLength from an overflow in Add.
        int arrayLength = checked((int)length);
        char[] array = ArrayPool<char>.Shared.Rent(arrayLength);
        Buffer.CopyTo(array);
        ReleaseBuffer();
        Buffer = array;
        PooledArray = array;
    }

    public string GetString() { return Buffer.Slice(0, Count).ToString(); }

    /// <summary>Returns the pooled array, if there is one. The collector must not be used afterwards.</summary>
    public void ReleaseBuffer() {
        if (PooledArray != null) ArrayPool<char>.Shared.Return(PooledArray);
    }
}

}