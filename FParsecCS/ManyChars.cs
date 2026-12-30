// Copyright (c) Stephan Tolksdorf 2008-2010
// License: Simplified BSD License. See accompanying documentation.

using System;
using Microsoft.FSharp.Core;

namespace FParsec {

internal class Many1Chars<TUserState> : FSharpFunc<CharStream<TUserState>, Reply<string>> {
    protected FSharpFunc<CharStream<TUserState>, Reply<char>> CharParser1;
    protected FSharpFunc<CharStream<TUserState>, Reply<char>> CharParser;

    public Many1Chars(FSharpFunc<CharStream<TUserState>, Reply<char>> charParser1,
                      FSharpFunc<CharStream<TUserState>, Reply<char>> charParser)
    {
        CharParser1 = charParser1;
        CharParser = charParser;
    }

    public override Reply<string> Invoke(CharStream<TUserState> stream) {
        var reply = CharParser1.Invoke(stream);
        if (reply.Status == ReplyStatus.Ok)
            return ParseRestOfString(stream, reply.Result, reply.Error);
        else
            return new Reply<string>{Status = reply.Status, Error = reply.Error};
    }

    protected Reply<string> ParseRestOfString(CharStream<TUserState> stream, char firstChar, ErrorMessageList error) {
        Span<char> buffer = stackalloc char[CharCollector.StackBufferLength];
        var chars = new CharCollector(buffer);
        try {
            chars.Add(firstChar);
            for (;;) {
                var tag = stream.StateTag;
                var reply = CharParser.Invoke(stream);
                if (reply.Status == ReplyStatus.Ok) {
                    if (tag == stream.StateTag)
                        throw Internal.ParserCombinatorInInfiniteLoopHelper.CreateException("manyChars", stream);
                    error = reply.Error;
                    chars.Add(reply.Result);
                } else if (reply.Status == ReplyStatus.Error && tag == stream.StateTag) {
                    string str = chars.GetString();
                    error = ErrorMessageList.Merge(error, reply.Error);
                    return new Reply<string>{Status = ReplyStatus.Ok, Result = str, Error = error};
                } else {
                    error = tag == stream.StateTag ? ErrorMessageList.Merge(error, reply.Error) : reply.Error;
                    return new Reply<string>{Status = reply.Status, Error = error};
                }
            }
        } finally {
            chars.ReleaseBuffer();
        }
    }

    public FSharpFunc<CharStream<TUserState>, Reply<string>> AsFSharpFunc { get { return this; } }
}


internal class ManyChars<TUserState> : Many1Chars<TUserState> {
    public ManyChars(FSharpFunc<CharStream<TUserState>, Reply<char>> charParser1,
                     FSharpFunc<CharStream<TUserState>, Reply<char>> charParser)
           : base(charParser1, charParser) { }

    public override Reply<string> Invoke(CharStream<TUserState> stream)  {
        var tag = stream.StateTag;
        var reply = CharParser1.Invoke(stream);
        if (reply.Status == ReplyStatus.Ok)
            return ParseRestOfString(stream, reply.Result, reply.Error);
        else if (reply.Status == ReplyStatus.Error && tag == stream.StateTag)
            return new Reply<string>{Status = ReplyStatus.Ok, Result = "", Error = reply.Error};
        else
            return new Reply<string>{Status = reply.Status, Error = reply.Error};
    }
}

internal class Many1CharsTill<TUserState, TEnd, TResult> : FSharpFunc<CharStream<TUserState>, Reply<TResult>> {
    protected FSharpFunc<CharStream<TUserState>, Reply<char>> CharParser1;
    protected FSharpFunc<CharStream<TUserState>, Reply<char>> CharParser;
    protected FSharpFunc<CharStream<TUserState>, Reply<TEnd>> EndParser;
    protected OptimizedClosures.FSharpFunc<string, TEnd, TResult> Mapping;

    public Many1CharsTill(FSharpFunc<CharStream<TUserState>, Reply<char>> charParser1,
                          FSharpFunc<CharStream<TUserState>, Reply<char>> charParser,
                          FSharpFunc<CharStream<TUserState>, Reply<TEnd>> endParser,
                          FSharpFunc<string, FSharpFunc<TEnd, TResult>> mapping)
    {
        CharParser1 = charParser1;
        CharParser = charParser;
        EndParser = endParser;
        Mapping = (OptimizedClosures.FSharpFunc<string, TEnd, TResult>)(object)OptimizedClosures.FSharpFunc<string, TEnd, TResult>.Adapt(mapping);
    }

    public override Reply<TResult> Invoke(CharStream<TUserState> stream)  {
        var reply = CharParser1.Invoke(stream);
        if (reply.Status == ReplyStatus.Ok)
            return ParseRestOfString(stream, reply.Result, reply.Error);
        else
            return new Reply<TResult>{Status = reply.Status, Error = reply.Error};
    }

    protected Reply<TResult> ParseRestOfString(CharStream<TUserState> stream, char firstChar, ErrorMessageList error) {
        Span<char> buffer = stackalloc char[CharCollector.StackBufferLength];
        var chars = new CharCollector(buffer);
        var tag = stream.StateTag;
        Reply<TEnd> eReply;
        string str;
        try {
            chars.Add(firstChar);
            for (;; tag = stream.StateTag) {
                eReply = EndParser.Invoke(stream);
                if (eReply.Status == ReplyStatus.Error && tag == stream.StateTag) {
                    var reply = CharParser.Invoke(stream);
                    if (reply.Status == ReplyStatus.Ok) {
                        if (tag == stream.StateTag)
                            throw Internal.ParserCombinatorInInfiniteLoopHelper.CreateException("manyCharsTill", stream);
                        error = reply.Error;
                        chars.Add(reply.Result);
                    } else {
                        error = tag == stream.StateTag
                                ? ErrorMessageList.Merge(ErrorMessageList.Merge(error, eReply.Error), reply.Error)
                                : reply.Error;
                        return new Reply<TResult>{Status = reply.Status, Error = error};
                    }
                } else if (eReply.Status == ReplyStatus.Ok) {
                    str = chars.GetString();
                    break;
                } else {
                    error = tag == stream.StateTag
                            ? ErrorMessageList.Merge(error, eReply.Error)
                            : eReply.Error;
                    return new Reply<TResult>{Status = eReply.Status, Error = error};
                }
            }
        } finally {
            chars.ReleaseBuffer();
        }
        var result = Mapping.Invoke(str, eReply.Result);
        error = tag == stream.StateTag
                ? ErrorMessageList.Merge(error, eReply.Error)
                : eReply.Error;
        return new Reply<TResult>{Status = ReplyStatus.Ok, Result = result, Error = error};
    }

    public FSharpFunc<CharStream<TUserState>, Reply<TResult>> AsFSharpFunc { get { return this; } }
}

internal class ManyCharsTill<TUserState, TEnd, TResult> : Many1CharsTill<TUserState, TEnd, TResult> {
    public ManyCharsTill(FSharpFunc<CharStream<TUserState>, Reply<char>> charParser1,
                         FSharpFunc<CharStream<TUserState>, Reply<char>> charParser,
                         FSharpFunc<CharStream<TUserState>, Reply<TEnd>> endParser,
                         FSharpFunc<string, FSharpFunc<TEnd, TResult>> mapping)
           : base(charParser1, charParser, endParser, mapping) { }

    public override Reply<TResult> Invoke(CharStream<TUserState> stream)  {
        var tag = stream.StateTag;
        var eReply = EndParser.Invoke(stream);
        if (eReply.Status == ReplyStatus.Error && tag == stream.StateTag) {
            var reply = CharParser1.Invoke(stream);
            if (reply.Status == ReplyStatus.Ok) {
                return ParseRestOfString(stream, reply.Result, reply.Error);
            } else {
                var error = tag == stream.StateTag
                            ? ErrorMessageList.Merge(eReply.Error, reply.Error)
                            : reply.Error;
                return new Reply<TResult>{Status = reply.Status, Error = error};
            }
        } else if (eReply.Status == ReplyStatus.Ok) {
            var result = Mapping.Invoke("", eReply.Result);
            return new Reply<TResult>{Status = ReplyStatus.Ok, Result = result, Error = eReply.Error};
        } else {
            return new Reply<TResult>{Status = eReply.Status, Error = eReply.Error};
        }
    }
}



}