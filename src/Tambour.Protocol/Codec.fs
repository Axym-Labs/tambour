namespace Tambour.Protocol

open System
open System.Buffers.Binary
open System.Text.Json
open System.Text.Json.Serialization

/// A message that is not one: an unknown tag, a body that does not parse, a truncated frame.
exception ProtocolException of string

/// A message's bytes: one tag byte, then its body. A body is JSON, except for a scene, a patch or
/// an export, where it is the figure's index (four bytes), its width and height (eight bytes
/// each), all little-endian, and then the bytes unchanged.
module Codec =

    let private json =
        JsonSerializerOptions(NumberHandling = JsonNumberHandling.AllowNamedFloatingPointLiterals)

    let private tagged (tag: byte) (value: 'a) =
        let body = JsonSerializer.SerializeToUtf8Bytes(value, json)
        let bytes = Array.zeroCreate (1 + body.Length)
        bytes.[0] <- tag
        Buffer.BlockCopy(body, 0, bytes, 1, body.Length)
        bytes

    [<Literal>]
    let private FrameHeader = 21

    let private binary (tag: byte) (frame: Frame) =
        let bytes = Array.zeroCreate (FrameHeader + frame.Bytes.Length)
        bytes.[0] <- tag
        BinaryPrimitives.WriteInt32LittleEndian(Span(bytes, 1, 4), frame.Figure)
        BinaryPrimitives.WriteDoubleLittleEndian(Span(bytes, 5, 8), frame.Width)
        BinaryPrimitives.WriteDoubleLittleEndian(Span(bytes, 13, 8), frame.Height)
        Buffer.BlockCopy(frame.Bytes, 0, bytes, FrameHeader, frame.Bytes.Length)
        bytes

    let private body<'a> (bytes: byte[]) : 'a =
        let value =
            try
                JsonSerializer.Deserialize<'a>(ReadOnlySpan(bytes, 1, bytes.Length - 1), json)
            with :? JsonException as e ->
                raise (ProtocolException $"message {bytes.[0]}: {e.Message}")

        if isNull (box value) then
            raise (ProtocolException $"message {bytes.[0]} has an empty body")

        value

    let private frame (bytes: byte[]) : Frame =
        if bytes.Length < FrameHeader then
            raise (ProtocolException $"message {bytes.[0]} is {bytes.Length} bytes, too short for a frame")

        { Figure = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(bytes, 1, 4))
          Width = BinaryPrimitives.ReadDoubleLittleEndian(ReadOnlySpan(bytes, 5, 8))
          Height = BinaryPrimitives.ReadDoubleLittleEndian(ReadOnlySpan(bytes, 13, 8))
          Bytes = bytes.[FrameHeader..] }

    let private nonEmpty (bytes: byte[]) =
        if isNull bytes || bytes.Length = 0 then
            raise (ProtocolException "an empty message")

    // Requests from 1, replies from 64, so that a message read in the wrong direction is caught.

    let encodeRequest (request: Request) : byte[] =
        match request with
        | Request.Init m -> tagged 1uy m
        | Request.Evaluate m -> tagged 2uy m
        | Request.Select figure -> tagged 3uy figure
        | Request.Live m -> tagged 4uy m
        | Request.Export m -> tagged 5uy m
        | Request.Table t ->
            // Binary: the name's length (four bytes) and UTF-8, then the bytes.
            let name = Text.Encoding.UTF8.GetBytes t.Name
            let bytes = Array.zeroCreate (5 + name.Length + t.Bytes.Length)
            bytes.[0] <- 6uy
            BinaryPrimitives.WriteInt32LittleEndian(Span(bytes, 1, 4), name.Length)
            Buffer.BlockCopy(name, 0, bytes, 5, name.Length)
            Buffer.BlockCopy(t.Bytes, 0, bytes, 5 + name.Length, t.Bytes.Length)
            bytes
        | Request.Pick m -> tagged 7uy m
        | Request.Place m -> tagged 8uy m

    let decodeRequest (bytes: byte[]) : Request =
        nonEmpty bytes

        match bytes.[0] with
        | 1uy -> Request.Init(body bytes)
        | 2uy -> Request.Evaluate(body bytes)
        | 3uy -> Request.Select(body bytes)
        | 4uy -> Request.Live(body bytes)
        | 5uy -> Request.Export(body bytes)
        | 6uy ->
            if bytes.Length < 5 then raise (ProtocolException "a table message too short for its name")
            let n = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(bytes, 1, 4))
            if n < 0 || 5 + n > bytes.Length then raise (ProtocolException $"a table's name of {n} bytes")
            Request.Table { Name = Text.Encoding.UTF8.GetString(bytes, 5, n); Bytes = bytes.[5 + n ..] }
        | 7uy -> Request.Pick(body bytes)
        | 8uy -> Request.Place(body bytes)
        | tag -> raise (ProtocolException $"no request has the tag {tag}")

    let encodeReply (reply: Reply) : byte[] =
        match reply with
        | Reply.Ready m -> tagged 64uy m
        | Reply.Evaluated m -> tagged 65uy m
        | Reply.Scene f -> binary 66uy f
        | Reply.Patch f -> binary 67uy f
        | Reply.Controls m -> tagged 68uy m
        | Reply.Readout m -> tagged 69uy m
        | Reply.Output m -> tagged 70uy m
        | Reply.Exported f -> binary 71uy f
        | Reply.Failed message -> tagged 72uy message
        | Reply.Picked m -> tagged 73uy m
        | Reply.Placed m -> tagged 74uy m
        | Reply.Snapshot f -> binary 75uy f
        | Reply.Displayed d ->
            // Binary: the name's and the MIME type's lengths (four bytes each) and UTF-8, then the bytes.
            let name = Text.Encoding.UTF8.GetBytes d.Name
            let mime = Text.Encoding.UTF8.GetBytes d.Mime
            let bytes = Array.zeroCreate (9 + name.Length + mime.Length + d.Bytes.Length)
            bytes.[0] <- 76uy
            BinaryPrimitives.WriteInt32LittleEndian(Span(bytes, 1, 4), name.Length)
            BinaryPrimitives.WriteInt32LittleEndian(Span(bytes, 5, 4), mime.Length)
            Buffer.BlockCopy(name, 0, bytes, 9, name.Length)
            Buffer.BlockCopy(mime, 0, bytes, 9 + name.Length, mime.Length)
            Buffer.BlockCopy(d.Bytes, 0, bytes, 9 + name.Length + mime.Length, d.Bytes.Length)
            bytes

    let decodeReply (bytes: byte[]) : Reply =
        nonEmpty bytes

        match bytes.[0] with
        | 64uy -> Reply.Ready(body bytes)
        | 65uy -> Reply.Evaluated(body bytes)
        | 66uy -> Reply.Scene(frame bytes)
        | 67uy -> Reply.Patch(frame bytes)
        | 68uy -> Reply.Controls(body bytes)
        | 69uy -> Reply.Readout(body bytes)
        | 70uy -> Reply.Output(body bytes)
        | 71uy -> Reply.Exported(frame bytes)
        | 72uy -> Reply.Failed(body bytes)
        | 73uy -> Reply.Picked(body bytes)
        | 74uy -> Reply.Placed(body bytes)
        | 75uy -> Reply.Snapshot(frame bytes)
        | 76uy ->
            if bytes.Length < 9 then raise (ProtocolException "a display message too short for its name")
            let n = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(bytes, 1, 4))
            let m = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(bytes, 5, 4))
            if n < 0 || m < 0 || 9L + int64 n + int64 m > int64 bytes.Length then
                raise (ProtocolException $"a display's name of {n} bytes and MIME type of {m}")
            Reply.Displayed
                { Name = Text.Encoding.UTF8.GetString(bytes, 9, n)
                  Mime = Text.Encoding.UTF8.GetString(bytes, 9 + n, m)
                  Bytes = bytes.[9 + n + m ..] }
        | tag -> raise (ProtocolException $"no reply has the tag {tag}")

    // The language service's requests from 16, its replies from 96.

    let encodeAnalysisRequest (request: AnalysisRequest) : byte[] =
        match request with
        | AnalysisRequest.Start m -> tagged 16uy m
        | AnalysisRequest.Check m -> tagged 17uy m
        | AnalysisRequest.Complete m -> tagged 18uy m
        | AnalysisRequest.Hover m -> tagged 19uy m
        | AnalysisRequest.Signature m -> tagged 20uy m
        | AnalysisRequest.Uses m -> tagged 21uy m
        | AnalysisRequest.Actions m -> tagged 22uy m
        | AnalysisRequest.Act m -> tagged 23uy m
        | AnalysisRequest.Plotted m -> tagged 24uy m
        | AnalysisRequest.Describe m -> tagged 25uy m
        | AnalysisRequest.Definition m -> tagged 26uy m

    let decodeAnalysisRequest (bytes: byte[]) : AnalysisRequest =
        nonEmpty bytes

        match bytes.[0] with
        | 16uy -> AnalysisRequest.Start(body bytes)
        | 17uy -> AnalysisRequest.Check(body bytes)
        | 18uy -> AnalysisRequest.Complete(body bytes)
        | 19uy -> AnalysisRequest.Hover(body bytes)
        | 20uy -> AnalysisRequest.Signature(body bytes)
        | 21uy -> AnalysisRequest.Uses(body bytes)
        | 22uy -> AnalysisRequest.Actions(body bytes)
        | 23uy -> AnalysisRequest.Act(body bytes)
        | 24uy -> AnalysisRequest.Plotted(body bytes)
        | 25uy -> AnalysisRequest.Describe(body bytes)
        | 26uy -> AnalysisRequest.Definition(body bytes)
        | tag -> raise (ProtocolException $"no analysis request has the tag {tag}")

    let encodeAnalysisReply (reply: AnalysisReply) : byte[] =
        match reply with
        | AnalysisReply.Started elapsed -> tagged 96uy elapsed
        | AnalysisReply.Checked m -> tagged 97uy m
        | AnalysisReply.Completions m -> tagged 98uy m
        | AnalysisReply.Hovered m -> tagged 99uy m
        | AnalysisReply.Signatures m -> tagged 100uy m
        | AnalysisReply.Used m -> tagged 101uy m
        | AnalysisReply.Actions m -> tagged 103uy m
        | AnalysisReply.Acted m -> tagged 104uy m
        | AnalysisReply.Plotted m -> tagged 105uy m
        | AnalysisReply.Defined m -> tagged 106uy m
        | AnalysisReply.Failed(id, message) -> tagged 102uy {| Id = id; Message = message |}

    let decodeAnalysisReply (bytes: byte[]) : AnalysisReply =
        nonEmpty bytes

        match bytes.[0] with
        | 96uy -> AnalysisReply.Started(body bytes)
        | 97uy -> AnalysisReply.Checked(body bytes)
        | 98uy -> AnalysisReply.Completions(body bytes)
        | 99uy -> AnalysisReply.Hovered(body bytes)
        | 100uy -> AnalysisReply.Signatures(body bytes)
        | 101uy -> AnalysisReply.Used(body bytes)
        | 103uy -> AnalysisReply.Actions(body bytes)
        | 104uy -> AnalysisReply.Acted(body bytes)
        | 105uy -> AnalysisReply.Plotted(body bytes)
        | 106uy -> AnalysisReply.Defined(body bytes)
        | 102uy ->
            let f: {| Id: int; Message: string |} = body bytes
            AnalysisReply.Failed(f.Id, f.Message)
        | tag -> raise (ProtocolException $"no analysis reply has the tag {tag}")

