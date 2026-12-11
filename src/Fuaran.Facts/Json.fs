namespace Fuaran.Facts

// `Fuaran.Core.Hash` is reached through an abbreviation, never written in an expression: compiled from
// source beside other Fuaran.Core packages, a qualified path in an expression can resolve to a union case
// of the same name in that namespace (see Definitions.fs). An abbreviation resolves among modules only.
module CoreHash = Fuaran.Core.Hash

/// A JSON value as read, members in document order, and as written. `JNumber` keeps the token's
/// text; `JMap` is written in ordinal key order (§3.1 rule 4) where `JObject` is written in the order
/// given (a record, rule 3).
type internal JsonValue =
    | JNull
    | JBool of bool
    | JNumber of string
    | JString of string
    | JArray of JsonValue list
    | JObject of (string * JsonValue) list
    | JMap of (string * JsonValue) list

/// The byte-level reader and the canonical writer. Pure F#: the same bytes on every host.
module internal Json =

    /// Strict UTF-8: no overlong form, no surrogate code point, nothing above U+10FFFF, no
    /// truncated sequence. `None` for bytes that are not UTF-8.
    let decodeUtf8 (bytes: byte[]) : string option =
        let n = bytes.Length
        let sb = System.Text.StringBuilder(n)
        let mutable i = 0
        let mutable ok = true

        let cont (k: int) = k < n && (int bytes[k] &&& 0xC0) = 0x80

        while ok && i < n do
            let b0 = int bytes[i]

            if b0 < 0x80 then
                sb.Append(char b0) |> ignore
                i <- i + 1
            elif b0 >= 0xC2 && b0 <= 0xDF && cont (i + 1) then
                sb.Append(char (((b0 &&& 0x1F) <<< 6) ||| (int bytes[i + 1] &&& 0x3F)))
                |> ignore

                i <- i + 2
            elif b0 >= 0xE0 && b0 <= 0xEF && cont (i + 1) && cont (i + 2) then
                let cp =
                    ((b0 &&& 0x0F) <<< 12)
                    ||| ((int bytes[i + 1] &&& 0x3F) <<< 6)
                    ||| (int bytes[i + 2] &&& 0x3F)

                if cp < 0x800 || (cp >= 0xD800 && cp <= 0xDFFF) then
                    ok <- false
                else
                    sb.Append(char cp) |> ignore
                    i <- i + 3
            elif b0 >= 0xF0 && b0 <= 0xF4 && cont (i + 1) && cont (i + 2) && cont (i + 3) then
                let cp =
                    ((b0 &&& 0x07) <<< 18)
                    ||| ((int bytes[i + 1] &&& 0x3F) <<< 12)
                    ||| ((int bytes[i + 2] &&& 0x3F) <<< 6)
                    ||| (int bytes[i + 3] &&& 0x3F)

                if cp < 0x10000 || cp > 0x10FFFF then
                    ok <- false
                else
                    let v = cp - 0x10000

                    sb.Append(char (0xD800 + (v >>> 10))).Append(char (0xDC00 + (v &&& 0x3FF)))
                    |> ignore

                    i <- i + 4
            else
                ok <- false

        if ok then Some(sb.ToString()) else None

    exception private JsonSyntax of string

    let private isWs (c: char) =
        c = ' ' || c = '\t' || c = '\n' || c = '\r'

    let private hexValue (c: char) =
        if c >= '0' && c <= '9' then int c - int '0'
        elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
        elif c >= 'A' && c <= 'F' then int c - int 'A' + 10
        else -1

    /// Maximum nesting depth of JSON containers (`{...}` and `[...]`). Any valid Fact wire document
    /// has depth at most 6; 64 leaves ample headroom for unknown extension members while preventing
    /// stack overflow on hostile input on both .NET and JavaScript hosts.
    [<Literal>]
    let MaxDepth = 64

    let private parseNonNull (text: string) : Result<JsonValue * bool, string> =
        let n = text.Length
        let mutable pos = 0
        let mutable canonicalFormat = true

        let fail (msg: string) =
            raise (JsonSyntax(sprintf "%s at %d" msg pos))

        let skipWs () =
            if pos < n && isWs text[pos] then
                canonicalFormat <- false
                pos <- pos + 1

                while pos < n && isWs text[pos] do
                    pos <- pos + 1

        let expect (c: char) =
            if pos < n && text[pos] = c then
                pos <- pos + 1
            else
                fail (sprintf "expected '%c'" c)

        let literal (word: string) (v: JsonValue) =
            let wl = word.Length

            if pos + wl <= n then
                let mutable i = 0
                let mutable matched = true

                while matched && i < wl do
                    if text[pos + i] <> word[i] then
                        matched <- false
                    else
                        i <- i + 1

                if matched then
                    pos <- pos + wl
                    v
                else
                    fail "unexpected token"
            else
                fail "unexpected token"

        let parseString () : string =
            expect '"'
            let start = pos

            while pos < n && text[pos] <> '"' && text[pos] <> '\\' && int text[pos] >= 0x20 do
                pos <- pos + 1

            if pos < n && text[pos] = '"' then
                let len = pos - start
                pos <- pos + 1
                if len = 0 then "" else text.Substring(start, len)
            else
                let sb = System.Text.StringBuilder((pos - start) + 16)

                if pos > start then
                    sb.Append(text, start, pos - start) |> ignore

                let mutable fin = false

                while not fin do
                    if pos >= n then
                        fail "unterminated string"

                    let c = text[pos]

                    if c = '"' then
                        pos <- pos + 1
                        fin <- true
                    elif c = '\\' then
                        if pos + 1 >= n then
                            fail "unterminated escape"

                        let e = text[pos + 1]
                        pos <- pos + 2

                        match e with
                        | '"' -> sb.Append('"') |> ignore
                        | '\\' -> sb.Append('\\') |> ignore
                        | '/' ->
                            canonicalFormat <- false
                            sb.Append('/') |> ignore
                        | 'b' -> sb.Append('\b') |> ignore
                        | 'f' -> sb.Append('\012') |> ignore
                        | 'n' -> sb.Append('\n') |> ignore
                        | 'r' -> sb.Append('\r') |> ignore
                        | 't' -> sb.Append('\t') |> ignore
                        | 'u' ->
                            if pos + 4 > n then
                                fail "short \\u escape"

                            let mutable v = 0
                            let mutable upperHex = false

                            for k = 0 to 3 do
                                let hc = text[pos + k]

                                if hc >= 'A' && hc <= 'F' then
                                    upperHex <- true

                                let h = hexValue hc

                                if h < 0 then
                                    fail "bad \\u escape"

                                v <- v * 16 + h

                            if upperHex || v >= 0x20 || v = 8 || v = 9 || v = 10 || v = 12 || v = 13 then
                                canonicalFormat <- false

                            sb.Append(char v) |> ignore
                            pos <- pos + 4
                        | _ -> fail "bad escape"
                    elif int c < 0x20 then
                        fail "control character in a string"
                    else
                        sb.Append(c) |> ignore
                        pos <- pos + 1

                sb.ToString()

        let parseNumber () : JsonValue =
            let start = pos

            let digits () =
                let s = pos

                while pos < n && TextRules.isDigit text[pos] do
                    pos <- pos + 1

                pos - s

            if pos < n && text[pos] = '-' then
                pos <- pos + 1

            if pos < n && text[pos] = '0' then
                if pos > start then
                    canonicalFormat <- false

                pos <- pos + 1
            elif digits () = 0 then
                fail "bad number"

            if pos < n && text[pos] = '.' then
                canonicalFormat <- false
                pos <- pos + 1

                if digits () = 0 then
                    fail "bad fraction"

            if pos < n && (text[pos] = 'e' || text[pos] = 'E') then
                canonicalFormat <- false
                pos <- pos + 1

                if pos < n && (text[pos] = '+' || text[pos] = '-') then
                    pos <- pos + 1

                if digits () = 0 then
                    fail "bad exponent"

            JNumber(text.Substring(start, pos - start))

        let rec value (depth: int) : JsonValue =
            skipWs ()

            if pos >= n then
                fail "unexpected end"

            match text[pos] with
            | '{' ->
                let nextDepth = depth + 1

                if nextDepth > MaxDepth then
                    fail (sprintf "maximum nesting depth (%d) exceeded" MaxDepth)

                pos <- pos + 1
                skipWs ()

                if pos < n && text[pos] = '}' then
                    pos <- pos + 1
                    JObject []
                else
                    let members = ResizeArray<string * JsonValue>(8)
                    let mutable seen = Set.empty<string>
                    let mutable useSet = false
                    let mutable fin = false

                    while not fin do
                        skipWs ()
                        let k = parseString ()

                        if useSet then
                            if Set.contains k seen then
                                fail (sprintf "duplicate member '%s'" k)

                            seen <- Set.add k seen
                        else
                            let count = members.Count
                            let mutable idx = 0

                            while idx < count do
                                let existing, _ = members[idx]

                                if existing = k then
                                    fail (sprintf "duplicate member '%s'" k)

                                idx <- idx + 1

                            if count = 16 then
                                useSet <- true

                                for j = 0 to count - 1 do
                                    let existing, _ = members[j]
                                    seen <- Set.add existing seen

                                seen <- Set.add k seen

                        skipWs ()
                        expect ':'
                        let v = value nextDepth
                        members.Add((k, v))
                        skipWs ()

                        if pos < n && text[pos] = ',' then
                            pos <- pos + 1
                        else
                            expect '}'
                            fin <- true

                    let mutable acc = []

                    for idx = members.Count - 1 downto 0 do
                        acc <- members[idx] :: acc

                    JObject acc
            | '[' ->
                let nextDepth = depth + 1

                if nextDepth > MaxDepth then
                    fail (sprintf "maximum nesting depth (%d) exceeded" MaxDepth)

                pos <- pos + 1
                skipWs ()

                if pos < n && text[pos] = ']' then
                    pos <- pos + 1
                    JArray []
                else
                    let items = ResizeArray<JsonValue>(4)
                    let mutable fin = false

                    while not fin do
                        items.Add(value nextDepth)
                        skipWs ()

                        if pos < n && text[pos] = ',' then
                            pos <- pos + 1
                        else
                            expect ']'
                            fin <- true

                    let mutable acc = []

                    for idx = items.Count - 1 downto 0 do
                        acc <- items[idx] :: acc

                    JArray acc
            | '"' -> JString(parseString ())
            | 't' -> literal "true" (JBool true)
            | 'f' -> literal "false" (JBool false)
            | 'n' -> literal "null" JNull
            | c when c = '-' || TextRules.isDigit c -> parseNumber ()
            | _ -> fail "unexpected character"

        try
            let v = value 0
            skipWs ()

            if pos <> n then
                fail "trailing content"

            Ok(v, canonicalFormat)
        with JsonSyntax msg ->
            Error msg

    /// Parses JSON text (RFC 8259; whitespace allowed) and also reports whether the token stream
    /// obeyed canonical formatting (no insignificant whitespace, canonical string escapes, and
    /// canonical integer tokens).
    let parseChecked (text: string) : Result<JsonValue * bool, string> =
        if isNull text then
            Error "null input"
        else
            parseNonNull text

    /// Parses JSON text (RFC 8259; whitespace allowed). `Error` names where it stops being JSON.
    let parse (text: string) : Result<JsonValue, string> =
        match parseChecked text with
        | Ok(v, _) -> Ok v
        | Error e -> Error e

    let private writeString (sb: System.Text.StringBuilder) (s: string) =
        sb.Append('"') |> ignore

        for c in s do
            match c with
            | '"' -> sb.Append("\\\"") |> ignore
            | '\\' -> sb.Append("\\\\") |> ignore
            | '\b' -> sb.Append("\\b") |> ignore
            | '\t' -> sb.Append("\\t") |> ignore
            | '\n' -> sb.Append("\\n") |> ignore
            | '\012' -> sb.Append("\\f") |> ignore
            | '\r' -> sb.Append("\\r") |> ignore
            | c when int c < 0x20 ->
                let hex = "0123456789abcdef"
                sb.Append("\\u00").Append(hex[int c >>> 4]).Append(hex[int c &&& 0xF]) |> ignore
            | c -> sb.Append(c) |> ignore

        sb.Append('"') |> ignore

    /// The canonical encoding (§3.1): no whitespace, records in the order given, maps in ordinal key
    /// order, strings escaped with lower-case hex.
    let write (v: JsonValue) : string =
        let sb = System.Text.StringBuilder(256)

        let rec go (v: JsonValue) =
            match v with
            | JNull -> sb.Append("null") |> ignore
            | JBool true -> sb.Append("true") |> ignore
            | JBool false -> sb.Append("false") |> ignore
            | JNumber t -> sb.Append(t) |> ignore
            | JString s -> writeString sb s
            | JArray items ->
                sb.Append('[') |> ignore
                let mutable first = true

                for x in items do
                    if not first then
                        sb.Append(',') |> ignore

                    first <- false
                    go x

                sb.Append(']') |> ignore
            | JObject members -> pairs members
            | JMap members -> pairs (members |> List.sortWith (fun (a, _) (b, _) -> Ordinal.compare a b))

        and pairs (members: (string * JsonValue) list) =
            sb.Append('{') |> ignore
            let mutable first = true

            for (k, x) in members do
                if not first then
                    sb.Append(',') |> ignore

                first <- false
                writeString sb k
                sb.Append(':') |> ignore
                go x

            sb.Append('}') |> ignore

        go v
        sb.ToString()

    /// The UTF-8 bytes of `text` (`Fuaran.Core`'s encoder).
    let utf8Bytes (text: string) : byte[] = CoreHash.utf8Bytes text
