module Paymos.Canonical exposing
    ( encodeRfc3986
    , canonicalQuery
    , sha256Hex
    , hmacSha256Hex
    , hmacSha256Base64
    , constantTimeEqual
    , SignInput
    , SignedHeaders
    , signRequest
    )

{-| Pure-Elm canonical request signing, RFC 3986 query encoding, FIPS 180-4
SHA-256, RFC 2104 HMAC-SHA256, RFC 4648 Base64, and constant-time comparison
for the [Paymos](https://paymos.io) Merchant API v1.

Paymos Merchant API requests authenticate using:

  - `Authorization: HMAC-SHA256 {api_key}:{base64_hmac_sha256}`
  - `X-Request-Timestamp: {unix_seconds}`

over the canonical string:

```text
{timestamp}\n{UPPERCASE_METHOD}\n{path}\n{query_with_optional_leading_question_mark}\n{body_hash}
```

where `body_hash` is the 64-character lowercase hexadecimal SHA-256 digest of
the exact UTF-8 request body bytes, or the **empty string `""`** when the
request has no body (never `sha256("")`).

UTF-8 encoding decodes exact UTF-16 code units in pure Elm, encoding valid
surrogate pairs to 4-byte UTF-8 and any unpaired surrogate to RFC 3629 `U+FFFD`
(`0xEF 0xBF 0xBD`) without consuming adjacent characters. Constant-time
equality compares exact UTF-16 code units so distinct unpaired surrogates never
collide.

> **Security notice:** Never ship Paymos API secrets (`sk_*`) in public browser
> bundles. Run request signing strictly on server-side, Node.js, or headless
> worker runtimes.

For full protocol details, see [Paymos Server SDKs](https://paymos.io/docs/server-sdks)
and [API Overview](https://paymos.io/docs/overview).


# RFC 3986 & Canonical Query Building

@docs encodeRfc3986, canonicalQuery


# Pure-Elm Cryptography

@docs sha256Hex, hmacSha256Hex, hmacSha256Base64, constantTimeEqual


# Request Signing

@docs SignInput, SignedHeaders, signRequest

-}

import Array exposing (Array)
import Bitwise


{-| Input parameters for signing a Paymos Merchant API v1 request with
[`signRequest`](#signRequest).

  - `apiKey`: Paymos Payment key (`pk_live_*` / `pk_test_*`) or Payout key
    (`rk_live_*` / `rk_test_*`). Must be non-empty printable ASCII without
    whitespace, control characters, or `:`.
  - `apiSecret`: Corresponding signing secret (`sk_*`). Must be non-empty and
    contain no ASCII control characters.
  - `timestamp`: Canonical non-negative Unix epoch seconds without leading
    zeros (except `"0"`), bounded to `0..253402300799` (year 9999).
  - `method`: HTTP method (automatically uppercased; ASCII letters only).
  - `path`: Canonical API path starting with `/` (for example `"/v1/invoices"`).
    Rejects `//`, `..`, `/./`, trailing `/.`, `?`, `#`, `\`, unsafe raw chars,
    malformed `%` escapes, encoded controls, and encoded traversal/separators
    (`%2e`, `%2f`, `%25`, `%5c`).
  - `query`: Unencoded query key-value pairs; sorted and RFC 3986 encoded by
    [`canonicalQuery`](#canonicalQuery).
  - `body`: Exact UTF-8 request body string, or `""` for body-less requests.
-}
type alias SignInput =
    { apiKey : String
    , apiSecret : String
    , timestamp : String
    , method : String
    , path : String
    , query : List ( String, String )
    , body : String
    }


{-| Signed authentication values produced by [`signRequest`](#signRequest).

  - `authorization`: Full `Authorization` header value
    (`"HMAC-SHA256 " ++ apiKey ++ ":" ++ signature`).
  - `timestamp`: Validated `X-Request-Timestamp` header value.
  - `signature`: Base64-encoded HMAC-SHA256 signature.
  - `bodyHash`: Lowercase hex SHA-256 of the body, or `""` when `body` is empty.
-}
type alias SignedHeaders =
    { authorization : String
    , timestamp : String
    , signature : String
    , bodyHash : String
    }


{-| Strict RFC 3986 percent-encoding over exact UTF-8 bytes.

Leaves only unreserved characters `[A-Za-z0-9\-._~]` unencoded and encodes all
other bytes as uppercase `%XX` triplets (for example, `'/'` becomes `"%2F"` and
`' '` becomes `"%20"`). Unpaired UTF-16 surrogates are encoded as RFC 3629
`U+FFFD` (`%EF%BF%BD`) without consuming adjacent characters.
-}
encodeRfc3986 : String -> String
encodeRfc3986 input =
    input
        |> utf8Bytes
        |> encodeRfc3986Loop []
        |> List.reverse
        |> String.concat


{-| Build the canonical Paymos query string from a list of raw `( key, value )`
pairs.

Returns `""` for an empty list. For a non-empty list, pairs are sorted
lexicographically by key and then by value (for repeated keys), each key and
value is encoded with [`encodeRfc3986`](#encodeRfc3986), joined with `"&"`,
and prefixed with `"?"`.

    canonicalQuery
        [ ( "status", "paid_over" )
        , ( "project_id", "prj/a" )
        , ( "limit", "50" )
        , ( "status", "paid" )
        ]
    -- "?limit=50&project_id=prj%2Fa&status=paid&status=paid_over"
-}
canonicalQuery : List ( String, String ) -> String
canonicalQuery params =
    case params of
        [] ->
            ""

        _ ->
            params
                |> List.sortBy (\( k, v ) -> ( k, v ))
                |> List.map (\( k, v ) -> encodeRfc3986 k ++ "=" ++ encodeRfc3986 v)
                |> String.join "&"
                |> (++) "?"


{-| Compute the FIPS 180-4 SHA-256 digest of a string's exact UTF-8 bytes and
return it as a 64-character lowercase hexadecimal string.
-}
sha256Hex : String -> String
sha256Hex input =
    input
        |> utf8Bytes
        |> sha256Bytes
        |> bytesToLowerHex


{-| Compute RFC 2104 HMAC-SHA256 over exact UTF-8 bytes and return a
64-character lowercase hexadecimal digest.

The first argument is the `secret` key and the second argument is the `message`.
-}
hmacSha256Hex : String -> String -> String
hmacSha256Hex secret message =
    hmacSha256Bytes (utf8Bytes secret) (utf8Bytes message)
        |> bytesToLowerHex


{-| Compute RFC 2104 HMAC-SHA256 over exact UTF-8 bytes and return a standard
RFC 4648 Base64-encoded digest (44 characters with `=` padding).

The first argument is the `secret` key and the second argument is the `message`.
-}
hmacSha256Base64 : String -> String -> String
hmacSha256Base64 secret message =
    hmacSha256Bytes (utf8Bytes secret) (utf8Bytes message)
        |> bytesToBase64


{-| Constant-time equality comparison over the exact UTF-16 code units of two
strings.

Accumulates bitwise XOR differences across every code unit of both inputs
without short-circuiting, ensuring distinct unpaired UTF-16 surrogates never
collide.
-}
constantTimeEqual : String -> String -> Bool
constantTimeEqual left right =
    let
        leftUnits =
            utf16CodeUnits left

        rightUnits =
            utf16CodeUnits right

        lenDiff =
            Bitwise.xor (List.length leftUnits) (List.length rightUnits)
    in
    xorFoldInts leftUnits rightUnits lenDiff == 0


{-| Sign a Paymos Merchant API v1 request according to the canonical HMAC-SHA256
wire specification.

Validates all inputs strictly before signing:

  - `apiKey`: non-empty, printable ASCII (`0x21..0x7E`), no whitespace, no
    control characters, no `:`
  - `apiSecret`: non-empty, no ASCII control characters (`0x00..0x1F`, `0x7F`)
  - `timestamp`: canonical Unix epoch seconds (`0..253402300799`, no leading
    zeros except `"0"`)
  - `method`: non-empty ASCII letters only (uppercased automatically)
  - `path`: starts with `/`, no `//`, `..`, `/./`, trailing `/.`, `?`, `#`,
    `\`, unsafe raw characters, malformed `%` escapes, encoded
    control/whitespace/non-ASCII bytes (`%00..%20`, `%7F..%FF`), or encoded
    traversal/separators (`%2E`, `%2F`, `%25`, `%5C`)
  - `query`: each key is non-empty, no key or value contains ASCII control chars
  - `body`: when `""`, `bodyHash` is `""` (never `sha256("")`)
-}
signRequest : SignInput -> Result String SignedHeaders
signRequest input =
    if String.isEmpty input.apiKey then
        Err "API key must not be empty"

    else if not (isValidApiKey input.apiKey) then
        Err "API key contains forbidden characters (whitespace, control characters, non-ASCII, or colon)"

    else if String.isEmpty input.apiSecret then
        Err "API secret must not be empty"

    else if hasAsciiControl input.apiSecret then
        Err "API secret must not contain ASCII control characters"

    else if not (isValidTimestamp input.timestamp) then
        Err "Timestamp must be canonical Unix epoch seconds in 0..253402300799 without leading zeros"

    else if String.isEmpty input.method || not (allCodeUnits isAsciiLetterCodeUnit input.method) then
        Err "HTTP method must be non-empty ASCII letters"

    else if not (isValidCanonicalPath input.path) then
        Err "Request path is not a valid canonical API path"

    else if not (areValidQueryParams input.query) then
        Err "Query parameters must have non-empty keys and no ASCII control characters"

    else
        let
            upperMethod =
                String.toUpper input.method

            queryString =
                canonicalQuery input.query

            bodyHash =
                if String.isEmpty input.body then
                    ""

                else
                    sha256Hex input.body

            canonicalPayload =
                String.join "\n"
                    [ input.timestamp
                    , upperMethod
                    , input.path
                    , queryString
                    , bodyHash
                    ]

            signature =
                hmacSha256Base64 input.apiSecret canonicalPayload
        in
        Ok
            { authorization = "HMAC-SHA256 " ++ input.apiKey ++ ":" ++ signature
            , timestamp = input.timestamp
            , signature = signature
            , bodyHash = bodyHash
            }



-- VALIDATION HELPERS


maxSafeTimestamp : Int
maxSafeTimestamp =
    253402300799


codeUnitAt : Int -> String -> Int
codeUnitAt idx str =
    case String.uncons (String.slice idx (idx + 1) str ++ "A") of
        Just ( c, "" ) ->
            -- High surrogate u in 0xD800..0xDBFF:
            -- Char.toCode (u ++ "A") == (u - 0xD800) * 1024 + (0x41 - 0xDC00 + 0x10000)
            0xD800 + ((Char.toCode c - 9281) // 1024)

        Just ( c, _ ) ->
            Char.toCode c

        Nothing ->
            0


allCodeUnits : (Int -> Bool) -> String -> Bool
allCodeUnits predicate str =
    allCodeUnitsLoop predicate 0 (String.length str) str


allCodeUnitsLoop : (Int -> Bool) -> Int -> Int -> String -> Bool
allCodeUnitsLoop predicate idx len str =
    if idx >= len then
        True

    else if predicate (codeUnitAt idx str) then
        allCodeUnitsLoop predicate (idx + 1) len str

    else
        False


isValidApiKey : String -> Bool
isValidApiKey key =
    allCodeUnits (\code -> code > 0x20 && code < 0x7F && code /= 0x3A) key


hasAsciiControl : String -> Bool
hasAsciiControl str =
    not (allCodeUnits (\u -> u > 0x1F && u /= 0x7F) str)


isValidTimestamp : String -> Bool
isValidTimestamp ts =
    let
        len =
            String.length ts
    in
    if len < 1 || len > 12 then
        False

    else if ts /= "0" && String.startsWith "0" ts then
        False

    else if not (allCodeUnits isAsciiDigitCodeUnit ts) then
        False

    else
        case String.toInt ts of
            Just parsed ->
                parsed >= 0 && parsed <= maxSafeTimestamp && String.fromInt parsed == ts

            Nothing ->
                False


isAsciiDigitCodeUnit : Int -> Bool
isAsciiDigitCodeUnit code =
    code >= 0x30 && code <= 0x39


isAsciiLetterCodeUnit : Int -> Bool
isAsciiLetterCodeUnit code =
    (code >= 0x41 && code <= 0x5A) || (code >= 0x61 && code <= 0x7A)


isValidCanonicalPath : String -> Bool
isValidCanonicalPath path =
    String.startsWith "/" path
        && not (String.contains "//" path)
        && not (String.contains ".." path)
        && not (String.contains "/./" path)
        && not (String.endsWith "/." path)
        && path
        /= "/."
        && allCodeUnits isSafeCanonicalPathCodeUnit path
        && hasOnlySafePathPercentEncodings path


isSafeCanonicalPathCodeUnit : Int -> Bool
isSafeCanonicalPathCodeUnit code =
    code
        > 0x20
        && code
        < 0x7F
        && code
        /= 0x3F
        && code
        /= 0x23
        && code
        /= 0x5C
        && code
        /= 0x22
        && code
        /= 0x27
        && code
        /= 0x3C
        && code
        /= 0x3E
        && code
        /= 0x60
        && code
        /= 0x7B
        && code
        /= 0x7D
        && code
        /= 0x7C
        && code
        /= 0x5E
        && code
        /= 0x5B
        && code
        /= 0x5D


hasOnlySafePathPercentEncodings : String -> Bool
hasOnlySafePathPercentEncodings str =
    checkPathPercentLoop 0 (String.length str) str


checkPathPercentLoop : Int -> Int -> String -> Bool
checkPathPercentLoop idx len str =
    if idx >= len then
        True

    else if String.slice idx (idx + 1) str == "%" then
        if idx + 2 >= len then
            False

        else
            case ( hexNibbleAt (idx + 1) str, hexNibbleAt (idx + 2) str ) of
                ( Just hi, Just lo ) ->
                    let
                        byteVal =
                            hi * 16 + lo
                    in
                    if
                        byteVal
                            <= 0x20
                            || byteVal
                            >= 0x7F
                            || byteVal
                            == 0x2E
                            || byteVal
                            == 0x2F
                            || byteVal
                            == 0x25
                            || byteVal
                            == 0x5C
                    then
                        False

                    else
                        checkPathPercentLoop (idx + 3) len str

                _ ->
                    False

    else
        checkPathPercentLoop (idx + 1) len str


hexNibbleAt : Int -> String -> Maybe Int
hexNibbleAt idx str =
    let
        code =
            codeUnitAt idx str
    in
    if code >= 0x30 && code <= 0x39 then
        Just (code - 0x30)

    else if code >= 0x41 && code <= 0x46 then
        Just (code - 0x41 + 10)

    else if code >= 0x61 && code <= 0x66 then
        Just (code - 0x61 + 10)

    else
        Nothing


areValidQueryParams : List ( String, String ) -> Bool
areValidQueryParams params =
    List.all
        (\( k, v ) ->
            not (String.isEmpty k)
                && not (hasAsciiControl k)
                && not (hasAsciiControl v)
        )
        params



-- EXACT PURE-ELM UTF-16 CODE UNITS & RFC 3629 UTF-8 ENCODING


utf16CodeUnits : String -> List Int
utf16CodeUnits str =
    utf16CodeUnitsLoop (String.length str - 1) str []


utf16CodeUnitsLoop : Int -> String -> List Int -> List Int
utf16CodeUnitsLoop idx str acc =
    if idx < 0 then
        acc

    else
        utf16CodeUnitsLoop (idx - 1) str (codeUnitAt idx str :: acc)


utf8Bytes : String -> List Int
utf8Bytes str =
    utf16CodeUnits str
        |> utf16UnitsToUtf8Loop []
        |> List.reverse


utf16UnitsToUtf8Loop : List Int -> List Int -> List Int
utf16UnitsToUtf8Loop revBytes units =
    case units of
        [] ->
            revBytes

        u1 :: u2 :: rest ->
            if u1 >= 0xD800 && u1 <= 0xDBFF && u2 >= 0xDC00 && u2 <= 0xDFFF then
                let
                    cp =
                        0x10000
                            + Bitwise.shiftLeftBy 10 (u1 - 0xD800)
                            + (u2 - 0xDC00)

                    b0 =
                        Bitwise.or 0xF0 (Bitwise.shiftRightZfBy 18 cp)

                    b1 =
                        Bitwise.or 0x80 (Bitwise.and 0x3F (Bitwise.shiftRightZfBy 12 cp))

                    b2 =
                        Bitwise.or 0x80 (Bitwise.and 0x3F (Bitwise.shiftRightZfBy 6 cp))

                    b3 =
                        Bitwise.or 0x80 (Bitwise.and 0x3F cp)
                in
                utf16UnitsToUtf8Loop (b3 :: b2 :: b1 :: b0 :: revBytes) rest

            else
                utf16UnitsToUtf8Loop (encodeBmpOrReplacement u1 revBytes) (u2 :: rest)

        [ u ] ->
            encodeBmpOrReplacement u revBytes


encodeBmpOrReplacement : Int -> List Int -> List Int
encodeBmpOrReplacement u revBytes =
    if u >= 0xD800 && u <= 0xDFFF then
        -- Unpaired UTF-16 surrogate -> RFC 3629 U+FFFD (EF BF BD)
        0xBD :: 0xBF :: 0xEF :: revBytes

    else if u <= 0x7F then
        u :: revBytes

    else if u <= 0x7FF then
        let
            b0 =
                Bitwise.or 0xC0 (Bitwise.shiftRightZfBy 6 u)

            b1 =
                Bitwise.or 0x80 (Bitwise.and 0x3F u)
        in
        b1 :: b0 :: revBytes

    else
        let
            b0 =
                Bitwise.or 0xE0 (Bitwise.shiftRightZfBy 12 u)

            b1 =
                Bitwise.or 0x80 (Bitwise.and 0x3F (Bitwise.shiftRightZfBy 6 u))

            b2 =
                Bitwise.or 0x80 (Bitwise.and 0x3F u)
        in
        b2 :: b1 :: b0 :: revBytes



-- RFC 3986 PERCENT-ENCODING


encodeRfc3986Loop : List String -> List Int -> List String
encodeRfc3986Loop acc bytes =
    case bytes of
        [] ->
            acc

        b :: rest ->
            let
                chunk =
                    if isRfc3986Unreserved b then
                        String.fromChar (Char.fromCode b)

                    else
                        "%"
                            ++ upperHexNibble (Bitwise.shiftRightZfBy 4 b)
                            ++ upperHexNibble (Bitwise.and 0x0F b)
            in
            encodeRfc3986Loop (chunk :: acc) rest


isRfc3986Unreserved : Int -> Bool
isRfc3986Unreserved b =
    (b >= 0x41 && b <= 0x5A)
        || (b >= 0x61 && b <= 0x7A)
        || (b >= 0x30 && b <= 0x39)
        || b
        == 0x2D
        || b
        == 0x2E
        || b
        == 0x5F
        || b
        == 0x7E


upperHexNibble : Int -> String
upperHexNibble n =
    case n of
        0 ->
            "0"

        1 ->
            "1"

        2 ->
            "2"

        3 ->
            "3"

        4 ->
            "4"

        5 ->
            "5"

        6 ->
            "6"

        7 ->
            "7"

        8 ->
            "8"

        9 ->
            "9"

        10 ->
            "A"

        11 ->
            "B"

        12 ->
            "C"

        13 ->
            "D"

        14 ->
            "E"

        _ ->
            "F"



-- PURE-ELM FIPS 180-4 SHA-256


u32 : Int -> Int
u32 x =
    Bitwise.shiftRightZfBy 0 x


rotr : Int -> Int -> Int
rotr n x =
    u32 (Bitwise.or (Bitwise.shiftRightZfBy n x) (Bitwise.shiftLeftBy (32 - n) x))


sha256K : Array Int
sha256K =
    Array.fromList
        [ 0x428A2F98
        , 0x71374491
        , 0xB5C0FBCF
        , 0xE9B5DBA5
        , 0x3956C25B
        , 0x59F111F1
        , 0x923F82A4
        , 0xAB1C5ED5
        , 0xD807AA98
        , 0x12835B01
        , 0x243185BE
        , 0x550C7DC3
        , 0x72BE5D74
        , 0x80DEB1FE
        , 0x9BDC06A7
        , 0xC19BF174
        , 0xE49B69C1
        , 0xEFBE4786
        , 0x0FC19DC6
        , 0x240CA1CC
        , 0x2DE92C6F
        , 0x4A7484AA
        , 0x5CB0A9DC
        , 0x76F988DA
        , 0x983E5152
        , 0xA831C66D
        , 0xB00327C8
        , 0xBF597FC7
        , 0xC6E00BF3
        , 0xD5A79147
        , 0x06CA6351
        , 0x14292967
        , 0x27B70A85
        , 0x2E1B2138
        , 0x4D2C6DFC
        , 0x53380D13
        , 0x650A7354
        , 0x766A0ABB
        , 0x81C2C92E
        , 0x92722C85
        , 0xA2BFE8A1
        , 0xA81A664B
        , 0xC24B8B70
        , 0xC76C51A3
        , 0xD192E819
        , 0xD6990624
        , 0xF40E3585
        , 0x106AA070
        , 0x19A4C116
        , 0x1E376C08
        , 0x2748774C
        , 0x34B0BCB5
        , 0x391C0CB3
        , 0x4ED8AA4A
        , 0x5B9CCA4F
        , 0x682E6FF3
        , 0x748F82EE
        , 0x78A5636F
        , 0x84C87814
        , 0x8CC70208
        , 0x90BEFFFA
        , 0xA4506CEB
        , 0xBEF9A3F7
        , 0xC67178F2
        ]


type alias ShaState =
    { h0 : Int
    , h1 : Int
    , h2 : Int
    , h3 : Int
    , h4 : Int
    , h5 : Int
    , h6 : Int
    , h7 : Int
    }


initialShaState : ShaState
initialShaState =
    { h0 = 0x6A09E667
    , h1 = 0xBB67AE85
    , h2 = 0x3C6EF372
    , h3 = 0xA54FF53A
    , h4 = 0x510E527F
    , h5 = 0x9B05688C
    , h6 = 0x1F83D9AB
    , h7 = 0x5BE0CD19
    }


sha256Bytes : List Int -> List Int
sha256Bytes messageBytes =
    let
        byteLen =
            List.length messageBytes

        zeroPadCount =
            modBy 64 (120 - modBy 64 (byteLen + 1))

        bitLenHigh =
            byteLen // 536870912

        bitLenLow =
            u32 (Bitwise.shiftLeftBy 3 byteLen)

        lengthBytes =
            wordToBytes bitLenHigh ++ wordToBytes bitLenLow

        padded =
            messageBytes
                ++ (0x80 :: List.repeat zeroPadCount 0)
                ++ lengthBytes

        finalState =
            processBlocks initialShaState padded
    in
    List.concat
        [ wordToBytes finalState.h0
        , wordToBytes finalState.h1
        , wordToBytes finalState.h2
        , wordToBytes finalState.h3
        , wordToBytes finalState.h4
        , wordToBytes finalState.h5
        , wordToBytes finalState.h6
        , wordToBytes finalState.h7
        ]


wordToBytes : Int -> List Int
wordToBytes w =
    [ Bitwise.and 0xFF (Bitwise.shiftRightZfBy 24 w)
    , Bitwise.and 0xFF (Bitwise.shiftRightZfBy 16 w)
    , Bitwise.and 0xFF (Bitwise.shiftRightZfBy 8 w)
    , Bitwise.and 0xFF w
    ]


processBlocks : ShaState -> List Int -> ShaState
processBlocks state bytes =
    case bytes of
        [] ->
            state

        _ ->
            let
                ( initialWords, restBytes ) =
                    parseBlockWords 16 bytes []

                schedule =
                    extendSchedule 16 (Array.fromList initialWords)

                nextState =
                    compressBlock state schedule
            in
            processBlocks nextState restBytes


parseBlockWords : Int -> List Int -> List Int -> ( List Int, List Int )
parseBlockWords remaining bytes acc =
    if remaining <= 0 then
        ( List.reverse acc, bytes )

    else
        case bytes of
            b0 :: b1 :: b2 :: b3 :: rest ->
                let
                    word =
                        u32
                            (Bitwise.or
                                (Bitwise.or
                                    (Bitwise.shiftLeftBy 24 b0)
                                    (Bitwise.shiftLeftBy 16 b1)
                                )
                                (Bitwise.or
                                    (Bitwise.shiftLeftBy 8 b2)
                                    b3
                                )
                            )
                in
                parseBlockWords (remaining - 1) rest (word :: acc)

            _ ->
                ( List.reverse acc, [] )


extendSchedule : Int -> Array Int -> Array Int
extendSchedule idx schedule =
    if idx >= 64 then
        schedule

    else
        let
            w16 =
                Array.get (idx - 16) schedule |> Maybe.withDefault 0

            w15 =
                Array.get (idx - 15) schedule |> Maybe.withDefault 0

            w7 =
                Array.get (idx - 7) schedule |> Maybe.withDefault 0

            w2 =
                Array.get (idx - 2) schedule |> Maybe.withDefault 0

            s0 =
                u32
                    (Bitwise.xor
                        (Bitwise.xor (rotr 7 w15) (rotr 18 w15))
                        (Bitwise.shiftRightZfBy 3 w15)
                    )

            s1 =
                u32
                    (Bitwise.xor
                        (Bitwise.xor (rotr 17 w2) (rotr 19 w2))
                        (Bitwise.shiftRightZfBy 10 w2)
                    )

            nextWord =
                u32 (w16 + s0 + w7 + s1)
        in
        extendSchedule (idx + 1) (Array.push nextWord schedule)


compressBlock : ShaState -> Array Int -> ShaState
compressBlock state schedule =
    let
        final =
            compressRounds 0
                schedule
                state.h0
                state.h1
                state.h2
                state.h3
                state.h4
                state.h5
                state.h6
                state.h7
    in
    { h0 = u32 (state.h0 + final.h0)
    , h1 = u32 (state.h1 + final.h1)
    , h2 = u32 (state.h2 + final.h2)
    , h3 = u32 (state.h3 + final.h3)
    , h4 = u32 (state.h4 + final.h4)
    , h5 = u32 (state.h5 + final.h5)
    , h6 = u32 (state.h6 + final.h6)
    , h7 = u32 (state.h7 + final.h7)
    }


compressRounds :
    Int
    -> Array Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> ShaState
compressRounds i schedule a b c d e f g h =
    if i >= 64 then
        { h0 = a
        , h1 = b
        , h2 = c
        , h3 = d
        , h4 = e
        , h5 = f
        , h6 = g
        , h7 = h
        }

    else
        let
            s1 =
                u32 (Bitwise.xor (Bitwise.xor (rotr 6 e) (rotr 11 e)) (rotr 25 e))

            ch =
                u32 (Bitwise.xor (Bitwise.and e f) (Bitwise.and (Bitwise.complement e) g))

            ki =
                Array.get i sha256K |> Maybe.withDefault 0

            wi =
                Array.get i schedule |> Maybe.withDefault 0

            temp1 =
                u32 (h + s1 + ch + ki + wi)

            s0 =
                u32 (Bitwise.xor (Bitwise.xor (rotr 2 a) (rotr 13 a)) (rotr 22 a))

            maj =
                u32
                    (Bitwise.xor
                        (Bitwise.xor (Bitwise.and a b) (Bitwise.and a c))
                        (Bitwise.and b c)
                    )

            temp2 =
                u32 (s0 + maj)
        in
        compressRounds
            (i + 1)
            schedule
            (u32 (temp1 + temp2))
            a
            b
            c
            (u32 (d + temp1))
            e
            f
            g



-- PURE-ELM RFC 2104 HMAC-SHA256


hmacSha256Bytes : List Int -> List Int -> List Int
hmacSha256Bytes keyBytes messageBytes =
    let
        normalizedKey =
            if List.length keyBytes > 64 then
                sha256Bytes keyBytes

            else
                keyBytes

        paddedKey =
            normalizedKey ++ List.repeat (64 - List.length normalizedKey) 0

        oKeyPad =
            List.map (\b -> Bitwise.xor b 0x5C) paddedKey

        iKeyPad =
            List.map (\b -> Bitwise.xor b 0x36) paddedKey

        innerHash =
            sha256Bytes (iKeyPad ++ messageBytes)
    in
    sha256Bytes (oKeyPad ++ innerHash)



-- HEX, BASE64 & CONSTANT-TIME FOLD


bytesToLowerHex : List Int -> String
bytesToLowerHex bytes =
    bytesToLowerHexLoop [] bytes
        |> List.reverse
        |> String.concat


bytesToLowerHexLoop : List String -> List Int -> List String
bytesToLowerHexLoop acc bytes =
    case bytes of
        [] ->
            acc

        b :: rest ->
            let
                pair =
                    lowerHexNibble (Bitwise.shiftRightZfBy 4 b)
                        ++ lowerHexNibble (Bitwise.and 0x0F b)
            in
            bytesToLowerHexLoop (pair :: acc) rest


lowerHexNibble : Int -> String
lowerHexNibble n =
    case n of
        0 ->
            "0"

        1 ->
            "1"

        2 ->
            "2"

        3 ->
            "3"

        4 ->
            "4"

        5 ->
            "5"

        6 ->
            "6"

        7 ->
            "7"

        8 ->
            "8"

        9 ->
            "9"

        10 ->
            "a"

        11 ->
            "b"

        12 ->
            "c"

        13 ->
            "d"

        14 ->
            "e"

        _ ->
            "f"


base64Alphabet : Array String
base64Alphabet =
    Array.fromList
        [ "A"
        , "B"
        , "C"
        , "D"
        , "E"
        , "F"
        , "G"
        , "H"
        , "I"
        , "J"
        , "K"
        , "L"
        , "M"
        , "N"
        , "O"
        , "P"
        , "Q"
        , "R"
        , "S"
        , "T"
        , "U"
        , "V"
        , "W"
        , "X"
        , "Y"
        , "Z"
        , "a"
        , "b"
        , "c"
        , "d"
        , "e"
        , "f"
        , "g"
        , "h"
        , "i"
        , "j"
        , "k"
        , "l"
        , "m"
        , "n"
        , "o"
        , "p"
        , "q"
        , "r"
        , "s"
        , "t"
        , "u"
        , "v"
        , "w"
        , "x"
        , "y"
        , "z"
        , "0"
        , "1"
        , "2"
        , "3"
        , "4"
        , "5"
        , "6"
        , "7"
        , "8"
        , "9"
        , "+"
        , "/"
        ]


b64Char : Int -> String
b64Char idx =
    Array.get idx base64Alphabet |> Maybe.withDefault "A"


bytesToBase64 : List Int -> String
bytesToBase64 bytes =
    bytesToBase64Loop [] bytes
        |> List.reverse
        |> String.concat


bytesToBase64Loop : List String -> List Int -> List String
bytesToBase64Loop acc bytes =
    case bytes of
        b0 :: b1 :: b2 :: rest ->
            let
                c0 =
                    Bitwise.shiftRightZfBy 2 b0

                c1 =
                    Bitwise.or
                        (Bitwise.shiftLeftBy 4 (Bitwise.and 0x03 b0))
                        (Bitwise.shiftRightZfBy 4 b1)

                c2 =
                    Bitwise.or
                        (Bitwise.shiftLeftBy 2 (Bitwise.and 0x0F b1))
                        (Bitwise.shiftRightZfBy 6 b2)

                c3 =
                    Bitwise.and 0x3F b2

                quad =
                    b64Char c0 ++ b64Char c1 ++ b64Char c2 ++ b64Char c3
            in
            bytesToBase64Loop (quad :: acc) rest

        [ b0, b1 ] ->
            let
                c0 =
                    Bitwise.shiftRightZfBy 2 b0

                c1 =
                    Bitwise.or
                        (Bitwise.shiftLeftBy 4 (Bitwise.and 0x03 b0))
                        (Bitwise.shiftRightZfBy 4 b1)

                c2 =
                    Bitwise.shiftLeftBy 2 (Bitwise.and 0x0F b1)

                quad =
                    b64Char c0 ++ b64Char c1 ++ b64Char c2 ++ "="
            in
            quad :: acc

        [ b0 ] ->
            let
                c0 =
                    Bitwise.shiftRightZfBy 2 b0

                c1 =
                    Bitwise.shiftLeftBy 4 (Bitwise.and 0x03 b0)

                quad =
                    b64Char c0 ++ b64Char c1 ++ "=="
            in
            quad :: acc

        [] ->
            acc


xorFoldInts : List Int -> List Int -> Int -> Int
xorFoldInts left right acc =
    case ( left, right ) of
        ( a :: aRest, b :: bRest ) ->
            xorFoldInts aRest bRest (Bitwise.or acc (Bitwise.xor a b))

        ( _ :: aRest, [] ) ->
            xorFoldInts aRest [] (Bitwise.or acc 1)

        ( [], _ :: bRest ) ->
            xorFoldInts [] bRest (Bitwise.or acc 1)

        ( [], [] ) ->
            acc
