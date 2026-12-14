module Paymos.Webhook exposing
    ( VerifyInput
    , VerifiedSignature
    , WebhookEvent
    , WebhookError(..)
    , webhookErrorToString
    , verifySignature
    , verifyAndDecode
    , eventDecoder
    )

{-| Fail-closed, constant-time HMAC-SHA256 webhook signature verification and
event decoding for [Paymos](https://paymos.io) webhooks.

Paymos signs webhook deliveries using the `X-Webhook-Signature` header:

```text
X-Webhook-Signature: t={unix_seconds},v1={64_lowercase_hex}[,v1=...]
```

where each `v1` digest is the lowercase hexadecimal HMAC-SHA256 of
`"{t}.{raw_utf8_body}"` keyed with the endpoint's webhook signing secret
(`whsec_*`).

Verification properties enforced by this module:

  - **Fail-closed before parsing:** [`verifyAndDecode`](#verifyAndDecode)
    always verifies the signature over the exact raw UTF-8 request body bytes
    before decoding JSON.
  - **Strict header parsing (no trimming):** Rejects leading/trailing or inner
    whitespace, ASCII control characters (`0x00..0x1F`, `0x7F`), non-ASCII
    characters, headers over 4096 characters, headers with over 32 segments,
    duplicate `t=` segments, timestamps with leading zeros or outside the safe
    IEEE-754 Unix-seconds range (`0..253402300799`), and **any** malformed
    `v1=` digest even when another `v1=` digest would match.
  - **Constant-time verification without short-circuiting:** Evaluates
    constant-time comparison across **every** configured secret and **every**
    `v1=` signature candidate to support zero-downtime secret rotation and
    dual-`v1=` headers without leaking timing information.
  - **Replay, future-skew, and IEEE-754 precision protection:** Guards
    `nowEpochSeconds` and `toleranceSeconds` to `[0, 4503599627370495]` so
    `abs (nowEpochSeconds - timestamp)` never loses IEEE-754 precision.
  - **Zero payload or secret leakage in errors:** [`InvalidPayload`](#WebhookError)
    errors sanitize `Json.Decode.Error` recursively and strictly discard raw
    JSON values and syntax snippets.

> **Security notice:** Never embed webhook signing secrets (`whsec_*`) in
> client-side browser Elm applications. Run webhook verification strictly on
> server-side, Node.js, or headless worker runtimes. Deduplicate deliveries
> using `event.eventId` from the verified payload (use `X-Webhook-Id` only for
> logging).

See [Paymos Webhooks](https://paymos.io/docs/webhooks) and
[Webhook Verification](https://paymos.io/docs/webhooks/verify).


# Types

@docs VerifyInput, VerifiedSignature, WebhookEvent, WebhookError, webhookErrorToString


# Verification and Decoding

@docs verifySignature, verifyAndDecode, eventDecoder

-}

import Json.Decode as Decode
import Paymos.Canonical


{-| Parameters required to verify an incoming Paymos `X-Webhook-Signature`
header.

  - `secrets`: Non-empty list of active webhook signing secrets (`whsec_*`),
    allowing multiple entries during secret rotation.
  - `header`: Exact raw `X-Webhook-Signature` header value (never trimmed).
  - `rawBody`: Exact raw UTF-8 request body string as received over HTTP.
  - `toleranceSeconds`: Maximum allowed clock skew / replay age in seconds,
    bounded to `0..4503599627370495` (recommended:
    [`Paymos.defaultWebhookToleranceSeconds`](Paymos#defaultWebhookToleranceSeconds), `300`).
  - `nowEpochSeconds`: Current Unix timestamp in seconds supplied by the caller,
    bounded to `0..4503599627370495`.
-}
type alias VerifyInput =
    { secrets : List String
    , header : String
    , rawBody : String
    , toleranceSeconds : Int
    , nowEpochSeconds : Int
    }


{-| Metadata returned when [`verifySignature`](#verifySignature) succeeds.

  - `timestamp`: Parsed Unix epoch timestamp from `t=`.
  - `matchedSignature`: The 64-character lowercase hexadecimal `v1=` signature
    that verified against one of the configured secrets.
-}
type alias VerifiedSignature =
    { timestamp : Int
    , matchedSignature : String
    }


{-| Verified Paymos webhook event envelope returned by
[`verifyAndDecode`](#verifyAndDecode).

  - `eventId`: Canonical event identifier (`event_id`) to use for idempotent
    deduplication.
  - `eventType`: Event type string (for example `"invoice.paid"`,
    `"withdrawal.completed"`, `"payment_channel.deposit.confirmed"`).
  - `version`: Payload schema version (`1`, `2`, ...).
  - `occurredAt`: Non-negative Unix epoch timestamp (`occurred_at`) when the
    event occurred.
  - `data`: Event-specific JSON object (`data`) preserved as a
    `Json.Decode.Value` for typed downstream decoding.
  - `timestamp`: Verified signature header timestamp (`t=`).
-}
type alias WebhookEvent =
    { eventId : String
    , eventType : String
    , version : Int
    , occurredAt : Int
    , data : Decode.Value
    , timestamp : Int
    }


{-| Typed failure reasons returned by [`verifySignature`](#verifySignature) and
[`verifyAndDecode`](#verifyAndDecode). Never contains secret material or raw
webhook JSON payload contents.
-}
type WebhookError
    = EmptySecrets
    | InvalidSecret
    | NegativeTolerance
    | InvalidTolerance
    | InvalidCurrentTime
    | InvalidHeader String
    | TimestampOutOfRange
        { timestamp : Int
        , nowEpochSeconds : Int
        , toleranceSeconds : Int
        }
    | SignatureMismatch
    | InvalidPayload String


{-| Format a [`WebhookError`](#WebhookError) into a safe, human-readable error
message that never reveals signing secrets or raw payload contents.
-}
webhookErrorToString : WebhookError -> String
webhookErrorToString err =
    case err of
        EmptySecrets ->
            "At least one webhook signing secret is required"

        InvalidSecret ->
            "Webhook signing secret must be non-empty and contain no ASCII control characters"

        NegativeTolerance ->
            "Webhook timestamp tolerance must be non-negative"

        InvalidTolerance ->
            "Webhook timestamp tolerance exceeds safe IEEE-754 integer bounds"

        InvalidCurrentTime ->
            "Current epoch timestamp is outside safe IEEE-754 integer bounds"

        InvalidHeader reason ->
            "Invalid X-Webhook-Signature header: " ++ reason

        TimestampOutOfRange info ->
            "Webhook timestamp "
                ++ String.fromInt info.timestamp
                ++ " is outside tolerance of "
                ++ String.fromInt info.toleranceSeconds
                ++ " seconds from "
                ++ String.fromInt info.nowEpochSeconds

        SignatureMismatch ->
            "Webhook signature verification failed"

        InvalidPayload reason ->
            "Invalid webhook payload: " ++ reason


{-| Verify a Paymos `X-Webhook-Signature` header over the exact raw UTF-8 body
using strict fail-closed parsing and constant-time HMAC-SHA256 comparison
across all secrets and all `v1=` signatures.
-}
verifySignature : VerifyInput -> Result WebhookError VerifiedSignature
verifySignature input =
    if List.isEmpty input.secrets then
        Err EmptySecrets

    else if not (List.all isValidSecret input.secrets) then
        Err InvalidSecret

    else if input.toleranceSeconds < 0 then
        Err NegativeTolerance

    else if input.toleranceSeconds > maxSafeEpochParam then
        Err InvalidTolerance

    else if input.nowEpochSeconds < 0 || input.nowEpochSeconds > maxSafeEpochParam then
        Err InvalidCurrentTime

    else
        case parseSignatureHeader input.header of
            Err headerErr ->
                Err headerErr

            Ok parsed ->
                if abs (input.nowEpochSeconds - parsed.timestamp) > input.toleranceSeconds then
                    Err
                        (TimestampOutOfRange
                            { timestamp = parsed.timestamp
                            , nowEpochSeconds = input.nowEpochSeconds
                            , toleranceSeconds = input.toleranceSeconds
                            }
                        )

                else
                    let
                        signedPayload =
                            parsed.rawTimestamp ++ "." ++ input.rawBody
                    in
                    case matchAllSecretsAndCandidates input.secrets signedPayload parsed.v1Signatures of
                        Just matched ->
                            Ok
                                { timestamp = parsed.timestamp
                                , matchedSignature = matched
                                }

                        Nothing ->
                            Err SignatureMismatch


{-| Verify a Paymos webhook signature over the exact raw UTF-8 body and, ONLY
after verification succeeds, decode the webhook JSON envelope into a
[`WebhookEvent`](#WebhookEvent).

Decode failures are sanitized to field paths and fixed reason strings so raw
payload values are never echoed into errors.
-}
verifyAndDecode : VerifyInput -> Result WebhookError WebhookEvent
verifyAndDecode input =
    case verifySignature input of
        Err err ->
            Err err

        Ok verified ->
            case Decode.decodeString (eventDecoder verified.timestamp) input.rawBody of
                Ok event ->
                    Ok event

                Err decodeErr ->
                    Err (InvalidPayload (sanitizeDecodeError decodeErr))


{-| JSON decoder for a Paymos webhook event envelope given its already-verified
signature timestamp. Requires non-empty `event_id` and `event_type`, positive
`version`, non-negative `occurred_at`, and a JSON object `data`.

Prefer [`verifyAndDecode`](#verifyAndDecode) so payloads are never decoded
prior to signature verification.
-}
eventDecoder : Int -> Decode.Decoder WebhookEvent
eventDecoder verifiedTimestamp =
    Decode.map5
        (\eventId eventType version occurredAt data ->
            { eventId = eventId
            , eventType = eventType
            , version = version
            , occurredAt = occurredAt
            , data = data
            , timestamp = verifiedTimestamp
            }
        )
        (Decode.field "event_id" nonEmptyStringDecoder)
        (Decode.field "event_type" nonEmptyStringDecoder)
        (Decode.field "version" positiveIntDecoder)
        (Decode.field "occurred_at" nonNegativeIntDecoder)
        (Decode.field "data" jsonObjectValueDecoder)



-- INTERNAL PARSING, SANITIZATION & CONSTANT-TIME MATCHING


type alias ParsedHeader =
    { rawTimestamp : String
    , timestamp : Int
    , v1Signatures : List String
    }


maxHeaderLength : Int
maxHeaderLength =
    4096


maxHeaderParts : Int
maxHeaderParts =
    32


maxSafeTimestamp : Int
maxSafeTimestamp =
    253402300799


maxSafeEpochParam : Int
maxSafeEpochParam =
    4503599627370495


codeUnitAt : Int -> String -> Int
codeUnitAt idx str =
    case String.uncons (String.slice idx (idx + 1) str ++ "A") of
        Just ( c, "" ) ->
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


isValidSecret : String -> Bool
isValidSecret secret =
    not (String.isEmpty secret)
        && allCodeUnits (\u -> u > 0x1F && u /= 0x7F) secret


parseSignatureHeader : String -> Result WebhookError ParsedHeader
parseSignatureHeader header =
    if String.isEmpty header then
        Err (InvalidHeader "missing header value")

    else if String.length header > maxHeaderLength then
        Err (InvalidHeader "header exceeds maximum length of 4096 characters")

    else if hasControlWhitespaceOrNonAscii header then
        Err (InvalidHeader "header contains forbidden whitespace, control characters, or non-ASCII bytes")

    else
        let
            parts =
                String.split "," header
        in
        if List.length parts > maxHeaderParts then
            Err (InvalidHeader "header exceeds maximum of 32 segments")

        else
            parseParts parts Nothing []


parseParts :
    List String
    -> Maybe ( String, Int )
    -> List String
    -> Result WebhookError ParsedHeader
parseParts parts maybeTimestamp revV1s =
    case parts of
        [] ->
            case maybeTimestamp of
                Nothing ->
                    Err (InvalidHeader "missing t= timestamp segment")

                Just ( rawTs, ts ) ->
                    case revV1s of
                        [] ->
                            Err (InvalidHeader "missing v1= signature segment")

                        _ ->
                            Ok
                                { rawTimestamp = rawTs
                                , timestamp = ts
                                , v1Signatures = List.reverse revV1s
                                }

        part :: rest ->
            if String.isEmpty part then
                Err (InvalidHeader "empty segment in signature header")

            else
                case splitFirstEquals part of
                    Nothing ->
                        Err (InvalidHeader "segment missing '=' separator")

                    Just ( key, value ) ->
                        if String.isEmpty key || String.isEmpty value then
                            Err (InvalidHeader "segment has empty key or value")

                        else if key == "t" then
                            case maybeTimestamp of
                                Just _ ->
                                    Err (InvalidHeader "duplicate t= timestamp segment")

                                Nothing ->
                                    case parseStrictTimestamp value of
                                        Nothing ->
                                            Err (InvalidHeader "timestamp must be canonical Unix epoch seconds in 0..253402300799 without leading zeros")

                                        Just ts ->
                                            parseParts rest (Just ( value, ts )) revV1s

                        else if key == "v1" then
                            if isValidLowerHex64 value then
                                parseParts rest maybeTimestamp (value :: revV1s)

                            else
                                Err (InvalidHeader "v1 signature must be exactly 64 lowercase hexadecimal characters")

                        else if isValidUnknownKey key then
                            parseParts rest maybeTimestamp revV1s

                        else
                            Err (InvalidHeader "invalid segment key")


splitFirstEquals : String -> Maybe ( String, String )
splitFirstEquals segment =
    case String.indexes "=" segment of
        idx :: _ ->
            Just ( String.left idx segment, String.dropLeft (idx + 1) segment )

        [] ->
            Nothing


parseStrictTimestamp : String -> Maybe Int
parseStrictTimestamp raw =
    let
        len =
            String.length raw
    in
    if len < 1 || len > 12 then
        Nothing

    else if raw /= "0" && String.startsWith "0" raw then
        Nothing

    else if not (allCodeUnits isAsciiDigitCodeUnit raw) then
        Nothing

    else
        case String.toInt raw of
            Just ts ->
                if ts >= 0 && ts <= maxSafeTimestamp && String.fromInt ts == raw then
                    Just ts

                else
                    Nothing

            Nothing ->
                Nothing


isValidLowerHex64 : String -> Bool
isValidLowerHex64 value =
    String.length value == 64 && allCodeUnits isLowerHexCodeUnit value


isLowerHexCodeUnit : Int -> Bool
isLowerHexCodeUnit code =
    (code >= 0x30 && code <= 0x39) || (code >= 0x61 && code <= 0x66)


isAsciiDigitCodeUnit : Int -> Bool
isAsciiDigitCodeUnit code =
    code >= 0x30 && code <= 0x39


isValidUnknownKey : String -> Bool
isValidUnknownKey key =
    allCodeUnits
        (\code ->
            (code >= 0x61 && code <= 0x7A)
                || (code >= 0x30 && code <= 0x39)
                || code
                == 0x5F
        )
        key


hasControlWhitespaceOrNonAscii : String -> Bool
hasControlWhitespaceOrNonAscii str =
    not (allCodeUnits (\code -> code > 0x20 && code < 0x7F) str)


matchAllSecretsAndCandidates :
    List String
    -> String
    -> List String
    -> Maybe String
matchAllSecretsAndCandidates secrets signedPayload candidates =
    List.foldl
        (\secret accOuter ->
            let
                expected =
                    Paymos.Canonical.hmacSha256Hex secret signedPayload
            in
            List.foldl
                (\candidate accInner ->
                    let
                        isMatch =
                            Paymos.Canonical.constantTimeEqual expected candidate
                    in
                    case ( accInner, isMatch ) of
                        ( Nothing, True ) ->
                            Just candidate

                        _ ->
                            accInner
                )
                accOuter
                candidates
        )
        Nothing
        secrets


sanitizeDecodeError : Decode.Error -> String
sanitizeDecodeError err =
    sanitizeDecodeErrorAt [] err


sanitizeDecodeErrorAt : List String -> Decode.Error -> String
sanitizeDecodeErrorAt revPath err =
    case err of
        Decode.Field name inner ->
            sanitizeDecodeErrorAt (sanitizePathSegment name :: revPath) inner

        Decode.Index idx inner ->
            sanitizeDecodeErrorAt (("[" ++ String.fromInt idx ++ "]") :: revPath) inner

        Decode.OneOf errors ->
            case errors of
                [] ->
                    formatSanitizedPath revPath "no matching decoder branch"

                first :: _ ->
                    sanitizeDecodeErrorAt revPath first

        Decode.Failure msg _ ->
            formatSanitizedPath revPath (sanitizeFailureMessage msg)


sanitizePathSegment : String -> String
sanitizePathSegment name =
    if String.length name <= 64 && allCodeUnits isSafeFieldNameCodeUnit name then
        name

    else
        "<field>"


isSafeFieldNameCodeUnit : Int -> Bool
isSafeFieldNameCodeUnit code =
    (code >= 0x41 && code <= 0x5A)
        || (code >= 0x61 && code <= 0x7A)
        || (code >= 0x30 && code <= 0x39)
        || code
        == 0x5F
        || code
        == 0x2D


sanitizeFailureMessage : String -> String
sanitizeFailureMessage msg =
    if String.startsWith "This is not valid JSON" msg then
        "malformed JSON syntax"

    else if String.startsWith "Expecting an OBJECT with a field named `" msg then
        "missing required envelope field"

    else if msg == "Expecting a STRING" then
        "expected a string"

    else if msg == "Expecting an INT" then
        "expected an integer"

    else if msg == "Expecting an OBJECT" then
        "expected a JSON object"

    else if msg == "Expected a non-empty string" then
        "expected a non-empty string"

    else if msg == "Expected a positive integer" then
        "expected a positive integer"

    else if msg == "Expected a non-negative integer" then
        "expected a non-negative integer"

    else
        "unexpected JSON type or format"


formatSanitizedPath : List String -> String -> String
formatSanitizedPath revPath reason =
    case List.reverse revPath of
        [] ->
            reason

        segments ->
            "at " ++ String.join "." segments ++ ": " ++ reason


nonEmptyStringDecoder : Decode.Decoder String
nonEmptyStringDecoder =
    Decode.string
        |> Decode.andThen
            (\s ->
                if String.isEmpty (String.trim s) then
                    Decode.fail "Expected a non-empty string"

                else
                    Decode.succeed s
            )


positiveIntDecoder : Decode.Decoder Int
positiveIntDecoder =
    Decode.int
        |> Decode.andThen
            (\n ->
                if n >= 1 then
                    Decode.succeed n

                else
                    Decode.fail "Expected a positive integer"
            )


nonNegativeIntDecoder : Decode.Decoder Int
nonNegativeIntDecoder =
    Decode.int
        |> Decode.andThen
            (\n ->
                if n >= 0 && n <= maxSafeTimestamp then
                    Decode.succeed n

                else
                    Decode.fail "Expected a non-negative integer"
            )


jsonObjectValueDecoder : Decode.Decoder Decode.Value
jsonObjectValueDecoder =
    Decode.dict Decode.value
        |> Decode.andThen (\_ -> Decode.value)
