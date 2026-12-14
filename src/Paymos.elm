module Paymos exposing
    ( apiBaseUrl
    , checkoutBaseUrl
    , dashboardBaseUrl
    , requestTimestampHeader
    , webhookSignatureHeader
    , webhookIdHeader
    , defaultWebhookToleranceSeconds
    , Asset(..)
    , allAssets
    , assetToString
    , assetFromString
    , invoiceDecimals
    , isStablecoin
    , Network(..)
    , allNetworks
    , withdrawalNetworks
    , networkToString
    , networkFromString
    , supportsWithdrawal
    , validateCheckoutUrl
    , validatePathId
    , ErrorKind(..)
    , errorKindFromStatus
    , errorKindToCode
    )

{-| Official pure-Elm constants, domain types, URL/path validators, and HTTP error
classification for the [Paymos](https://paymos.io) Merchant API v1.

Paymos is a custodial cryptocurrency payment processor supporting 4 stablecoins
(`USDT`, `USDC`, `USD1`, `DAI`) and 1 gold-backed asset (`XAUT`) across 13
mainnet networks for deposits and 11 networks for withdrawals (`NEAR` and `SUI`
are deposit-only).

Production (`pk_live_*` / `rk_live_*`) and Sandbox (`pk_test_*` / `rk_test_*`)
credentials share the single canonical API host `https://api.paymos.io`.

> **Security notice:** Never embed Paymos API secrets (`sk_*`) or webhook
> signing secrets (`whsec_*`) in browser-delivered Elm bundles. Use
> [`Paymos.Canonical`](Paymos-Canonical) and [`Paymos.Webhook`](Paymos-Webhook)
> exclusively in server-side, Node.js, or headless worker runtimes.

For complete API documentation, see [Paymos Overview](https://paymos.io/docs/overview)
and [Supported Currencies](https://paymos.io/docs/supported-currencies).


# Canonical Hosts and Headers

@docs apiBaseUrl, checkoutBaseUrl, dashboardBaseUrl
@docs requestTimestampHeader, webhookSignatureHeader, webhookIdHeader
@docs defaultWebhookToleranceSeconds


# Supported Assets

@docs Asset, allAssets, assetToString, assetFromString, invoiceDecimals, isStablecoin


# Supported Mainnet Networks

@docs Network, allNetworks, withdrawalNetworks, networkToString, networkFromString, supportsWithdrawal


# Security Validators

@docs validateCheckoutUrl, validatePathId


# HTTP Error Classification

@docs ErrorKind, errorKindFromStatus, errorKindToCode

-}

import Url


{-| Canonical Paymos Merchant API v1 base URL shared by both Production
(`pk_live_*` / `rk_live_*`) and Sandbox (`pk_test_*` / `rk_test_*`).
-}
apiBaseUrl : String
apiBaseUrl =
    "https://api.paymos.io"


{-| Canonical Paymos hosted checkout origin (`https://checkout.paymos.io`).
-}
checkoutBaseUrl : String
checkoutBaseUrl =
    "https://checkout.paymos.io"


{-| Canonical Paymos Merchant Dashboard origin (`https://app.paymos.io`).
-}
dashboardBaseUrl : String
dashboardBaseUrl =
    "https://app.paymos.io"


{-| Canonical request timestamp header (`X-Request-Timestamp`) carrying Unix
epoch seconds for Merchant API v1 HMAC-SHA256 request signing.
-}
requestTimestampHeader : String
requestTimestampHeader =
    "X-Request-Timestamp"


{-| Canonical webhook signature header (`X-Webhook-Signature`) carrying
`t={unix},v1={64-lower-hex}` segments.
-}
webhookSignatureHeader : String
webhookSignatureHeader =
    "X-Webhook-Signature"


{-| Optional webhook delivery identifier header (`X-Webhook-Id`) intended for
logging; deduplicate deliveries using `event_id` from the verified payload.
-}
webhookIdHeader : String
webhookIdHeader =
    "X-Webhook-Id"


{-| Default replay and future-skew tolerance window (300 seconds) for webhook
signature verification.
-}
defaultWebhookToleranceSeconds : Int
defaultWebhookToleranceSeconds =
    300


{-| Cryptographic assets supported by Paymos: 4 stablecoins (`USDT`, `USDC`,
`USD1`, `DAI`) and 1 gold-backed asset (`XAUT`).

`XAUT` is backed by physical gold and is strictly distinct from stablecoins:
`isStablecoin XAUT` is `False` and `invoiceDecimals XAUT` is `6`.
-}
type Asset
    = USDT
    | USDC
    | USD1
    | DAI
    | XAUT


{-| All 5 assets supported by Paymos in canonical order.
-}
allAssets : List Asset
allAssets =
    [ USDT, USDC, USD1, DAI, XAUT ]


{-| Convert an [`Asset`](#Asset) to its canonical uppercase wire code.
-}
assetToString : Asset -> String
assetToString asset =
    case asset of
        USDT ->
            "USDT"

        USDC ->
            "USDC"

        USD1 ->
            "USD1"

        DAI ->
            "DAI"

        XAUT ->
            "XAUT"


{-| Parse an exact uppercase wire code into an [`Asset`](#Asset).
-}
assetFromString : String -> Maybe Asset
assetFromString raw =
    case raw of
        "USDT" ->
            Just USDT

        "USDC" ->
            Just USDC

        "USD1" ->
            Just USD1

        "DAI" ->
            Just DAI

        "XAUT" ->
            Just XAUT

        _ ->
            Nothing


{-| Invoice decimal precision for a supported [`Asset`](#Asset):
`2` for the 4 stablecoins (`USDT`, `USDC`, `USD1`, `DAI`) and `6` for
gold-backed `XAUT`.
-}
invoiceDecimals : Asset -> Int
invoiceDecimals asset =
    case asset of
        USDT ->
            2

        USDC ->
            2

        USD1 ->
            2

        DAI ->
            2

        XAUT ->
            6


{-| Return `True` for the 4 supported stablecoins (`USDT`, `USDC`, `USD1`, `DAI`)
and `False` for gold-backed `XAUT`.
-}
isStablecoin : Asset -> Bool
isStablecoin asset =
    case asset of
        USDT ->
            True

        USDC ->
            True

        USD1 ->
            True

        DAI ->
            True

        XAUT ->
            False


{-| All 13 mainnet networks supported for deposits on Paymos.

11 networks support both deposits and withdrawals; `NEAR` and `SUI` are
deposit-only (`supportsWithdrawal NEAR == False`, `supportsWithdrawal SUI == False`).
-}
type Network
    = TRC20
    | ERC20
    | BEP20
    | POLYGON
    | ARBITRUM
    | OPTIMISM
    | BASE
    | TON
    | AVAX
    | SOL
    | NEAR
    | SUI
    | PLASMA


{-| All 13 mainnet deposit networks supported by Paymos.
-}
allNetworks : List Network
allNetworks =
    [ TRC20
    , ERC20
    , BEP20
    , POLYGON
    , ARBITRUM
    , OPTIMISM
    , BASE
    , TON
    , AVAX
    , SOL
    , NEAR
    , SUI
    , PLASMA
    ]


{-| The 11 mainnet networks that support withdrawals (excludes deposit-only
`NEAR` and `SUI`).
-}
withdrawalNetworks : List Network
withdrawalNetworks =
    List.filter supportsWithdrawal allNetworks


{-| Convert a [`Network`](#Network) to its canonical uppercase wire code.
-}
networkToString : Network -> String
networkToString network =
    case network of
        TRC20 ->
            "TRC20"

        ERC20 ->
            "ERC20"

        BEP20 ->
            "BEP20"

        POLYGON ->
            "POLYGON"

        ARBITRUM ->
            "ARBITRUM"

        OPTIMISM ->
            "OPTIMISM"

        BASE ->
            "BASE"

        TON ->
            "TON"

        AVAX ->
            "AVAX"

        SOL ->
            "SOL"

        NEAR ->
            "NEAR"

        SUI ->
            "SUI"

        PLASMA ->
            "PLASMA"


{-| Parse an exact uppercase wire code into a [`Network`](#Network).
-}
networkFromString : String -> Maybe Network
networkFromString raw =
    case raw of
        "TRC20" ->
            Just TRC20

        "ERC20" ->
            Just ERC20

        "BEP20" ->
            Just BEP20

        "POLYGON" ->
            Just POLYGON

        "ARBITRUM" ->
            Just ARBITRUM

        "OPTIMISM" ->
            Just OPTIMISM

        "BASE" ->
            Just BASE

        "TON" ->
            Just TON

        "AVAX" ->
            Just AVAX

        "SOL" ->
            Just SOL

        "NEAR" ->
            Just NEAR

        "SUI" ->
            Just SUI

        "PLASMA" ->
            Just PLASMA

        _ ->
            Nothing


{-| Return `True` if Paymos supports outbound withdrawals on the given
[`Network`](#Network). Returns `False` for deposit-only networks (`NEAR`, `SUI`)
and `True` for the remaining 11 mainnet networks.
-}
supportsWithdrawal : Network -> Bool
supportsWithdrawal network =
    case network of
        NEAR ->
            False

        SUI ->
            False

        _ ->
            True


{-| Validate a Paymos hosted checkout or payment URL before redirecting a payer
or rendering an external link.

Allows **only** `https://` URLs whose host is `checkout.paymos.io`,
`pay.paymos.io`, `paymos.io`, or a valid subdomain `*.paymos.io`. Rejects:

  - empty URLs or URLs exceeding 2048 characters
  - non-`https://` schemes (including `http://`, `javascript:`, uppercase `HTTPS://`)
  - any ASCII control character, whitespace, or non-ASCII character
  - embedded userinfo (`user@host`), explicit `:port`, or `#` fragments
  - unsafe raw characters in path/query (`"`, `'`, `<`, `>`, `` ` ``, `{`, `}`, `|`, `^`, `[`, `]`, `\`, `#`)
  - dot-segment path traversal (`..`, `/./`, trailing `/.`)
  - malformed `%` escapes and percent-encoded control/whitespace/non-ASCII bytes
    (`<= 0x20`, `>= 0x7F`) or encoded separators (`%2e`, `%2f`, `%25`, `%5c`)

Returns `Ok url` unchanged when valid.
-}
validateCheckoutUrl : String -> Result String String
validateCheckoutUrl rawUrl =
    if String.isEmpty rawUrl then
        Err "Checkout URL must not be empty"

    else if String.length rawUrl > 2048 then
        Err "Checkout URL exceeds maximum length of 2048 characters"

    else if hasControlOrWhitespaceOrNonAscii rawUrl then
        Err "Checkout URL must not contain control characters, whitespace, or non-ASCII characters"

    else if String.contains "\\" rawUrl then
        Err "Checkout URL must not contain backslashes"

    else if not (String.startsWith "https://" rawUrl) then
        Err "Checkout URL must use the lowercase https:// scheme"

    else
        let
            afterScheme =
                String.dropLeft 8 rawUrl

            ( authority, remainder ) =
                splitAuthorityAndRemainder afterScheme
        in
        if String.isEmpty authority then
            Err "Checkout URL is missing a host"

        else if String.contains "@" authority then
            Err "Checkout URL must not contain userinfo"

        else if String.contains ":" authority then
            Err "Checkout URL must not contain an explicit port"

        else if not (isAllowedPaymosHost authority) then
            Err "Checkout URL host must be paymos.io or a valid *.paymos.io subdomain"

        else if String.contains "#" remainder then
            Err "Checkout URL must not contain a fragment"

        else if not (allCodeUnits isSafeUrlRemainderCodeUnit remainder) then
            Err "Checkout URL contains unsafe characters in path or query"

        else if hasForbiddenDotSegments remainder then
            Err "Checkout URL contains forbidden path traversal segments"

        else if not (hasOnlySafePercentEncodings remainder) then
            Err "Checkout URL contains malformed or forbidden percent-encoded sequences"

        else
            case Url.fromString rawUrl of
                Just parsed ->
                    if
                        parsed.protocol
                            == Url.Https
                            && parsed.port_
                            == Nothing
                            && parsed.fragment
                            == Nothing
                            && String.toLower parsed.host
                            == String.toLower authority
                    then
                        Ok rawUrl

                    else
                        Err "Checkout URL failed canonical URL verification"

                Nothing ->
                    Err "Checkout URL is not a valid URL"


{-| Validate a resource path identifier (such as an invoice ID, withdrawal ID,
refund ID, payment channel ID, or deposit ID) before interpolating it into a
`/v1/...` route.

Allows strictly RFC 3986 unreserved characters `[A-Za-z0-9._~-]` up to 128
characters and rejects empty strings, `"."`, and `".."` traversal segments.
Returns `Ok id` unchanged when valid.
-}
validatePathId : String -> Result String String
validatePathId rawId =
    if String.isEmpty rawId then
        Err "Path identifier must not be empty"

    else if String.length rawId > 128 then
        Err "Path identifier exceeds maximum length of 128 characters"

    else if rawId == "." || String.contains ".." rawId then
        Err "Path identifier must not contain path traversal segments"

    else if not (allCodeUnits isUnreservedPathIdCodeUnit rawId) then
        Err "Path identifier must contain only RFC 3986 unreserved characters [A-Za-z0-9._~-]"

    else
        Ok rawId


{-| Typed classification of HTTP error status codes defined by the Paymos
Merchant API v1 contract. See [Error Codes](https://paymos.io/docs/errors/codes).
-}
type ErrorKind
    = Validation
    | Authentication
    | Permission
    | NotFound
    | Conflict
    | Gone
    | RateLimit
    | Server
    | Unavailable
    | Other Int


{-| Map an HTTP status code to its canonical [`ErrorKind`](#ErrorKind) per the
Paymos Merchant API v1 contract (`400`, `401`, `403`, `404`, `409`, `410`,
`429`, `500`, `503`).
-}
errorKindFromStatus : Int -> ErrorKind
errorKindFromStatus status =
    case status of
        400 ->
            Validation

        401 ->
            Authentication

        403 ->
            Permission

        404 ->
            NotFound

        409 ->
            Conflict

        410 ->
            Gone

        429 ->
            RateLimit

        500 ->
            Server

        503 ->
            Unavailable

        code ->
            Other code


{-| Return the canonical snake_case contract identifier for an
[`ErrorKind`](#ErrorKind).
-}
errorKindToCode : ErrorKind -> String
errorKindToCode kind =
    case kind of
        Validation ->
            "validation"

        Authentication ->
            "authentication"

        Permission ->
            "permission"

        NotFound ->
            "not_found"

        Conflict ->
            "conflict"

        Gone ->
            "gone"

        RateLimit ->
            "rate_limit"

        Server ->
            "server"

        Unavailable ->
            "unavailable"

        Other code ->
            "http_" ++ String.fromInt code



-- INTERNAL HELPERS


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


hasControlOrWhitespaceOrNonAscii : String -> Bool
hasControlOrWhitespaceOrNonAscii str =
    not (allCodeUnits (\code -> code > 0x20 && code < 0x7F) str)


isUnreservedPathIdCodeUnit : Int -> Bool
isUnreservedPathIdCodeUnit code =
    (code >= 0x41 && code <= 0x5A)
        || (code >= 0x61 && code <= 0x7A)
        || (code >= 0x30 && code <= 0x39)
        || code
        == 0x2D
        || code
        == 0x2E
        || code
        == 0x5F
        || code
        == 0x7E


isSafeUrlRemainderCodeUnit : Int -> Bool
isSafeUrlRemainderCodeUnit code =
    code
        > 0x20
        && code
        < 0x7F
        && (isUnreservedPathIdCodeUnit code
                || code
                == 0x2F
                || code
                == 0x3F
                || code
                == 0x26
                || code
                == 0x3D
                || code
                == 0x3A
                || code
                == 0x2B
                || code
                == 0x2C
                || code
                == 0x40
                || code
                == 0x21
                || code
                == 0x24
                || code
                == 0x28
                || code
                == 0x29
                || code
                == 0x2A
                || code
                == 0x3B
                || code
                == 0x25
           )


splitAuthorityAndRemainder : String -> ( String, String )
splitAuthorityAndRemainder afterScheme =
    let
        delimiterIndices =
            List.concat
                [ String.indexes "/" afterScheme
                , String.indexes "?" afterScheme
                , String.indexes "#" afterScheme
                ]
    in
    case List.minimum delimiterIndices of
        Just idx ->
            ( String.left idx afterScheme, String.dropLeft idx afterScheme )

        Nothing ->
            ( afterScheme, "" )


isAllowedPaymosHost : String -> Bool
isAllowedPaymosHost rawHost =
    let
        host =
            String.toLower rawHost
    in
    if String.length host > 253 then
        False

    else if host == "paymos.io" || String.endsWith ".paymos.io" host then
        let
            labels =
                String.split "." host
        in
        List.length labels >= 2 && List.all isValidDnsLabel labels

    else
        False


isValidDnsLabel : String -> Bool
isValidDnsLabel label =
    let
        len =
            String.length label
    in
    len
        >= 1
        && len
        <= 63
        && not (String.startsWith "-" label)
        && not (String.endsWith "-" label)
        && allCodeUnits isDnsLabelCodeUnit label


isDnsLabelCodeUnit : Int -> Bool
isDnsLabelCodeUnit code =
    (code >= 0x61 && code <= 0x7A)
        || (code >= 0x30 && code <= 0x39)
        || code
        == 0x2D


hasForbiddenDotSegments : String -> Bool
hasForbiddenDotSegments remainder =
    let
        pathPart =
            case String.indexes "?" remainder of
                idx :: _ ->
                    String.left idx remainder

                [] ->
                    remainder
    in
    String.contains ".." remainder
        || String.contains "/./" pathPart
        || String.endsWith "/." pathPart
        || pathPart
        == "/."


hasOnlySafePercentEncodings : String -> Bool
hasOnlySafePercentEncodings str =
    checkPercentLoop 0 (String.length str) str


checkPercentLoop : Int -> Int -> String -> Bool
checkPercentLoop idx len str =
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
                        checkPercentLoop (idx + 3) len str

                _ ->
                    False

    else
        checkPercentLoop (idx + 1) len str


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
