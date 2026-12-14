module PaymosTest exposing (suite)

import Expect
import Json.Decode as Decode
import Paymos
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Paymos domain constants, types, validators, and error kinds"
        [ describe "canonical constants"
            [ test "single shared API base URL for Production and Sandbox" <|
                \_ ->
                    Expect.equal "https://api.paymos.io" Paymos.apiBaseUrl
            , test "hosted checkout base URL" <|
                \_ ->
                    Expect.equal "https://checkout.paymos.io" Paymos.checkoutBaseUrl
            , test "dashboard base URL" <|
                \_ ->
                    Expect.equal "https://app.paymos.io" Paymos.dashboardBaseUrl
            , test "canonical header names" <|
                \_ ->
                    Expect.equal
                        ( "X-Request-Timestamp", "X-Webhook-Signature", "X-Webhook-Id" )
                        ( Paymos.requestTimestampHeader, Paymos.webhookSignatureHeader, Paymos.webhookIdHeader )
            , test "default webhook tolerance is 300 seconds" <|
                \_ ->
                    Expect.equal 300 Paymos.defaultWebhookToleranceSeconds
            ]
        , describe "Asset catalog (4 stablecoins + 1 gold-backed XAUT)"
            [ test "exactly 5 supported assets" <|
                \_ ->
                    Expect.equal 5 (List.length Paymos.allAssets)
            , test "exactly 4 stablecoins and XAUT is strictly not a stablecoin" <|
                \_ ->
                    let
                        stablecoins =
                            List.filter Paymos.isStablecoin Paymos.allAssets
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ Paymos.USDT, Paymos.USDC, Paymos.USD1, Paymos.DAI ] stablecoins
                        , \_ -> Expect.equal False (Paymos.isStablecoin Paymos.XAUT)
                        ]
                        ()
            , test "invoiceDecimals returns 2 for stablecoins and 6 for XAUT" <|
                \_ ->
                    Expect.equal
                        [ ( Paymos.USDT, 2 )
                        , ( Paymos.USDC, 2 )
                        , ( Paymos.USD1, 2 )
                        , ( Paymos.DAI, 2 )
                        , ( Paymos.XAUT, 6 )
                        ]
                        (List.map (\a -> ( a, Paymos.invoiceDecimals a )) Paymos.allAssets)
            , test "assetToString and assetFromString round-trip strictly" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (List.map Just Paymos.allAssets)
                                (List.map (Paymos.assetToString >> Paymos.assetFromString) Paymos.allAssets)
                        , \_ -> Expect.equal Nothing (Paymos.assetFromString "usdt")
                        , \_ -> Expect.equal Nothing (Paymos.assetFromString "BTC")
                        , \_ -> Expect.equal Nothing (Paymos.assetFromString " USDT ")
                        ]
                        ()
            ]
        , describe "Network catalog (13 deposit networks, 11 withdrawal networks)"
            [ test "exactly 13 deposit networks and 11 withdrawal networks" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal 13 (List.length Paymos.allNetworks)
                        , \_ -> Expect.equal 11 (List.length Paymos.withdrawalNetworks)
                        ]
                        ()
            , test "NEAR and SUI are deposit-only; remaining 11 support withdrawals" <|
                \_ ->
                    let
                        depositOnly =
                            List.filter (Paymos.supportsWithdrawal >> not) Paymos.allNetworks
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ Paymos.NEAR, Paymos.SUI ] depositOnly
                        , \_ -> Expect.equal False (Paymos.supportsWithdrawal Paymos.NEAR)
                        , \_ -> Expect.equal False (Paymos.supportsWithdrawal Paymos.SUI)
                        , \_ -> Expect.equal True (Paymos.supportsWithdrawal Paymos.TRC20)
                        , \_ -> Expect.equal True (Paymos.supportsWithdrawal Paymos.ERC20)
                        , \_ -> Expect.equal True (Paymos.supportsWithdrawal Paymos.TON)
                        , \_ -> Expect.equal True (Paymos.supportsWithdrawal Paymos.PLASMA)
                        ]
                        ()
            , test "networkToString and networkFromString round-trip strictly" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (List.map Just Paymos.allNetworks)
                                (List.map (Paymos.networkToString >> Paymos.networkFromString) Paymos.allNetworks)
                        , \_ -> Expect.equal Nothing (Paymos.networkFromString "trc20")
                        , \_ -> Expect.equal Nothing (Paymos.networkFromString "BTC")
                        ]
                        ()
            ]
        , describe "validateCheckoutUrl"
            [ test "accepts checkout.paymos.io, pay.paymos.io, paymos.io, and *.paymos.io" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok "https://checkout.paymos.io/invoice/inv_74BPZFhr9qy9Uz2fbRkdJX")
                                (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_74BPZFhr9qy9Uz2fbRkdJX")
                        , \_ ->
                            Expect.equal
                                (Ok "https://pay.paymos.io/i/inv_prod_1")
                                (Paymos.validateCheckoutUrl "https://pay.paymos.io/i/inv_prod_1")
                        , \_ ->
                            Expect.equal
                                (Ok "https://paymos.io")
                                (Paymos.validateCheckoutUrl "https://paymos.io")
                        , \_ ->
                            Expect.equal
                                (Ok "https://paymos.io/docs/overview")
                                (Paymos.validateCheckoutUrl "https://paymos.io/docs/overview")
                        , \_ ->
                            Expect.equal
                                (Ok "https://eu.checkout.paymos.io/invoice/inv_1")
                                (Paymos.validateCheckoutUrl "https://eu.checkout.paymos.io/invoice/inv_1")
                        ]
                        ()
            , test "rejects non-HTTPS schemes and uppercase scheme" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validateCheckoutUrl "http://checkout.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "HTTPS://checkout.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "javascript:alert(1)")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "//checkout.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "")
                        ]
                        ()
            , test "rejects foreign domains and lookalike suffixes" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validateCheckoutUrl "https://evil.example/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://evilpaymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://paymos.io.evil.example/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io./invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://-bad.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://bad-.paymos.io/invoice/inv_1")
                        ]
                        ()
            , test "rejects userinfo and explicit ports" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validateCheckoutUrl "https://user@checkout.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io@evil.example/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io:443/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io:8443/invoice/inv_1")
                        ]
                        ()
            , test "rejects path traversal, encoded traversal/slashes, double encoding, and backslashes" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/../admin")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/%2e%2e/admin")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/%2E%2E/admin")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/%2fadmin")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/%2Fadmin")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/%252e%252e")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/%5cadmin")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io\\@evil.example")
                        ]
                        ()
            , test "rejects fragments, encoded controls, malformed %, unsafe raw chars, and /./ dot segments (H3)" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1#frag")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1%0d%0a")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1%00")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1%20")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1%7f")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1%GG")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1%2")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/\"onclick=alert(1)")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/'onclick=alert(1)")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/<script>")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/{x}")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/./inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/.")
                        ]
                        ()
            , test "rejects control characters, whitespace, and oversized URLs" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validateCheckoutUrl " https://checkout.paymos.io/invoice/inv_1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1 ")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv 1")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1\n")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl "https://checkout.paymos.io/invoice/inv_1\u{0000}")
                        , \_ -> Expect.err (Paymos.validateCheckoutUrl ("https://checkout.paymos.io/invoice/" ++ String.repeat 2040 "a"))
                        ]
                        ()
            ]
        , describe "validatePathId"
            [ test "accepts canonical Paymos IDs and UUIDs" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal (Ok "inv_74BPZFhr9qy9Uz2fbRkdJX") (Paymos.validatePathId "inv_74BPZFhr9qy9Uz2fbRkdJX")
                        , \_ -> Expect.equal (Ok "wdr_1") (Paymos.validatePathId "wdr_1")
                        , \_ -> Expect.equal (Ok "550e8400-e29b-41d4-a716-446655440000") (Paymos.validatePathId "550e8400-e29b-41d4-a716-446655440000")
                        , \_ -> Expect.equal (Ok "id~1.2_a-b") (Paymos.validatePathId "id~1.2_a-b")
                        , \_ -> Expect.equal (Ok (String.repeat 128 "a")) (Paymos.validatePathId (String.repeat 128 "a"))
                        ]
                        ()
            , test "rejects non-unreserved chars, traversal, delimiters, whitespace, control chars, non-ASCII, and > 128 chars (M1)" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Paymos.validatePathId "")
                        , \_ -> Expect.err (Paymos.validatePathId ".")
                        , \_ -> Expect.err (Paymos.validatePathId "..")
                        , \_ -> Expect.err (Paymos.validatePathId "inv..1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv/1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv\\1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv%2F1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv?x=1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv#frag")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1;admin=1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1\"<script>")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1{x}")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1[0]")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1'")
                        , \_ -> Expect.err (Paymos.validatePathId "inv 1")
                        , \_ -> Expect.err (Paymos.validatePathId " inv_1")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1\r\n")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_1\u{0000}")
                        , \_ -> Expect.err (Paymos.validatePathId "inv_é")
                        , \_ -> Expect.err (Paymos.validatePathId (String.repeat 129 "a"))
                        ]
                        ()
            , test "rejects leading and trailing lone low/high UTF-16 surrogates without hanging or crashing (R2-H1)" <|
                \_ ->
                    case
                        ( Decode.decodeString Decode.string "\"\\udc00\""
                        , Decode.decodeString Decode.string "\"\\ud800\""
                        )
                    of
                        ( Ok loneLow, Ok loneHigh ) ->
                            Expect.all
                                [ \_ -> Expect.err (Paymos.validatePathId loneLow)
                                , \_ -> Expect.err (Paymos.validatePathId (loneLow ++ "inv_1"))
                                , \_ -> Expect.err (Paymos.validatePathId ("inv_1" ++ loneLow))
                                , \_ -> Expect.err (Paymos.validatePathId loneHigh)
                                , \_ -> Expect.err (Paymos.validatePathId ("inv_1" ++ loneHigh))
                                , \_ -> Expect.err (Paymos.validateCheckoutUrl loneLow)
                                , \_ -> Expect.err (Paymos.validateCheckoutUrl ("https://checkout.paymos.io/invoice/" ++ loneLow))
                                , \_ -> Expect.err (Paymos.validateCheckoutUrl ("https://" ++ loneLow ++ ".paymos.io/invoice/inv_1"))
                                , \_ -> Expect.err (Paymos.validateCheckoutUrl ("https://checkout.paymos.io/invoice/" ++ loneHigh))
                                ]
                                ()

                        _ ->
                            Expect.fail "Failed to construct lone surrogate test strings"
            ]
        , describe "ErrorKind status mapping (contract.json)"
            [ test "maps all 9 contract status codes and unknown statuses accurately" <|
                \_ ->
                    let
                        cases =
                            [ ( 400, Paymos.Validation, "validation" )
                            , ( 401, Paymos.Authentication, "authentication" )
                            , ( 403, Paymos.Permission, "permission" )
                            , ( 404, Paymos.NotFound, "not_found" )
                            , ( 409, Paymos.Conflict, "conflict" )
                            , ( 410, Paymos.Gone, "gone" )
                            , ( 429, Paymos.RateLimit, "rate_limit" )
                            , ( 500, Paymos.Server, "server" )
                            , ( 503, Paymos.Unavailable, "unavailable" )
                            , ( 418, Paymos.Other 418, "http_418" )
                            ]
                    in
                    Expect.equal
                        (List.map (\( _, k, c ) -> ( k, c )) cases)
                        (List.map
                            (\( s, _, _ ) ->
                                let
                                    k =
                                        Paymos.errorKindFromStatus s
                                in
                                ( k, Paymos.errorKindToCode k )
                            )
                            cases
                        )
            ]
        ]
