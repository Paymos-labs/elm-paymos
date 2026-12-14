module CanonicalTest exposing (suite)

import Expect
import Json.Decode as Decode
import Paymos.Canonical as Canonical
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Paymos.Canonical cryptography, RFC 3986, and request signing conformance"
        [ describe "FIPS 180-4 SHA-256 vectors"
            [ test "empty string" <|
                \_ ->
                    Expect.equal
                        "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                        (Canonical.sha256Hex "")
            , test "NIST 'abc'" <|
                \_ ->
                    Expect.equal
                        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                        (Canonical.sha256Hex "abc")
            , test "NIST 2-block 56-byte message" <|
                \_ ->
                    Expect.equal
                        "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
                        (Canonical.sha256Hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
            , test "55-byte, 56-byte, 64-byte, and 128-byte block boundaries" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318"
                                (Canonical.sha256Hex (String.repeat 55 "a"))
                        , \_ ->
                            Expect.equal
                                "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a"
                                (Canonical.sha256Hex (String.repeat 56 "a"))
                        , \_ ->
                            Expect.equal
                                "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"
                                (Canonical.sha256Hex (String.repeat 64 "a"))
                        , \_ ->
                            Expect.equal
                                "6836cf13bac400e9105071cd6af47084dfacad4e5e302c94bfed24e013afb73e"
                                (Canonical.sha256Hex (String.repeat 128 "a"))
                        ]
                        ()
            , test "multi-byte UTF-8 (Cyrillic, CJK, astral emojis)" <|
                \_ ->
                    Expect.equal
                        "2d6f513f5c79e596a370709a0a3814020e3ee6bf94dd546314803a31b85787da"
                        (Canonical.sha256Hex "Привет 中文 🚀😀")
            ]
        , describe "RFC 2104 / RFC 4231 HMAC-SHA256 and RFC 4648 Base64"
            [ test "RFC 4231 Test Case 2 (Jefe)" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
                                (Canonical.hmacSha256Hex "Jefe" "what do ya want for nothing?")
                        , \_ ->
                            Expect.equal
                                "W9zBRr9gdU5qBCQmCJV1x1oAPwidJzmDnexYuWTsOEM="
                                (Canonical.hmacSha256Base64 "Jefe" "what do ya want for nothing?")
                        ]
                        ()
            , test "keys at and above 64-byte block size (64-byte, 65-byte, and 131-byte keys)" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                "87b7c84805e4e96277d07b737f641ba1c2e1f19f24eea56963b571db0fa6e236"
                                (Canonical.hmacSha256Hex (String.repeat 64 "k") "boundary-key-64")
                        , \_ ->
                            Expect.equal
                                "h7fISAXk6WJ30Htzf2QbocLh8Z8k7qVpY7Vx2w+m4jY="
                                (Canonical.hmacSha256Base64 (String.repeat 64 "k") "boundary-key-64")
                        , \_ ->
                            Expect.equal
                                "54676284116b358d15f01b16f7c8dec3f0398e9c076a7ddcbc37c89446232ebd"
                                (Canonical.hmacSha256Hex (String.repeat 65 "k") "boundary-key-65")
                        , \_ ->
                            Expect.equal
                                "VGdihBFrNY0V8BsW98jew/A5jpwHan3cvDfIlEYjLr0="
                                (Canonical.hmacSha256Base64 (String.repeat 65 "k") "boundary-key-65")
                        , \_ ->
                            Expect.equal
                                "70e4b005732fa7ff79392aa24fb240159b925dbc9f1398420c0f45e6763dcf14"
                                (Canonical.hmacSha256Hex (String.repeat 131 "k") "Test Using Larger Than Block-Size Key - Hash Key First")
                        , \_ ->
                            Expect.equal
                                "cOSwBXMvp/95OSqiT7JAFZuSXbyfE5hCDA9F5nY9zxQ="
                                (Canonical.hmacSha256Base64 (String.repeat 131 "k") "Test Using Larger Than Block-Size Key - Hash Key First")
                        ]
                        ()
            , test "multi-byte UTF-8 key and message + empty key/message" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                "614f4c14c4022bd7aa84c6779403be2c0006c03d9b6991c9ce2c9659c0b573fd"
                                (Canonical.hmacSha256Hex "ключ🔑" "данные中文🚀")
                        , \_ ->
                            Expect.equal
                                "YU9MFMQCK9eqhMZ3lAO+LAAGwD2baZHJziyWWcC1c/0="
                                (Canonical.hmacSha256Base64 "ключ🔑" "данные中文🚀")
                        , \_ ->
                            Expect.equal
                                "b613679a0814d9ec772f95d778c35fc5ff1697c493715653c6c712144292c5ad"
                                (Canonical.hmacSha256Hex "" "")
                        , \_ ->
                            Expect.equal
                                "thNnmggU2ex3L5XXeMNfxf8Wl8STcVZTxscSFEKSxa0="
                                (Canonical.hmacSha256Base64 "" "")
                        ]
                        ()
            ]
        , describe "RFC 3986 encoding, canonicalQuery, and constantTimeEqual"
            [ test "leaves unreserved characters intact and percent-encodes reserved + UTF-8 in uppercase" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                "ABCxyz0123-._~"
                                (Canonical.encodeRfc3986 "ABCxyz0123-._~")
                        , \_ ->
                            Expect.equal
                                "prj%2Fa"
                                (Canonical.encodeRfc3986 "prj/a")
                        , \_ ->
                            Expect.equal
                                "%20%21%2A%27%28%29%3B%3A%40%26%3D%2B%24%2C%2F%3F%23%5B%5D"
                                (Canonical.encodeRfc3986 " !*'();:@&=+$,/?#[]")
                        , \_ ->
                            Expect.equal
                                "%F0%9F%98%80"
                                (Canonical.encodeRfc3986 "😀")
                        ]
                        ()
            , test "canonicalQuery returns empty string for [] and sorts keys + repeated values" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal "" (Canonical.canonicalQuery [])
                        , \_ ->
                            Expect.equal
                                "?limit=50&project_id=prj%2Fa&status=paid&status=paid_over"
                                (Canonical.canonicalQuery
                                    [ ( "status", "paid_over" )
                                    , ( "project_id", "prj/a" )
                                    , ( "limit", "50" )
                                    , ( "status", "paid" )
                                    ]
                                )
                        ]
                        ()
            , test "constantTimeEqual compares UTF-16 code units accurately" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal True (Canonical.constantTimeEqual "abc123" "abc123")
                        , \_ -> Expect.equal False (Canonical.constantTimeEqual "abc123" "abc124")
                        , \_ -> Expect.equal False (Canonical.constantTimeEqual "abc123" "abc12")
                        , \_ -> Expect.equal False (Canonical.constantTimeEqual "abc12" "abc123")
                        , \_ -> Expect.equal True (Canonical.constantTimeEqual "" "")
                        ]
                        ()
            , test "lone UTF-16 surrogates never collide in constantTimeEqual and preserve following chars in UTF-8 (M4)" <|
                \_ ->
                    case
                        ( Decode.decodeString Decode.string "\"\\ud800\""
                        , Decode.decodeString Decode.string "\"\\ud801\""
                        )
                    of
                        ( Ok s1, Ok s2 ) ->
                            Expect.all
                                [ \_ -> Expect.equal False (Canonical.constantTimeEqual s1 s2)
                                , \_ -> Expect.equal True (Canonical.constantTimeEqual s1 s1)
                                , \_ -> Expect.equal "%EF%BF%BDA" (Canonical.encodeRfc3986 (s1 ++ "A"))
                                , \_ ->
                                    Expect.equal
                                        "1b6d8a78363cf390895eba876b9fefb99d73506bb40fe31c4efeb2b58f7fe1fc"
                                        (Canonical.sha256Hex (s1 ++ "A"))
                                ]
                                ()

                        _ ->
                            Expect.fail "Failed to construct lone surrogate test strings via Json.Decode"
            ]
        , describe "Paymos SDK Conformance Vectors — Request Signing (3/3)"
            [ test "conformance vector 1/20: post_signing" <|
                \_ ->
                    Expect.equal
                        (Ok
                            { authorization = "HMAC-SHA256 pk_test_key:AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak="
                            , timestamp = "1700000000"
                            , signature = "AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak="
                            , bodyHash = "e9eb495accbce2a0e95bbe079b9f9e42ccae20371c1516e3ed3036d2a787cf53"
                            }
                        )
                        (Canonical.signRequest
                            { apiKey = "pk_test_key"
                            , apiSecret = "sk_test_secret"
                            , timestamp = "1700000000"
                            , method = "POST"
                            , path = "/v1/invoices"
                            , query = []
                            , body = "{\"amount\":\"10.00\"}"
                            }
                        )
            , test "conformance vector 2/20: post_empty_body_signing (empty bodyHash, never sha256(\"\"))" <|
                \_ ->
                    Expect.equal
                        (Ok
                            { authorization = "HMAC-SHA256 pk_test_key:3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8="
                            , timestamp = "1700000000"
                            , signature = "3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8="
                            , bodyHash = ""
                            }
                        )
                        (Canonical.signRequest
                            { apiKey = "pk_test_key"
                            , apiSecret = "sk_test_secret"
                            , timestamp = "1700000000"
                            , method = "POST"
                            , path = "/v1/invoices/inv_74BPZFhr9qy9Uz2fbRkdJX/cancel"
                            , query = []
                            , body = ""
                            }
                        )
            , test "conformance vector 3/20: get_query_signing (sorted RFC 3986 query + lowercase method uppercased)" <|
                \_ ->
                    Expect.equal
                        (Ok
                            { authorization = "HMAC-SHA256 pk_test_key:O8M5GGSzzJAgj5w1jDViIWS4njJvohvnZi7+twuG+e0="
                            , timestamp = "1700000000"
                            , signature = "O8M5GGSzzJAgj5w1jDViIWS4njJvohvnZi7+twuG+e0="
                            , bodyHash = ""
                            }
                        )
                        (Canonical.signRequest
                            { apiKey = "pk_test_key"
                            , apiSecret = "sk_test_secret"
                            , timestamp = "1700000000"
                            , method = "get"
                            , path = "/v1/invoices"
                            , query =
                                [ ( "status", "paid_over" )
                                , ( "project_id", "prj/a" )
                                , ( "limit", "50" )
                                , ( "status", "paid" )
                                ]
                            , body = ""
                            }
                        )
            ]
        , describe "signRequest adversarial input hardening"
            [ test "rejects invalid apiKey (empty, colon, space, CR, LF, NUL)" <|
                \_ ->
                    let
                        withKey k =
                            Canonical.signRequest
                                { apiKey = k
                                , apiSecret = "sk_test_secret"
                                , timestamp = "1700000000"
                                , method = "GET"
                                , path = "/v1/time"
                                , query = []
                                , body = ""
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.err (withKey "")
                        , \_ -> Expect.err (withKey "pk_test:evil")
                        , \_ -> Expect.err (withKey "pk_test key")
                        , \_ -> Expect.err (withKey "pk_test\r\n")
                        , \_ -> Expect.err (withKey "pk_test\u{0000}")
                        ]
                        ()
            , test "rejects invalid apiSecret, timestamp, method, path, and query params" <|
                \_ ->
                    let
                        base =
                            { apiKey = "pk_test_key"
                            , apiSecret = "sk_test_secret"
                            , timestamp = "1700000000"
                            , method = "GET"
                            , path = "/v1/time"
                            , query = []
                            , body = ""
                            }
                    in
                    Expect.all
                        [ \_ -> Expect.err (Canonical.signRequest { base | apiSecret = "" })
                        , \_ -> Expect.err (Canonical.signRequest { base | apiSecret = "sk_test\nsecret" })
                        , \_ -> Expect.err (Canonical.signRequest { base | apiSecret = "sk_test\u{0000}secret" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "-1700000000" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "1700000000\n" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = String.repeat 20 "1" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "00" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "01700000000" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "253402300800" })
                        , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "9007199254740993" })
                        , \_ -> Expect.ok (Canonical.signRequest { base | timestamp = "0" })
                        , \_ -> Expect.ok (Canonical.signRequest { base | timestamp = "253402300799" })
                        , \_ -> Expect.err (Canonical.signRequest { base | method = "" })
                        , \_ -> Expect.err (Canonical.signRequest { base | method = "GET\nPOST" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "v1/time" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "//v1/time" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1//time" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/./time" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/time/." })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%2e%2e/balances" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%2f/balances" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%252e" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%5c" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%GG" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%00" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%0d%0a" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%20" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%7f" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%80" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/%ff" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/time?a=1" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/time#frag" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/time\n/v1/balances" })
                        , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/invoices/../balances" })
                        , \_ -> Expect.err (Canonical.signRequest { base | query = [ ( "", "1" ) ] })
                        , \_ -> Expect.err (Canonical.signRequest { base | query = [ ( "a", "1\n2" ) ] })
                        ]
                        ()
            , test "rejects leading and trailing lone low/high UTF-16 surrogates in apiKey, timestamp, method, and path (R2-H1)" <|
                \_ ->
                    let
                        base =
                            { apiKey = "pk_test_key"
                            , apiSecret = "sk_test_secret"
                            , timestamp = "1700000000"
                            , method = "GET"
                            , path = "/v1/time"
                            , query = []
                            , body = ""
                            }
                    in
                    case
                        ( Decode.decodeString Decode.string "\"\\udc00\""
                        , Decode.decodeString Decode.string "\"\\ud800\""
                        )
                    of
                        ( Ok loneLow, Ok loneHigh ) ->
                            Expect.all
                                [ \_ -> Expect.err (Canonical.signRequest { base | apiKey = loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | apiKey = "pk_test" ++ loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | timestamp = loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | timestamp = "170000000" ++ loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | method = loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | method = "GET" ++ loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | path = loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/time" ++ loneLow })
                                , \_ -> Expect.err (Canonical.signRequest { base | path = "/v1/time" ++ loneHigh })
                                ]
                                ()

                        _ ->
                            Expect.fail "Failed to construct lone surrogate test strings"
            ]
        ]
