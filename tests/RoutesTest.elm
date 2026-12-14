module RoutesTest exposing (suite)

import Expect
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Paymos
import Paymos.Canonical as Canonical
import Paymos.Routes as Routes
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Paymos.Routes canonical paths, encoders, decoders, and RFC 9457 ProblemDetails"
        [ describe "Canonical /v1/... and /v1/sandbox/... routes"
            [ test "static collection and system routes match contract.json exactly" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal "/v1/time" Routes.timePath
                        , \_ -> Expect.equal "/v1/invoices" Routes.invoicesPath
                        , \_ -> Expect.equal "/v1/withdrawals" Routes.withdrawalsPath
                        , \_ -> Expect.equal "/v1/refunds" Routes.refundsPath
                        , \_ -> Expect.equal "/v1/balances" Routes.balancesPath
                        , \_ -> Expect.equal "/v1/payment-channels" Routes.paymentChannelsPath
                        , \_ -> Expect.equal "/v1/payment-channel-deposits" Routes.paymentChannelDepositsPath
                        ]
                        ()
            , test "parameterized resource and sandbox simulation routes match contract.json exactly" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal (Ok "/v1/invoices/inv_1") (Routes.invoicePath "inv_1")
                        , \_ -> Expect.equal (Ok "/v1/invoices/inv_1/cancel") (Routes.invoiceCancelPath "inv_1")
                        , \_ -> Expect.equal (Ok "/v1/invoices/inv_1/confirm-payment") (Routes.invoiceConfirmPaymentPath "inv_1")
                        , \_ -> Expect.equal (Ok "/v1/sandbox/invoices/inv_1/simulate-payment") (Routes.sandboxSimulateInvoicePaymentPath "inv_1")
                        , \_ -> Expect.equal (Ok "/v1/withdrawals/wdr_1") (Routes.withdrawalPath "wdr_1")
                        , \_ -> Expect.equal (Ok "/v1/withdrawals/wdr_1/cancel") (Routes.withdrawalCancelPath "wdr_1")
                        , \_ -> Expect.equal (Ok "/v1/sandbox/withdrawals/wdr_1/simulate-completion") (Routes.sandboxSimulateWithdrawalCompletionPath "wdr_1")
                        , \_ -> Expect.equal (Ok "/v1/refunds/wdr_2") (Routes.refundPath "wdr_2")
                        , \_ -> Expect.equal (Ok "/v1/sandbox/refunds/wdr_2/simulate") (Routes.sandboxSimulateRefundPath "wdr_2")
                        , \_ -> Expect.equal (Ok "/v1/payment-channels/pch_1") (Routes.paymentChannelPath "pch_1")
                        , \_ -> Expect.equal (Ok "/v1/payment-channels/pch_1/block") (Routes.paymentChannelBlockPath "pch_1")
                        , \_ -> Expect.equal (Ok "/v1/payment-channels/pch_1/unblock") (Routes.paymentChannelUnblockPath "pch_1")
                        , \_ -> Expect.equal (Ok "/v1/sandbox/payment-channels/pch_1/simulate-deposit") (Routes.sandboxSimulatePaymentChannelDepositPath "pch_1")
                        , \_ -> Expect.equal (Ok "/v1/payment-channel-deposits/pcd_1") (Routes.paymentChannelDepositPath "pcd_1")
                        ]
                        ()
            , test "parameterized routes reject path traversal and delimiter smuggling" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.err (Routes.invoicePath "../balances")
                        , \_ -> Expect.err (Routes.withdrawalCancelPath "wdr_1/extra")
                        , \_ -> Expect.err (Routes.refundPath "wdr_2?admin=1")
                        , \_ -> Expect.err (Routes.paymentChannelPath "")
                        , \_ -> Expect.err (Routes.sandboxSimulateRefundPath "wdr%2F1")
                        ]
                        ()
            , test "endpointUrl targets https://api.paymos.io and prevents authority hijacking / SSRF (H4)" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok "https://api.paymos.io/v1/invoices?limit=50&project_id=prj%2Fa&status=paid&status=paid_over")
                                (Routes.endpointUrl
                                    Routes.invoicesPath
                                    [ ( "status", "paid_over" )
                                    , ( "project_id", "prj/a" )
                                    , ( "limit", "50" )
                                    , ( "status", "paid" )
                                    ]
                                )
                        , \_ -> Expect.err (Routes.endpointUrl "@evil.com/v1/time" [])
                        , \_ -> Expect.err (Routes.endpointUrl ".evil.com/v1/time" [])
                        , \_ -> Expect.err (Routes.endpointUrl ":8443/v1/time" [])
                        , \_ -> Expect.err (Routes.endpointUrl "//evil.com/v1/time" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/./time" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/time/." [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/../admin" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/%2e%2e/admin" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/%0d%0a" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/time?a=1" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/time#frag" [])
                        , \_ -> Expect.err (Routes.endpointUrl "/v1/time" [ ( "", "1" ) ])
                        ]
                        ()
            , test "endpointUrl rejects leading and trailing lone low/high UTF-16 surrogates without hanging (R2-H1)" <|
                \_ ->
                    case
                        ( Decode.decodeString Decode.string "\"\\udc00\""
                        , Decode.decodeString Decode.string "\"\\ud800\""
                        )
                    of
                        ( Ok loneLow, Ok loneHigh ) ->
                            Expect.all
                                [ \_ -> Expect.err (Routes.endpointUrl loneLow [])
                                , \_ -> Expect.err (Routes.endpointUrl (loneLow ++ "/v1/time") [])
                                , \_ -> Expect.err (Routes.endpointUrl ("/v1/time" ++ loneLow) [])
                                , \_ -> Expect.err (Routes.endpointUrl ("/v1/time" ++ loneHigh) [])
                                ]
                                ()

                        _ ->
                            Expect.fail "Failed to construct lone surrogate test strings"
            , test "signedHttpHeaders produces Authorization and X-Request-Timestamp headers" <|
                \_ ->
                    case
                        Canonical.signRequest
                            { apiKey = "pk_test_key"
                            , apiSecret = "sk_test_secret"
                            , timestamp = "1700000000"
                            , method = "GET"
                            , path = Routes.timePath
                            , query = []
                            , body = ""
                            }
                    of
                        Err err ->
                            Expect.fail err

                        Ok signed ->
                            Expect.equal
                                [ Http.header "Authorization" signed.authorization
                                , Http.header "X-Request-Timestamp" "1700000000"
                                ]
                                (Routes.signedHttpHeaders signed)
            ]
        , describe "Refunds contract (full & overpayment, forbidden fields, wire decoder)"
            [ test "encodes full and overpayment refunds with exact contract keys" <|
                \_ ->
                    let
                        fullRes =
                            Routes.encodeCreateRefund
                                { invoiceId = "inv_74BPZFhr9qy9Uz2fbRkdJX"
                                , mode = Routes.FullRefund
                                , externalOrderId = "refund-order-1"
                                }
                                |> Result.map (Encode.encode 0)

                        overpayRes =
                            Routes.encodeCreateRefund
                                { invoiceId = "inv_74BPZFhr9qy9Uz2fbRkdJX"
                                , mode = Routes.OverpaymentRefund
                                , externalOrderId = "refund-order-2"
                                }
                                |> Result.map (Encode.encode 0)
                    in
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok "{\"invoice_id\":\"inv_74BPZFhr9qy9Uz2fbRkdJX\",\"mode\":\"full\",\"external_order_id\":\"refund-order-1\"}")
                                fullRes
                        , \_ ->
                            Expect.equal
                                (Ok "{\"invoice_id\":\"inv_74BPZFhr9qy9Uz2fbRkdJX\",\"mode\":\"overpayment\",\"external_order_id\":\"refund-order-2\"}")
                                overpayRes
                        ]
                        ()
            , test "validateRefundPayloadFields rejects all 6 forbidden fields case-insensitively, unexpected keys, and missing required fields (L1)" <|
                \_ ->
                    let
                        validKeys =
                            [ "invoice_id", "mode", "external_order_id" ]
                    in
                    Expect.all
                        ([ \_ -> Expect.equal (Ok ()) (Routes.validateRefundPayloadFields validKeys)
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields [ "invoice_id", "mode" ])
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields [ "mode", "external_order_id" ])
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields [ "invoice_id", "external_order_id" ])
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields ("Amount" :: validKeys))
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields ("CURRENCY" :: validKeys))
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields ("Destination_Address" :: validKeys))
                         , \_ -> Expect.err (Routes.validateRefundPayloadFields ("unexpected_extra" :: validKeys))
                         , \_ ->
                            Expect.equal
                                [ "amount", "currency", "network", "destination_address", "address", "parts" ]
                                Routes.refundRejectedFields
                         ]
                            ++ List.map
                                (\bad -> \_ -> Expect.err (Routes.validateRefundPayloadFields (bad :: validKeys)))
                                Routes.refundRejectedFields
                        )
                        ()
            , test "encoders reject whitespace-only strings (L1)" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.err
                                (Routes.encodeCreateRefund
                                    { invoiceId = "inv_1"
                                    , mode = Routes.FullRefund
                                    , externalOrderId = "   "
                                    }
                                )
                        , \_ ->
                            Expect.err
                                (Routes.encodeCreateInvoice
                                    { projectId = "prj_1"
                                    , amount = "   "
                                    , currency = "USD"
                                    , externalOrderId = "ord_1"
                                    , products = Nothing
                                    }
                                )
                        , \_ ->
                            Expect.err
                                (Routes.encodeCreateWithdrawal
                                    { destinationAddress = "   "
                                    , network = Paymos.TRC20
                                    , currency = Paymos.USDT
                                    , amount = "10.00"
                                    , externalOrderId = "w_1"
                                    }
                                )
                        , \_ ->
                            Expect.err
                                (Routes.encodeCreatePaymentChannel
                                    { projectId = "prj_1"
                                    , externalId = "   "
                                    }
                                )
                        ]
                        ()
            , test "decodes canonical Refund wire payload and encodes sandbox refund statuses" <|
                \_ ->
                    let
                        wireJson =
                            "{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"mode\":\"overpayment\",\"external_order_id\":\"refund-order-1\",\"status\":\"completed\",\"is_final\":true,\"is_test\":false,\"amount\":\"10.50\",\"currency\":\"USDT\",\"network\":\"TON\",\"first_sender\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"created_at\":1700000000,\"completed_at\":1700000000,\"type\":\"refund\",\"project_id\":\"prj_1\"}"
                    in
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok
                                    { withdrawalId = "wdr_2"
                                    , invoiceId = "inv_1"
                                    , mode = Routes.OverpaymentRefund
                                    , amount = "10.50"
                                    , currency = "USDT"
                                    , network = "TON"
                                    , status = "completed"
                                    , firstSender = "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA"
                                    , createdAt = 1700000000
                                    , recordType = "refund"
                                    , projectId = "prj_1"
                                    , externalOrderId = Just "refund-order-1"
                                    , completedAt = Just 1700000000
                                    , isFinal = Just True
                                    , isTest = Just False
                                    }
                                )
                                (Decode.decodeString Routes.refundDecoder wireJson)
                        , \_ ->
                            Expect.equal
                                "{\"status\":\"completed\"}"
                                (Encode.encode 0 (Routes.encodeSandboxRefundSimulation Routes.RefundCompleted))
                        , \_ ->
                            Expect.equal
                                "{\"status\":\"failed\"}"
                                (Encode.encode 0 (Routes.encodeSandboxRefundSimulation Routes.RefundFailed))
                        , \_ ->
                            Expect.equal
                                "{\"status\":\"cancelled\"}"
                                (Encode.encode 0 (Routes.encodeSandboxRefundSimulation Routes.RefundCancelled))
                        ]
                        ()
            ]
        , describe "Invoices, withdrawals, payment channels, balances, and server time"
            [ test "encodes single-product, multi-product (omitting Nothing description), and legacy invoices + enforces 1..50 bounds" <|
                \_ ->
                    let
                        multiRes =
                            Routes.encodeCreateInvoice
                                { projectId = "prj_1"
                                , amount = "59.00"
                                , currency = "USD"
                                , externalOrderId = "order-product-multi"
                                , products =
                                    Just
                                        [ { title = "Studio Pro"
                                          , description = Just "One-month access"
                                          , quantity = 2
                                          , unitAmount = "24.50"
                                          }
                                        , { title = "Priority Support"
                                          , description = Nothing
                                          , quantity = 1
                                          , unitAmount = "12.00"
                                          }
                                        ]
                                }
                                |> Result.map (Encode.encode 0)

                        legacyRes =
                            Routes.encodeCreateInvoice
                                { projectId = "prj_1"
                                , amount = "30.00"
                                , currency = "USD"
                                , externalOrderId = "order-legacy-1"
                                , products = Nothing
                                }
                                |> Result.map (Encode.encode 0)

                        emptyProducts =
                            Routes.encodeCreateInvoice
                                { projectId = "prj_1"
                                , amount = "30.00"
                                , currency = "USD"
                                , externalOrderId = "order-empty"
                                , products = Just []
                                }

                        tooManyProducts =
                            Routes.encodeCreateInvoice
                                { projectId = "prj_1"
                                , amount = "30.00"
                                , currency = "USD"
                                , externalOrderId = "order-51"
                                , products =
                                    Just
                                        (List.repeat 51
                                            { title = "Item"
                                            , description = Nothing
                                            , quantity = 1
                                            , unitAmount = "1.00"
                                            }
                                        )
                                }
                    in
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok "{\"project_id\":\"prj_1\",\"amount\":\"59.00\",\"currency\":\"USD\",\"external_order_id\":\"order-product-multi\",\"products\":[{\"title\":\"Studio Pro\",\"description\":\"One-month access\",\"quantity\":2,\"unit_amount\":\"24.50\"},{\"title\":\"Priority Support\",\"quantity\":1,\"unit_amount\":\"12.00\"}]}")
                                multiRes
                        , \_ ->
                            Expect.equal
                                (Ok "{\"project_id\":\"prj_1\",\"amount\":\"30.00\",\"currency\":\"USD\",\"external_order_id\":\"order-legacy-1\"}")
                                legacyRes
                        , \_ -> Expect.err emptyProducts
                        , \_ -> Expect.err tooManyProducts
                        ]
                        ()
            , test "decodes contract.json invoice responses (with products and without products)" <|
                \_ ->
                    let
                        withProductsJson =
                            "{\"invoice_id\":\"inv_prod_1\",\"project_id\":\"prj_1\",\"status\":\"awaiting_client\",\"is_final\":false,\"is_test\":true,\"payment_url\":\"https://pay.paymos.io/i/inv_prod_1\",\"order\":{\"external_id\":\"order-product-single\",\"amount\":\"47.00\",\"currency\":\"USD\",\"products\":[{\"title\":\"Studio Pro\",\"description\":\"One-month access\",\"quantity\":2,\"unit_amount\":\"24.50\"}]},\"created_at\":1700000000,\"updated_at\":1700000000}"

                        legacyJson =
                            "{\"invoice_id\":\"inv_legacy_1\",\"project_id\":\"prj_1\",\"status\":\"awaiting_client\",\"is_final\":false,\"is_test\":true,\"payment_url\":\"https://pay.paymos.io/i/inv_legacy_1\",\"order\":{\"external_id\":\"order-legacy-1\",\"amount\":\"30.00\",\"currency\":\"USD\"},\"created_at\":1700000000,\"updated_at\":1700000000}"
                    in
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok
                                    { invoiceId = "inv_prod_1"
                                    , projectId = "prj_1"
                                    , status = "awaiting_client"
                                    , isFinal = False
                                    , isTest = True
                                    , paymentUrl = "https://pay.paymos.io/i/inv_prod_1"
                                    , order =
                                        { externalId = "order-product-single"
                                        , amount = "47.00"
                                        , currency = "USD"
                                        , products =
                                            Just
                                                [ { title = "Studio Pro"
                                                  , description = Just "One-month access"
                                                  , quantity = 2
                                                  , unitAmount = "24.50"
                                                  }
                                                ]
                                        }
                                    , createdAt = 1700000000
                                    , updatedAt = 1700000000
                                    }
                                )
                                (Decode.decodeString Routes.invoiceDecoder withProductsJson)
                        , \_ ->
                            Expect.equal
                                (Ok Nothing)
                                (Decode.decodeString Routes.invoiceDecoder legacyJson
                                    |> Result.map (.order >> .products)
                                )
                        ]
                        ()
            , test "encodeCreateWithdrawal rejects deposit-only NEAR and SUI and accepts withdrawal networks" <|
                \_ ->
                    let
                        makeReq net =
                            Routes.encodeCreateWithdrawal
                                { destinationAddress = "T9yD14Nj9j7xAB4dbGeiX9h8unkKHxuWwb"
                                , network = net
                                , currency = Paymos.USDT
                                , amount = "25.00"
                                , externalOrderId = "payout-1"
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.err (makeReq Paymos.NEAR)
                        , \_ -> Expect.err (makeReq Paymos.SUI)
                        , \_ ->
                            Expect.equal
                                (Ok "{\"destination_address\":\"T9yD14Nj9j7xAB4dbGeiX9h8unkKHxuWwb\",\"network\":\"TRC20\",\"currency\":\"USDT\",\"amount\":\"25.00\",\"external_order_id\":\"payout-1\"}")
                                (Result.map (Encode.encode 0) (makeReq Paymos.TRC20))
                        ]
                        ()
            , test "decodes Balance and ServerTime and encodes confirmPayment and PaymentChannel" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Ok { currency = "USDT", available = "125.50", onHold = Just "10.00" })
                                (Decode.decodeString Routes.balanceDecoder "{\"currency\":\"USDT\",\"available\":\"125.50\",\"on_hold\":\"10.00\"}")
                        , \_ ->
                            Expect.equal
                                (Ok { serverTime = 1700000000 })
                                (Decode.decodeString Routes.serverTimeDecoder "{\"server_time\":1700000000}")
                        , \_ ->
                            Expect.equal
                                "{\"currency\":\"XAUT\",\"network\":\"ERC20\"}"
                                (Encode.encode 0 (Routes.encodeConfirmPayment Paymos.XAUT Paymos.ERC20))
                        , \_ ->
                            Expect.equal
                                (Ok "{\"project_id\":\"prj_1\",\"external_id\":\"customer-42\"}")
                                (Routes.encodeCreatePaymentChannel { projectId = "prj_1", externalId = "customer-42" }
                                    |> Result.map (Encode.encode 0)
                                )
                        ]
                        ()
            ]
        , describe "RFC 9457 ProblemDetails decoder (contract.json flat and multi shapes)"
            [ test "decodes flat 409 Conflict ProblemDetails" <|
                \_ ->
                    let
                        flatJson =
                            "{\"type\":\"about:blank\",\"title\":\"Conflict\",\"status\":409,\"detail\":\"Conflict.\",\"code\":\"conflict\",\"field\":\"client_request_id\"}"
                    in
                    Expect.equal
                        (Ok
                            { problemType = "about:blank"
                            , title = "Conflict"
                            , status = 409
                            , detail = Just "Conflict."
                            , code = Just "conflict"
                            , field = Just "client_request_id"
                            , errors = []
                            , errorKind = Paymos.Conflict
                            }
                        )
                        (Decode.decodeString Routes.problemDetailsDecoder flatJson)
            , test "decodes multi-error 400 Bad Request ProblemDetails" <|
                \_ ->
                    let
                        multiJson =
                            "{\"type\":\"about:blank\",\"title\":\"Bad Request\",\"status\":400,\"detail\":\"Validation failed.\",\"code\":\"validation_failed\",\"errors\":[{\"code\":\"field_required\",\"field\":\"address\",\"message\":\"Required.\"}]}"
                    in
                    Expect.equal
                        (Ok
                            { problemType = "about:blank"
                            , title = "Bad Request"
                            , status = 400
                            , detail = Just "Validation failed."
                            , code = Just "validation_failed"
                            , field = Nothing
                            , errors =
                                [ { code = "field_required"
                                  , field = "address"
                                  , message = "Required."
                                  }
                                ]
                            , errorKind = Paymos.Validation
                            }
                        )
                        (Decode.decodeString Routes.problemDetailsDecoder multiJson)
            ]
        ]
