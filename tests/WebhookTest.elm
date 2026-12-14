module WebhookTest exposing (suite)

import Expect
import Json.Decode as Decode
import Paymos.Canonical as Canonical
import Paymos.Webhook as Webhook
import Test exposing (Test, describe, test)


type ExpectedVal
    = ExpectStr String
    | ExpectBool Bool
    | ExpectInt Int


type alias TonVector =
    { name : String
    , eventId : String
    , eventType : String
    , version : Int
    , header : String
    , rawBody : String
    , expect : List ( List String, ExpectedVal )
    }


rawAddr : String
rawAddr =
    "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e"


rawContract : String
rawContract =
    "0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe"


friendlyAddr : String
friendlyAddr =
    "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA"


friendlyContract : String
friendlyContract =
    "EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs"


tonVectors : List TonVector
tonVectors =
    [ { name = "invoice_raw"
      , eventId = "evt_invoice_raw"
      , eventType = "invoice.paid"
      , version = 1
      , header = "t=1700000000,v1=a4fa25190387f446a419bb30ab7e77845a420ca711044b55c4e2cc9cb0face4c"
      , rawBody = "{\"event_id\":\"evt_invoice_raw\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"expected\":\"10.50\"}}}"
      , expect =
            [ ( [ "payment", "address" ], ExpectStr rawAddr )
            , ( [ "payment", "contract_address" ], ExpectStr rawContract )
            , ( [ "payment", "expected" ], ExpectStr "10.50" )
            , ( [ "payment", "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "withdrawal_raw"
      , eventId = "evt_withdrawal_raw"
      , eventType = "withdrawal.completed"
      , version = 1
      , header = "t=1700000000,v1=d2ddcc287aa77e0270f4a75af04e9f4008306ad8bb6f57803e6dc706875eac26"
      , rawBody = "{\"event_id\":\"evt_withdrawal_raw\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr rawAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "refund_raw"
      , eventId = "evt_refund_raw"
      , eventType = "withdrawal.completed"
      , version = 1
      , header = "t=1700000000,v1=624a1fe24a1af4dbc4937b739dd56e858f38f9077b1424ada3ddcef8e77bf649"
      , rawBody = "{\"event_id\":\"evt_refund_raw\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"mode\":\"overpayment\",\"external_order_id\":\"refund-order-1\",\"status\":\"completed\",\"is_final\":true,\"is_test\":false,\"amount\":\"10.50\",\"currency\":\"USDT\",\"network\":\"TON\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"first_sender\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"created_at\":1700000000,\"completed_at\":1700000000}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr rawAddr )
            , ( [ "first_sender" ], ExpectStr rawAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            , ( [ "invoice_id" ], ExpectStr "inv_1" )
            , ( [ "mode" ], ExpectStr "overpayment" )
            , ( [ "external_order_id" ], ExpectStr "refund-order-1" )
            , ( [ "is_final" ], ExpectBool True )
            , ( [ "created_at" ], ExpectInt 1700000000 )
            , ( [ "completed_at" ], ExpectInt 1700000000 )
            ]
      }
    , { name = "channel_deposit_raw"
      , eventId = "evt_channel_deposit_raw"
      , eventType = "payment_channel.deposit.confirmed"
      , version = 1
      , header = "t=1700000000,v1=65304a7b178cf3585bd4dbf8896e7819539aa23a66b566f12142cc0f601e304b"
      , rawBody = "{\"event_id\":\"evt_channel_deposit_raw\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"source_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      , expect =
            [ ( [ "contract_address" ], ExpectStr rawContract )
            , ( [ "source_address" ], ExpectStr rawAddr )
            , ( [ "destination_address" ], ExpectStr rawAddr )
            , ( [ "gross" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "invoice_friendly"
      , eventId = "evt_invoice_friendly"
      , eventType = "invoice.paid"
      , version = 1
      , header = "t=1700000000,v1=443f23a357da0190dbe80a62a3543cbe31d901d94a56fbb02164b9670755b4e3"
      , rawBody = "{\"event_id\":\"evt_invoice_friendly\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"expected\":\"10.50\"}}}"
      , expect =
            [ ( [ "payment", "address" ], ExpectStr friendlyAddr )
            , ( [ "payment", "contract_address" ], ExpectStr friendlyContract )
            , ( [ "payment", "expected" ], ExpectStr "10.50" )
            , ( [ "payment", "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "withdrawal_friendly"
      , eventId = "evt_withdrawal_friendly"
      , eventType = "withdrawal.completed"
      , version = 1
      , header = "t=1700000000,v1=db8ec30417aa24b9f9a1fef4029d6ee9783b9c4d51fa910552f3f69f3e85f76e"
      , rawBody = "{\"event_id\":\"evt_withdrawal_friendly\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr friendlyAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "refund_friendly"
      , eventId = "evt_refund_friendly"
      , eventType = "withdrawal.completed"
      , version = 1
      , header = "t=1700000000,v1=12091805f2b1ef4272463081317ebe8397d0f435f7cc614b28f621dd76af3a1b"
      , rawBody = "{\"event_id\":\"evt_refund_friendly\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"mode\":\"overpayment\",\"external_order_id\":\"refund-order-1\",\"status\":\"completed\",\"is_final\":true,\"is_test\":false,\"amount\":\"10.50\",\"currency\":\"USDT\",\"network\":\"TON\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"first_sender\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"created_at\":1700000000,\"completed_at\":1700000000,\"type\":\"refund\",\"project_id\":\"prj_1\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr friendlyAddr )
            , ( [ "first_sender" ], ExpectStr friendlyAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            , ( [ "invoice_id" ], ExpectStr "inv_1" )
            , ( [ "mode" ], ExpectStr "overpayment" )
            , ( [ "external_order_id" ], ExpectStr "refund-order-1" )
            , ( [ "is_final" ], ExpectBool True )
            , ( [ "created_at" ], ExpectInt 1700000000 )
            , ( [ "completed_at" ], ExpectInt 1700000000 )
            , ( [ "type" ], ExpectStr "refund" )
            , ( [ "project_id" ], ExpectStr "prj_1" )
            ]
      }
    , { name = "channel_deposit_friendly"
      , eventId = "evt_channel_deposit_friendly"
      , eventType = "payment_channel.deposit.confirmed"
      , version = 1
      , header = "t=1700000000,v1=71d49447016c1f340b666a1b9098d8389347898e1bbf0eb43dda2b72ae0908c3"
      , rawBody = "{\"event_id\":\"evt_channel_deposit_friendly\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"source_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      , expect =
            [ ( [ "contract_address" ], ExpectStr friendlyContract )
            , ( [ "source_address" ], ExpectStr friendlyAddr )
            , ( [ "destination_address" ], ExpectStr friendlyAddr )
            , ( [ "gross" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "invoice_v1"
      , eventId = "evt_invoice_v1"
      , eventType = "invoice.paid"
      , version = 1
      , header = "t=1700000000,v1=5c3feef93b8332f1d0bb4b66f5bfca34e9d45d6a798ecf195877c3eeefe71196"
      , rawBody = "{\"event_id\":\"evt_invoice_v1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"expected\":\"10.50\"}}}"
      , expect =
            [ ( [ "payment", "address" ], ExpectStr rawAddr )
            , ( [ "payment", "contract_address" ], ExpectStr rawContract )
            , ( [ "payment", "expected" ], ExpectStr "10.50" )
            , ( [ "payment", "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "withdrawal_v1"
      , eventId = "evt_withdrawal_v1"
      , eventType = "withdrawal.completed"
      , version = 1
      , header = "t=1700000000,v1=fdbbc099095180b35f8939c8021bf73158cb3d2c99cf478b89ce7fd860447c63"
      , rawBody = "{\"event_id\":\"evt_withdrawal_v1\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr rawAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "refund_v1"
      , eventId = "evt_refund_v1"
      , eventType = "withdrawal.completed"
      , version = 1
      , header = "t=1700000000,v1=64ea37ea6428a281e13bc1edb5965f9b826f7fdbce04e859548cbf0f5989dbba"
      , rawBody = "{\"event_id\":\"evt_refund_v1\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"type\":\"refund\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"first_sender\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr rawAddr )
            , ( [ "first_sender" ], ExpectStr rawAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            , ( [ "type" ], ExpectStr "refund" )
            , ( [ "invoice_id" ], ExpectStr "inv_1" )
            ]
      }
    , { name = "channel_deposit_v1"
      , eventId = "evt_channel_deposit_v1"
      , eventType = "payment_channel.deposit.confirmed"
      , version = 1
      , header = "t=1700000000,v1=26171784044cbce51177d844f98bd4dff1ccb33f7ea9be273ee5a266eb396557"
      , rawBody = "{\"event_id\":\"evt_channel_deposit_v1\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"source_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      , expect =
            [ ( [ "contract_address" ], ExpectStr rawContract )
            , ( [ "source_address" ], ExpectStr rawAddr )
            , ( [ "destination_address" ], ExpectStr rawAddr )
            , ( [ "gross" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "invoice_v2"
      , eventId = "evt_invoice_v2"
      , eventType = "invoice.paid"
      , version = 2
      , header = "t=1700000000,v1=b8aab224da702b154a069dd39a1c0ffa2bc3b5670436f577fe46e7a7d57e7bea"
      , rawBody = "{\"event_id\":\"evt_invoice_v2\",\"event_type\":\"invoice.paid\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"expected\":\"10.50\"}}}"
      , expect =
            [ ( [ "payment", "address" ], ExpectStr friendlyAddr )
            , ( [ "payment", "contract_address" ], ExpectStr friendlyContract )
            , ( [ "payment", "expected" ], ExpectStr "10.50" )
            , ( [ "payment", "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "withdrawal_v2"
      , eventId = "evt_withdrawal_v2"
      , eventType = "withdrawal.completed"
      , version = 2
      , header = "t=1700000000,v1=188597aa50246e9c4906d31728643cc9c539c1e4bdec083cd0a312a305882fc5"
      , rawBody = "{\"event_id\":\"evt_withdrawal_v2\",\"event_type\":\"withdrawal.completed\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr friendlyAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    , { name = "refund_v2"
      , eventId = "evt_refund_v2"
      , eventType = "withdrawal.completed"
      , version = 2
      , header = "t=1700000000,v1=7a9ebb281ce92c8e2e3860f5111ba39400ca62b7ca1433d83d541381c1508276"
      , rawBody = "{\"event_id\":\"evt_refund_v2\",\"event_type\":\"withdrawal.completed\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"type\":\"refund\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"first_sender\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      , expect =
            [ ( [ "destination_address" ], ExpectStr friendlyAddr )
            , ( [ "first_sender" ], ExpectStr friendlyAddr )
            , ( [ "amount" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            , ( [ "type" ], ExpectStr "refund" )
            , ( [ "invoice_id" ], ExpectStr "inv_1" )
            ]
      }
    , { name = "channel_deposit_v2"
      , eventId = "evt_channel_deposit_v2"
      , eventType = "payment_channel.deposit.confirmed"
      , version = 2
      , header = "t=1700000000,v1=97136e2e98719857858cae4a2db9cdc3a4592b8fd45d0b064f81192ecc1d732f"
      , rawBody = "{\"event_id\":\"evt_channel_deposit_v2\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"source_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      , expect =
            [ ( [ "contract_address" ], ExpectStr friendlyContract )
            , ( [ "source_address" ], ExpectStr friendlyAddr )
            , ( [ "destination_address" ], ExpectStr friendlyAddr )
            , ( [ "gross" ], ExpectStr "10.50" )
            , ( [ "network" ], ExpectStr "TON" )
            , ( [ "is_test" ], ExpectBool False )
            ]
      }
    ]


checkExpectedPath : Decode.Value -> ( List String, ExpectedVal ) -> Expect.Expectation
checkExpectedPath dataVal ( path, expected ) =
    case expected of
        ExpectStr s ->
            Expect.equal (Ok s) (Decode.decodeValue (Decode.at path Decode.string) dataVal)

        ExpectBool b ->
            Expect.equal (Ok b) (Decode.decodeValue (Decode.at path Decode.bool) dataVal)

        ExpectInt n ->
            Expect.equal (Ok n) (Decode.decodeValue (Decode.at path Decode.int) dataVal)


runTonVector : Int -> TonVector -> Test
runTonVector idx vec =
    test ("conformance vector " ++ String.fromInt (idx + 4) ++ "/20: ton_webhooks." ++ vec.name) <|
        \_ ->
            case
                Webhook.verifyAndDecode
                    { secrets = [ "whsec_sdk_fixture" ]
                    , header = vec.header
                    , rawBody = vec.rawBody
                    , toleranceSeconds = 300
                    , nowEpochSeconds = 1700000000
                    }
            of
                Err err ->
                    Expect.fail ("Expected Ok but got Err: " ++ Webhook.webhookErrorToString err)

                Ok event ->
                    Expect.all
                        ([ \_ -> Expect.equal vec.eventId event.eventId
                         , \_ -> Expect.equal vec.eventType event.eventType
                         , \_ -> Expect.equal vec.version event.version
                         , \_ -> Expect.equal 1700000000 event.occurredAt
                         , \_ -> Expect.equal 1700000000 event.timestamp
                         ]
                            ++ List.map (\assertion -> \_ -> checkExpectedPath event.data assertion) vec.expect
                        )
                        ()


generalBody : String
generalBody =
    "{\"event_id\":\"evt_123\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_123\"}}"


generalSig : String
generalSig =
    "8f62822925c2d12af1b822edcc1e9392ce064c20d003cbbc11f131485348005b"


generalHeader : String
generalHeader =
    "t=1700000000,v1=ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff,v1=" ++ generalSig


suite : Test
suite =
    describe "Paymos.Webhook conformance (17/17 webhook vectors) and adversarial hardening"
        [ describe "Paymos SDK Conformance Vectors — TON Webhooks (16/16)"
            (List.indexedMap runTonVector tonVectors)
        , describe "Paymos SDK Conformance Vector — General Dual-v1 Webhook (20/20)"
            [ test "conformance vector 20/20: general dual-v1 webhook" <|
                \_ ->
                    case
                        Webhook.verifyAndDecode
                            { secrets = [ "whsec_test_secret" ]
                            , header = generalHeader
                            , rawBody = generalBody
                            , toleranceSeconds = 300
                            , nowEpochSeconds = 1700000000
                            }
                    of
                        Err err ->
                            Expect.fail ("Expected Ok but got Err: " ++ Webhook.webhookErrorToString err)

                        Ok event ->
                            Expect.all
                                [ \_ -> Expect.equal "evt_123" event.eventId
                                , \_ -> Expect.equal "invoice.paid" event.eventType
                                , \_ -> Expect.equal 1 event.version
                                , \_ -> Expect.equal 1700000000 event.occurredAt
                                , \_ ->
                                    Expect.equal
                                        (Ok "inv_123")
                                        (Decode.decodeValue (Decode.field "invoice_id" Decode.string) event.data)
                                ]
                                ()
            , test "secret rotation succeeds when matching secret is second in list" <|
                \_ ->
                    Expect.equal
                        (Ok { timestamp = 1700000000, matchedSignature = generalSig })
                        (Webhook.verifySignature
                            { secrets = [ "whsec_old_rotated", "whsec_test_secret", "whsec_next" ]
                            , header = generalHeader
                            , rawBody = generalBody
                            , toleranceSeconds = 300
                            , nowEpochSeconds = 1700000000
                            }
                        )
            , test "forward-compatible unknown key alongside valid t= and v1= is accepted" <|
                \_ ->
                    Expect.ok
                        (Webhook.verifySignature
                            { secrets = [ "whsec_test_secret" ]
                            , header = "t=1700000000,v2=futureformat,v1=" ++ generalSig
                            , rawBody = generalBody
                            , toleranceSeconds = 300
                            , nowEpochSeconds = 1700000000
                            }
                        )
            ]
        , describe "Adversarial header hardening (no trimming, strict grammar, bounds)"
            [ test "rejects leading, trailing, and inner whitespace" <|
                \_ ->
                    let
                        verify h =
                            Webhook.verifySignature
                                { secrets = [ "whsec_test_secret" ]
                                , header = h
                                , rawBody = generalBody
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.err (verify (" t=1700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ " "))
                        , \_ -> Expect.err (verify ("t=1700000000, v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t= 1700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1= " ++ generalSig))
                        ]
                        ()
            , test "rejects control characters (NUL, CR, LF, TAB, DEL)" <|
                \_ ->
                    let
                        verify h =
                            Webhook.verifySignature
                                { secrets = [ "whsec_test_secret" ]
                                , header = h
                                , rawBody = generalBody
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ "\u{0000}"))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ "\r"))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ "\n"))
                        , \_ -> Expect.err (verify ("\tt=1700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ "\u{007F}"))
                        ]
                        ()
            , test "rejects uppercase hex v1= and malformed v1= even when another valid v1= is present" <|
                \_ ->
                    let
                        verify h =
                            Webhook.verifySignature
                                { secrets = [ "whsec_test_secret" ]
                                , header = h
                                , rawBody = generalBody
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.err (verify ("t=1700000000,v1=" ++ String.toUpper generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ ",v1=short"))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=short,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ ",v1=" ++ String.toUpper generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ "a"))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ String.dropRight 1 generalSig))
                        ]
                        ()
            , test "rejects duplicate t=, invalid timestamps, missing parts, empty parts, >32 parts, and >4096 chars" <|
                \_ ->
                    let
                        verify h =
                            Webhook.verifySignature
                                { secrets = [ "whsec_test_secret" ]
                                , header = h
                                , rawBody = generalBody
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }

                        manyV1 =
                            "t=1700000000,"
                                ++ String.join "," (List.repeat 32 ("v1=" ++ generalSig))

                        hugeHeader =
                            "t=1700000000,v1=" ++ generalSig ++ ",v2=" ++ String.repeat 4100 "a"
                    in
                    Expect.all
                        [ \_ -> Expect.err (verify ("t=1700000000,t=1700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,t=1700000001,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=-1700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000a,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=" ++ String.repeat 20 "1" ++ ",v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=9007199254740993,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=9999999999999999999,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=0000000001700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=01700000000,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=00,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=253402300800,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("v1=" ++ generalSig))
                        , \_ -> Expect.err (verify "t=1700000000")
                        , \_ -> Expect.err (verify ("t=1700000000,,v1=" ++ generalSig))
                        , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ ","))
                        , \_ -> Expect.err (verify "")
                        , \_ -> Expect.err (verify manyV1)
                        , \_ -> Expect.err (verify hugeHeader)
                        ]
                        ()
            , test "rejects leading and trailing lone low/high UTF-16 surrogates in signature header without hanging (R2-H1)" <|
                \_ ->
                    let
                        verify h =
                            Webhook.verifySignature
                                { secrets = [ "whsec_test_secret" ]
                                , header = h
                                , rawBody = generalBody
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }
                    in
                    case
                        ( Decode.decodeString Decode.string "\"\\udc00\""
                        , Decode.decodeString Decode.string "\"\\ud800\""
                        )
                    of
                        ( Ok loneLow, Ok loneHigh ) ->
                            Expect.all
                                [ \_ -> Expect.err (verify loneLow)
                                , \_ -> Expect.err (verify (loneLow ++ "t=1700000000,v1=" ++ generalSig))
                                , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ loneLow))
                                , \_ -> Expect.err (verify ("t=" ++ loneLow ++ ",v1=" ++ generalSig))
                                , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ String.dropRight 1 generalSig ++ loneLow))
                                , \_ -> Expect.err (verify ("t=1700000000," ++ loneLow ++ "=x,v1=" ++ generalSig))
                                , \_ -> Expect.err (verify ("t=1700000000,v1=" ++ generalSig ++ loneHigh))
                                ]
                                ()

                        _ ->
                            Expect.fail "Failed to construct lone surrogate test strings"
            ]
        , describe "Timestamp tolerance, secrets validation, and fail-closed decoding"
            [ test "enforces exact +/- tolerance boundaries including tolerance 0 and rejects negative tolerance" <|
                \_ ->
                    let
                        verify now tol =
                            Webhook.verifySignature
                                { secrets = [ "whsec_test_secret" ]
                                , header = generalHeader
                                , rawBody = generalBody
                                , toleranceSeconds = tol
                                , nowEpochSeconds = now
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.ok (verify 1700000300 300)
                        , \_ -> Expect.ok (verify 1699999700 300)
                        , \_ -> Expect.err (verify 1700000301 300)
                        , \_ -> Expect.err (verify 1699999699 300)
                        , \_ -> Expect.ok (verify 1700000000 0)
                        , \_ -> Expect.err (verify 1700000001 0)
                        , \_ -> Expect.equal (Err Webhook.NegativeTolerance) (verify 1700000000 -1)
                        , \_ -> Expect.equal (Err Webhook.InvalidTolerance) (verify 1700000000 9007199254740993)
                        , \_ -> Expect.equal (Err Webhook.InvalidCurrentTime) (verify -1 300)
                        , \_ -> Expect.equal (Err Webhook.InvalidCurrentTime) (verify 9007199254740993 300)
                        ]
                        ()
            , test "accepts canonical t=0 when nowEpochSeconds=0 and tolerance=0 (H1)" <|
                \_ ->
                    let
                        zeroHeader =
                            "t=0,v1=" ++ Canonical.hmacSha256Hex "whsec_test_secret" ("0." ++ generalBody)
                    in
                    Expect.ok
                        (Webhook.verifySignature
                            { secrets = [ "whsec_test_secret" ]
                            , header = zeroHeader
                            , rawBody = generalBody
                            , toleranceSeconds = 0
                            , nowEpochSeconds = 0
                            }
                        )
            , test "rejects empty secret list, empty secret, and control-char secret even alongside valid secret" <|
                \_ ->
                    let
                        verify secrets =
                            Webhook.verifySignature
                                { secrets = secrets
                                , header = generalHeader
                                , rawBody = generalBody
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Err Webhook.EmptySecrets) (verify [])
                        , \_ -> Expect.equal (Err Webhook.InvalidSecret) (verify [ "" ])
                        , \_ -> Expect.equal (Err Webhook.InvalidSecret) (verify [ "whsec_test_secret", "" ])
                        , \_ -> Expect.equal (Err Webhook.InvalidSecret) (verify [ "whsec_test_secret", "whsec_bad\nsecret" ])
                        , \_ -> Expect.equal (Err Webhook.InvalidSecret) (verify [ "whsec_bad\u{0000}secret" ])
                        ]
                        ()
            , test "fails closed on tampered body, strips raw payload from InvalidPayload (H2), and enforces strict envelope (M3)" <|
                \_ ->
                    let
                        signBody body =
                            "t=1700000000,v1=" ++ Canonical.hmacSha256Hex "whsec_test_secret" ("1700000000." ++ body)

                        verifyBody body =
                            Webhook.verifyAndDecode
                                { secrets = [ "whsec_test_secret" ]
                                , header = signBody body
                                , rawBody = body
                                , toleranceSeconds = 300
                                , nowEpochSeconds = 1700000000
                                }

                        expectSanitizedInvalidPayload body =
                            case verifyBody body of
                                Err ((Webhook.InvalidPayload _) as err) ->
                                    Expect.equal False (String.contains "TOP_SECRET_123" (Webhook.webhookErrorToString err))

                                Err otherErr ->
                                    Expect.fail ("Expected InvalidPayload, got: " ++ Webhook.webhookErrorToString otherErr)

                                Ok _ ->
                                    Expect.fail "Expected InvalidPayload, got Ok"
                    in
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Err Webhook.SignatureMismatch)
                                (Webhook.verifyAndDecode
                                    { secrets = [ "whsec_test_secret" ]
                                    , header = generalHeader
                                    , rawBody = generalBody ++ " "
                                    , toleranceSeconds = 300
                                    , nowEpochSeconds = 1700000000
                                    }
                                )
                        , \_ -> expectSanitizedInvalidPayload "{not valid json TOP_SECRET_123"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":123,\"secret\":\"TOP_SECRET_123\"}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"TOP_SECRET_123\",\"event_type\":\"invoice.paid\",\"version\":0,\"occurred_at\":1700000000,\"data\":{}}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"evt_1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":-1,\"data\":{\"s\":\"TOP_SECRET_123\"}}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"evt_1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":null}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"evt_1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":[\"TOP_SECRET_123\"]}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"evt_1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":\"TOP_SECRET_123\"}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"evt_1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":123}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"evt_1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":true}"
                        , \_ -> expectSanitizedInvalidPayload "{\"event_id\":\"   \",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{}}"
                        , \_ ->
                            let
                                msg =
                                    Webhook.webhookErrorToString Webhook.SignatureMismatch
                            in
                            Expect.equal False (String.contains "whsec_test_secret" msg)
                        ]
                        ()
            ]
        ]
