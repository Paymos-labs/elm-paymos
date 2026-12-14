module Paymos.Routes exposing
    ( endpointUrl
    , signedHttpHeaders
    , timePath
    , invoicesPath
    , invoicePath
    , invoiceCancelPath
    , invoiceConfirmPaymentPath
    , sandboxSimulateInvoicePaymentPath
    , withdrawalsPath
    , withdrawalPath
    , withdrawalCancelPath
    , sandboxSimulateWithdrawalCompletionPath
    , refundsPath
    , refundPath
    , sandboxSimulateRefundPath
    , balancesPath
    , paymentChannelsPath
    , paymentChannelPath
    , paymentChannelBlockPath
    , paymentChannelUnblockPath
    , sandboxSimulatePaymentChannelDepositPath
    , paymentChannelDepositsPath
    , paymentChannelDepositPath
    , RefundMode(..)
    , refundModeToString
    , refundModeFromString
    , refundRejectedFields
    , validateRefundPayloadFields
    , CreateRefundRequest
    , encodeCreateRefund
    , SandboxRefundStatus(..)
    , encodeSandboxRefundSimulation
    , Refund
    , refundDecoder
    , InvoiceProduct
    , CreateInvoiceRequest
    , encodeCreateInvoice
    , InvoiceOrder
    , Invoice
    , invoiceDecoder
    , encodeConfirmPayment
    , CreateWithdrawalRequest
    , encodeCreateWithdrawal
    , CreatePaymentChannelRequest
    , encodeCreatePaymentChannel
    , Balance
    , balanceDecoder
    , ServerTime
    , serverTimeDecoder
    , ProblemFieldError
    , ProblemDetails
    , problemDetailsDecoder
    )

{-| Canonical Merchant API v1 route builders, `elm/http` authentication header
helpers, request encoders, and response/error decoders for
[Paymos](https://paymos.io).

All endpoints target the single shared API host `https://api.paymos.io`
([`Paymos.apiBaseUrl`](Paymos#apiBaseUrl)) for both Production
(`pk_live_*` / `rk_live_*`) and Sandbox (`pk_test_*` / `rk_test_*`), including
sandbox simulation routes under `/v1/sandbox/...`.

> **Security notice:** Merchant API signing keys (`sk_*`) are strictly
> server-side credentials. Never embed API secrets in public browser bundles.

See [Paymos Overview](https://paymos.io/docs/overview),
[Testing in Sandbox](https://paymos.io/docs/testing), and
[Error Codes](https://paymos.io/docs/errors/codes).


# Endpoint URL & HTTP Header Helpers

@docs endpointUrl, signedHttpHeaders


# System & Balances Routes

@docs timePath, balancesPath


# Invoice Routes

@docs invoicesPath, invoicePath, invoiceCancelPath, invoiceConfirmPaymentPath, sandboxSimulateInvoicePaymentPath


# Withdrawal Routes

@docs withdrawalsPath, withdrawalPath, withdrawalCancelPath, sandboxSimulateWithdrawalCompletionPath


# Refund Routes

@docs refundsPath, refundPath, sandboxSimulateRefundPath


# Payment Channel & Deposit Routes

@docs paymentChannelsPath, paymentChannelPath, paymentChannelBlockPath, paymentChannelUnblockPath, sandboxSimulatePaymentChannelDepositPath
@docs paymentChannelDepositsPath, paymentChannelDepositPath


# Refunds

@docs RefundMode, refundModeToString, refundModeFromString, refundRejectedFields, validateRefundPayloadFields
@docs CreateRefundRequest, encodeCreateRefund, SandboxRefundStatus, encodeSandboxRefundSimulation
@docs Refund, refundDecoder


# Invoices

@docs InvoiceProduct, CreateInvoiceRequest, encodeCreateInvoice, InvoiceOrder, Invoice, invoiceDecoder, encodeConfirmPayment


# Withdrawals, Payment Channels, Balances & Time

@docs CreateWithdrawalRequest, encodeCreateWithdrawal
@docs CreatePaymentChannelRequest, encodeCreatePaymentChannel
@docs Balance, balanceDecoder, ServerTime, serverTimeDecoder


# RFC 9457 Problem Details

@docs ProblemFieldError, ProblemDetails, problemDetailsDecoder

-}

import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Paymos
import Paymos.Canonical



-- ENDPOINT URL & HTTP HEADERS


{-| Validate a canonical `/v1/...` path and query parameters, then build the
complete Paymos API URL on [`Paymos.apiBaseUrl`](Paymos#apiBaseUrl) using
[`Paymos.Canonical.canonicalQuery`](Paymos-Canonical#canonicalQuery).

Rejects paths that do not start with `/` (preventing authority hijacking such
as `@evil.com/v1/time`, `.evil.com/v1/time`, or `:8443/v1/time`), paths with
`//`, `..`, `/./`, trailing `/.`, `?`, `#`, `\`, unsafe raw characters,
malformed `%` escapes, encoded controls, or encoded separators (`%2e`, `%2f`,
`%25`, `%5c`), as well as query parameters with empty keys or ASCII control
characters.
-}
endpointUrl : String -> List ( String, String ) -> Result String String
endpointUrl path query =
    if not (isValidCanonicalPath path) then
        Err "Endpoint path must be a valid canonical path starting with '/'"

    else if not (areValidQueryParams query) then
        Err "Query parameters must have non-empty keys and no ASCII control characters"

    else
        Ok (Paymos.apiBaseUrl ++ path ++ Paymos.Canonical.canonicalQuery query)


{-| Convert [`Paymos.Canonical.SignedHeaders`](Paymos-Canonical#SignedHeaders)
into the canonical `elm/http` authentication headers (`Authorization` and
`X-Request-Timestamp`).
-}
signedHttpHeaders : Paymos.Canonical.SignedHeaders -> List Http.Header
signedHttpHeaders signed =
    [ Http.header "Authorization" signed.authorization
    , Http.header Paymos.requestTimestampHeader signed.timestamp
    ]



-- CANONICAL ROUTE PATHS


{-| Canonical server time endpoint (`GET /v1/time`).
-}
timePath : String
timePath =
    "/v1/time"


{-| Canonical invoices collection endpoint (`POST /v1/invoices`, `GET /v1/invoices`).
-}
invoicesPath : String
invoicesPath =
    "/v1/invoices"


{-| Canonical single-invoice endpoint (`GET /v1/invoices/{id}`). Validates `id`
with [`Paymos.validatePathId`](Paymos#validatePathId).
-}
invoicePath : String -> Result String String
invoicePath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/invoices/" ++ safeId)


{-| Canonical invoice cancellation endpoint (`POST /v1/invoices/{id}/cancel`).
-}
invoiceCancelPath : String -> Result String String
invoiceCancelPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/invoices/" ++ safeId ++ "/cancel")


{-| Canonical Host-to-Host payment confirmation endpoint
(`POST /v1/invoices/{id}/confirm-payment`).
-}
invoiceConfirmPaymentPath : String -> Result String String
invoiceConfirmPaymentPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/invoices/" ++ safeId ++ "/confirm-payment")


{-| Canonical sandbox invoice payment simulation endpoint
(`POST /v1/sandbox/invoices/{id}/simulate-payment`).
-}
sandboxSimulateInvoicePaymentPath : String -> Result String String
sandboxSimulateInvoicePaymentPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/sandbox/invoices/" ++ safeId ++ "/simulate-payment")


{-| Canonical withdrawals collection endpoint (`POST /v1/withdrawals`,
`GET /v1/withdrawals`). Requires a Payout key (`rk_*`).
-}
withdrawalsPath : String
withdrawalsPath =
    "/v1/withdrawals"


{-| Canonical single-withdrawal endpoint (`GET /v1/withdrawals/{id}`).
-}
withdrawalPath : String -> Result String String
withdrawalPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/withdrawals/" ++ safeId)


{-| Canonical withdrawal cancellation endpoint (`POST /v1/withdrawals/{id}/cancel`).
-}
withdrawalCancelPath : String -> Result String String
withdrawalCancelPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/withdrawals/" ++ safeId ++ "/cancel")


{-| Canonical sandbox withdrawal completion simulation endpoint
(`POST /v1/sandbox/withdrawals/{id}/simulate-completion`).
-}
sandboxSimulateWithdrawalCompletionPath : String -> Result String String
sandboxSimulateWithdrawalCompletionPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/sandbox/withdrawals/" ++ safeId ++ "/simulate-completion")


{-| Canonical refunds collection endpoint (`POST /v1/refunds`, `GET /v1/refunds`).
Requires a Payment key (`pk_*`).
-}
refundsPath : String
refundsPath =
    "/v1/refunds"


{-| Canonical single-refund endpoint (`GET /v1/refunds/{id}`). The refund `{id}`
is its `withdrawal_id`.
-}
refundPath : String -> Result String String
refundPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/refunds/" ++ safeId)


{-| Canonical sandbox refund simulation endpoint
(`POST /v1/sandbox/refunds/{id}/simulate`).
-}
sandboxSimulateRefundPath : String -> Result String String
sandboxSimulateRefundPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/sandbox/refunds/" ++ safeId ++ "/simulate")


{-| Canonical merchant balances endpoint (`GET /v1/balances`). Requires a
Payout key (`rk_*`).
-}
balancesPath : String
balancesPath =
    "/v1/balances"


{-| Canonical payment channels collection endpoint (`POST /v1/payment-channels`,
`GET /v1/payment-channels`).
-}
paymentChannelsPath : String
paymentChannelsPath =
    "/v1/payment-channels"


{-| Canonical single payment channel endpoint (`GET /v1/payment-channels/{id}`).
-}
paymentChannelPath : String -> Result String String
paymentChannelPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/payment-channels/" ++ safeId)


{-| Canonical payment channel block endpoint
(`POST /v1/payment-channels/{id}/block`).
-}
paymentChannelBlockPath : String -> Result String String
paymentChannelBlockPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/payment-channels/" ++ safeId ++ "/block")


{-| Canonical payment channel unblock endpoint
(`POST /v1/payment-channels/{id}/unblock`).
-}
paymentChannelUnblockPath : String -> Result String String
paymentChannelUnblockPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/payment-channels/" ++ safeId ++ "/unblock")


{-| Canonical sandbox payment channel deposit simulation endpoint
(`POST /v1/sandbox/payment-channels/{id}/simulate-deposit`).
-}
sandboxSimulatePaymentChannelDepositPath : String -> Result String String
sandboxSimulatePaymentChannelDepositPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/sandbox/payment-channels/" ++ safeId ++ "/simulate-deposit")


{-| Canonical payment channel deposits feed endpoint
(`GET /v1/payment-channel-deposits`).
-}
paymentChannelDepositsPath : String
paymentChannelDepositsPath =
    "/v1/payment-channel-deposits"


{-| Canonical single payment channel deposit endpoint
(`GET /v1/payment-channel-deposits/{id}`).
-}
paymentChannelDepositPath : String -> Result String String
paymentChannelDepositPath id =
    Paymos.validatePathId id
        |> Result.map (\safeId -> "/v1/payment-channel-deposits/" ++ safeId)



-- REFUNDS


{-| Server-calculated refund mode accepted by `POST /v1/refunds`.
-}
type RefundMode
    = FullRefund
    | OverpaymentRefund


{-| Convert a [`RefundMode`](#RefundMode) to its wire string (`"full"` or
`"overpayment"`).
-}
refundModeToString : RefundMode -> String
refundModeToString mode =
    case mode of
        FullRefund ->
            "full"

        OverpaymentRefund ->
            "overpayment"


{-| Parse a wire string (`"full"` or `"overpayment"`) into a
[`RefundMode`](#RefundMode).
-}
refundModeFromString : String -> Maybe RefundMode
refundModeFromString raw =
    case raw of
        "full" ->
            Just FullRefund

        "overpayment" ->
            Just OverpaymentRefund

        _ ->
            Nothing


{-| Fields strictly rejected by `POST /v1/refunds` because refund amount,
currency, network, and recipient address (`first_sender`) are calculated
server-side by Paymos.
-}
refundRejectedFields : List String
refundRejectedFields =
    [ "amount"
    , "currency"
    , "network"
    , "destination_address"
    , "address"
    , "parts"
    ]


{-| Validate a list of raw JSON field names intended for `POST /v1/refunds`.

Enforces that:

  - NONE of [`refundRejectedFields`](#refundRejectedFields) are present
    (case-insensitive match on `amount`, `currency`, `network`,
    `destination_address`, `address`, `parts`)
  - ONLY the allowed canonical fields (`invoice_id`, `mode`,
    `external_order_id`) appear (no unexpected extra keys)
  - ALL three required canonical fields (`invoice_id`, `mode`,
    `external_order_id`) are present
-}
validateRefundPayloadFields : List String -> Result String ()
validateRefundPayloadFields fieldNames =
    let
        requiredFields =
            [ "invoice_id", "mode", "external_order_id" ]

        forbiddenPresent =
            List.filter
                (\name -> List.member (String.toLower name) refundRejectedFields)
                fieldNames

        unexpectedPresent =
            List.filter
                (\name -> not (List.member name requiredFields))
                fieldNames

        missingRequired =
            List.filter
                (\req -> not (List.member req fieldNames))
                requiredFields
    in
    case forbiddenPresent of
        bad :: _ ->
            Err ("Refund request must not specify server-calculated field: " ++ bad)

        [] ->
            case unexpectedPresent of
                extra :: _ ->
                    Err ("Refund request contains unexpected field: " ++ extra)

                [] ->
                    case missingRequired of
                        missing :: _ ->
                            Err ("Refund request is missing required field: " ++ missing)

                        [] ->
                            Ok ()


{-| Request payload for creating a server-calculated refund via `POST /v1/refunds`.

Only `invoiceId`, `mode`, and `externalOrderId` (idempotency key) are accepted.
-}
type alias CreateRefundRequest =
    { invoiceId : String
    , mode : RefundMode
    , externalOrderId : String
    }


{-| Validate and encode a [`CreateRefundRequest`](#CreateRefundRequest) into the
exact wire JSON object for `POST /v1/refunds`.
-}
encodeCreateRefund : CreateRefundRequest -> Result String Encode.Value
encodeCreateRefund req =
    case Paymos.validatePathId req.invoiceId of
        Err err ->
            Err ("Invalid invoice_id: " ++ err)

        Ok safeInvoiceId ->
            if not (isNonEmptyNoControl req.externalOrderId) then
                Err "Refund external_order_id must be non-blank and contain no control characters"

            else
                Ok
                    (Encode.object
                        [ ( "invoice_id", Encode.string safeInvoiceId )
                        , ( "mode", Encode.string (refundModeToString req.mode) )
                        , ( "external_order_id", Encode.string req.externalOrderId )
                        ]
                    )


{-| Terminal status options accepted by `POST /v1/sandbox/refunds/{id}/simulate`.
-}
type SandboxRefundStatus
    = RefundCompleted
    | RefundFailed
    | RefundCancelled


{-| Encode a [`SandboxRefundStatus`](#SandboxRefundStatus) for
`POST /v1/sandbox/refunds/{id}/simulate`.
-}
encodeSandboxRefundSimulation : SandboxRefundStatus -> Encode.Value
encodeSandboxRefundSimulation status =
    let
        wireStatus =
            case status of
                RefundCompleted ->
                    "completed"

                RefundFailed ->
                    "failed"

                RefundCancelled ->
                    "cancelled"
    in
    Encode.object [ ( "status", Encode.string wireStatus ) ]


{-| Wire representation of a Paymos refund returned by `/v1/refunds` endpoints.
Amounts are preserved as decimal strings and timestamps as Unix epoch seconds.
-}
type alias Refund =
    { withdrawalId : String
    , invoiceId : String
    , mode : RefundMode
    , amount : String
    , currency : String
    , network : String
    , status : String
    , firstSender : String
    , createdAt : Int
    , recordType : String
    , projectId : String
    , externalOrderId : Maybe String
    , completedAt : Maybe Int
    , isFinal : Maybe Bool
    , isTest : Maybe Bool
    }


{-| Decode a Paymos refund JSON object matching the Merchant API v1 contract.
-}
refundDecoder : Decode.Decoder Refund
refundDecoder =
    Decode.succeed Refund
        |> andMap (Decode.field "withdrawal_id" Decode.string)
        |> andMap (Decode.field "invoice_id" Decode.string)
        |> andMap (Decode.field "mode" refundModeDecoder)
        |> andMap (Decode.field "amount" Decode.string)
        |> andMap (Decode.field "currency" Decode.string)
        |> andMap (Decode.field "network" Decode.string)
        |> andMap (Decode.field "status" Decode.string)
        |> andMap (Decode.field "first_sender" Decode.string)
        |> andMap (Decode.field "created_at" Decode.int)
        |> andMap (Decode.field "type" Decode.string)
        |> andMap (Decode.field "project_id" Decode.string)
        |> andMap (optionalField "external_order_id" Decode.string)
        |> andMap (optionalField "completed_at" Decode.int)
        |> andMap (optionalField "is_final" Decode.bool)
        |> andMap (optionalField "is_test" Decode.bool)


refundModeDecoder : Decode.Decoder RefundMode
refundModeDecoder =
    Decode.string
        |> Decode.andThen
            (\raw ->
                case refundModeFromString raw of
                    Just mode ->
                        Decode.succeed mode

                    Nothing ->
                        Decode.fail ("Unsupported refund mode: " ++ raw)
            )



-- INVOICES


{-| Optional line item included in an invoice's `products` array (1 to 50 items).

When `description` is `Nothing`, the `"description"` key is omitted from the
encoded JSON object per the Paymos wire contract.
-}
type alias InvoiceProduct =
    { title : String
    , description : Maybe String
    , quantity : Int
    , unitAmount : String
    }


{-| Request payload for creating an invoice via `POST /v1/invoices`.

`amount` and `unitAmount` are decimal strings (for example `"47.00"`).
`currency` may be one of the 45 supported ISO 4217 fiat codes or a supported
crypto asset code.
-}
type alias CreateInvoiceRequest =
    { projectId : String
    , amount : String
    , currency : String
    , externalOrderId : String
    , products : Maybe (List InvoiceProduct)
    }


{-| Validate and encode a [`CreateInvoiceRequest`](#CreateInvoiceRequest) into
the canonical JSON body for `POST /v1/invoices`.

Enforces that when `products` is `Just items`, `items` contains between 1 and
50 valid items (non-blank `title`, `quantity >= 1`, non-blank `unitAmount`) and
omits `"description"` when `Nothing`.
-}
encodeCreateInvoice : CreateInvoiceRequest -> Result String Encode.Value
encodeCreateInvoice req =
    case Paymos.validatePathId req.projectId of
        Err err ->
            Err ("Invalid project_id: " ++ err)

        Ok safeProjectId ->
            if not (isNonEmptyNoControl req.amount) then
                Err "Invoice amount must be a non-blank decimal string"

            else if not (isNonEmptyNoControl req.currency) then
                Err "Invoice currency must be non-blank"

            else if not (isNonEmptyNoControl req.externalOrderId) then
                Err "Invoice external_order_id must be non-blank and contain no control characters"

            else
                let
                    baseFields =
                        [ ( "project_id", Encode.string safeProjectId )
                        , ( "amount", Encode.string req.amount )
                        , ( "currency", Encode.string req.currency )
                        , ( "external_order_id", Encode.string req.externalOrderId )
                        ]
                in
                case req.products of
                    Nothing ->
                        Ok (Encode.object baseFields)

                    Just items ->
                        case validateAndEncodeProducts items of
                            Err err ->
                                Err err

                            Ok encodedProducts ->
                                Ok (Encode.object (baseFields ++ [ ( "products", encodedProducts ) ]))


validateAndEncodeProducts : List InvoiceProduct -> Result String Encode.Value
validateAndEncodeProducts items =
    let
        count =
            List.length items
    in
    if count < 1 || count > 50 then
        Err "Invoice products must contain between 1 and 50 items"

    else
        encodeProductList items []
            |> Result.map (\rev -> Encode.list identity (List.reverse rev))


encodeProductList : List InvoiceProduct -> List Encode.Value -> Result String (List Encode.Value)
encodeProductList remaining acc =
    case remaining of
        [] ->
            Ok acc

        item :: rest ->
            if not (isNonEmptyNoControl item.title) then
                Err "Invoice product title must be non-blank"

            else if item.quantity < 1 then
                Err "Invoice product quantity must be at least 1"

            else if not (isNonEmptyNoControl item.unitAmount) then
                Err "Invoice product unit_amount must be a non-blank decimal string"

            else
                let
                    descriptionFields =
                        case item.description of
                            Just desc ->
                                if hasAsciiControl desc then
                                    Err "Invoice product description must not contain control characters"

                                else
                                    Ok [ ( "description", Encode.string desc ) ]

                            Nothing ->
                                Ok []
                in
                case descriptionFields of
                    Err err ->
                        Err err

                    Ok extraDesc ->
                        let
                            encoded =
                                Encode.object
                                    ([ ( "title", Encode.string item.title ) ]
                                        ++ extraDesc
                                        ++ [ ( "quantity", Encode.int item.quantity )
                                           , ( "unit_amount", Encode.string item.unitAmount )
                                           ]
                                    )
                        in
                        encodeProductList rest (encoded :: acc)


{-| Decoded `order` sub-object inside an [`Invoice`](#Invoice) response.
-}
type alias InvoiceOrder =
    { externalId : String
    , amount : String
    , currency : String
    , products : Maybe (List InvoiceProduct)
    }


{-| Decoded Paymos invoice returned by `/v1/invoices` endpoints.
-}
type alias Invoice =
    { invoiceId : String
    , projectId : String
    , status : String
    , isFinal : Bool
    , isTest : Bool
    , paymentUrl : String
    , order : InvoiceOrder
    , createdAt : Int
    , updatedAt : Int
    }


{-| Decode a Paymos [`Invoice`](#Invoice) JSON response matching the Merchant
API v1 contract.
-}
invoiceDecoder : Decode.Decoder Invoice
invoiceDecoder =
    Decode.succeed Invoice
        |> andMap (Decode.field "invoice_id" Decode.string)
        |> andMap (Decode.field "project_id" Decode.string)
        |> andMap (Decode.field "status" Decode.string)
        |> andMap (Decode.field "is_final" Decode.bool)
        |> andMap (Decode.field "is_test" Decode.bool)
        |> andMap (Decode.field "payment_url" Decode.string)
        |> andMap (Decode.field "order" invoiceOrderDecoder)
        |> andMap (Decode.field "created_at" Decode.int)
        |> andMap (Decode.field "updated_at" Decode.int)


invoiceOrderDecoder : Decode.Decoder InvoiceOrder
invoiceOrderDecoder =
    Decode.map4 InvoiceOrder
        (Decode.field "external_id" Decode.string)
        (Decode.field "amount" Decode.string)
        (Decode.field "currency" Decode.string)
        (optionalField "products" (Decode.list invoiceProductDecoder))


invoiceProductDecoder : Decode.Decoder InvoiceProduct
invoiceProductDecoder =
    Decode.map4 InvoiceProduct
        (Decode.field "title" Decode.string)
        (optionalField "description" Decode.string)
        (Decode.field "quantity" Decode.int)
        (Decode.field "unit_amount" Decode.string)


{-| Encode the JSON body for `POST /v1/invoices/{id}/confirm-payment` to lock a
crypto asset and deposit network for Host-to-Host checkout.
-}
encodeConfirmPayment : Paymos.Asset -> Paymos.Network -> Encode.Value
encodeConfirmPayment asset network =
    Encode.object
        [ ( "currency", Encode.string (Paymos.assetToString asset) )
        , ( "network", Encode.string (Paymos.networkToString network) )
        ]



-- WITHDRAWALS, PAYMENT CHANNELS, BALANCES & TIME


{-| Request payload for creating a merchant withdrawal via `POST /v1/withdrawals`.

Requires a Payout key (`rk_*`). Deposit-only networks (`NEAR`, `SUI`) are
rejected by [`encodeCreateWithdrawal`](#encodeCreateWithdrawal).
-}
type alias CreateWithdrawalRequest =
    { destinationAddress : String
    , network : Paymos.Network
    , currency : Paymos.Asset
    , amount : String
    , externalOrderId : String
    }


{-| Validate and encode a [`CreateWithdrawalRequest`](#CreateWithdrawalRequest)
for `POST /v1/withdrawals`. Rejects deposit-only networks (`NEAR`, `SUI`).
-}
encodeCreateWithdrawal : CreateWithdrawalRequest -> Result String Encode.Value
encodeCreateWithdrawal req =
    if not (Paymos.supportsWithdrawal req.network) then
        Err ("Network " ++ Paymos.networkToString req.network ++ " is deposit-only and does not support withdrawals")

    else if not (isNonEmptyNoControl req.destinationAddress) then
        Err "Withdrawal destination_address must be non-blank and contain no control characters"

    else if not (isNonEmptyNoControl req.amount) then
        Err "Withdrawal amount must be a non-blank decimal string"

    else if not (isNonEmptyNoControl req.externalOrderId) then
        Err "Withdrawal external_order_id must be non-blank and contain no control characters"

    else
        Ok
            (Encode.object
                [ ( "destination_address", Encode.string req.destinationAddress )
                , ( "network", Encode.string (Paymos.networkToString req.network) )
                , ( "currency", Encode.string (Paymos.assetToString req.currency) )
                , ( "amount", Encode.string req.amount )
                , ( "external_order_id", Encode.string req.externalOrderId )
                ]
            )


{-| Request payload for creating or retrieving a permanent customer Payment
Channel via `POST /v1/payment-channels`.
-}
type alias CreatePaymentChannelRequest =
    { projectId : String
    , externalId : String
    }


{-| Validate and encode a [`CreatePaymentChannelRequest`](#CreatePaymentChannelRequest)
for `POST /v1/payment-channels`.
-}
encodeCreatePaymentChannel : CreatePaymentChannelRequest -> Result String Encode.Value
encodeCreatePaymentChannel req =
    case Paymos.validatePathId req.projectId of
        Err err ->
            Err ("Invalid project_id: " ++ err)

        Ok safeProjectId ->
            if not (isNonEmptyNoControl req.externalId) then
                Err "Payment channel external_id must be non-blank and contain no control characters"

            else
                Ok
                    (Encode.object
                        [ ( "project_id", Encode.string safeProjectId )
                        , ( "external_id", Encode.string req.externalId )
                        ]
                    )


{-| Merchant asset balance entry returned by `GET /v1/balances`. Amounts are
decimal strings.
-}
type alias Balance =
    { currency : String
    , available : String
    , onHold : Maybe String
    }


{-| Decode a merchant [`Balance`](#Balance) JSON object from `GET /v1/balances`.
-}
balanceDecoder : Decode.Decoder Balance
balanceDecoder =
    Decode.map3 Balance
        (Decode.field "currency" Decode.string)
        (Decode.field "available" Decode.string)
        (optionalField "on_hold" Decode.string)


{-| Server timestamp returned by `GET /v1/time`.
-}
type alias ServerTime =
    { serverTime : Int
    }


{-| Decode the JSON response from `GET /v1/time`.
-}
serverTimeDecoder : Decode.Decoder ServerTime
serverTimeDecoder =
    Decode.map ServerTime
        (Decode.field "server_time" Decode.int)



-- RFC 9457 PROBLEM DETAILS


{-| Field-level validation entry inside an RFC 9457
[`ProblemDetails`](#ProblemDetails) `errors` array.
-}
type alias ProblemFieldError =
    { code : String
    , field : String
    , message : String
    }


{-| Decoded RFC 9457 `application/problem+json` error envelope returned by the
Paymos Merchant API v1. Supports both flat errors (`code` + optional `field`)
and multi-error validation payloads (`errors` list).
-}
type alias ProblemDetails =
    { problemType : String
    , title : String
    , status : Int
    , detail : Maybe String
    , code : Maybe String
    , field : Maybe String
    , errors : List ProblemFieldError
    , errorKind : Paymos.ErrorKind
    }


{-| Decode an RFC 9457 [`ProblemDetails`](#ProblemDetails) JSON payload,
automatically populating `errorKind` via
[`Paymos.errorKindFromStatus`](Paymos#errorKindFromStatus).
-}
problemDetailsDecoder : Decode.Decoder ProblemDetails
problemDetailsDecoder =
    Decode.map7
        (\maybeType title status detail code field maybeErrors ->
            { problemType = Maybe.withDefault "about:blank" maybeType
            , title = title
            , status = status
            , detail = detail
            , code = code
            , field = field
            , errors = Maybe.withDefault [] maybeErrors
            , errorKind = Paymos.errorKindFromStatus status
            }
        )
        (optionalField "type" Decode.string)
        (Decode.field "title" Decode.string)
        (Decode.field "status" Decode.int)
        (optionalField "detail" Decode.string)
        (optionalField "code" Decode.string)
        (optionalField "field" Decode.string)
        (optionalField "errors" (Decode.list problemFieldErrorDecoder))


problemFieldErrorDecoder : Decode.Decoder ProblemFieldError
problemFieldErrorDecoder =
    Decode.map3 ProblemFieldError
        (Decode.field "code" Decode.string)
        (Decode.field "field" Decode.string)
        (Decode.field "message" Decode.string)



-- INTERNAL HELPERS


andMap : Decode.Decoder a -> Decode.Decoder (a -> b) -> Decode.Decoder b
andMap =
    Decode.map2 (|>)


optionalField : String -> Decode.Decoder a -> Decode.Decoder (Maybe a)
optionalField name decoder =
    Decode.field name Decode.value
        |> Decode.maybe
        |> Decode.andThen
            (\maybeVal ->
                case maybeVal of
                    Nothing ->
                        Decode.succeed Nothing

                    Just _ ->
                        Decode.field name (Decode.nullable decoder)
            )


isNonEmptyNoControl : String -> Bool
isNonEmptyNoControl str =
    not (String.isEmpty (String.trim str)) && not (hasAsciiControl str)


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


hasAsciiControl : String -> Bool
hasAsciiControl str =
    not (allCodeUnits (\u -> u > 0x1F && u /= 0x7F) str)


areValidQueryParams : List ( String, String ) -> Bool
areValidQueryParams params =
    List.all
        (\( k, v ) ->
            not (String.isEmpty k)
                && not (hasAsciiControl k)
                && not (hasAsciiControl v)
        )
        params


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
