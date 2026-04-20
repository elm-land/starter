module ElmLand.Http exposing
    ( Request, get, post, put, delete, request
    , map, toCmd, toCmdSplit
    , Response, Error
    , Expect
    , expectString, expectJson, expectBytes
    , expectStringResponse, expectBytesResponse
    )

{-|

> _Similar to `elm/http`, but lets you represent your HTTP requests as values
> that can be inspected, tested, and easily used with custom commands._


## **How you'll use this module**

In Elm Land, you define your own `App.Cmd` values that are converted to
`Platform.Cmd` values expected by the Elm runtime.

When defining commands that can send HTTP requests, this module will help
define the value so you only have one `msg` type variable and helper functions
for `map` and `toCmd` are already defined for you.

    -- module App.Cmd exposing (..)


    import ElmLand.Http

    type Cmd msg
        = Http (ElmLand.Http.Request msg)


# **Requests**

Functions for creating, modifying, and performing HTTP requests as
commands.

@docs Request, get, post, put, delete, request
@docs map, toCmd, toCmdSplit


# **Responses & Errors**

Type aliases re-exposed from the `Http` module to avoid the
need for extra module imports in your app code.

@docs Response, Error


# **Expectations**

Functions that allow you to specify different expected responses
from the server.

@docs Expect
@docs expectString, expectJson, expectBytes
@docs expectStringResponse, expectBytesResponse

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Http
import Json.Decode



-- REQUEST


{-| Represents an HTTP request that can be passed around as a value.
-}
type alias Request msg =
    { method : String
    , url : String
    , headers : List Http.Header
    , body : Http.Body
    , expect : Expect msg
    , timeout : Maybe Float
    , tracker : Maybe String
    }


{-| Create an HTTP request with a record.

_Similar to [Http.request](https://package.elm-lang.org/packages/elm/http/latest/Http#request)_

-}
request :
    { method : String
    , url : String
    , headers : List Http.Header
    , body : Http.Body
    , expect : Expect msg
    , timeout : Maybe Float
    , tracker : Maybe String
    }
    -> Request msg
request record =
    record


{-| Create an HTTP GET request for a JSON endpoint

_Similar to [Http.get](https://package.elm-lang.org/packages/elm/http/latest/Http#get), but specific to JSON responses_

-}
get :
    { url : String
    , decoder : Json.Decode.Decoder value
    , onResponse : Result Http.Error value -> msg
    }
    -> Request msg
get props =
    { method = "GET"
    , url = props.url
    , headers = []
    , body = Http.emptyBody
    , expect = expectJson props.onResponse props.decoder
    , timeout = Nothing
    , tracker = Nothing
    }


{-| Create an HTTP POST request for a JSON endpoint

_Similar to [Http.post](https://package.elm-lang.org/packages/elm/http/latest/Http#post), but specific to JSON responses_

-}
post :
    { url : String
    , body : Json.Decode.Value
    , decoder : Json.Decode.Decoder value
    , onResponse : Result Http.Error value -> msg
    }
    -> Request msg
post props =
    { method = "POST"
    , url = props.url
    , headers = []
    , body = Http.jsonBody props.body
    , expect = expectJson props.onResponse props.decoder
    , timeout = Nothing
    , tracker = Nothing
    }


{-| Create an HTTP PUT request for a JSON endpoint

_Similar to [Http.put](https://package.elm-lang.org/packages/elm/http/latest/Http#put), but specific to JSON responses_

-}
put :
    { url : String
    , body : Json.Decode.Value
    , decoder : Json.Decode.Decoder value
    , onResponse : Result Http.Error value -> msg
    }
    -> Request msg
put props =
    { method = "PUT"
    , url = props.url
    , headers = []
    , body = Http.jsonBody props.body
    , expect = expectJson props.onResponse props.decoder
    , timeout = Nothing
    , tracker = Nothing
    }


{-| Create an HTTP DELETE request for a JSON endpoint

_Similar to [Http.delete](https://package.elm-lang.org/packages/elm/http/latest/Http#delete), but specific to JSON responses_

-}
delete :
    { url : String
    , decoder : Json.Decode.Decoder value
    , onResponse : Result Http.Error value -> msg
    }
    -> Request msg
delete props =
    { method = "DELETE"
    , url = props.url
    , headers = []
    , body = Http.emptyBody
    , expect = expectJson props.onResponse props.decoder
    , timeout = Nothing
    , tracker = Nothing
    }


{-| Convert an HTTP request from one message type to another.
-}
map : (msg1 -> msg2) -> Request msg1 -> Request msg2
map fn req =
    { method = req.method
    , url = req.url
    , headers = req.headers
    , body = req.body
    , expect = mapExpect fn req.expect
    , timeout = req.timeout
    , tracker = req.tracker
    }


{-| Perform this HTTP request as a Cmd for the Elm runtime.
-}
toCmd : Request msg -> Cmd msg
toCmd req =
    Http.request
        { method = req.method
        , url = req.url
        , headers = req.headers
        , body = req.body
        , expect = toHttpExpect { onSuccess = identity, onFailure = always identity } req.expect
        , timeout = req.timeout
        , tracker = req.tracker
        }


{-| Perform this HTTP request as a Cmd, but split the failure
case into a separate message so you can automatically report all
HTTP errors.

    -- module Main exposing (..)


    import App.Cmd exposing (Cmd)
    import ElmLand.Http
    import Platform.Cmd
    import Shared

    toPlatformCmd :
        { url : Url
        , key : Key
        , shared : Shared.Model
        , toMsgsForEvent : Event -> List Msg
        }
        -> Cmd Msg
        -> ( Shared.Model, Platform.Cmd.Cmd Msg )
    toPlatformCmd ctx cmd =
        case cmd of
            --
            -- ...
            --
            Http request ->
                ( ctx.shared
                , ElmLand.Http.toCmdSplit
                    { onSuccess =
                        -- Respond normally
                        \originalMsg ->
                            originalMsg
                    , onFailure =
                        -- Respond normally
                        -- AND report to logging service
                        \httpError originalMsg ->
                            Program.Batch
                                [ originalMsg
                                , httpError
                                    |> Shared.reportError
                                    |> Program.Shared
                                ]
                    }
                    request
                )

This function makes it easy for your Elm Land app to **guarantee** that
_every_ HTTP request error will be logged to your error reporting service.

-}
toCmdSplit :
    { onSuccess : msg -> msg
    , onFailure : Http.Error -> msg -> msg
    }
    -> Request msg
    -> Cmd msg
toCmdSplit props req =
    Http.request
        { method = req.method
        , url = req.url
        , headers = req.headers
        , body = req.body
        , expect = toHttpExpect props req.expect
        , timeout = req.timeout
        , tracker = req.tracker
        }



-- EXPECT


{-| Represents the response you expect after sending an HTTP request.
-}
type Expect msg
    = Expect (ExpectSuccess msg) (Http.Error -> msg)
    | ExpectBytesResponse (Response Bytes -> Result msg msg)
    | ExpectStringResponse (Response String -> Result msg msg)


type ExpectSuccess msg
    = ExpectWhatever (() -> msg)
    | ExpectString (String -> msg)
    | ExpectBytes (Bytes.Decode.Decoder msg)
    | ExpectJson (Json.Decode.Decoder msg)


{-| Expect this HTTP response to come back with [Bytes](https://package.elm-lang.org/packages/elm/bytes/latest),
rather than a `String` value.
-}
expectBytesResponse :
    (Result error value -> msg)
    -> (Response Bytes -> Result error value)
    -> Expect msg
expectBytesResponse toMsg toResult =
    ExpectBytesResponse (toResponseMsgExpect toMsg toResult)


{-| Expect the HTTP response to be a `String`
-}
expectStringResponse :
    (Result error value -> msg)
    -> (Response String -> Result error value)
    -> Expect msg
expectStringResponse toMsg toResult =
    ExpectStringResponse (toResponseMsgExpect toMsg toResult)


{-| Don't have any expectations about the HTTP response.
-}
expectWhatever : (Result Http.Error () -> msg) -> Expect msg
expectWhatever toMsg =
    Expect
        (ExpectWhatever (Ok >> toMsg))
        (Err >> toMsg)


{-| Expect an HTTP bytes response, and provide a bytes decoder to handle the result.
-}
expectBytes : (Result Http.Error value -> msg) -> Bytes.Decode.Decoder value -> Expect msg
expectBytes toMsg decoder =
    Expect
        (ExpectBytes (Bytes.Decode.map (Ok >> toMsg) decoder))
        (Err >> toMsg)


{-| Expect an HTTP string response.
-}
expectString : (Result Http.Error String -> msg) -> Expect msg
expectString toMsg =
    Expect
        (ExpectString (Ok >> toMsg))
        (Err >> toMsg)


{-| Expect an HTTP JSON response, and provide a JSON decoder to handle the result.
-}
expectJson : (Result Http.Error value -> msg) -> Json.Decode.Decoder value -> Expect msg
expectJson toMsg decoder =
    Expect
        (ExpectJson (Json.Decode.map (Ok >> toMsg) decoder))
        (Err >> toMsg)


toHttpExpect :
    { onSuccess : msg -> msg
    , onFailure : Http.Error -> msg -> msg
    }
    -> Expect msg
    -> Http.Expect msg
toHttpExpect props expect =
    case expect of
        Expect (ExpectWhatever success) failure ->
            Http.expectWhatever (expectSimple props success failure)

        Expect (ExpectString success) failure ->
            Http.expectString (expectSimple props success failure)

        Expect (ExpectBytes decoder) failure ->
            Http.expectBytes (expectDecoder props failure) decoder

        Expect (ExpectJson decoder) failure ->
            Http.expectJson (expectDecoder props failure) decoder

        ExpectBytesResponse toResult ->
            Http.expectBytesResponse (expectResponse props toResult) Ok

        ExpectStringResponse toResult ->
            Http.expectStringResponse (expectResponse props toResult) Ok



-- RESPONSE


{-| An alias for `Http.Response` type, so you don't need to import
the HTTP module just for type annotations.
-}
type alias Response body =
    Http.Response body


{-| An alias for `Http.Error` type, so you don't need to import
the HTTP module just for type annotations.
-}
type alias Error =
    Http.Error



-- HELPERS


expectSimple :
    { onSuccess : msg -> msg
    , onFailure : Http.Error -> msg -> msg
    }
    -> (value -> msg)
    -> (Http.Error -> msg)
    -> Result Http.Error value
    -> msg
expectSimple props success failure result =
    case result of
        Ok value ->
            success value
                |> props.onSuccess

        Err httpError ->
            failure httpError
                |> props.onFailure httpError


expectDecoder :
    { onSuccess : msg -> msg
    , onFailure : Http.Error -> msg -> msg
    }
    -> (Http.Error -> msg)
    -> Result Http.Error msg
    -> msg
expectDecoder props failure result =
    case result of
        Ok msg ->
            props.onSuccess msg

        Err httpError ->
            props.onFailure httpError (failure httpError)


expectResponse :
    { onSuccess : msg -> msg
    , onFailure : Http.Error -> msg -> msg
    }
    -> (Response body -> Result msg msg)
    -> Result (Response body) (Response body)
    -> msg
expectResponse props toResult result =
    let
        response : Response body
        response =
            merge result

        httpError : Http.Error
        httpError =
            toHttpError response
    in
    case toResult response of
        Ok msg ->
            props.onSuccess msg

        Err msg ->
            props.onFailure httpError msg


toResponseMsgExpect :
    (Result error value -> msg)
    -> (Response body -> Result error value)
    -> (Response body -> Result msg msg)
toResponseMsgExpect toMsg toResult response =
    case toResult response of
        Ok value ->
            Ok (toMsg (Ok value))

        Err error ->
            Err (toMsg (Err error))


merge : Result a a -> a
merge result =
    case result of
        Ok a ->
            a

        Err a ->
            a


toHttpError : Response x -> Http.Error
toHttpError response =
    case response of
        Http.Timeout_ ->
            Http.Timeout

        Http.NetworkError_ ->
            Http.NetworkError

        Http.BadUrl_ url ->
            Http.BadUrl url

        Http.BadStatus_ meta _ ->
            Http.BadStatus meta.statusCode

        Http.GoodStatus_ meta _ ->
            Http.BadStatus meta.statusCode



-- MAPPING


mapExpect : (msg1 -> msg2) -> Expect msg1 -> Expect msg2
mapExpect fn expect =
    case expect of
        Expect success failure ->
            Expect (mapExpectSuccess fn success) (fn << failure)

        ExpectBytesResponse toResult ->
            ExpectBytesResponse (toResult >> Result.map fn >> Result.mapError fn)

        ExpectStringResponse toResult ->
            ExpectStringResponse (toResult >> Result.map fn >> Result.mapError fn)


mapExpectSuccess : (msg1 -> msg2) -> ExpectSuccess msg1 -> ExpectSuccess msg2
mapExpectSuccess fn expectSuccess =
    case expectSuccess of
        ExpectWhatever fromSuccess ->
            ExpectWhatever (fromSuccess >> fn)

        ExpectBytes fromSuccess ->
            ExpectBytes (Bytes.Decode.map fn fromSuccess)

        ExpectString fromSuccess ->
            ExpectString (fromSuccess >> fn)

        ExpectJson decoder ->
            ExpectJson (Json.Decode.map fn decoder)
