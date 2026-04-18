module Shared exposing
    ( Model, Msg
    , init, update, subscriptions
    )

{-|

@docs Model, Msg
@docs init, update, subscriptions

-}

import App.Cmd exposing (Cmd)
import App.Sub exposing (Sub)
import ElmLand.Navigation
import Http
import Json.Decode as Json
import Route exposing (Route)
import Url exposing (Url)



-- MODEL


type alias Model =
    {}



-- INIT


type alias Flags =
    {}


decoder : Json.Decoder Flags
decoder =
    Json.succeed Flags


init : Json.Value -> Route () -> ( Model, Cmd Msg )
init json route =
    let
        flags : Flags
        flags =
            json
                |> Json.decodeValue decoder
                |> Result.withDefault {}
    in
    ( {}
    , App.Cmd.none
    )



-- UPDATE


type Msg
    = UrlChanged Url


update : Route () -> Msg -> Model -> ( Model, Cmd Msg )
update route msg model =
    case msg of
        UrlChanged oldUrl ->
            ( model
            , App.Cmd.none
            )



-- SUBSCRIPTIONS


subscriptions : Route () -> Model -> Sub Msg
subscriptions route model =
    App.Sub.batch
        [ App.Sub.onUrlChanged UrlChanged
        ]
