module Pages.ERROR_ exposing
    ( Model, init
    , Msg, update, subscriptions
    , view
    )

{-| Handles requests to the "/\*" route.

@docs Model, init
@docs Msg, update, subscriptions
@docs view

-}

import App.Cmd exposing (Cmd)
import App.Sub exposing (Sub)
import Browser
import ElmLand.Navigation as Navigation
import Html
import Route exposing (Route)
import Shared



-- CONTEXT


type alias Context =
    { shared : Shared.Model
    , route : Route ()
    , data : Navigation.Problem
    }



-- MODEL


type alias Model =
    {}


init : Context -> ( Model, Cmd Msg )
init ctx =
    ( {}
    , App.Cmd.none
    )



-- UPDATE


type Msg
    = DoNothing


update : Context -> Msg -> Model -> ( Model, Cmd Msg )
update ctx msg model =
    case msg of
        DoNothing ->
            ( model, App.Cmd.none )



-- SUBSCRIPTIONS


subscriptions : Context -> Model -> Sub Msg
subscriptions ctx model =
    App.Sub.none



-- VIEW


view : Context -> Model -> Browser.Document Msg
view ctx model =
    { title = "404"
    , body =
        [ Html.h1 [] [ Html.text "Page not found" ]
        , Html.p [] [ Html.text "Edit this file at 'src/Pages/ALL_.elm'" ]
        ]
    }
