module Pages.ALL_ exposing
    ( Model, init
    , Msg, update, subscriptions
    , view
    , Data, decoder
    , toMeta
    )

{-| Handles requests to the "/\*" route.

@docs Model, init
@docs Msg, update, subscriptions
@docs view

@docs Data, decoder

@docs toMeta

-}

import App.Cmd exposing (Cmd)
import App.Sub exposing (Sub)
import Browser
import ElmLand.Build
import ElmLand.Content as Content
import ElmLand.Markdown
import ElmLand.Meta as Meta exposing (Meta)
import Route exposing (Route)
import Shared



-- META (Because you picked "mpa" output mode)


toMeta : Data -> ElmLand.Build.Context -> Meta
toMeta data { env, now } =
    Meta.html [ Meta.lang "en" ]
        [ Meta.meta [ Meta.charset "UTF-8" ]
        , Meta.meta
            [ Meta.name "viewport"
            , Meta.content "width=device-width, initial-scale=1"
            ]
        , Meta.title "ALL Page"
        , Meta.meta
            [ Meta.name "description"
            , Meta.content "This is the description used for all other pages"
            ]
        ]



-- DATA (Because you picked the "markdown" router)


type alias Data =
    { markdown : String
    }


decoder : Content.Decoder Data
decoder =
    Content.new Data
        |> Content.withMarkdownBody



-- CONTEXT


type alias Context =
    { shared : Shared.Model
    , route : Route { all_ : List String }
    , data : Data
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
        [ ElmLand.Markdown.view ctx.data.markdown
        ]
    }
