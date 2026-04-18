module Main exposing (main, toMeta)

import App.Cmd exposing (Cmd)
import App.Event exposing (Event)
import App.Sub exposing (Sub)
import Browser.Navigation exposing (Key)
import ElmLand.Build
import ElmLand.Cmd
import ElmLand.Meta as Meta exposing (Meta)
import ElmLand.Sub
import Json.Decode as Json
import Platform.Cmd
import Platform.Sub
import Program exposing (Msg, Program)
import Shared
import Url exposing (Url)


toMeta : ElmLand.Build.Context -> Meta
toMeta { env, now } =
    Meta.html [ Meta.lang "en" ]
        [ Meta.meta [ Meta.charset "UTF-8" ]
        , Meta.meta
            [ Meta.name "viewport"
            , Meta.content "width=device-width, initial-scale=1"
            ]
        , Meta.title "Elm Online"
        , Meta.meta
            [ Meta.name "description"
            , Meta.content "Create and share Elm projects in the browser"
            ]
        ]


main : Program
main =
    Program.new
        { toPlatformCmd = toPlatformCmd
        , toPlatformSub = toPlatformSub
        , onUrlChangedEvent = App.Event.UrlChanged
        }


toPlatformCmd :
    { url : Url
    , key : Key
    , shared : Shared.Model
    , toMsgsForEvent : Event -> List Msg
    }
    -> Cmd Msg
    -> ( Shared.Model, Platform.Cmd.Cmd Msg )
toPlatformCmd ({ shared } as ctx) cmd =
    case cmd of
        App.Cmd.None ->
            ElmLand.Cmd.none ctx

        App.Cmd.Batch list ->
            ElmLand.Cmd.batch ctx toPlatformCmd list

        App.Cmd.Broadcast event ->
            ElmLand.Cmd.broadcast ctx event

        App.Cmd.PushUrl url ->
            ElmLand.Cmd.pushUrl ctx url


toPlatformSub : Sub Msg -> ElmLand.Sub.Handler Event Msg
toPlatformSub customSub =
    case customSub of
        App.Sub.None ->
            ElmLand.Sub.none

        App.Sub.Batch list ->
            ElmLand.Sub.batch toPlatformSub list

        App.Sub.OnUrlChanged toMsg ->
            ElmLand.Sub.onEvent
                (\event ->
                    case event of
                        App.Event.UrlChanged url ->
                            Just (toMsg url)

                        _ ->
                            Nothing
                )
