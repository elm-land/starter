module ElmLand.Sub exposing
    ( Handler, onEvent, onPlatformSub
    , none, batch
    , onAnimationFrame, onAnimationFrameDelta
    , onClick, onKeyDown, onKeyPress, onKeyUp
    , onMouseDown, onMouseMove, onMouseUp
    , onResize, onVisibilityChange
    , fromHandlerToSub, fromHandlerToMsgs
    )

{-| A helper module for defining your own "Sub" module. Comes
with functions for all the "Sub msg" functions defined in "elm/\*" packages.


## **How you'll use this module**

Elm Land's architecture allows you to define custom subscription for events that
occur in the Elm runtime, from a JavaScript port, or in another part of your Elm
app (like `Shared.update`).

We recommend to use this module in your own `Main` module
when defining how your custom "App.Sub" should be be converted to the
`Platform.Sub` type expected by the Elm runtime.

    -- module Main exposing (main)

    import App.Cmd exposing (Cmd)
    import App.Event exposing (Event)
    import Platform.Cmd
    import Program exposing (Msg)
    import Shared

    -- ...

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

            ...


## **Handlers**

@docs Handler, onEvent, onPlatformSub


### **elm/core**

@docs none, batch


### **elm/browser**

@docs onAnimationFrame, onAnimationFrameDelta
@docs onClick, onKeyDown, onKeyPress, onKeyUp
@docs onMouseDown, onMouseMove, onMouseUp
@docs onResize, onVisibilityChange


## **Internals**

These functions are only exposed for generated Elm Land code.

@docs fromHandlerToSub, fromHandlerToMsgs

-}

import Browser.Events
import Json.Decode as Json
import Platform.Sub
import Time


{-| Handler for `Sub.none`
-}
none : Handler event msg
none =
    HandleSub <| Sub.none


{-| Handler for `Sub.batch`
-}
batch : (subMsg -> Handler event msg) -> List subMsg -> Handler event msg
batch toHandler children =
    HandleBatch (List.map toHandler children)


{-| Handler for listening for a specific event

    import App.Event exposing (Event)
    import App.Sub exposing (Sub)
    import ElmLand.Sub exposing (Handler)

    toPlatformSub : Sub msg -> Handler Event msg
    toPlatformSub sub =
        case sub of
            --
            -- ...
            --
            App.Sub.OnUrlChanged toMsg ->
                ElmLand.Sub.onEvent
                    (\event ->
                        case event of
                            App.Event.UrlChanged url ->
                                Just (toMsg url)

                            _ ->
                                Nothing
                    )

-}
onEvent : (event -> Maybe msg) -> Handler event msg
onEvent toMaybeMsg =
    HandleEvent toMaybeMsg


{-| Handler for creating a standard platform subscription.

This is particularly useful when working with ports:

    import App.Event exposing (Event)
    import App.Sub exposing (Sub)
    import ElmLand.Sub exposing (Handler)

    port onTokenExpired : (Bool -> msg) -> Sub msg

    toPlatformSub : Sub msg -> Handler Event msg
    toPlatformSub sub =
        case sub of
            --
            -- ...
            --
            App.Sub.OnTokenExpired toMsg ->
                ElmLand.Sub.onPlatformSub
                    (onTokenExpired toMsg)

-}
onPlatformSub : Platform.Sub.Sub msg -> Handler event msg
onPlatformSub sub_ =
    HandleSub sub_


{-| Handler for `Browser.Events.onResize`
-}
onResize : (Int -> Int -> msg) -> Handler event msg
onResize handler =
    HandleSub <| Browser.Events.onResize handler


{-| Handler for `Browser.Events.onAnimationFrame`
-}
onAnimationFrame : (Time.Posix -> msg) -> Handler event msg
onAnimationFrame handler =
    HandleSub <| Browser.Events.onAnimationFrame handler


{-| Handler for `Browser.Events.onAnimationFrameDelta`
-}
onAnimationFrameDelta : (Float -> msg) -> Handler event msg
onAnimationFrameDelta handler =
    HandleSub <| Browser.Events.onAnimationFrameDelta handler


{-| Handler for `Browser.Events.onKeyDown`
-}
onKeyDown : Json.Decoder msg -> Handler event msg
onKeyDown decoder =
    HandleSub <| Browser.Events.onKeyDown decoder


{-| Handler for `Browser.Events.onKeyPress`
-}
onKeyPress : Json.Decoder msg -> Handler event msg
onKeyPress decoder =
    HandleSub <| Browser.Events.onKeyPress decoder


{-| Handler for `Browser.Events.onKeyUp`
-}
onKeyUp : Json.Decoder msg -> Handler event msg
onKeyUp decoder =
    HandleSub <| Browser.Events.onKeyUp decoder


{-| Handler for `Browser.Events.onClick`
-}
onClick : Json.Decoder msg -> Handler event msg
onClick decoder =
    HandleSub <| Browser.Events.onClick decoder


{-| Handler for `Browser.Events.onMouseDown`
-}
onMouseDown : Json.Decoder msg -> Handler event msg
onMouseDown decoder =
    HandleSub <| Browser.Events.onMouseDown decoder


{-| Handler for `Browser.Events.onMouseMove`
-}
onMouseMove : Json.Decoder msg -> Handler event msg
onMouseMove decoder =
    HandleSub <| Browser.Events.onMouseMove decoder


{-| Handler for `Browser.Events.onMouseUp`
-}
onMouseUp : Json.Decoder msg -> Handler event msg
onMouseUp decoder =
    HandleSub <| Browser.Events.onMouseUp decoder


{-| Handler for `Browser.Events.onVisibilityChange`
-}
onVisibilityChange : (Browser.Events.Visibility -> msg) -> Handler event msg
onVisibilityChange fn =
    HandleSub <| Browser.Events.onVisibilityChange fn



-- HANDLERS


{-| When converting an "App.Sub" to a "Platform.Sub", you'll be asked to provide
a `toPlatformSub` function.

This type represents if a given app subscription should be translated into a standard
platform subscription or emit a message for a custom "App.Event"

-}
type Handler event msg
    = HandleSub (Platform.Sub.Sub msg)
    | HandleEvent (event -> Maybe msg)
    | HandleBatch (List (Handler event msg))



-- INTERNALS


{-| INTERNAL USE ONLY

Used by Elm Land to register subscriptions with the Elm runtime

-}
fromHandlerToSub : Handler event msg -> Platform.Sub.Sub msg
fromHandlerToSub handler =
    case handler of
        HandleSub sub_ ->
            sub_

        HandleEvent _ ->
            Platform.Sub.none

        HandleBatch inner ->
            Platform.Sub.batch (List.map fromHandlerToSub inner)


{-| INTERNAL USE ONLY

Used by Elm Land to find messages to emit for a given event

-}
fromHandlerToMsgs : event -> Handler event msg -> List msg
fromHandlerToMsgs event_ handler =
    case handler of
        HandleSub _ ->
            []

        HandleEvent fn ->
            case fn event_ of
                Just msg ->
                    [ msg ]

                Nothing ->
                    []

        HandleBatch inner ->
            List.concatMap (fromHandlerToMsgs event_) inner
