module ElmLand.Cmd exposing
    ( none, batch
    , request
    , pushUrl, replaceUrl, back, forward, load, reload, reloadAndSkipCache
    , focus, blur, getViewport, getViewportOf, setViewport, setViewportOf, getElement
    , broadcast, sendMsg, sendMsgAfterDelay
    )

{-|

> _"A collection of functions that help you create the Elm runtime's
> `Platform.Cmd` values from your own custom `App.Cmd` type."_


## **How you'll use this module**

Elm Land's architecture allows you to perform custom commands that can be sent
as normal Elm commands or update the `Shared.Model` used across your app.

We recommend to use this module in your own `Main` module
when defining how your custom "App.Cmd" should be handled by the
Elm runtime.

    -- module Main exposing (main)

    import App.Cmd exposing (Cmd)
    import App.Event exposing (Event)
    import Platform.Cmd
    import Program exposing (Msg)
    import Shared

    -- ...

    toPlatformCmd :
        { url : Url
        , key : Key
        , shared : Shared.Model
        , toMsgsForEvent : Event -> List Msg
        }
        -> App.Cmd.Cmd Msg
        -> ( Shared.Model, Platform.Cmd.Cmd Msg )
    toPlatformCmd ctx cmd =
        case cmd of
            App.Cmd.None ->
                ElmLand.Cmd.none ctx

            App.Cmd.Batch inner ->
                ElmLand.Cmd.batch ctx toPlatformCmd inner

            ...


# **@elm/core**

Functions for performing "elm/core" commands.

@docs none, batch


# **@elm/http**

Functions for performing "elm/http" commands.

@docs request


# **@elm/browser**

Functions for performing "elm/browser" commands.

@docs pushUrl, replaceUrl, back, forward, load, reload, reloadAndSkipCache

@docs focus, blur, getViewport, getViewportOf, setViewport, setViewportOf, getElement


# **Other useful stuff**

Functions for other common Elm Land needs.

@docs broadcast, sendMsg, sendMsgAfterDelay

-}

import Browser.Dom
import Browser.Navigation exposing (Key)
import ElmLand.Http
import ElmLand.Sub
import Platform.Cmd as Platform
import Process
import Task
import Url exposing (Url)



-- ELM/CORE


{-| Performs [Cmd.none](#/packages/elm/core/latest/Platform-Cmd#none) without modifying the shared model.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            App.Cmd.None ->
                ElmLand.Cmd.none ctx

            ...

-}
none : { ctx | shared : shared } -> ( shared, Platform.Cmd msg )
none ctx =
    ( ctx.shared, Platform.none )


{-| Performs [Cmd.batch](/packages/elm/core/latest/Platform-Cmd#batch),
applying any shared model updates from in list order.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            -- ...

            App.Cmd.Batch list ->
                ElmLand.Cmd.batch ctx toPlatformCmd list

            ...

-}
batch :
    { ctx | shared : shared }
    -> ({ ctx | shared : shared } -> appCmd -> ( shared, Platform.Cmd msg ))
    -> List appCmd
    -> ( shared, Platform.Cmd msg )
batch ctx handle appCmds =
    appCmds
        |> List.foldl
            (\appCmd ( sharedSoFar, cmdsSoFar ) ->
                appCmd
                    |> handle { ctx | shared = sharedSoFar }
                    |> Tuple.mapSecond (\newCmd -> newCmd :: cmdsSoFar)
            )
            ( ctx.shared, [] )
        |> Tuple.mapSecond (List.reverse >> Platform.batch)



-- ELM/HTTP


{-| Performs [Http.request](/packages/elm/http/latest/Http#request),
using a [`ElmLand.Http.Request`](/packages/elm-land/deps/1.0.0/ElmLand-Http#Request) value

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Http request ->
                ElmLand.Cmd.request ctx request

            ...

-}
request :
    { ctx | shared : shared }
    -> ElmLand.Http.Request msg
    -> ( shared, Platform.Cmd msg )
request ctx req =
    ( ctx.shared, ElmLand.Http.toCmd req )



-- ELM/BROWSER


{-| Performs [Browser.Navigation.pushUrl](/packages/elm/browser/latest/Browser-Navigation#pushUrl) with
the provided URL.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.PushUrl url ->
                ElmLand.Cmd.pushUrl ctx url

            ...


### **Suggestion: Type-safe navigation**

For more type-safe routing, you can define custom commands like
`PushRoute` or `PushPath` that use the generated `Route` or `Route.Path`
types created by Elm Land. This means if you delete an Elm Land page, you
will get nice Elm compiler messages if that results in broken links!

-}
pushUrl :
    { ctx | shared : shared, key : Key }
    -> String
    -> ( shared, Platform.Cmd msg )
pushUrl ctx url =
    ( ctx.shared
    , Browser.Navigation.pushUrl ctx.key url
    )


{-| Performs [Browser.Navigation.replaceUrl](/packages/elm/browser/latest/Browser-Navigation#replaceUrl) with
the provided URL.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.ReplaceUrl url ->
                ElmLand.Cmd.replaceUrl ctx url

            ...

_**Note:** Take a look at the suggestion above on ["Type-safe navigation"](#-suggestion-type-safe-navigation-)_

-}
replaceUrl :
    { ctx | shared : shared, key : Key }
    -> String
    -> ( shared, Platform.Cmd msg )
replaceUrl ctx url =
    ( ctx.shared
    , Browser.Navigation.replaceUrl ctx.key url
    )


{-| Performs [Browser.Navigation.back](/packages/elm/browser/latest/Browser-Navigation#back)

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Back amount ->
                ElmLand.Cmd.back ctx amount

            ...

-}
back :
    { ctx | shared : shared, key : Key }
    -> Int
    -> ( shared, Platform.Cmd msg )
back ctx amount =
    ( ctx.shared
    , Browser.Navigation.back ctx.key amount
    )


{-| Performs [Browser.Navigation.forward](/packages/elm/browser/latest/Browser-Navigation#forward)

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Forward amount ->
                ElmLand.Cmd.forward ctx amount

            ...

-}
forward :
    { ctx | shared : shared, key : Key }
    -> Int
    -> ( shared, Platform.Cmd msg )
forward ctx amount =
    ( ctx.shared
    , Browser.Navigation.forward ctx.key amount
    )


{-| Performs [Browser.Navigation.load](/packages/elm/browser/latest/Browser-Navigation#load) for navigating
to an external link using the provided URL.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Load href ->
                ElmLand.Cmd.load ctx href

            ...

-}
load :
    { ctx | shared : shared }
    -> String
    -> ( shared, Platform.Cmd msg )
load ctx url =
    ( ctx.shared
    , Browser.Navigation.load url
    )


{-| Performs [Browser.Navigation.reload](/packages/elm/browser/latest/Browser-Navigation#reload)
to reload the current page.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Reload ->
                ElmLand.Cmd.reload ctx

            ...

-}
reload :
    { ctx | shared : shared }
    -> ( shared, Platform.Cmd msg )
reload ctx =
    ( ctx.shared
    , Browser.Navigation.reload
    )


{-| Performs [Browser.Navigation.reloadAndSkipCache](/packages/elm/browser/latest/Browser-Navigation#reloadAndSkipCache)
to reload the current page without using the browser cache.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.ReloadAndSkipCache ->
                ElmLand.Cmd.reloadAndSkipCache ctx

            ...

-}
reloadAndSkipCache :
    { ctx | shared : shared }
    -> ( shared, Platform.Cmd msg )
reloadAndSkipCache ctx =
    ( ctx.shared
    , Browser.Navigation.reloadAndSkipCache
    )


{-| Performs [Browser.Dom.focus](/packages/elm/browser/latest/Browser-Dom#focus)
to get focus for a DOM node.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Blur id onResult ->
                ElmLand.Cmd.focus ctx id onResult

            ...

-}
focus :
    { ctx | shared : shared }
    -> String
    -> (Result Browser.Dom.Error () -> msg)
    -> ( shared, Platform.Cmd msg )
focus ctx id onResult =
    ( ctx.shared
    , Browser.Dom.focus id
        |> Task.attempt onResult
    )


{-| Performs [Browser.Dom.blur](/packages/elm/browser/latest/Browser-Dom#blur)
to lose focus for a DOM node.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Blur id onResult ->
                ElmLand.Cmd.blur ctx id onResult

            ...

-}
blur :
    { ctx | shared : shared }
    -> String
    -> (Result Browser.Dom.Error () -> msg)
    -> ( shared, Platform.Cmd msg )
blur ctx id onResult =
    ( ctx.shared
    , Browser.Dom.blur id
        |> Task.attempt onResult
    )


{-| Performs [Browser.Dom.getViewport](/packages/elm/browser/latest/Browser-Dom#getViewport)
to get information on the current viewport of the browser.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.GetViewport toMsg ->
                ElmLand.Cmd.getViewport ctx toMsg

            ...

-}
getViewport :
    { ctx | shared : shared }
    -> (Browser.Dom.Viewport -> msg)
    -> ( shared, Platform.Cmd msg )
getViewport ctx toMsg =
    ( ctx.shared
    , Browser.Dom.getViewport
        |> Task.perform toMsg
    )


{-| Performs [Browser.Dom.getViewportOf](/packages/elm/browser/latest/Browser-Dom#getViewportOf)
to get information on the viewport for a DOM node by ID.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.GetViewportOf id toMsg ->
                ElmLand.Cmd.getViewportOf ctx id toMsg

            ...

-}
getViewportOf :
    { ctx | shared : shared }
    -> String
    -> (Result Browser.Dom.Error Browser.Dom.Viewport -> msg)
    -> ( shared, Platform.Cmd msg )
getViewportOf ctx id toMsg =
    ( ctx.shared
    , Browser.Dom.getViewportOf id
        |> Task.attempt toMsg
    )


{-| Performs [Browser.Dom.setViewport](/packages/elm/browser/latest/Browser-Dom#setViewport)
to set the scroll position for the current viewport of the browser.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.SetViewport x y msg ->
                ElmLand.Cmd.setViewport ctx x y msg

            ...

_**Note:** This is great for scrolling to the top of the page._

-}
setViewport :
    { ctx | shared : shared }
    -> Float
    -> Float
    -> msg
    -> ( shared, Platform.Cmd msg )
setViewport ctx x y msg =
    ( ctx.shared
    , Browser.Dom.setViewport x y
        |> Task.perform (always msg)
    )


{-| Performs [Browser.Dom.setViewportOf](/packages/elm/browser/latest/Browser-Dom#setViewportOf)
to set the scroll position for a specific DOM node.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.SetViewportOf id x y toMsg ->
                ElmLand.Cmd.setViewportOf ctx id x y toMsg

            ...

-}
setViewportOf :
    { ctx | shared : shared }
    -> String
    -> Float
    -> Float
    -> (Result Browser.Dom.Error () -> msg)
    -> ( shared, Platform.Cmd msg )
setViewportOf ctx id x y toMsg =
    ( ctx.shared
    , Browser.Dom.setViewportOf id x y
        |> Task.attempt toMsg
    )


{-| Performs [Browser.Dom.getElement](/packages/elm/browser/latest/Browser-Dom#getElement)
to get position information for a DOM node by ID.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.GetElement id toMsg ->
                ElmLand.Cmd.getElement ctx id toMsg

            ...

-}
getElement :
    { ctx | shared : shared }
    -> String
    -> (Result Browser.Dom.Error Browser.Dom.Element -> msg)
    -> ( shared, Platform.Cmd msg )
getElement ctx id toMsg =
    ( ctx.shared
    , Browser.Dom.getElement id
        |> Task.attempt toMsg
    )



-- OTHER


{-| A helper function for sending a `msg` as a `Cmd msg`.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.SendMsg msg ->
                ElmLand.Cmd.sendMsg ctx msg

            ...

-}
sendMsg : { ctx | shared : shared } -> msg -> ( shared, Platform.Cmd msg )
sendMsg ctx msg =
    ( ctx.shared
    , Task.succeed msg |> Task.perform identity
    )


{-| A helper function for sending a `msg` as a `Cmd msg` after a given delay in milliseconds.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.SendMsgAfterDelay delay msg ->
                ElmLand.Cmd.sendMsgAfterDelay ctx delay msg

            ...

-}
sendMsgAfterDelay :
    { ctx | shared : shared }
    -> Float
    -> msg
    -> ( shared, Platform.Cmd msg )
sendMsgAfterDelay ctx delayInMs msg =
    ( ctx.shared
    , Process.sleep delayInMs
        |> Task.perform (\_ -> msg)
    )


{-| In Elm Land, you can define your own custom subscriptions with `App.Sub`. A custom
subscription involves:

1.  Defining an event that you are interested in sharing.
2.  **Broadcasting that event from any page, layout, or module** \*
3.  Subscribing to those events anywhere you like.

This function allows you to handle the second item: broadcasting events.

    -- Example usage

    toPlatformCmd ctx cmd =
        case cmd of
            ...

            App.Cmd.Broadcast event ->
                ElmLand.Cmd.broadcast ctx event

            ...

-}
broadcast :
    { ctx | shared : shared, toMsgsForEvent : event -> List msg }
    -> event
    -> ( shared, Platform.Cmd msg )
broadcast ctx event =
    ( ctx.shared
    , ctx.toMsgsForEvent event
        |> List.map (Task.succeed >> Task.perform identity)
        |> Platform.batch
    )
