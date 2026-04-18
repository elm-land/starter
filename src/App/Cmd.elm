module App.Cmd exposing
    ( Cmd(..)
    , none, batch, map
    , broadcast
    , pushUrl
    )

{-|

@docs Cmd
@docs none, batch, map
@docs broadcast

@docs scrollTo, jumpTo
@docs focus, blur
@docs pushUrl
@docs setTheme

-}

import App.Event exposing (Event)


type Cmd msg
    = None
    | Batch (List (Cmd msg))
    | Broadcast Event
    | PushUrl String


none : Cmd msg
none =
    None


batch : List (Cmd msg) -> Cmd msg
batch =
    Batch


broadcast : Event -> Cmd msg
broadcast =
    Broadcast


pushUrl : String -> Cmd msg
pushUrl =
    PushUrl


map : (msg1 -> msg2) -> Cmd msg1 -> Cmd msg2
map fn sub =
    case sub of
        None ->
            None

        Batch list ->
            Batch (List.map (map fn) list)

        Broadcast event ->
            Broadcast event

        PushUrl info ->
            PushUrl info
