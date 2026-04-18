module App.Sub exposing
    ( Sub(..), none, batch, map
    , onUrlChanged
    )

{-|

@docs Sub, none, batch, map
@docs onUrlChanged
@docs onKeyDown

-}

import ElmLand.Navigation
import Json.Decode as Json
import Url exposing (Url)


type Sub msg
    = None
    | Batch (List (Sub msg))
    | OnUrlChanged (Url -> msg)


none : Sub msg
none =
    None


batch : List (Sub msg) -> Sub msg
batch =
    Batch


onUrlChanged : (Url -> msg) -> Sub msg
onUrlChanged =
    OnUrlChanged


map : (msg1 -> msg2) -> Sub msg1 -> Sub msg2
map fn sub =
    case sub of
        None ->
            None

        Batch list ->
            Batch (List.map (map fn) list)

        OnUrlChanged toMsg ->
            OnUrlChanged (\arg -> fn (toMsg arg))
