module App.Event exposing (Event(..))

import ElmLand.Navigation
import Url exposing (Url)


type Event
    = UrlChanged Url
    | Navigation ElmLand.Navigation.Event
