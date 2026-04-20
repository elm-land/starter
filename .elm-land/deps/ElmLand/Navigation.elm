module ElmLand.Navigation exposing
    ( Event(..)
    , Problem(..)
    )

{-|

> _Types related to the data-fetching process that occurs during navigation when
> using the the "markdown" router mode._

---

⚠️ **Not using the "markdown" router?** You can ignore these module docs!

---


## **How you'll use this module**

If you are using Elm Land's `markdown` router, the generated `Elm.Program.new` function will
register an `App.Event` for navigation events that occur on click.

You'll import this module when annotating your types and customizing how things should behave
when a user clicks a link from one page to another.

@docs Event
@docs Problem

-}

import Http
import Json.Decode
import Url exposing (Url)


{-| When Elm Land navigates to a new page, it must first fetch data for
that page. These events occur in "ElmLand.Program" and are provided
so you can show loading UI and gracefully handle any HTTP errors
that occur during navigation.
-}
type Event
    = Start Url
    | Success
    | Failure Url Http.Error


{-| When using Elm Land's "markdown" mode, there are two kinds
of errors that might prevent the app from loading a page:

  - 404: There is no data for that page (no markdown file found)
  - 500: The data for that page did not match our expectations (decoder failed)

In either case, our Elm app doesn't crash– it loads the "src/Pages/ERROR\_.elm"
page and provides the "Problem" as context.

-}
type Problem
    = Problem404
    | Problem500 Json.Decode.Error
