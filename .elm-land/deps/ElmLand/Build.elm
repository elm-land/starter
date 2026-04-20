module ElmLand.Build exposing (Context, Page)

{-| Common types used when generating meta, sitemaps, and RSS feeds.


## **How you'll use this module**

If your Elm Land project is using the "spa/mpa" output mode, the
"sitemap", or the "rss" options, you will have access to some build-time
environment variables when the `elm-land build` command runs.

These allow you to encode different information depending on if you
are building the site for production or just running it locally during
development.

@docs Context, Page

-}

import Time


{-| Context provided by Elm Land at build time.

This provides access to environment variables and
the current time.

    -- Example usage
    toMeta : Build.Context -> Meta
    toMeta { env, now } =
        html [ lang "en" ]
            [ title (env "APP_TITLE" |> Maybe.Default "???")
            ]

-}
type alias Context =
    { env : String -> Maybe String
    , now : Time.Posix
    }


{-| The information provided for each page in your
app when generating a sitemap or RSS feed.
-}
type alias Page data =
    { url : String
    , data : data
    }
