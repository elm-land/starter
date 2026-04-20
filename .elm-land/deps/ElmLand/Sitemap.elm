module ElmLand.Sitemap exposing
    ( Sitemap, new, crash
    , Entry, entry
    , optional
    , lastModDate, lastModTime, lastModYear, lastModYearAndMonth
    , priority
    , changeFreq
    , Frequency, always, hourly, daily, weekly, monthly, yearly, never
    , toXmlString
    )

{-|

> _A module for specifying sitemaps that follow [the official
> Sitemap protocol](https://www.sitemaps.org/protocol.html)_

---

⚠️ **Not using the "markdown" router?** You can ignore these module docs!

---


## **How you'll use this module**

For Elm Land apps using the "markdown" router and "mpa" output, you'll be able to
specify a `sitemap: true` option in your Elm Land configuration.

This makes visiting `/sitemap.xml` run your own "src/Sitemap.elm" code to generate
a valid XML file that can be understood by search engines.

    -- module Sitemap exposing (..)


    import ElmLand.Build exposing (..)
    import ElmLand.Frontmatter as Frontmatter
    import ElmLand.Sitemap as Sitemap exposing (Sitemap)

    type alias Data =
        { publishDate : Frontmatter.Date
        }

    decoder : Frontmatter.Decoder Data
    decoder =
        Frontmatter.new Data
            |> Frontmatter.withOptionalField "publishDate" Frontmatter.date

    toSitemap : Context -> List (Page Data) -> Sitemap
    toSitemap { env, now } pages =
        let
            toEntry : Page Data -> Sitemap.Entry
            toEntry page =
                Sitemap.entry page.url
                    |> Sitemap.optional
                        Sitemap.lastModDate
                        page.data.publishDate
        in
        case env "APP_URL" of
            Nothing ->
                Sitemap.crash "Expected $APP_URL"

            Just domain ->
                Sitemap.new
                    { domain = domain
                    , entries = List.map toEntry pages
                    }


# **Sitemaps**

@docs Sitemap, new, crash


# **Entries**

@docs Entry, entry
@docs optional

@docs lastModDate, lastModTime, lastModYear, lastModYearAndMonth
@docs priority
@docs changeFreq


## **Frequencies**

@docs Frequency, always, hourly, daily, weekly, monthly, yearly, never


# **Internals**

@docs toXmlString

-}

import ElmLand.Frontmatter
import ElmLand.Xml as Xml exposing (..)
import Iso8601
import Time



-- SITEMAP


{-| A value that describes your entire `sitemap.xml` file.
-}
type Sitemap
    = Sitemap (Result String Internals)


type alias Internals =
    { entries : List Entry
    }


{-| Create a new sitemap with the given domain and entries.
-}
new :
    { entries : List Entry
    }
    -> Sitemap
new props =
    Sitemap (Ok props)


{-| Crash the sitemap build process at build time.

Particularly useful when a missing environment variable
should prevent a deployment from making it into production.

-}
crash : String -> Sitemap
crash reason =
    Sitemap (Err reason)



-- ENTRY


{-| Represents a single `<url>` entry in your sitemap.
-}
type Entry
    = Entry Entry_


type alias Entry_ =
    { path : String
    , lastMod : Maybe DateTime
    , changeFreq : Maybe Frequency
    , priority : Maybe Float
    }


{-| A helper function for optionally modifying an entry, based on the
presence of an optional field.

    type alias Data =
        { publishDate : Maybe Date
        }

    toEntry : Page Data -> Sitemap.Entry
    toEntry page =
        entry page.url
            |> optional lastModDate page.data.publishDate

-}
optional : (value -> Entry -> Entry) -> Maybe value -> Entry -> Entry
optional fn maybe theEntry =
    case maybe of
        Just value ->
            fn value theEntry

        Nothing ->
            theEntry


{-| Create an entry from a URL path.

    entry "/"

    entry "/blog/123"

    entry "/blog/123"

    entry "/contact-us"

**Note:** The domain will be added for you, no need to use
`++` here

-}
entry : String -> Entry
entry path =
    Entry (Entry_ path Nothing Nothing Nothing)



-- DATE TIME


{-| Represents a [W3C Datetime](https://www.w3.org/TR/NOTE-datetime) value that is allowed to be used with `lastMod`
-}
type DateTime
    = Year Int
    | YearAndMonth Int Time.Month
    | Date ElmLand.Frontmatter.Date
    | Time Time.Posix


{-| Specify this page's last modified datetime with a date value (format: "YYYY-MM-DD")
-}
lastModDate : ElmLand.Frontmatter.Date -> Entry -> Entry
lastModDate d (Entry record) =
    Entry { record | lastMod = Just (Date d) }


{-| Specify this page's last modified datetime with a posix value (format: "YYYY-MM-DDThh:mm:ssZ")
-}
lastModTime : Time.Posix -> Entry -> Entry
lastModTime t (Entry record) =
    Entry { record | lastMod = Just (Time t) }


{-| Specify this page's last modified datetime with only a year (format: "YYYY")
-}
lastModYear : Int -> Entry -> Entry
lastModYear y (Entry record) =
    Entry { record | lastMod = Just (Year y) }


{-| Specify this page's last modified datetime with only a year and a month (format: "YYYY-MM")
-}
lastModYearAndMonth : Int -> Time.Month -> Entry -> Entry
lastModYearAndMonth y m (Entry record) =
    Entry { record | lastMod = Just (YearAndMonth y m) }



-- FREQUENCY


{-| Represents a valid `<changefreq>` value.
-}
type Frequency
    = Always
    | Hourly
    | Daily
    | Weekly
    | Monthly
    | Yearly
    | Never_


{-| Specify how frequently this page is expected to change
-}
changeFreq : Frequency -> Entry -> Entry
changeFreq f (Entry record) =
    Entry { record | changeFreq = Just f }


{-| Pages that change each time they are accessed.
-}
always : Frequency
always =
    Always


{-| Pages that are expected to change hourly.
-}
hourly : Frequency
hourly =
    Hourly


{-| Pages that are expected to change daily.
-}
daily : Frequency
daily =
    Daily


{-| Pages that are expected to change weekly.
-}
weekly : Frequency
weekly =
    Weekly


{-| Pages that are expected to change monthly.
-}
monthly : Frequency
monthly =
    Monthly


{-| Pages that are expected to change yearly.
-}
yearly : Frequency
yearly =
    Yearly


{-| Pages that are expected to never change, like archived URLs.
-}
never : Frequency
never =
    Never_


{-| The priority of this URL relative to other URLs on your site. Valid values range from 0.0 to 1.0.

This value does not affect how your pages are compared to pages on other sites—it only lets the
search engines know which pages you deem most important for the crawlers. The default priority of a page is 0.5.

-}
priority : Float -> Entry -> Entry
priority num (Entry record) =
    Entry { record | priority = Just num }



-- USED BY ELM LAND


{-| Render a sitemap as an XML string
-}
toXmlString : Sitemap -> Result String String
toXmlString (Sitemap result) =
    case result of
        Err reason ->
            Err reason

        Ok { entries } ->
            "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
                ++ Xml.toString
                    (Node "urlset"
                        [ Attr "xmlns" "http://www.sitemaps.org/schemas/sitemap/0.9" ]
                        (Children (List.map toEntryNode entries))
                    )
                |> Ok


toEntryNode : Entry -> Node
toEntryNode (Entry entry_) =
    Node "url"
        []
        (Children <|
            List.concat
                [ [ Node "loc" [] (Children [ Text entry_.path ]) ]
                , case entry_.lastMod of
                    Just d ->
                        [ Node "lastmod" [] (Children [ Text (toDatetimeXmlString d) ]) ]

                    Nothing ->
                        []
                , case entry_.changeFreq of
                    Just f ->
                        [ Node "changefreq" [] (Children [ Text (toFrequencyString f) ]) ]

                    Nothing ->
                        []
                , case entry_.priority of
                    Just f ->
                        [ Node "priority" [] (Children [ Text (String.fromFloat (f |> Basics.clamp 0 1)) ]) ]

                    Nothing ->
                        []
                ]
        )


toDatetimeXmlString : DateTime -> String
toDatetimeXmlString dt =
    case dt of
        Year year ->
            String.fromInt year

        YearAndMonth year month ->
            String.fromInt year ++ "-" ++ fromMonthToString month

        Date { year, month, day } ->
            String.fromInt year ++ "-" ++ fromMonthToString month ++ "-" ++ String.padLeft 2 '0' (String.fromInt day)

        Time posix ->
            Iso8601.fromTime posix


fromMonthToString : Time.Month -> String
fromMonthToString month =
    case month of
        Time.Jan ->
            "01"

        Time.Feb ->
            "02"

        Time.Mar ->
            "03"

        Time.Apr ->
            "04"

        Time.May ->
            "05"

        Time.Jun ->
            "06"

        Time.Jul ->
            "07"

        Time.Aug ->
            "08"

        Time.Sep ->
            "09"

        Time.Oct ->
            "10"

        Time.Nov ->
            "11"

        Time.Dec ->
            "12"


toFrequencyString : Frequency -> String
toFrequencyString freq =
    case freq of
        Always ->
            "always"

        Hourly ->
            "hourly"

        Daily ->
            "daily"

        Weekly ->
            "weekly"

        Monthly ->
            "monthly"

        Yearly ->
            "yearly"

        Never_ ->
            "never"
