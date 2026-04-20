module ElmLand.Rss exposing
    ( Rss, new, crash
    , Channel, channel
    , language, copyright, managingEditor, webMaster, pubDate, lastBuildDate, category, generator, docs, cloud, ttl, image, rating, textInput, skipHours, skipDays
    , Item, item
    , description, author, itemCategory, comments, enclosure, guid, itemPubDate, source
    , toXmlString
    )

{-|

> _A module that lets you specify how your `/rss.xml` file is generated. Based on [the RSS 2.0 specification](https://cyber.harvard.edu/rss/rss.html)._

---

⚠️ **Not using the "markdown" router?** You can ignore these module docs!

---


## **How you'll use this module**

For Elm Land apps using the "markdown" router and "mpa" output, you'll be able to
specify a `rss: true` option in your Elm Land configuration.

This makes visiting `/rss.xml` run your own "src/Rss.elm" code to generate
a valid XML file that can be understood by RSS readers.

    -- module Rss exposing (..)


    import ElmLand.Build exposing (..)
    import ElmLand.Frontmatter as Frontmatter
    import ElmLand.Rss as Rss exposing (Rss)

    type alias Data =
        { title : String
        }

    decoder : Frontmatter.Decoder Data
    decoder =
        Frontmatter.new Data
            |> Frontmatter.withRequiredField
                "title"
                Frontmatter.string

    toRss : Context -> List (Page Data) -> Rss
    toRss { env, now } pages =
        let
            toRssItem : Page Data -> Maybe Rss.Item
            toRssItem page =
                if String.startsWith "/blog" page.url then
                    Just
                        (Rss.item
                            { title = page.title
                            , link = page.url
                            }
                        )

                else
                    Nothing
        in
        case env "APP_URL" of
            Nothing ->
                Rss.crash "Expected $APP_URL"

            Just domain ->
                Rss.new
                    { channel =
                        Rss.channel
                            { title = "My cool app"
                            , link = domain
                            , description = "This is where I share cool projects."
                            }
                    , items = List.filterMap toRssItem pages
                    }


# **RSS Feeds**

@docs Rss, new, crash


# **Channels**

@docs Channel, channel
@docs language, copyright, managingEditor, webMaster, pubDate, lastBuildDate, category, generator, docs, cloud, ttl, image, rating, textInput, skipHours, skipDays


# **Items**

@docs Item, item
@docs description, author, itemCategory, comments, enclosure, guid, itemPubDate, source


# **Internals**

@docs toXmlString

-}

import ElmLand.Xml exposing (..)
import Time



-- RSS


{-| Represents the content for your "rss.xml" file.
-}
type Rss
    = Rss
        (Result
            String
            { channel : Channel
            , items : List Item
            }
        )


{-| Create a new RSS feed by specifying channel options and the
items featured in your RSS feed.
-}
new :
    { channel : Channel
    , items : List Item
    }
    -> Rss
new props =
    Rss (Ok props)


{-| Intentionally throw an error during RSS feed generation to
prevent building your site when a certain condition is not met.
-}
crash : String -> Rss
crash reason =
    Rss (Err reason)


{-| Used by Elm Land internally to convert your `Rss` value into
a nicely-encoded XML string
-}
toXmlString : Rss -> Result String String
toXmlString (Rss r) =
    case r of
        Ok x ->
            Ok
                (toString
                    (Node "rss"
                        [ Attr "version" "2.0" ]
                        (Children [ toChannelNode x.channel x.items ])
                    )
                )

        Err e ->
            Err e



-- CHANNEL


{-| Represents options for your RSS "channel"
-}
type Channel
    = Channel Channel_


{-| Create a new RSS channel with the required options.
-}
channel :
    { title : String
    , link : String
    , description : String
    }
    -> Channel
channel props =
    Channel
        (Channel_
            props.title
            props.link
            props.description
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
        )
        |> generator "Elm Land 1.0.0"


type alias Channel_ =
    { title : String
    , link : String
    , description : String
    , language : Maybe String
    , copyright : Maybe String
    , managingEditor : Maybe String
    , webMaster : Maybe String
    , pubDate : Maybe String
    , lastBuildDate : Maybe String
    , category : Maybe Category
    , generator : Maybe String
    , docs : Maybe String
    , cloud : Maybe Cloud
    , ttl : Maybe Int
    , image : Maybe Image
    , rating : Maybe String
    , textInput : Maybe TextInput
    , skipHours : Maybe (List Int)
    , skipDays : Maybe (List Time.Weekday)
    }


{-| The language the channel is written in. This allows aggregators to group all Italian language sites, for example, on a single page. A list of allowable values for this element, as provided by Netscape, is here. You may also use values defined by the W3C.
-}
language : String -> Channel -> Channel
language x (Channel info) =
    Channel { info | language = Just x }


{-| Copyright notice for content in the channel.
-}
copyright : String -> Channel -> Channel
copyright x (Channel info) =
    Channel { info | copyright = Just x }


{-| Email address for person responsible for editorial content.
-}
managingEditor : String -> Channel -> Channel
managingEditor x (Channel info) =
    Channel { info | managingEditor = Just x }


{-| Email address for person responsible for technical issues relating to channel.
-}
webMaster : String -> Channel -> Channel
webMaster x (Channel info) =
    Channel { info | webMaster = Just x }


{-| The publication date for the content in the channel. For example, the New York Times publishes on a daily basis, the publication date flips once every 24 hours. That's when the pubDate of the channel changes. All date-times in RSS conform to the Date and Time Specification of RFC 822, with the exception that the year may be expressed with two characters or four characters (four preferred).
-}
pubDate : String -> Channel -> Channel
pubDate x (Channel info) =
    Channel { info | pubDate = Just x }


{-| The last time the content of the channel changed.
-}
lastBuildDate : String -> Channel -> Channel
lastBuildDate x (Channel info) =
    Channel { info | lastBuildDate = Just x }


{-| Specify one or more categories that the channel belongs to. Follows the same rules as the `<item>`-level category element.
-}
category : String -> Maybe String -> Channel -> Channel
category n d (Channel info) =
    Channel { info | category = Just (Category n d) }


{-| A string indicating the program used to generate the channel.
-}
generator : String -> Channel -> Channel
generator x (Channel info) =
    Channel { info | generator = Just x }


{-| A URL that points to the documentation for the format used in the RSS file. It's probably a pointer to this page. It's for people who might stumble across an RSS file on a Web server 25 years from now and wonder what it is.
-}
docs : String -> Channel -> Channel
docs x (Channel info) =
    Channel { info | docs = Just x }


{-| Allows processes to register with a cloud to be notified of updates to the channel, implementing a lightweight publish-subscribe protocol for RSS feeds.
-}
cloud : Cloud -> Channel -> Channel
cloud x (Channel info) =
    Channel { info | cloud = Just x }


{-| ttl stands for time to live. It's a number of minutes that indicates how long a channel can be cached before refreshing from the source.
-}
ttl : Int -> Channel -> Channel
ttl x (Channel info) =
    Channel { info | ttl = Just x }


{-| Specifies a GIF, JPEG or PNG image that can be displayed with the channel.
-}
image : Image -> Channel -> Channel
image x (Channel info) =
    Channel { info | image = Just x }


{-| The PICS rating for the channel.
-}
rating : String -> Channel -> Channel
rating x (Channel info) =
    Channel { info | rating = Just x }


{-| Specifies a text input box that can be displayed with the channel.
-}
textInput : TextInput -> Channel -> Channel
textInput x (Channel info) =
    Channel { info | textInput = Just x }


{-| A hint for aggregators telling them which hours they can skip. This element contains up to 24 `<hour>` sub-elements whose value is a number between 0 and 23, representing a time in GMT, when aggregators, if they support the feature, may not read the channel on hours listed in the `<skipHours>` element. The hour beginning at midnight is hour zero.
-}
skipHours : List Int -> Channel -> Channel
skipHours x (Channel info) =
    Channel { info | skipHours = Just x }


{-| A hint for aggregators telling them which days they can skip. This element contains up to seven `<day>` sub-elements whose value is Monday, Tuesday, Wednesday, Thursday, Friday, Saturday or Sunday. Aggregators may not read the channel during days listed in the `<skipDays>` element.
-}
skipDays : List Time.Weekday -> Channel -> Channel
skipDays x (Channel info) =
    Channel { info | skipDays = Just x }



-- ITEM


{-| Represents an individual item in your RSS feed (like details for a specific blog post).
-}
type Item
    = Item Item_


{-| Create a new RSS item for your feed with the required arguments.
-}
item :
    { title : String
    , link : String
    }
    -> Item
item props =
    Item
        (Item_ props.title
            props.link
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
            Nothing
        )


{-| Include a `<description>` with this RSS item
-}
description : String -> Item -> Item
description x (Item info) =
    Item { info | description = Just x }


{-| Include a `<author>` with this RSS item
-}
author : String -> Item -> Item
author x (Item info) =
    Item { info | author = Just x }


{-| Include a `<category>` with this RSS item
-}
itemCategory : String -> Item -> Item
itemCategory x (Item info) =
    Item { info | category = Just x }


{-| Include a `<comments>` with this RSS item
-}
comments : String -> Item -> Item
comments x (Item info) =
    Item { info | comments = Just x }


{-| Include a `<enclosure>` with this RSS item
-}
enclosure : Enclosure -> Item -> Item
enclosure x (Item info) =
    Item { info | enclosure = Just x }


{-| Include a `<guid>` with this RSS item
-}
guid : String -> Item -> Item
guid x (Item info) =
    Item { info | guid = Just x }


{-| Include a `<pubDate>` with this RSS item
-}
itemPubDate : String -> Item -> Item
itemPubDate x (Item info) =
    Item { info | pubDate = Just x }


{-| Include a `<source>` with this RSS item
-}
source : String -> Item -> Item
source x (Item info) =
    Item { info | source = Just x }



-- INTERNALS


type alias Category =
    { name : String
    , domain : Maybe String
    }


toCategoryNode : Category -> Node
toCategoryNode x =
    Node "category"
        (case x.domain of
            Just d ->
                [ Attr "domain" d ]

            Nothing ->
                []
        )
        (Children [ Text x.name ])


type alias Cloud =
    { domain : String
    , port_ : Int
    , path : String
    , registerProcedure : String
    , protocol : String
    }


toCloudNode : Cloud -> Node
toCloudNode x =
    Node "cloud"
        [ Attr "domain" x.domain
        , Attr "port" (String.fromInt x.port_)
        , Attr "path" x.path
        , Attr "registerProcedure" x.registerProcedure
        , Attr "protocol" x.protocol
        ]
        SelfClosing


type alias Image =
    { url : String
    , title : String
    , link : String
    , width : Maybe Int
    , height : Maybe Int
    , description : Maybe String
    }


toImageNode : Image -> Node
toImageNode x =
    Node "image"
        []
        (Children <|
            List.concat
                [ [ Node "url" [] (Children [ Text x.url ]) ]
                , [ Node "title" [] (Children [ Text x.title ]) ]
                , [ Node "link" [] (Children [ Text x.link ]) ]
                , case x.width of
                    Nothing ->
                        []

                    Just w ->
                        [ Node "width" [] (Children [ Text (String.fromInt w) ]) ]
                , case x.height of
                    Nothing ->
                        []

                    Just h ->
                        [ Node "height" [] (Children [ Text (String.fromInt h) ]) ]
                , case x.description of
                    Nothing ->
                        []

                    Just d ->
                        [ Node "description" [] (Children [ Text d ]) ]
                ]
        )


type alias TextInput =
    { title : String
    , description : String
    , name : String
    , link : String
    }


toTextInputNode : TextInput -> Node
toTextInputNode x =
    Node "textInput"
        []
        (Children <|
            List.concat
                [ [ Node "title" [] (Children [ Text x.title ]) ]
                , [ Node "description" [] (Children [ Text x.description ]) ]
                , [ Node "name" [] (Children [ Text x.name ]) ]
                , [ Node "link" [] (Children [ Text x.link ]) ]
                ]
        )


type alias Item_ =
    { title : String
    , link : String
    , description : Maybe String
    , author : Maybe String
    , category : Maybe String
    , comments : Maybe String
    , enclosure : Maybe Enclosure
    , guid : Maybe String
    , pubDate : Maybe String
    , source : Maybe String
    }


toItemNode : Item -> Node
toItemNode (Item i) =
    Node "item"
        []
        (Children
            (List.concat
                [ [ Node "title" [] (Children [ Text i.title ]) ]
                , [ Node "link" [] (Children [ Text i.link ]) ]
                , maybe i.description <| \x -> [ Node "description" [] (Children [ Text x ]) ]
                , maybe i.author <| \x -> [ Node "author" [] (Children [ Text x ]) ]
                , maybe i.category <| \x -> [ Node "category" [] (Children [ Text x ]) ]
                , maybe i.comments <| \x -> [ Node "comments" [] (Children [ Text x ]) ]
                , maybe i.enclosure <| \x -> [ toEnclosureNode x ]
                , maybe i.guid <| \x -> [ Node "guid" [] (Children [ Text x ]) ]
                , maybe i.pubDate <| \x -> [ Node "pubDate" [] (Children [ Text x ]) ]
                , maybe i.source <| \x -> [ Node "source" [] (Children [ Text x ]) ]
                ]
            )
        )


type alias Enclosure =
    { url : String
    , length : Int
    , type_ : String
    }


toEnclosureNode : Enclosure -> Node
toEnclosureNode e =
    Node "enclosure"
        [ Attr "url" e.url
        , Attr "length" (String.fromInt e.length)
        , Attr "type" e.type_
        ]
        SelfClosing


toSkipHoursNode : List Int -> Node
toSkipHoursNode hours =
    Node "skipHours"
        []
        (Children
            (List.map
                (\x -> Node "hour" [] (Children [ Text (String.fromInt x) ]))
                hours
            )
        )


toSkipDaysNode : List Time.Weekday -> Node
toSkipDaysNode days =
    Node "skipDays"
        []
        (Children
            (List.map
                (\x -> Node "day" [] (Children [ Text (toWeekdayName x) ]))
                days
            )
        )


toWeekdayName : Time.Weekday -> String
toWeekdayName weekday =
    case weekday of
        Time.Mon ->
            "Monday"

        Time.Tue ->
            "Tuesday"

        Time.Wed ->
            "Wednesday"

        Time.Thu ->
            "Thursday"

        Time.Fri ->
            "Friday"

        Time.Sat ->
            "Saturday"

        Time.Sun ->
            "Sunday"


toChannelNode : Channel -> List Item -> Node
toChannelNode (Channel c) items =
    Node "channel"
        []
        (Children
            (List.concat
                [ [ Node "title" [] (Children [ Text c.title ]) ]
                , [ Node "link" [] (Children [ Text c.link ]) ]
                , [ Node "description" [] (Children [ Text c.description ]) ]
                , maybe c.language <| \x -> [ Node "language" [] (Children [ Text x ]) ]
                , maybe c.copyright <| \x -> [ Node "copyright" [] (Children [ Text x ]) ]
                , maybe c.managingEditor <| \x -> [ Node "managingEditor" [] (Children [ Text x ]) ]
                , maybe c.webMaster <| \x -> [ Node "webMaster" [] (Children [ Text x ]) ]
                , maybe c.pubDate <| \x -> [ Node "pubDate" [] (Children [ Text x ]) ]
                , maybe c.lastBuildDate <| \x -> [ Node "lastBuildDate" [] (Children [ Text x ]) ]
                , maybe c.category <| \x -> [ toCategoryNode x ]
                , maybe c.generator <| \x -> [ Node "generator" [] (Children [ Text x ]) ]
                , maybe c.docs <| \x -> [ Node "docs" [] (Children [ Text x ]) ]
                , maybe c.cloud <| \x -> [ toCloudNode x ]
                , maybe c.ttl <| \x -> [ Node "ttl" [] (Children [ Text (String.fromInt x) ]) ]
                , maybe c.image <| \x -> [ toImageNode x ]
                , maybe c.rating <| \x -> [ Node "rating" [] (Children [ Text x ]) ]
                , maybe c.textInput <| \x -> [ toTextInputNode x ]
                , maybe c.skipHours <| \x -> [ toSkipHoursNode x ]
                , maybe c.skipDays <| \x -> [ toSkipDaysNode x ]
                , List.map toItemNode items
                ]
            )
        )


maybe : Maybe a -> (a -> List x) -> List x
maybe m fn =
    case m of
        Nothing ->
            []

        Just v ->
            fn v
