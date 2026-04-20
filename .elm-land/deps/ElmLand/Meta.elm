module ElmLand.Meta exposing
    ( Meta, html
    , Tag
    , title, base
    , link, style, meta, script, noscript
    , none, batch, optional, crash
    , Attribute, attribute
    , as_, async, blocking, charset, class, content, crossorigin, defer, disabled, fetchpriority
    , href, hreflang, httpEquiv, id, imagesizes, imagesrcset, integrity, lang, media
    , name, nomodule, property, referrerpolicy, rel, sizes, target, title_, type_, xmlns
    , encode
    )

{-| _Helpers for defining the HTML tags that should render in your initial HTML on page load– helpful for SEO and social media previews._

---

⚠️ **Not using the "mpa" or "spa" output mode?** You can ignore these module docs!

---


## **How you'll use this module**

  - **If you are using the "spa" output mode**, you will need to expose a `toMeta` function
    in your top-level `Main` module.
  - **If you are using the "mpa" output mode**, you will need to expose a `toMeta` function
    for each page in your `Pages` folder.

In either case, this module is where you will find the tags and attributes that allow you to render your HTML
files at build time, so that you get all the SEO and social media previews you expect when sharing your app
online.


# **Meta**

@docs Meta, html


# **Tags**

@docs Tag

@docs title, base
@docs link, style, meta, script, noscript

@docs none, batch, optional, crash


# **Attributes**

@docs Attribute, attribute
@docs as_, async, blocking, charset, class, content, crossorigin, defer, disabled, fetchpriority
@docs href, hreflang, httpEquiv, id, imagesizes, imagesrcset, integrity, lang, media
@docs name, nomodule, property, referrerpolicy, rel, sizes, target, title_, type_, xmlns


## **Internals**

@docs encode

-}

import Dict exposing (Dict)
import Json.Encode as Encode
import Set exposing (Set)
import Time



-- META


{-| A collection of HTML tags to be rendered in the HTML
sent with the page before JavaScript runs in the browser.
-}
type Meta
    = Meta MetaInfo


{-| Create an HTML document with HTML attributes and a list of HTML tags to render
in the `<head>` section.

    html [ lang "en" ]
        [ title "My cool app"
        , meta [ name "description", content "Welcome to my site!" ]
        ]
    --
    -- Emits:
    --
    -- <html lang="en">
    -- <head>
    --   <title>My cool app</title>
    --   <meta name="description" content="Welcome to my site!">
    -- </head>
    -- <body>...</body>
    --

-}
html : List Attribute -> List Tag -> Meta
html attributes_ tags =
    Meta
        { html = attributes_
        , tags = tags
        }



-- META TAGS


{-| Renders a <title> tag.

    -- <title>My cool app</title>
    title "My cool app"

-}
title : String -> Tag
title str =
    Tag (TagInfo "title" [] (HasClosingTagWithContent str))


{-| Renders a <link> tag.

    -- <link rel="stylesheet" href="style.css"></link>
    link [ rel "stylesheet", href "style.css" ]

-}
link : List Attribute -> Tag
link attributes_ =
    Tag (TagInfo "link" attributes_ HasClosingTag)


{-| Renders a <base> tag.

    -- <base target="_top" href="https://example.com/">
    base [ target "utf-8" ]

-}
base : List Attribute -> Tag
base attributes_ =
    Tag (TagInfo "base" attributes_ SelfClosing)


{-| Renders a <meta> tag.

    -- <meta charset="utf-8">
    meta [ charset "utf-8" ]

    -- <meta property="og:image" content="https://example.com/image.jpg">
    meta [ property "og:image", content "https://example.com/image.jpg" ]

-}
meta : List Attribute -> Tag
meta attributes_ =
    Tag (TagInfo "meta" attributes_ SelfClosing)


{-| Renders a <style> tag.

    -- <style>body { font-family: sans-serif; }</style>
    style [] "body { font-family: sans-serif; }"

-}
style : List Attribute -> String -> Tag
style attrs content_ =
    Tag (TagInfo "style" attrs (HasClosingTagWithContent content_))


{-| Renders a <script> tag.

    -- <script type="application/javascript" src="/jquery.js"></script>
    script
        [ type_ "application/javascript"
        , src "/jquery.js"
        ]
        ""

    -- <script>console.log('Hello, world!');</script>
    script [] "console.log('Hello, world!');"

-}
script : List Attribute -> String -> Tag
script attributes_ content_ =
    Tag
        (TagInfo "script"
            attributes_
            (HasClosingTagWithContent content_)
        )


{-| Renders a <noscript> tag. This renders a fallback for browsers that
do not support JavaScript or have it disabled.

    -- <noscript>This website relies on JavaScript to create a great experience.</noscript>
    noscript "This website relies on JavaScript to create a great experience."

-}
noscript : String -> Tag
noscript content_ =
    NoScript content_


{-| Helpful for conditionals where you don't want to render a tag at all
-}
none : Tag
none =
    None


{-| Helpful for conditionally rendering a group of tags

    meta : Build.Context -> Meta
    meta { env, now } =
        html [ lang "en" ]
            [ title "My cool app"
            , case env "APP_URL" of
                Just appUrl ->
                    batch
                        [ meta [ property "og:title", content "My cool app" ]
                        , meta [ property "og:url", content appUrl ]
                        ]

                Nothing ->
                    crash "Missing APP_URL env variable"
            ]

-}
batch : List Tag -> Tag
batch =
    Batch


{-| A helper for working with "Maybe" values

    type alias Data =
        { title : String
        , description : Maybe String
        }

    meta : Data -> Build.Context -> Meta
    meta data { env, now } =
        html [ lang "en" ]
            [ title data.title
            , optional description data.description
            ]

    description : String -> Tag
    description str =
        meta [ name "description", content str ]

If the `Maybe` value is `Nothing`– no tag will be rendered.

-}
optional : (value -> Tag) -> Maybe value -> Tag
optional toTag maybe =
    case maybe of
        Just value ->
            toTag value

        Nothing ->
            none


{-| If a build time value is not what you expect, you can opt to crash
the build process and report the provided error in your logs.

Useful when missing environment variables like `APP_URL` that you
need to generate complete URLs.

-}
crash : String -> Tag
crash =
    Crash



-- INTERNALS


{-| Represents an HTML tag like "<title>" or "<meta>"
-}
type Tag
    = Tag TagInfo
    | None
    | NoScript String
    | Crash String
    | Batch (List Tag)


type alias TagInfo =
    { name : String
    , attributes : List Attribute
    , content : HtmlContent
    }


type HtmlContent
    = SelfClosing
    | HasClosingTag
    | HasClosingTagWithContent String



-- ATTRIBUTES


{-| An attribute can be added to any tag. The common attributes
are provided below.
-}
type Attribute
    = Attribute String String


{-| Add a custom attribute
-}
attribute : String -> String -> Attribute
attribute key value =
    Attribute key value


{-| The "id" attribute
-}
id : String -> Attribute
id =
    attribute "id"


{-| The "class" attribute
-}
class : String -> Attribute
class =
    attribute "class"


{-| The "as" attribute
-}
as_ : String -> Attribute
as_ =
    attribute "as"


{-| The "async" attribute
-}
async : String -> Attribute
async =
    attribute "async"


{-| The "blocking" attribute
-}
blocking : String -> Attribute
blocking =
    attribute "blocking"


{-| The "charset" attribute
-}
charset : String -> Attribute
charset =
    attribute "charset"


{-| The "content" attribute
-}
content : String -> Attribute
content =
    attribute "content"


{-| The "crossorigin" attribute
-}
crossorigin : String -> Attribute
crossorigin =
    attribute "crossorigin"


{-| The "defer" attribute
-}
defer : String -> Attribute
defer =
    attribute "defer"


{-| The "disabled" attribute
-}
disabled : String -> Attribute
disabled =
    attribute "disabled"


{-| The "fetchpriority" attribute
-}
fetchpriority : String -> Attribute
fetchpriority =
    attribute "fetchpriority"


{-| The "href" attribute
-}
href : String -> Attribute
href =
    attribute "href"


{-| The "hreflang" attribute
-}
hreflang : String -> Attribute
hreflang =
    attribute "hreflang"


{-| The "http-equiv" attribute
-}
httpEquiv : String -> Attribute
httpEquiv =
    attribute "http-equiv"


{-| The "imagesizes" attribute
-}
imagesizes : String -> Attribute
imagesizes =
    attribute "imagesizes"


{-| The "imagesrcset" attribute
-}
imagesrcset : String -> Attribute
imagesrcset =
    attribute "imagesrcset"


{-| The "integrity" attribute
-}
integrity : String -> Attribute
integrity =
    attribute "integrity"


{-| The "lang" attribute
-}
lang : String -> Attribute
lang =
    attribute "lang"


{-| The "media" attribute
-}
media : String -> Attribute
media =
    attribute "media"


{-| The "name" attribute
-}
name : String -> Attribute
name =
    attribute "name"


{-| The "nomodule" attribute
-}
nomodule : String -> Attribute
nomodule =
    attribute "nomodule"


{-| The "property" attribute
-}
property : String -> Attribute
property =
    attribute "property"


{-| The "referrerpolicy" attribute
-}
referrerpolicy : String -> Attribute
referrerpolicy =
    attribute "referrerpolicy"


{-| The "rel" attribute
-}
rel : String -> Attribute
rel =
    attribute "rel"


{-| The "sizes" attribute
-}
sizes : String -> Attribute
sizes =
    attribute "sizes"


{-| The "target" attribute
-}
target : String -> Attribute
target =
    attribute "target"


{-| The "title" attribute
-}
title_ : String -> Attribute
title_ =
    attribute "title"


{-| The "type" attribute
-}
type_ : String -> Attribute
type_ =
    attribute "type"


{-| The "xmlns" attribute
-}
xmlns : String -> Attribute
xmlns =
    attribute "xmlns"



-- NEEDED BY ELM LAND


{-| Encode a Meta value to a JSON value that can be rendered in
the head of an HTML page.

-- If it worked:

    {
        "html": { "language": "en" },
        "head": [
            { "name": "title", attributes: {}, content: "My cool-app" },
            { "name": "meta", attributes: { "charset": "utf-8" } }
        ],
        "noscript": null
    }

-- If it failed:

    {
        "error": "Expected the APP_URL environment variable!"
    }

-}
encode : Meta -> Encode.Value
encode (Meta info) =
    let
        loop : Tag -> EncodeState -> EncodeState
        loop htmlTag state =
            case htmlTag of
                None ->
                    state

                Tag tag ->
                    { state | head = tag :: state.head }

                Crash reason ->
                    { state | crash = Just reason }

                NoScript string ->
                    if state.noScript == Nothing then
                        { state | noScript = state.noScript |> Maybe.withDefault string |> Just }

                    else
                        state

                Batch inner ->
                    List.foldr loop state inner

        final : EncodeState
        final =
            info.tags
                |> List.foldr loop
                    { crash = Nothing
                    , noScript = Nothing
                    , head = []
                    }
    in
    case final.crash of
        Just reason ->
            Encode.object
                [ ( "error", Encode.string reason )
                ]

        Nothing ->
            Encode.object
                [ ( "html", toJsonAttribute info.html )
                , ( "head", Encode.list toJsonTag final.head )
                , ( "noScript"
                  , case final.noScript of
                        Nothing ->
                            Encode.null

                        Just str ->
                            Encode.string str
                  )
                ]


type alias EncodeState =
    { crash : Maybe String
    , head : List TagInfo
    , noScript : Maybe String
    }



-- INTERNALS


type alias MetaInfo =
    { html : List Attribute
    , tags : List Tag
    }


toJsonTag : TagInfo -> Encode.Value
toJsonTag tag_ =
    Encode.object
        [ ( "name", Encode.string tag_.name )
        , ( "attributes", toJsonAttribute tag_.attributes )
        , ( "content", toJsonContent tag_.content )
        ]


toJsonAttribute : List Attribute -> Encode.Value
toJsonAttribute list =
    Encode.object
        (List.map
            (\(Attribute k v) ->
                ( k, Encode.string v )
            )
            list
        )


toJsonContent : HtmlContent -> Encode.Value
toJsonContent content_ =
    case content_ of
        SelfClosing ->
            Encode.null

        HasClosingTag ->
            Encode.string ""

        HasClosingTagWithContent c ->
            Encode.string c
