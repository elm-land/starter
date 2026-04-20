module ElmLand.Markdown exposing
    ( Decoder, new
    , withMarkdownBody, withFrontmatter
    , withRequiredField, withOptionalField
    , withUrl
    , map
    , view
    , Block, parse
    , Renderer, defaultRenderer, viewCustom
    , toJsonDecoder
    )

{-| _Define decoders for safely reading and viewing Markdown files in your project's "content/" folder._


## **How you'll use this module**

This module is only relevant if you are using `ElmLand.Content.withFile` or
another function in your page's `decoder` function that specifies a `ElmLand.File.Decoder`
for a markdown file.

This module's API is nearly identical to `ElmLand.Content`– but it doesn't allow you to
request related files.


# **Decoders**

@docs Decoder, new
@docs withMarkdownBody, withFrontmatter
@docs withRequiredField, withOptionalField
@docs withUrl
@docs map


# **Rendering**

This module uses Dillon Kearn's **incredible** [elm-markdown](http://localhost:8000/packages/dillonkearns/elm-markdown/latest/)
package to provide a convenient way to turn a markdown string into HTML to render in your app.

@docs view


## **Advanced rendering**

You might need to use this if you are customizing the default renderer or want to
render your

@docs Block, parse
@docs Renderer, defaultRenderer, viewCustom


# **Internals**

@docs toJsonDecoder

-}

import Dict exposing (Dict)
import ElmLand.Frontmatter as Frontmatter
import Html exposing (Html)
import Html.Attributes
import Json.Decode.Exploration as Json
import Markdown.Block
import Markdown.Parser


{-| Represents the content you want to access
-}
type Decoder value
    = Decoder (Json.Decoder value)


{-| Create a new decoder.
-}
new : value -> Decoder value
new value =
    Decoder (Json.succeed value)


with : Decoder a -> Decoder (a -> value) -> Decoder value
with (Decoder decoder) (Decoder fnDecoder) =
    Decoder (Json.map2 (|>) decoder fnDecoder)


{-| Get the markdown body for this page
-}
withMarkdownBody : Decoder (String -> value) -> Decoder value
withMarkdownBody fnDecoder =
    with (Decoder (Json.field "markdown" Json.string)) fnDecoder


{-| Get the frontmatter for this markdown file
-}
withFrontmatter :
    Frontmatter.Decoder frontmatter
    -> Decoder (frontmatter -> value)
    -> Decoder value
withFrontmatter frontmatterDecoder fnDecoder =
    with
        (Decoder
            (Json.field "frontmatter"
                (Frontmatter.toJsonDecoder frontmatterDecoder)
            )
        )
        fnDecoder


{-| Shorthand for directly accessing a required frontmatter field
for a markdown file.
-}
withRequiredField :
    String
    -> Frontmatter.Decoder field
    -> Decoder (field -> value)
    -> Decoder value
withRequiredField name frontmatterDecoder (Decoder fnDecoder) =
    Json.map2 (|>)
        (Json.at [ "frontmatter", name ] (Frontmatter.toJsonDecoder frontmatterDecoder))
        fnDecoder
        |> Decoder


{-| Shorthand for directly accessing an optional frontmatter field
for a markdown file.
-}
withOptionalField :
    String
    -> Frontmatter.Decoder field
    -> Decoder (Maybe field -> value)
    -> Decoder value
withOptionalField name frontmatterDecoder (Decoder decoder) =
    Json.map2 (|>)
        (Json.maybe
            (Json.at [ "frontmatter", name ]
                (Frontmatter.toJsonDecoder frontmatterDecoder)
            )
        )
        decoder
        |> Decoder


{-| Include the URL path of the markdown file.

While the current URL path is already available in "ctx.route",
this is intended for determining another page's URL so you
can link to it from the current page.

Imagine you are rendering links to all blog posts from your
"/blog" page. You will want to have access to the URL for each blog post
in order to link to it.

The "withUrl" function provides you with access to that information.

-}
withUrl : Decoder (String -> value) -> Decoder value
withUrl fnDecoder =
    with (Decoder (Json.field "url" Json.string)) fnDecoder


{-| Map from one decoder to another
-}
map : (a -> value) -> Decoder a -> Decoder value
map fn (Decoder decoder) =
    Decoder (Json.map fn decoder)



-- INTERNALS


{-| INTERNAL USE ONLY

Used by Elm Land to run this decoder as a JSON decoder.

-}
toJsonDecoder : Decoder value -> Json.Decoder value
toJsonDecoder (Decoder decoder) =
    decoder



-- PARSING/RENDERING


{-| A type alias for `Markdown.Block`, re-exposed from this module
so you don't need to import more modules for type annotations.
-}
type alias Block =
    Markdown.Block.Block


{-| Turn a Markdown string into a nice data structure.

Powered by Dillon Kearn's `Markdown.Parser` module

-}
parse : String -> Result () (List Block)
parse str =
    str
        |> String.replace "\u{000D}\n" "\n"
        |> Markdown.Parser.parse
        |> Result.mapError (always ())


{-| Render markdown using `elm/html`.

**Note:** If you would rather render Elm UI or elm-css,
check out the `parse` function above or use any custom
Markdown rendering package you like!

-}
view : String -> Html msg
view str =
    viewCustom
        (Html.div [ Html.Attributes.class "markdown" ])
        defaultRenderer
        str


{-| View something other than standard HTML elements:

    fromElmUi : String -> Element msg
    fromElmUi markdown =
        viewCustom (col []) elmUiRenderer markdown

    elmUiRenderer : Renderer (Element msg)
    elmUiRenderer =
        { heading = \level id rawContent content ->
            el [ Region.heading level ] content
        , ...
        }

-}
viewCustom : (List node -> node) -> Renderer node -> String -> node
viewCustom fromList renderer str =
    str
        |> parse
        |> Result.withDefault []
        |> viewBlocks False renderer Dict.empty
        |> Tuple.first
        |> fromList


viewBlocks :
    Bool
    -> Renderer html
    -> Dict String Int
    -> List Block
    -> ( List html, Dict String Int )
viewBlocks isInline renderer initialDict list =
    list
        |> List.foldl
            (\block ( blocks, dict ) ->
                let
                    ( html, newDict ) =
                        viewBlock isInline renderer dict block
                in
                ( html :: blocks
                , newDict
                )
            )
            ( [], initialDict )
        |> Tuple.mapFirst List.reverse


viewListItemBlocks :
    Markdown.Block.ListSpacing
    -> Renderer html
    -> Dict String Int
    -> List (Markdown.Block.ListItem Block)
    -> ( List html, Dict String Int )
viewListItemBlocks spacing renderer initialDict list =
    list
        |> List.foldl
            (\listItem ( htmlList, dict ) ->
                let
                    ( html, newDictOuter ) =
                        viewListItemBlock spacing renderer dict listItem
                in
                ( html :: htmlList
                , newDictOuter
                )
            )
            ( [], initialDict )
        |> Tuple.mapFirst List.reverse


viewInlines : Renderer html -> Dict String Int -> List Markdown.Block.Inline -> ( List html, Dict String Int )
viewInlines renderer initialDict list =
    list
        |> List.foldl
            (\block ( blocks, dict ) ->
                let
                    ( html, newDict ) =
                        viewInline renderer dict block
                in
                ( html :: blocks
                , newDict
                )
            )
            ( [], initialDict )
        |> Tuple.mapFirst List.reverse


{-| Represents how each Markdown Block should be turned into an HTML node (or Element, Styled Node, table of contents, etc)
-}
type alias Renderer node =
    { heading : Int -> String -> String -> List node -> node
    , paragraph : List node -> node
    , span : List node -> node
    , codeBlock : Maybe String -> String -> node
    , thematicBreak : node
    , hardlineBreak : node
    , codeSpan : String -> node
    , emphasis : List node -> node
    , strong : List node -> node
    , strikeThrough : List node -> node
    , link : String -> Maybe String -> List node -> node
    , image : String -> Maybe String -> List node -> node
    , text : String -> node
    , blockquote : List node -> node
    , table : List node -> node
    , tableHeader : List node -> node
    , tableBody : List node -> node
    , tableRow : List node -> node
    , tableCell : Maybe Markdown.Block.Alignment -> List node -> node
    , tableHeaderCell : Maybe Markdown.Block.Alignment -> List node -> node
    , html : String -> List Markdown.Block.HtmlAttribute -> List node -> node
    , htmlComment : String -> node
    , htmlDeclaration : String -> String -> node
    , htmlProcessingInstruction : String -> node
    , htmlCdata : String -> node
    , ol : Int -> List node -> node
    , ul : List node -> node
    , li : Markdown.Block.ListSpacing -> Markdown.Block.Task -> List node -> node
    }


{-| The default implementation Elm Land's Markdown renderer, which you can use as
a starting point if adding custom HTML tags.

    -- Ignores custom HTML tags like `<MyThing />`
    { defaultRenderer | html = \tag attrs -> text "" }

-}
defaultRenderer : Renderer (Html msg)
defaultRenderer =
    { heading =
        \level id rawContent content ->
            case level of
                1 ->
                    Html.h1 [ Html.Attributes.id id ] content

                2 ->
                    Html.h2 [ Html.Attributes.id id ] content

                3 ->
                    Html.h3 [ Html.Attributes.id id ] content

                4 ->
                    Html.h4 [ Html.Attributes.id id ] content

                5 ->
                    Html.h5 [ Html.Attributes.id id ] content

                _ ->
                    Html.h6 [ Html.Attributes.id id ] content
    , paragraph = Html.p []
    , span = Html.span []
    , codeBlock = \lang text -> Html.pre [] [ Html.code [] [ Html.text text ] ]
    , thematicBreak = Html.hr [] []
    , hardlineBreak = Html.br [] []
    , codeSpan = \s -> Html.code [] [ Html.text s ]
    , emphasis = Html.em []
    , strong = Html.strong []
    , strikeThrough = Html.del [ Html.Attributes.style "text-decoration" "line-through" ]
    , link =
        \url title ->
            Html.a
                (List.concat
                    [ if List.any (\p -> String.startsWith p url) [ "http://", "https://" ] then
                        [ Html.Attributes.target "_blank"
                        , Html.Attributes.rel "noopener"
                        , Html.Attributes.href url
                        ]

                      else
                        [ Html.Attributes.href url ]
                    , case title of
                        Just t ->
                            [ Html.Attributes.title t ]

                        Nothing ->
                            []
                    ]
                )
    , image =
        \src alt ->
            Html.img
                ([ Html.Attributes.src src ]
                    ++ (case alt of
                            Just a ->
                                [ Html.Attributes.alt a ]

                            Nothing ->
                                []
                       )
                )
    , text = Html.text
    , blockquote = Html.blockquote []
    , table = Html.table []
    , tableHeader = Html.thead []
    , tableBody = Html.tbody []
    , tableRow = Html.tr []
    , tableCell = \alignment -> Html.td (toAlignmentAttrs alignment)
    , tableHeaderCell = \alignment -> Html.th (toAlignmentAttrs alignment)
    , ol =
        \start ->
            Html.ol
                (if start == 1 then
                    []

                 else
                    [ Html.Attributes.start start ]
                )
    , ul = Html.ul []
    , li =
        \spacing task inner ->
            let
                wrap : List (Html msg) -> List (Html msg)
                wrap children =
                    case spacing of
                        Markdown.Block.Tight ->
                            children

                        Markdown.Block.Loose ->
                            [ Html.p [] children ]
            in
            case task of
                Markdown.Block.NoTask ->
                    Html.li [] (wrap inner)

                Markdown.Block.IncompleteTask ->
                    Html.li [ Html.Attributes.style "list-style" "none" ]
                        (wrap
                            (Html.input
                                [ Html.Attributes.type_ "checkbox"
                                , Html.Attributes.disabled True
                                , Html.Attributes.checked False
                                ]
                                []
                                :: inner
                            )
                        )

                Markdown.Block.CompletedTask ->
                    Html.li [ Html.Attributes.style "list-style" "none" ]
                        (wrap
                            (Html.input
                                [ Html.Attributes.type_ "checkbox"
                                , Html.Attributes.disabled True
                                , Html.Attributes.checked True
                                ]
                                []
                                :: inner
                            )
                        )
    , html = \tag attrs -> Html.node tag (List.map (\{ name, value } -> Html.Attributes.attribute name value) attrs)
    , htmlComment = \content -> Html.text ""
    , htmlDeclaration = \name content -> Html.text ""
    , htmlProcessingInstruction = \content -> Html.text ""
    , htmlCdata = \content -> Html.text ""
    }


toAlignmentAttrs : Maybe Markdown.Block.Alignment -> List (Html.Attribute msg)
toAlignmentAttrs maybeAlignment =
    case maybeAlignment of
        Nothing ->
            []

        Just Markdown.Block.AlignLeft ->
            [ Html.Attributes.style "text-align" "left" ]

        Just Markdown.Block.AlignCenter ->
            [ Html.Attributes.style "text-align" "center" ]

        Just Markdown.Block.AlignRight ->
            [ Html.Attributes.style "text-align" "right" ]


viewBlock : Bool -> Renderer html -> Dict String Int -> Block -> ( html, Dict String Int )
viewBlock isInline renderer dict block =
    case block of
        Markdown.Block.HtmlBlock htmlBlock ->
            viewHtmlBlock renderer dict htmlBlock

        Markdown.Block.UnorderedList listSpacing listItems ->
            let
                ( children, newDict ) =
                    viewListItemBlocks listSpacing renderer dict listItems
            in
            ( renderer.ul children
            , newDict
            )

        Markdown.Block.OrderedList listSpacing start listOfListOfBlocks ->
            let
                ( children, newDict ) =
                    listOfListOfBlocks
                        |> List.foldl
                            (\blocks ( htmlList, dictInner ) ->
                                let
                                    ( html, newDictInner ) =
                                        blocks
                                            |> viewBlocks (listSpacing == Markdown.Block.Tight) renderer dict
                                in
                                ( renderer.li listSpacing Markdown.Block.NoTask html :: htmlList
                                , newDictInner
                                )
                            )
                            ( [], dict )
                        |> Tuple.mapFirst List.reverse
            in
            ( renderer.ol start children
            , newDict
            )

        Markdown.Block.BlockQuote blocks ->
            let
                ( children, newDict ) =
                    viewBlocks False renderer dict blocks
            in
            ( renderer.blockquote children, newDict )

        Markdown.Block.Paragraph inlines ->
            let
                ( html, newDict ) =
                    viewInlines renderer dict inlines
            in
            if isInline then
                ( renderer.span html, newDict )

            else
                ( renderer.paragraph html, newDict )

        Markdown.Block.Table labelAlignments listOfRows ->
            let
                alignments : Dict Int Markdown.Block.Alignment
                alignments =
                    labelAlignments
                        |> List.indexedMap (\i { alignment } -> ( i, alignment ))
                        |> List.filterMap (\( i, m ) -> m |> Maybe.map (\a -> ( i, a )))
                        |> Dict.fromList

                ( tableHeaderContent, dictAfterTableHeader ) =
                    labelAlignments
                        |> List.foldl
                            (\{ label, alignment } ( list, dictSoFar ) ->
                                let
                                    ( html, newDict ) =
                                        viewInlines renderer dictSoFar label
                                in
                                ( renderer.tableHeaderCell alignment html :: list
                                , newDict
                                )
                            )
                            ( [], dict )
                        |> Tuple.mapFirst List.reverse

                ( tableBodyContent, dictAfterTableBody ) =
                    listOfRows
                        |> List.foldl
                            (\row ( listOuter, dictOuter ) ->
                                let
                                    ( htmlOuter, newDictOuter ) =
                                        row
                                            |> List.indexedMap Tuple.pair
                                            |> List.foldl
                                                (\( colIndex, inlines ) ( listInner, dictInner ) ->
                                                    let
                                                        ( htmlInner, newDictInner ) =
                                                            viewInlines renderer dictInner inlines
                                                    in
                                                    ( renderer.tableCell (Dict.get colIndex alignments) htmlInner :: listInner
                                                    , newDictInner
                                                    )
                                                )
                                                ( [], dictOuter )
                                            |> Tuple.mapFirst List.reverse
                                in
                                ( renderer.tableRow htmlOuter :: listOuter
                                , newDictOuter
                                )
                            )
                            ( [], dict )
                        |> Tuple.mapFirst List.reverse
            in
            ( renderer.table
                [ renderer.tableHeader tableHeaderContent
                , renderer.tableBody tableBodyContent
                ]
            , dict
            )

        Markdown.Block.CodeBlock { body, language } ->
            ( renderer.codeBlock language body, dict )

        Markdown.Block.ThematicBreak ->
            ( renderer.thematicBreak, dict )

        Markdown.Block.Heading level inlines ->
            let
                baseId : String
                baseId =
                    toBaseId rawText

                rawText : String
                rawText =
                    Markdown.Block.extractInlineText inlines

                newDict : Dict String Int
                newDict =
                    Dict.update baseId
                        (Maybe.map ((+) 1) >> Maybe.withDefault 1 >> Just)
                        dict

                count : Int
                count =
                    Dict.get baseId newDict
                        |> Maybe.withDefault 0

                id : String
                id =
                    if count < 2 then
                        baseId

                    else
                        baseId ++ "-" ++ String.fromInt (count - 1)

                ( html, newDictAfterInlines ) =
                    viewInlines renderer newDict inlines
            in
            ( renderer.heading
                (Markdown.Block.headingLevelToInt level)
                id
                rawText
                html
            , newDictAfterInlines
            )


viewListItemBlock :
    Markdown.Block.ListSpacing
    -> Renderer html
    -> Dict String Int
    -> Markdown.Block.ListItem Block
    -> ( html, Dict String Int )
viewListItemBlock spacing renderer dict (Markdown.Block.ListItem task blocks) =
    let
        ( html, newDict ) =
            viewBlocks
                (spacing == Markdown.Block.Tight)
                renderer
                dict
                blocks
    in
    ( renderer.li spacing task html, newDict )


viewInline : Renderer html -> Dict String Int -> Markdown.Block.Inline -> ( html, Dict String Int )
viewInline renderer dict inline =
    case inline of
        Markdown.Block.HtmlInline htmlBlock ->
            viewHtmlBlock renderer dict htmlBlock

        Markdown.Block.Link url title inlines ->
            let
                ( html, newDict ) =
                    viewInlines renderer dict inlines
            in
            ( renderer.link url title html, newDict )

        Markdown.Block.Image src alt inlines ->
            let
                ( html, newDict ) =
                    viewInlines renderer dict inlines
            in
            ( renderer.image src alt html, newDict )

        Markdown.Block.Emphasis inlines ->
            let
                ( html, newDict ) =
                    viewInlines renderer dict inlines
            in
            ( renderer.emphasis html, newDict )

        Markdown.Block.Strong inlines ->
            let
                ( html, newDict ) =
                    viewInlines renderer dict inlines
            in
            ( renderer.strong html, newDict )

        Markdown.Block.Strikethrough inlines ->
            let
                ( html, newDict ) =
                    viewInlines renderer dict inlines
            in
            ( renderer.strikeThrough html, newDict )

        Markdown.Block.CodeSpan str ->
            ( renderer.codeSpan str, dict )

        Markdown.Block.Text str ->
            ( renderer.text str, dict )

        Markdown.Block.HardLineBreak ->
            ( renderer.hardlineBreak, dict )


viewHtmlBlock : Renderer html -> Dict String Int -> Markdown.Block.Html Block -> ( html, Dict String Int )
viewHtmlBlock renderer dict htmlBlock =
    case htmlBlock of
        Markdown.Block.HtmlElement tag attrs blocks ->
            let
                ( children, newDict ) =
                    viewBlocks False renderer dict blocks
            in
            ( renderer.html tag attrs children, newDict )

        Markdown.Block.HtmlComment str ->
            ( renderer.htmlComment str, dict )

        Markdown.Block.HtmlDeclaration tag attrs ->
            ( renderer.htmlDeclaration tag attrs, dict )

        Markdown.Block.ProcessingInstruction str ->
            ( renderer.htmlProcessingInstruction str, dict )

        Markdown.Block.Cdata str ->
            ( renderer.htmlCdata str, dict )


{-| Taken from <https://docs.gitlab.com/user/markdown/#heading-ids-and-links>

The IDs are generated from the content of the heading according to the following rules:

1.  All text is converted to lowercase.
2.  All non-word text (such as punctuation or HTML) is removed.
3.  All spaces are converted to hyphens.
    ~~4. Two or more hyphens in a row are converted to one.~~
4.  If a heading with the same ID has already been generated, a unique incrementing number is appended, starting at 1.

-}
toBaseId : String -> String
toBaseId str =
    str
        |> String.toLower
        |> String.filter (\c -> Char.isAlphaNum c || c == ' ' || c == '-')
        |> String.replace " " "-"
