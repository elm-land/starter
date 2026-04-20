module ElmLand.File exposing
    ( Decoder
    , json, markdown, custom
    , map
    , toJsonDecoder
    )

{-| _Define decoders for safely reading Markdown, JSON, or other text files from your project's "content/" folder._

---

⚠️ **Not using the "markdown" router?** You can ignore these module docs!

---


## **How you'll use this module**

When using a function like [ElmLand.Content.withFile](./ElmLand-Content#withFile) or
[ElmLand.Content.withFilesInFolder](./ElmLand-Content#withFilesInFolder), you'll need
to provide a "File.Decoder" to explain how each file should be processed.

This allows you to specify markdown, JSON, or other file decoders (like ".csv") that will
run when your app builds for production. The content in those files will then be available
to your page.


# **Decoders**

@docs Decoder
@docs json, markdown, custom
@docs map


# **Internals**

Functions used by Elm Land internally. You
won't use these in your app code!

@docs toJsonDecoder

-}

import ElmLand.Markdown as Markdown
import Json.Decode
import Json.Decode.Exploration as Json


{-| Represents the file content you are expecting.
-}
type Decoder value
    = JsonDecoder (Json.Decode.Decoder value)
    | MarkdownDecoder (Markdown.Decoder value)
    | CustomDecoder (String -> Result String value)


{-| Create a JSON file decoder using "elm/json"

    import ElmLand.File as File
    import Json.Decode as Json

    type alias TeamMember =
        { name : String
        , githubUrl : String
        }

    jsonFileDecoder : File.Decoder (List TeamMember)
    jsonFileDecoder =
        File.json
            (Json.list teamMemberDecoder)

    teamMemberDecoder : Json.Decoder TeamMember
    teamMemberDecoder =
        Json.map2 TeamMember
            (Json.field "name" Json.string)
            (Json.field "githubUrl" Json.string)

-}
json : Json.Decode.Decoder value -> Decoder value
json decoder =
    JsonDecoder decoder


{-| Create a Markdown file decoder

    import ElmLand.File as File
    import ElmLand.Markdown as Markdown

    type alias Info =
        { markdown : String
        }

    mdFileDecoder : File.Decoder Info
    mdFileDecoder =
        File.markdown
            (Markdown.new Info
                |> Markdown.withMarkdownBody
            )

-}
markdown : Markdown.Decoder value -> Decoder value
markdown decoder =
    MarkdownDecoder decoder


{-| Create a custom text file decoder

    -- elm install BrianHicks/elm-csv
    import Csv.Decode
    import ElmLand.File as File

    csvFileDecoder : File.Decoder (List Person)
    csvFileDecoder =
        File.custom fromCsvFile

    fromCsvFile : String -> Result String (List Person)
    fromCsvFile rawCsvText =
        case Csv.Decode.decodeCsv ... of
            Ok people ->
                Ok people

            Err error ->
                Err (Csv.Decode.errorToString error)

-}
custom : (String -> Result String value) -> Decoder value
custom fn =
    CustomDecoder fn


{-| Map from one decoder to another
-}
map : (a -> value) -> Decoder a -> Decoder value
map fn theDecoder =
    case theDecoder of
        JsonDecoder decoder ->
            JsonDecoder (Json.Decode.map fn decoder)

        MarkdownDecoder decoder ->
            MarkdownDecoder (Markdown.map fn decoder)

        CustomDecoder toResult ->
            CustomDecoder (Result.map fn << toResult)


{-| Converts this file decoder into a standard JSON decoder. Elm Land
will run the decoder on your content at build time to prevent problems in production.
-}
toJsonDecoder : Decoder value -> Json.Decoder value
toJsonDecoder decoder =
    case decoder of
        JsonDecoder jsonDecoder ->
            Json.string
                |> Json.andThen
                    (\str ->
                        case Json.Decode.decodeString jsonDecoder str of
                            Ok value ->
                                Json.succeed value

                            Err error ->
                                Json.fail (Json.Decode.errorToString error)
                    )

        MarkdownDecoder markdownDecoder ->
            Markdown.toJsonDecoder markdownDecoder

        CustomDecoder toResult ->
            Json.string
                |> Json.andThen
                    (\str ->
                        case toResult str of
                            Ok value ->
                                Json.succeed value

                            Err error ->
                                Json.fail error
                    )
