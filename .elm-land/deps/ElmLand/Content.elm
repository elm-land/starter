module ElmLand.Content exposing
    ( Decoder, new
    , map
    , withMarkdownBody
    , withRequiredField, withOptionalField
    , withFile, withFilesInFolder, withFilesInFolderRecursive
    , minify, decode
    , FilesNeeded, toFilesNeeded, isReferenced
    , decodeValue
    )

{-| _Define decoders for safely reading content from static files in your project's "content/" folder._

---

⚠️ **Not using the "markdown" router?** You can ignore these module docs!

---


## **How you'll use this module**

If you are using Elm Land's `markdown` router, each page will be able to specify what data it
expects to be available for a given markdown file.

For example, your homepage content at `./content/README.md` might look like this:

```md
---
title: My cool app!
description: Check out all the cool stuff it does
created_at: 2024-01-24
---

# Welcome to my app!

Here's some stuff that it can do [...]
```

The **ElmLand.Content** module will be used by the Elm page that you want to render that
markdown content in the browser:

    -- module Pages.HOME_ exposing (..)


    import ElmLand.Content as Content
    import ElmLand.Frontmatter as Frontmatter

    {-| The data you expect from your ".md" file.
    -}
    type alias Data =
        { title : String
        , description : Maybe String
        , markdown : String
        }

    {-| Describes how to safely decode that data.
    -}
    decoder : Content.Decoder Data
    decoder =
        Content.new Data
            |> Content.withRequiredField "title" Frontmatter.string
            |> Content.withOptionalField "description" Frontmatter.string
            |> Content.withMarkdownBody

In addition to accessing frontmatter and markdown content, this module also
comes with helpers for accessing other files and folders in the "content" folder.
This can be useful for pages like "/blog" that should list all blog posts matching
"blog/\*\*.md", or for listing team members at "/our-team" from a `team.json` file.


# **Decoders**

@docs Decoder, new
@docs map


# **Frontmatter & Markdown**

Functions for accessing the content from this page's
markdown file.

@docs withMarkdownBody
@docs withRequiredField, withOptionalField


# **Related files**

Functions for accessing other files in the "content/" folder.

@docs withFile, withFilesInFolder, withFilesInFolderRecursive


# **Internals**

Functions used by Elm Land internally. You
won't use these in your app code!

@docs minify, decode
@docs FilesNeeded, toFilesNeeded, isReferenced
@docs decodeValue

-}

import ElmLand.File as File
import ElmLand.Frontmatter as Frontmatter
import Json.Decode
import Json.Decode.Exploration as Json
import Json.Decode.Exploration.Located as Located exposing (Located)
import Json.Encode
import List.Nonempty



-- DECODERS


{-| A value that describes what content your page expects.

This prevents your website from crashing if you have a typo in your frontmatter.

-}
type Decoder value
    = Decoder
        { toDecoder : DecoderWithFilepaths value
        , folders : List Folder
        , files : List String
        }


type alias Filepath =
    String



-- Helper for decoders that need context
-- to properly dead-json eliminate


type alias DecoderWithFilepaths value =
    List Filepath -> Json.Decoder value


with :
    DecoderWithFilepaths field
    -> DecoderWithFilepaths (field -> output)
    -> DecoderWithFilepaths output
with toFieldDecoder toExistingDecoder filepaths =
    Json.map2 (|>)
        (toFieldDecoder filepaths)
        (toExistingDecoder filepaths)


mapJsonDecoder : (a -> b) -> DecoderWithFilepaths a -> DecoderWithFilepaths b
mapJsonDecoder fn toDecoderA filepaths =
    toDecoderA filepaths
        |> Json.map fn


{-| Map from one decoder to another
-}
map : (a -> b) -> Decoder a -> Decoder b
map fn (Decoder record) =
    Decoder
        { toDecoder = mapJsonDecoder fn record.toDecoder
        , folders = record.folders
        , files = record.files
        }


{-| Tells Elm Land what folders to request at build time.

This is useful for allowing the "/blog" route to request content
from the "blog" folder at build time.

-}
type alias Folder =
    { path : String
    , isRecursive : Bool
    }


{-| Create a new decoder for your content that always succeeds.

Is mainly used to build up a record type alias like "Content" with
all the content and information you need.

    type alias Content =
        { title : String
        , description : Maybe String
        , markdown : String
        }

    content : Decoder Content
    content =
        new Content
            |> withRequired "title"
            |> withOptional "description"
            |> withMarkdown

-}
new : value -> Decoder value
new value =
    Decoder
        { toDecoder = \_ -> Json.succeed value
        , folders = []
        , files = []
        }



-- MODIFIERS


{-| Get a frontmatter field that is required.

If the field is not found, the decoder will fail, and you will
receive a helpful error message during development (or a build error
to prevent you from deploying a broken site).

-}
withRequiredField : String -> Frontmatter.Decoder value -> Decoder (value -> output) -> Decoder output
withRequiredField name fmDecoder (Decoder fn) =
    Decoder
        { toDecoder =
            fn.toDecoder
                |> with (\_ -> Json.at [ "frontmatter", name ] (Frontmatter.toJsonDecoder fmDecoder))
        , folders = fn.folders
        , files = fn.files
        }


{-| Get a frontmatter field that is optional.

If the field is not found, or it doesn't match the expected type,
the decoder will succeed with a "Nothing" value.

Use this for fields that might be missing, or cannot be trusted to
always be present with the same shape.

-}
withOptionalField : String -> Frontmatter.Decoder value -> Decoder (Maybe value -> output) -> Decoder output
withOptionalField name fmDecoder (Decoder fn) =
    Decoder
        { toDecoder =
            fn.toDecoder
                |> with (\_ -> Json.maybe (Json.at [ "frontmatter", name ] (Frontmatter.toJsonDecoder fmDecoder)))
        , folders = fn.folders
        , files = fn.files
        }


{-| Include the markdown content of the file.

This is useful for pages that want to render the markdown
content as HTML in the browser.

-}
withMarkdownBody : Decoder (String -> output) -> Decoder output
withMarkdownBody (Decoder existing) =
    Decoder
        { toDecoder =
            existing.toDecoder
                |> with (\_ -> Json.field "markdown" Json.string)
        , folders = existing.folders
        , files = existing.files
        }


{-| Include content for a single file.
-}
withFile : String -> File.Decoder file -> Decoder (file -> output) -> Decoder output
withFile filepath fileDecoder (Decoder existing) =
    let
        toFileDecoder : List Filepath -> Json.Decoder file
        toFileDecoder _ =
            Json.at [ "content", filepath ]
                (File.toJsonDecoder fileDecoder)
    in
    Decoder
        { toDecoder =
            existing.toDecoder
                |> with toFileDecoder
        , folders = existing.folders
        , files = filepath :: existing.files
        }


{-| Include all files directly within a given folder.

Example: "withFilesInFolder "/blog" ..."

  - "/blog/123" ✅
  - "/blog/456" ✅
  - "/blog/topic/123" ❌
  - "/settings" ❌

This is useful for allowing the "/blog" route to request content
from the "blog" folder at build time.

**Note:** You can not use this within nested decoders– this only
works on the top level Content.Decoder.

-}
withFilesInFolder : String -> File.Decoder file -> Decoder (List file -> output) -> Decoder output
withFilesInFolder folder fileDecoder (Decoder existing) =
    Decoder
        { toDecoder =
            existing.toDecoder
                |> with (toWithFilesInFolder isDirectChildOf folder fileDecoder)
        , folders = { path = folder, isRecursive = False } :: existing.folders
        , files = existing.files
        }


{-| Same as "withFilesInFolder", but finds files in nested folders:

Example: "withFilesInFolder "/blog" ..."

  - "/blog/123" ✅
  - "/blog/456" ✅
  - "/blog/topic/123" ✅
  - "/settings" ❌

-}
withFilesInFolderRecursive : String -> File.Decoder file -> Decoder (List file -> output) -> Decoder output
withFilesInFolderRecursive folder fileDecoder (Decoder existing) =
    Decoder
        { toDecoder =
            existing.toDecoder
                |> with (toWithFilesInFolder isDescendantOf folder fileDecoder)
        , folders = { path = folder, isRecursive = True } :: existing.folders
        , files = existing.files
        }



-- INTERNALS


{-| Strip down the JSON value to only include the fields
required by the decoder.

This is useful for reducing the size of the JSON included
in your initial HTML file and fetched during page navigation.

Note: If the provided JSON doesn't work with the decoder, you will get an
error as if you ran the "decode" function

-}
minify :
    Decoder value
    -> Json.Value
    -> Result Json.Decode.Error ( value, Json.Value )
minify (Decoder record) json =
    let
        filepaths : List Filepath
        filepaths =
            toFilepathsFromJson json
    in
    Result.map2 Tuple.pair
        (decode (Decoder record) json)
        (json
            |> Json.stripValue (record.toDecoder filepaths)
            |> Result.mapError fromErrorsToError
        )


{-| Run the decoder on a JSON value.

This is useful for decoding content from a JSON file.

The expected JSON structure is:

    {
        "url": "/",
        "markdown": "..."
        "frontmatter": {
            "title": "Homepage",
            ...
        },
        "content": {
            "blog/123.md": {
                "url": "/blog/123",
                "markdown": "...",
                "frontmatter": { ... }
            },
            "blog/456.md": {
                "url": "/blog/456",
                "markdown": "...",
                "frontmatter": { ... }
            },
            "numbers.json": "[ 1, 2, 3 ]"
        }
    }

For performance reasons, Elm Land breaks getting content into three steps:

1.  For a given page, Elm Land will ask the page's "decoder" what files and folders should be loaded
    from the filesystem.
2.  Elm Land loads only those files and provides things in the JSON format shown above, along with all
    content folder filepaths that were accessed from the file system.
3.  This allows Elm Land to call this "decode" function with those filepaths and the JSON to test if the file system
    passes the decoding test.
      - If the decoder passes, we use the "minify" function to get the subset of JSON needed to get the page's initial Data
      - If the decoder fails, we send an error during "elm-land server" and fail the build during "elm-land make"

-}
decode : Decoder value -> Json.Value -> Result Json.Decode.Error value
decode (Decoder record) json =
    json
        |> Json.decodeValue (record.toDecoder (toFilepathsFromJson json))
        |> toResult


toFilepathsFromJson : Json.Value -> List Filepath
toFilepathsFromJson json =
    Json.decodeValue
        (Json.field "content"
            (Json.keyValuePairs (Json.succeed ()))
            |> Json.map (List.map Tuple.first)
        )
        json
        |> toResult
        |> Result.withDefault []


{-| Return the list of folders required to decode the
content.

This allows the "/blog" route to request content
from the "blog" folder at build time.

-}
folders : Decoder value -> List Folder
folders (Decoder record) =
    record.folders



-- FILES NEEDED


{-| Represents the files needed for a particular page.
-}
type alias FilesNeeded =
    { files : List Filepath
    , folders : List { path : Filepath, isRecursive : Bool }
    }


{-| Helps Elm Land's build process determin which files to read from disk
during a build.
-}
toFilesNeeded : Decoder value -> FilesNeeded
toFilesNeeded (Decoder record) =
    FilesNeeded
        record.files
        record.folders


{-| Tells Elm Land if a markdown filepath is referenced by this decoder. Used
during development to see if a hot-reload would be useful.
-}
isReferenced : Filepath -> Decoder value -> Bool
isReferenced target (Decoder record) =
    let
        isReferencedInFolderSearch : { path : Filepath, isRecursive : Bool } -> Bool
        isReferencedInFolderSearch { path, isRecursive } =
            if isRecursive then
                isDescendantOf path target

            else
                isDirectChildOf path target
    in
    List.member target record.files
        || List.any isReferencedInFolderSearch record.folders



-- JSON EXTRA


combine : List (Json.Decoder a) -> Json.Decoder (List a)
combine decoders =
    List.foldr
        (Json.map2 (::))
        (Json.succeed [])
        decoders


isDirectChildOf : Filepath -> Filepath -> Bool
isDirectChildOf folder file =
    let
        folderParts =
            splitIntoParts folder

        fileParts =
            splitIntoParts file
    in
    if List.length fileParts == List.length folderParts + 1 then
        isDescendantOf folder file

    else
        False


isDescendantOf : Filepath -> Filepath -> Bool
isDescendantOf folder file =
    trimSurroundingSlashes file
        |> String.startsWith (trimSurroundingSlashes folder)


trimSurroundingSlashes : String -> String
trimSurroundingSlashes str =
    str
        |> String.split "/"
        |> List.filter (String.isEmpty >> not)
        |> String.join "/"


splitIntoParts : Filepath -> List String
splitIntoParts filepath =
    trimSurroundingSlashes filepath
        |> String.split "/"


toWithFilesInFolder :
    (Filepath -> Filepath -> Bool)
    -> String
    -> File.Decoder file
    -> List Filepath
    -> Json.Decoder (List file)
toWithFilesInFolder isMatch folder fileDecoder filepaths =
    let
        filesInFolder : List Filepath
        filesInFolder =
            filepaths |> List.filter (isMatch folder)

        toFileDecoder : Filepath -> Json.Decoder file
        toFileDecoder filepath =
            Json.at [ "content", filepath ] (File.toJsonDecoder fileDecoder)
    in
    filesInFolder
        |> List.map toFileDecoder
        |> combine



-- CONVERTING JSON EXPLORATION ERRORS TO JSON ERRORS


{-| Used by other Elm Land modules to run JSON decoders in a consistent way.
-}
decodeValue : Json.Decoder a -> Json.Value -> Result Json.Decode.Error a
decodeValue decoder_ value_ =
    Json.decodeValue decoder_ value_
        |> toResult


toResult : Json.DecodeResult value -> Result Json.Decode.Error value
toResult jsonDecodeResult =
    case jsonDecodeResult of
        Json.BadJson ->
            Err (Json.Decode.Failure "Expected a JSON value" Json.Encode.null)

        Json.Errors errors ->
            Err (fromErrorsToError errors)

        Json.WithWarnings _ value ->
            Ok value

        Json.Success value ->
            Ok value


fromErrorsToError : Json.Errors -> Json.Decode.Error
fromErrorsToError errors =
    case List.Nonempty.toList errors |> List.map fromLocatedError of
        [ error ] ->
            error

        list ->
            Json.Decode.OneOf list


fromLocatedError : Located Json.Error -> Json.Decode.Error
fromLocatedError located =
    case located of
        Located.InField field inner ->
            Json.Decode.Field field (fromErrorsToError inner)

        Located.AtIndex index inner ->
            Json.Decode.Index index (fromErrorsToError inner)

        Located.Here error ->
            fromError error


fromError : Json.Error -> Json.Decode.Error
fromError error =
    case error of
        Json.BadOneOf inner ->
            Json.Decode.OneOf (List.map fromErrorsToError inner)

        Json.Expected Json.TString value ->
            Json.Decode.Failure "Expected a string" value

        Json.Expected Json.TBool value ->
            Json.Decode.Failure "Expected a boolean" value

        Json.Expected Json.TInt value ->
            Json.Decode.Failure "Expected a integer" value

        Json.Expected Json.TNumber value ->
            Json.Decode.Failure "Expected a number" value

        Json.Expected Json.TArray value ->
            Json.Decode.Failure "Expected an array" value

        Json.Expected Json.TObject value ->
            Json.Decode.Failure "Expected an object" value

        Json.Expected Json.TNull value ->
            Json.Decode.Failure "Expected a null" value

        Json.Expected (Json.TArrayIndex i) value ->
            Json.Decode.Failure ("Expected array index " ++ String.fromInt i) value

        Json.Expected (Json.TObjectField f) value ->
            Json.Decode.Failure ("Expected object field \"" ++ f ++ "\"") value

        Json.Failure msg (Just value) ->
            Json.Decode.Failure msg value

        Json.Failure msg Nothing ->
            Json.Decode.Failure msg Json.Encode.null
