module ElmLand.Frontmatter exposing
    ( Decoder
    , string, int, float, bool, null
    , Date, date, time
    , object, withRequiredField, withOptionalField
    , list, maybe, dict, oneOf
    , map, map2, andThen
    , toJsonDecoder
    )

{-| _Define decoders for safely reading the frontmatter content at the top of a markdown file._

---

⚠️ **Not using the "markdown" router?** You can ignore these module docs!

---


## **How you'll use this module**

As soon as you want to read frontmatter data for any page in your
Elm Land app, you'll need to specify the shape you expect for that
markdown field in your page's `decoder` function.

This will make it possible to get `String` values for your "title" field,
`Bool` values for your "draft" field, and more!


# **Decoders**

@docs Decoder
@docs string, int, float, bool, null
@docs Date, date, time
@docs object, withRequiredField, withOptionalField
@docs list, maybe, dict, oneOf
@docs map, map2, andThen


# **Internals**

Functions used by Elm Land internally. You
won't use these in your app code!

@docs toJsonDecoder

-}

import Dict exposing (Dict)
import Iso8601
import Json.Decode.Exploration as Json
import Time


{-| Represents the frontmatter you want to access
-}
type Decoder value
    = Decoder (Json.Decoder value)


{-| Decode a String value from a frontmatter field

```md
---
title: "Hello"
---

...
```

-}
string : Decoder String
string =
    Decoder Json.string


{-| Decode an Int value

```md
---
id: 123
---

...
```

-}
int : Decoder Int
int =
    Decoder Json.int


{-| Decode a Float value

```md
---
rating: 4.5
---

...
```

-}
float : Decoder Float
float =
    Decoder Json.float


{-| Decode a Bool value

```md
---
draft: false
---

...
```

-}
bool : Decoder Bool
bool =
    Decoder Json.bool


{-| Represents a specific date as a record
with `month`, `day`, and `year`.
-}
type alias Date =
    { month : Time.Month
    , day : Int
    , year : Int
    }


toDate : Time.Posix -> Date
toDate posix =
    { month = Time.toMonth Time.utc posix
    , day = Time.toDay Time.utc posix
    , year = Time.toYear Time.utc posix
    }


{-| Decode a Date in the format "YYYY-MM-DD"

```md
---
publish_date: 2024-10-13
---

...
```

-}
date : Decoder Date
date =
    Decoder (iso8601Decoder |> Json.map toDate)


iso8601Decoder : Json.Decoder Time.Posix
iso8601Decoder =
    Json.string
        |> Json.andThen
            (\iso8601 ->
                case Iso8601.toTime iso8601 of
                    Ok posix ->
                        Json.succeed posix

                    Err _ ->
                        Json.fail "Invalid ISO 8601 date"
            )


{-| Decode a Datetime value in the format "YYYY-MM-DDTHH:mm:ss.SSSZ" format

```md
---
created_at: 2025-11-15T13:02:17.000Z
---

...
```

-}
time : Decoder Time.Posix
time =
    Decoder iso8601Decoder


{-| Decode a value from "null"

```md
---
password: null
---

...
```

-}
null : value -> Decoder value
null value =
    Decoder (Json.null value)


{-| Create a decoder for a nested object.

```md
---
person:
  name: "Ryan"
  handle: "@ryan-haskell"
---

...
```

Here's how you might decode the object above:

    import ElmLand.Frontmatter as Frontmatter

    type alias Person =
        { name : String
        , handle : Maybe String
        }

    personDecoder : Frontmatter.Decoder Person
    personDecoder =
        Frontmatter.object Person
            |> Frontmatter.withRequiredField "name" Frontmatter.string
            |> Frontmatter.withOptionalField "handle" Frontmatter.string

-}
object : value -> Decoder value
object value =
    Decoder (Json.succeed value)


{-| Shorthand for directly accessing a required frontmatter field.

This will fail the build process if the field is missing or has
an unexpected value.

-}
withRequiredField :
    String
    -> Decoder field
    -> Decoder (field -> value)
    -> Decoder value
withRequiredField name (Decoder decoder) (Decoder decoder2) =
    Decoder
        (Json.map2 (|>)
            (Json.field name decoder)
            decoder2
        )


{-| Shorthand for directly accessing an optional frontmatter field.

This will pass the build process even if the field is missing or has
an unexpected value.

-}
withOptionalField :
    String
    -> Decoder field
    -> Decoder (Maybe field -> value)
    -> Decoder value
withOptionalField name (Decoder decoder) (Decoder decoder2) =
    Decoder
        (Json.map2 (|>)
            (Json.maybe (Json.field name decoder))
            decoder2
        )


{-| Decode a list of values

```md
---
friends: ["Scott", "Kelch", "Rayna"]
---

...
```

-}
list : Decoder value -> Decoder (List value)
list (Decoder decoder) =
    Decoder (Json.list decoder)


{-| Decode a generic dictionary of values

```md
---
settings:
  send_emails: false
  push_notifications: true
---

...
```

-}
dict : Decoder value -> Decoder (Dict String value)
dict (Decoder decoder) =
    Decoder (Json.dict decoder)


{-| Decode a value from one of the given decoders

This allows you to attempt multiple decoders, and fallback to
others in the order you have specified.

-}
oneOf : List (Decoder value) -> Decoder value
oneOf decoders =
    Decoder (Json.oneOf (List.map toJsonDecoder decoders))


{-| Decode an optional value that may not always be present.

Will always pass the build process.

-}
maybe : Decoder value -> Decoder (Maybe value)
maybe (Decoder decoder) =
    Decoder (Json.maybe decoder)


{-| Map from one decoder to another
-}
map : (a -> value) -> Decoder a -> Decoder value
map fn (Decoder decoder) =
    Decoder (Json.map fn decoder)


{-| Similar to `Json.Decode.map2`
-}
map2 : (a -> b -> value) -> Decoder a -> Decoder b -> Decoder value
map2 fn (Decoder decoder) (Decoder decoder2) =
    Decoder (Json.map2 fn decoder decoder2)


{-| Make one decoder based on the result of another decoder.
-}
andThen : (a -> Decoder value) -> Decoder a -> Decoder value
andThen fn (Decoder decoder) =
    Decoder (Json.andThen (fn >> toJsonDecoder) decoder)


{-| INTERNAL USE ONLY

Convert this decoder to a JSON decoder

-}
toJsonDecoder : Decoder value -> Json.Decoder value
toJsonDecoder (Decoder decoder) =
    decoder
