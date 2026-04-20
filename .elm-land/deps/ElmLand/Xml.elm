module ElmLand.Xml exposing
    ( Attr(..)
    , Children(..)
    , Node(..)
    , toString
    )


type Node
    = Node String (List Attr) Children
    | Text String


type Children
    = SelfClosing
    | Children (List Node)


type Attr
    = Attr String String


toString : Node -> String
toString node =
    case node of
        Text t ->
            safeContent t

        Node t a c ->
            let
                isSelfClosing =
                    c == SelfClosing

                openTagClose =
                    if isSelfClosing then
                        " />"

                    else
                        ">"
            in
            String.join ""
                [ if List.isEmpty a then
                    "<" ++ t ++ openTagClose

                  else
                    "<" ++ t ++ " " ++ attrsToString a ++ openTagClose
                , case c of
                    SelfClosing ->
                        ""

                    Children [] ->
                        ""

                    Children [ Text txt ] ->
                        -- Don't create new lines for nodes like
                        -- `<ttl>60</ttl>` with only one text child
                        safeContent txt

                    Children n ->
                        n
                            |> List.map (toString >> String.append "\n")
                            |> String.join ""
                            |> indent
                            |> (\s -> s ++ "\n")
                , if isSelfClosing then
                    ""

                  else
                    "</" ++ t ++ ">"
                ]


attrsToString : List Attr -> String
attrsToString attrs =
    attrs
        |> List.map attrToString
        |> String.join " "


attrToString : Attr -> String
attrToString (Attr k v) =
    k ++ "=\"" ++ safeAttr v ++ "\""


indent : String -> String
indent =
    String.split "\n"
        >> List.map (String.append "  ")
        >> String.join "\n"


safeContent : String -> String
safeContent s =
    s
        |> String.replace "&" "&amp;"
        |> String.replace "<" "&lt;"
        |> String.replace ">" "&gt;"


safeAttr : String -> String
safeAttr s =
    s
        |> String.replace "&" "&amp;"
        |> String.replace "<" "&lt;"
        |> String.replace ">" "&gt;"
        |> String.replace "\"" "&quot;"
        |> String.replace "'" "&apos;"
