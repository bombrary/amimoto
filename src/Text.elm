module Text exposing (estimateWidth, wrap)

{-| SVG テキストの幅をフォントメトリクスなしで見積もる。

ブラウザに測らせる（getBBox）と DOM の往復が必要になり、レイアウトが
非同期になる。見積もりにすればノードの大きさが純粋関数のままになる。

-}


{-| 全角は 1em、ラテンはおよそ 0.55em として扱う。
-}
charWidth : Float -> Char -> Float
charWidth fontSize c =
    let
        code =
            Char.toCode c
    in
    if code >= 0x2E80 then
        fontSize

    else if code >= 0x80 then
        fontSize * 0.6

    else
        fontSize * 0.55


estimateWidth : Float -> String -> Float
estimateWidth fontSize text =
    String.foldl (\c acc -> acc + charWidth fontSize c) 0 text


{-| maxWidth に収まるよう行を分ける。空白があればそこで、なければ任意の位置で
折る（日本語や長い識別子のため）。元の改行は保存される。
-}
wrap : Float -> Float -> String -> List String
wrap maxWidth fontSize text =
    List.concatMap (wrapLine maxWidth fontSize) (String.lines text)


type alias Acc =
    { done : List String
    , current : String
    }


wrapLine : Float -> Float -> String -> List String
wrapLine maxWidth fontSize line =
    let
        acc =
            String.foldl (addChar maxWidth fontSize) { done = [], current = "" } line

        all =
            if acc.current == "" then
                acc.done

            else
                acc.current :: acc.done
    in
    case List.reverse all of
        [] ->
            [ "" ]

        lines ->
            lines


addChar : Float -> Float -> Char -> Acc -> Acc
addChar maxWidth fontSize c acc =
    let
        candidate =
            acc.current ++ String.fromChar c
    in
    if acc.current == "" || estimateWidth fontSize candidate <= maxWidth then
        { acc | current = candidate }

    else
        case lastSpace acc.current of
            Just i ->
                { done = String.left i acc.current :: acc.done
                , current = String.dropLeft (i + 1) acc.current ++ String.fromChar c
                }

            Nothing ->
                { done = acc.current :: acc.done
                , current = String.fromChar c
                }


lastSpace : String -> Maybe Int
lastSpace s =
    String.indexes " " s
        |> List.filter (\i -> i > 0)
        |> List.reverse
        |> List.head
