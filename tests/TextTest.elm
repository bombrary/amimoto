module TextTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Text


suite : Test
suite =
    describe "Text"
        [ describe "estimateWidth"
            [ test "全角はラテンより幅を取る" <|
                \_ ->
                    Text.estimateWidth 12 "あああ"
                        |> Expect.greaterThan (Text.estimateWidth 12 "aaa")
            , test "空文字列は 0" <|
                \_ ->
                    Text.estimateWidth 12 ""
                        |> Expect.within (Expect.Absolute 0.001) 0
            , test "フォントサイズに比例する" <|
                \_ ->
                    Text.estimateWidth 24 "abc"
                        |> Expect.within (Expect.Absolute 0.001) (2 * Text.estimateWidth 12 "abc")
            ]
        , describe "wrap"
            [ test "収まるなら折り返さない" <|
                \_ ->
                    Text.wrap 500 12 "iPhone"
                        |> Expect.equal [ "iPhone" ]
            , test "長い語は途中でも折る" <|
                \_ ->
                    Text.wrap 40 12 "IntelCorporate"
                        |> List.length
                        |> Expect.greaterThan 1
            , test "各行は maxWidth に収まる" <|
                \_ ->
                    Text.wrap 60 12 "これはながい日本語のラベルです"
                        |> List.map (Text.estimateWidth 12)
                        |> List.maximum
                        |> Maybe.withDefault 0
                        |> Expect.atMost 60
            , test "空白があればそこで折る" <|
                \_ ->
                    Text.wrap 60 12 "hello world"
                        |> Expect.equal [ "hello", "world" ]
            , test "元の改行は保たれる" <|
                \_ ->
                    Text.wrap 500 12 "a\nb"
                        |> Expect.equal [ "a", "b" ]
            , test "1 文字も入らない幅でも無限ループにならない" <|
                \_ ->
                    Text.wrap 1 12 "abc"
                        |> Expect.equal [ "a", "b", "c" ]
            ]
        ]
