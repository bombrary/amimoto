module DslTest exposing (suite)

import Dsl
import Expect
import Test exposing (Test, describe, test)


plainEdge : String -> String -> Dsl.Edge
plainEdge from to =
    { from = from, fromLabel = "", to = to, toLabel = "", label = "" }


node : String -> String -> String -> Dsl.Node
node kind id label =
    { id = id, kind = kind, label = label, color = "", group = "", size = Nothing, weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }


sized : ( Float, Float ) -> Dsl.Node -> Dsl.Node
sized wh n =
    { n | size = Just wh }


suite : Test
suite =
    describe "Dsl.parse"
        [ test "寸法を拾う" <|
            \_ ->
                Dsl.parse "box a \"ラベル\" 220x120"
                    |> Expect.equal
                        (Ok
                            { nodes = [ sized ( 220, 120 ) (node "box" "a" "ラベル") ]
                            , edges = []
                            }
                        )
        , test "寸法は色と並べて書ける" <|
            \_ ->
                Dsl.parse "box a 220x120 : blue"
                    |> Expect.equal
                        (Ok
                            { nodes =
                                [ sized ( 220, 120 )
                                    { id = "a"
                                    , kind = "box"
                                    , label = ""
                                    , color = "blue"
                                    , group = ""
                                    , size = Nothing
                                    , weight = Nothing
                                    , link = Nothing
                                    , shape = ""
                                    , at = ""
                                    , dir = ""
                                    , rot = Nothing
                                    , fill = ""
                                    , on = ""
                                    , mount = ""
                                    }
                                ]
                            , edges = []
                            }
                        )
        , test "太さを拾う" <|
            \_ ->
                Dsl.parse "box a w=3"
                    |> Result.map (.nodes >> List.map .weight)
                    |> Expect.equal (Ok [ Just 3 ])
        , test "寸法と太さを並べて書ける" <|
            \_ ->
                Dsl.parse "box a 220x120 w=1.5"
                    |> Result.map (.nodes >> List.map (\n -> ( n.size, n.weight )))
                    |> Expect.equal (Ok [ ( Just ( 220, 120 ), Just 1.5 ) ])
        , test "枠なしの 0 を拾う" <|
            \_ ->
                Dsl.parse "segment s w=0"
                    |> Result.map (.nodes >> List.map .weight)
                    |> Expect.equal (Ok [ Just 0 ])
        , test "接続の太さを拾う" <|
            \_ ->
                Dsl.parse "segment s link=4"
                    |> Result.map (.nodes >> List.map .link)
                    |> Expect.equal (Ok [ Just 4 ])
        , test "枠と接続の太さは別々に拾う" <|
            \_ ->
                Dsl.parse "segment s w=0 link=6"
                    |> Result.map (.nodes >> List.map (\n -> ( n.weight, n.link )))
                    |> Expect.equal (Ok [ ( Just 0, Just 6 ) ])
        , test "形を拾う" <|
            \_ ->
                Dsl.parse "box a shape=square"
                    |> Result.map (.nodes >> List.map .shape)
                    |> Expect.equal (Ok [ "square" ])
        , test "形と塗りは別々に拾う" <|
            \_ ->
                Dsl.parse "box a shape=square fill=gray"
                    |> Result.map (.nodes >> List.map (\n -> ( n.shape, n.fill )))
                    |> Expect.equal (Ok [ ( "square", "gray" ) ])
        , test "形を書かなければ空" <|
            \_ ->
                Dsl.parse "box a"
                    |> Result.map (.nodes >> List.map .shape)
                    |> Expect.equal (Ok [ "" ])
        , test "名前の位置を拾う" <|
            \_ ->
                Dsl.parse "segment s at=tr"
                    |> Result.map (.nodes >> List.map .at)
                    |> Expect.equal (Ok [ "tr" ])
        , test "名前の位置と形は別々に拾う" <|
            \_ ->
                Dsl.parse "segment s shape=square at=bl"
                    |> Result.map (.nodes >> List.map (\n -> ( n.shape, n.at )))
                    |> Expect.equal (Ok [ ( "square", "bl" ) ])
        , test "名前の位置を書かなければ空" <|
            \_ ->
                Dsl.parse "segment s"
                    |> Result.map (.nodes >> List.map .at)
                    |> Expect.equal (Ok [ "" ])
        , test "向きを拾う" <|
            \_ ->
                Dsl.parse "segment s dir=v"
                    |> Result.map (.nodes >> List.map .dir)
                    |> Expect.equal (Ok [ "v" ])
        , test "向きと名前の位置は別々に拾う" <|
            \_ ->
                Dsl.parse "segment s dir=v at=tr"
                    |> Result.map (.nodes >> List.map (\n -> ( n.dir, n.at )))
                    |> Expect.equal (Ok [ ( "v", "tr" ) ])
        , test "向きを書かなければ空" <|
            \_ ->
                Dsl.parse "segment s"
                    |> Result.map (.nodes >> List.map .dir)
                    |> Expect.equal (Ok [ "" ])
        , test "傾きを拾う" <|
            \_ ->
                Dsl.parse "segment s rot=-90"
                    |> Result.map (.nodes >> List.map .rot)
                    |> Expect.equal (Ok [ Just -90 ])
        , test "傾き 0 は自動と区別する" <|
            \_ ->
                Dsl.parse "segment s rot=0"
                    |> Result.map (.nodes >> List.map .rot)
                    |> Expect.equal (Ok [ Just 0 ])
        , test "傾きと向きは別々に拾う" <|
            \_ ->
                Dsl.parse "segment s dir=v rot=45"
                    |> Result.map (.nodes >> List.map (\n -> ( n.dir, n.rot )))
                    |> Expect.equal (Ok [ ( "v", Just 45 ) ])
        , test "傾きを書かなければ未指定" <|
            \_ ->
                Dsl.parse "segment s"
                    |> Result.map (.nodes >> List.map .rot)
                    |> Expect.equal (Ok [ Nothing ])
        , test "塗りを拾う" <|
            \_ ->
                Dsl.parse "box a fill=gray"
                    |> Result.map (.nodes >> List.map .fill)
                    |> Expect.equal (Ok [ "gray" ])
        , test "塗りと線の色は別々に拾う" <|
            \_ ->
                Dsl.parse "box a fill=light : blue"
                    |> Result.map (.nodes >> List.map (\n -> ( n.fill, n.color )))
                    |> Expect.equal (Ok [ ( "light", "blue" ) ])
        , test "端点注記の数字は寸法と見間違えない" <|
            \_ ->
                Dsl.parse "box a\nbox b\na 2201 -- b"
                    |> Result.map (.edges >> List.map .fromLabel)
                    |> Expect.equal (Ok [ "2201" ])
        , test "基本のノードとエッジ" <|
            \_ ->
                Dsl.parse "router r1\nswitch sw1\nr1 -- sw1"
                    |> Expect.equal
                        (Ok
                            { nodes =
                                [ node "router" "r1" ""
                                , node "switch" "sw1" ""
                                ]
                            , edges = [ plainEdge "r1" "sw1" ]
                            }
                        )
        , test "ラベル付きノードと中央ラベル" <|
            \_ ->
                Dsl.parse "router r1 \"コア\"\nswitch sw1\nr1 -- sw1 : \"10G\""
                    |> Expect.equal
                        (Ok
                            { nodes =
                                [ node "router" "r1" "コア"
                                , node "switch" "sw1" ""
                                ]
                            , edges =
                                [ { from = "r1", fromLabel = "", to = "sw1", toLabel = "", label = "10G" } ]
                            }
                        )
        , test "両端の注記" <|
            \_ ->
                Dsl.parse "box a\nbox b\na .1 -- b .2"
                    |> Result.map .edges
                    |> Expect.equal
                        (Ok
                            [ { from = "a", fromLabel = ".1", to = "b", toLabel = ".2", label = "" } ]
                        )
        , test "片側だけの注記と中央ラベルは併用できる" <|
            \_ ->
                Dsl.parse "box a\nsegment lan\na 10.0.0.1 -- lan : \"tagged\""
                    |> Result.map .edges
                    |> Expect.equal
                        (Ok
                            [ { from = "a"
                              , fromLabel = "10.0.0.1"
                              , to = "lan"
                              , toLabel = ""
                              , label = "tagged"
                              }
                            ]
                        )
        , test "注記は引用符で囲める" <|
            \_ ->
                Dsl.parse "box a\nbox b\na \"eth0 側\" -- b"
                    |> Result.map (List.map .fromLabel << .edges)
                    |> Expect.equal (Ok [ "eth0 側" ])
        , test "複数 ID の一括宣言" <|
            \_ ->
                Dsl.parse "server web1 web2 web3"
                    |> Result.map (List.map .id << .nodes)
                    |> Expect.equal (Ok [ "web1", "web2", "web3" ])
        , test "コメントと空行を無視する" <|
            \_ ->
                Dsl.parse "# コメント\n\nrouter r1  # 行末コメント\n"
                    |> Result.map (List.length << .nodes)
                    |> Expect.equal (Ok 1)
        , test "未知の種別も受け入れる" <|
            \_ ->
                Dsl.parse "loadbalancer lb1"
                    |> Result.map (List.map .kind << .nodes)
                    |> Expect.equal (Ok [ "loadbalancer" ])
        , test "囲いの中のノードに group が付く" <|
            \_ ->
                Dsl.parse "group gw \"ホスト\" {\nbox a\nbox b\n}\nbox outside"
                    |> Result.map (List.map (\n -> ( n.id, n.group )) << .nodes)
                    |> Expect.equal
                        (Ok
                            [ ( "gw", "" )
                            , ( "a", "gw" )
                            , ( "b", "gw" )
                            , ( "outside", "" )
                            ]
                        )
        , test "色を指定できる" <|
            \_ ->
                Dsl.parse "segment lan \"LAN\" : blue"
                    |> Result.map (List.map .color << .nodes)
                    |> Expect.equal (Ok [ "blue" ])
        , test "引用符の中の \\n は改行になる" <|
            \_ ->
                Dsl.parse "segment lan \"LAN\\n10.0.0.1\""
                    |> Result.map (List.map .label << .nodes)
                    |> Expect.equal (Ok [ "LAN\n10.0.0.1" ])
        , test "閉じていない { はエラー" <|
            \_ ->
                case Dsl.parse "group gw \"gw\" {\nbox a" of
                    Err errors ->
                        Expect.equal 1 (List.length errors)

                    _ ->
                        Expect.fail "エラーになるはず"
        , test "グループの入れ子はエラー" <|
            \_ ->
                case Dsl.parse "group a \"a\" {\ngroup b \"b\" {\n}\n}" of
                    Err errors ->
                        Expect.equal 2 (Maybe.withDefault 0 (Maybe.map .line (List.head errors)))

                    _ ->
                        Expect.fail "エラーになるはず"
        , test "未定義ノードへのエッジはエラー" <|
            \_ ->
                case Dsl.parse "router r1\nr1 -- nai" of
                    Err [ e ] ->
                        Expect.equal 2 e.line

                    _ ->
                        Expect.fail "エラーになるはず"
        , test "ID の重複はエラー" <|
            \_ ->
                case Dsl.parse "router a\nswitch a" of
                    Err [ e ] ->
                        Expect.equal 2 e.line

                    _ ->
                        Expect.fail "エラーになるはず"
        , test "閉じていない引用符はエラー" <|
            \_ ->
                case Dsl.parse "router r1 \"abc" of
                    Err [ e ] ->
                        Expect.equal 1 e.line

                    _ ->
                        Expect.fail "エラーになるはず"
        , test "端点に語を並べすぎるとエラー" <|
            \_ ->
                case Dsl.parse "box a\nbox b\na x y -- b" of
                    Err [ e ] ->
                        Expect.equal 3 e.line

                    _ ->
                        Expect.fail "エラーになるはず"
        ]
