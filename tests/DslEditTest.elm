module DslEditTest exposing (suite)

import DslEdit
import Expect
import Set
import Test exposing (Test, describe, test)


sample : String
sample =
    String.join "\n"
        [ "# コメントは残す"
        , "box a"
        , "box b"
        , ""
        , "a -- b"
        ]


suite : Test
suite =
    describe "DslEdit"
        [ describe "addNode"
            [ test "最初のエッジ行の手前に入る" <|
                \_ ->
                    DslEdit.addNode { kind = "box", id = "c", label = "", size = Nothing } sample
                        |> Expect.equal
                            (String.join "\n"
                                [ "# コメントは残す"
                                , "box a"
                                , "box b"
                                , ""
                                , "box c"
                                , "a -- b"
                                ]
                            )
            , test "ラベル付きは引用符で囲む" <|
                \_ ->
                    DslEdit.addNode { kind = "box", id = "c", label = "C 機", size = Nothing } ""
                        |> String.contains "box c \"C 機\""
                        |> Expect.equal True
            , test "寸法を渡すと行に残る" <|
                \_ ->
                    DslEdit.addNode
                        { kind = "box", id = "c", label = "", size = Just ( 220.4, 119.6 ) }
                        "box a"
                        |> Expect.equal "box a\nbox c 220x120"
            , test "エッジがなければ末尾に追加" <|
                \_ ->
                    DslEdit.addNode { kind = "box", id = "b", label = "", size = Nothing } "box a"
                        |> Expect.equal "box a\nbox b"
            , test "囲いの内側には入れない" <|
                \_ ->
                    DslEdit.addNode { kind = "box", id = "z", label = "", size = Nothing }
                        (String.join "\n" [ "group g \"g\" {", "box a", "}", "box b", "a -- b" ])
                        |> Expect.equal
                            (String.join "\n"
                                [ "group g \"g\" {", "box a", "}", "box b", "box z", "a -- b" ]
                            )
            ]
        , describe "addEdge"
            [ test "末尾に追加される" <|
                \_ ->
                    DslEdit.addEdge "a" "b" "box a\nbox b"
                        |> Expect.equal "box a\nbox b\na -- b"
            , test "既にある接続は重複しない" <|
                \_ ->
                    DslEdit.addEdge "a" "b" sample
                        |> Expect.equal sample
            , test "向きを逆にしても重複と見なす" <|
                \_ ->
                    DslEdit.addEdge "b" "a" sample
                        |> Expect.equal sample
            ]
        , describe "removeEdge"
            [ test "該当行だけ消える" <|
                \_ ->
                    DslEdit.removeEdge "a" "b" sample
                        |> Expect.equal
                            (String.join "\n" [ "# コメントは残す", "box a", "box b", "" ])
            , test "向きを逆にしても消せる" <|
                \_ ->
                    DslEdit.removeEdge "b" "a" sample
                        |> String.contains "a -- b"
                        |> Expect.equal False
            , test "端点注記付きでも消せる" <|
                \_ ->
                    DslEdit.removeEdge "a" "b" "box a\nbox b\na .1 -- b .2"
                        |> Expect.equal "box a\nbox b"
            ]
        , describe "removeNode"
            [ test "宣言と接続を一緒に消す" <|
                \_ ->
                    DslEdit.removeNode "a" sample
                        |> Expect.equal
                            (String.join "\n" [ "# コメントは残す", "box b", "" ])
            , test "まとめ宣言はその id だけ抜く" <|
                \_ ->
                    DslEdit.removeNode "web2" "server web1 web2 web3"
                        |> Expect.equal "server web1 web3"
            , test "関係のない行は触らない" <|
                \_ ->
                    DslEdit.removeNode "zzz" sample
                        |> Expect.equal sample
            ]
        , describe "removeGroupWrapper"
            [ test "枠だけ取って中身は残す" <|
                \_ ->
                    DslEdit.removeGroupWrapper "g"
                        (String.join "\n" [ "group g \"gw\" {", "box a", "}", "box b" ])
                        |> Expect.equal (String.join "\n" [ "box a", "box b" ])
            ]
        , describe "setNodeProps"
            [ test "ラベルと色を付け直す" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "A 機", color = "blue", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a\nbox b"
                        |> Expect.equal "box a \"A 機\" : blue\nbox b"
            , test "太さを付ける" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Just 3, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a"
                        |> Expect.equal "box a w=3"
            , test "太さを外すと行から消える" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a w=3"
                        |> Expect.equal "box a"
            , test "太さを変えても寸法は残る" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Just 5, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a 220x120"
                        |> Expect.equal "box a 220x120 w=5"
            , test "枠をなしにする" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Just 0, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s w=0"
            , test "接続の太さを枠と別に付ける" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Just 0, link = Just 6, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s w=0 link=6"
            , test "枠を変えても接続の太さは残る" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Just 6, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s w=0 link=6"
                        |> Expect.equal "segment s link=6"
            , test "形を直角にする" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Nothing, link = Nothing, shape = "square", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a"
                        |> Expect.equal "box a shape=square"
            , test "角丸に戻すと行から消える" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a shape=square"
                        |> Expect.equal "box a"
            , test "形を変えても寸法と塗りは残る" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Nothing, link = Nothing, shape = "square", at = "", dir = "", rot = Nothing, fill = "gray", on = "", mount = "" }
                        "box a 220x120 fill=gray"
                        |> Expect.equal "box a 220x120 shape=square fill=gray"
            , test "接続の端に注記を付ける" <|
                \_ ->
                    DslEdit.setEdgeLabels "a"
                        "b"
                        { fromLabel = ".1", toLabel = ".2", label = "" }
                        "a -- b"
                        |> Expect.equal "a .1 -- b .2"
            , test "線のラベルは引用符で囲む" <|
                \_ ->
                    DslEdit.setEdgeLabels "a"
                        "b"
                        { fromLabel = "", toLabel = "", label = "1G" }
                        "a -- b"
                        |> Expect.equal "a -- b : \"1G\""
            , test "空にすると注記が行から消える" <|
                \_ ->
                    DslEdit.setEdgeLabels "a"
                        "b"
                        { fromLabel = "", toLabel = "", label = "" }
                        "a .1 -- b .2 : \"1G\""
                        |> Expect.equal "a -- b"
            , test "他のエッジ行は触らない" <|
                \_ ->
                    DslEdit.setEdgeLabels "a"
                        "b"
                        { fromLabel = "x", toLabel = "", label = "" }
                        (String.join "\n" [ "a -- b", "a -- c" ])
                        |> Expect.equal (String.join "\n" [ "a x -- b", "a -- c" ])
            , test "空白を含む注記は引用符で囲む" <|
                \_ ->
                    DslEdit.setEdgeLabels "a"
                        "b"
                        { fromLabel = "eth0 側", toLabel = "", label = "" }
                        "a -- b"
                        |> Expect.equal "a \"eth0 側\" -- b"
            , test "名前の位置を付ける" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "tr", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s at=tr"
            , test "左に戻すと行から消える" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s at=tr"
                        |> Expect.equal "segment s"
            , test "名前の位置を変えても色は残る" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "blue", weight = Nothing, link = Nothing, shape = "", at = "br", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s : blue"
                        |> Expect.equal "segment s at=br : blue"
            , test "向きを付ける" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "v", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s dir=v"
            , test "横に戻すと行から消える" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s dir=v"
                        |> Expect.equal "segment s"
            , test "向きと名前の位置は並んで残る" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "tr", dir = "v", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s at=tr dir=v"
            , test "傾きを付ける" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Just -90, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s rot=-90"
            , test "自動に戻すと行から消える" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "segment s rot=-90"
                        |> Expect.equal "segment s"
            , test "傾き 0 は行に残る" <|
                \_ ->
                    DslEdit.setNodeProps "s"
                        { kind = "segment", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Just 0, fill = "", on = "", mount = "" }
                        "segment s"
                        |> Expect.equal "segment s rot=0"
            , test "塗りを付ける" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "gray", on = "", mount = "" }
                        "box a"
                        |> Expect.equal "box a fill=gray"
            , test "塗りを外すと行から消える" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a fill=gray"
                        |> Expect.equal "box a"
            , test "塗りと線の色は並べて書ける" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "", color = "blue", weight = Just 3, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "light", on = "", mount = "" }
                        "box a"
                        |> Expect.equal "box a w=3 fill=light : blue"
            , test "種別を変える" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "router", label = "", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a"
                        |> Expect.equal "router a"
            , test "まとめ宣言の 1 つを直すと専用行が立つ" <|
                \_ ->
                    DslEdit.setNodeProps "web2"
                        { kind = "server", label = "Web 2", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "server web1 web2 web3"
                        |> Expect.equal "server web1 web3\nserver web2 \"Web 2\""
            , test "囲いは group のまま中身を保つ" <|
                \_ ->
                    DslEdit.setNodeProps "g"
                        { kind = "box", label = "GW", color = "red", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        (String.join "\n" [ "group g \"gw\" {", "box a", "}" ])
                        |> Expect.equal
                            (String.join "\n" [ "group g \"GW\" : red {", "box a", "}" ])
            , test "ラベルの引用符と改行を逃がす" <|
                \_ ->
                    DslEdit.setNodeProps "a"
                        { kind = "box", label = "上\n\"下\"", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        "box a"
                        |> Expect.equal "box a \"上\\n\\\"下\\\"\""
            , test "関係のない行は触らない" <|
                \_ ->
                    DslEdit.setNodeProps "zzz"
                        { kind = "box", label = "x", color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                        sample
                        |> Expect.equal sample
            ]
        , describe "addGroup"
            [ test "選んだものを中に移す" <|
                \_ ->
                    DslEdit.addGroup { id = "g", label = "", members = [ "a", "b" ] }
                        (String.join "\n" [ "box a", "box b", "box c", "a -- b" ])
                        |> Expect.equal
                            (String.join "\n"
                                [ "group g {", "    box a", "    box b", "}", "box c", "a -- b" ]
                            )
            , test "選んでいないものは元の位置に残る" <|
                \_ ->
                    DslEdit.addGroup { id = "g", label = "", members = [ "b" ] }
                        (String.join "\n" [ "box a", "box b", "box c" ])
                        |> Expect.equal
                            (String.join "\n" [ "box a", "group g {", "    box b", "}", "box c" ])
            , test "ラベルや寸法を落とさない" <|
                \_ ->
                    DslEdit.addGroup { id = "g", label = "拠点", members = [ "a" ] }
                        "box a \"A 機\" 220x120 fill=gray : blue"
                        |> Expect.equal
                            (String.join "\n"
                                [ "group g \"拠点\" {"
                                , "    box a \"A 機\" 220x120 fill=gray : blue"
                                , "}"
                                ]
                            )
            , test "まとめ宣言からはその id だけ抜く" <|
                \_ ->
                    DslEdit.addGroup { id = "g", label = "", members = [ "web1" ] }
                        "server web1 web2 web3"
                        |> Expect.equal
                            (String.join "\n"
                                [ "group g {", "    server web1", "}", "server web2 web3" ]
                            )
            , test "中身がなければ空の囲い" <|
                \_ ->
                    DslEdit.addGroup { id = "g", label = "", members = [] } "box a"
                        |> Expect.equal (String.join "\n" [ "box a", "group g {", "}" ])
            ]
        , describe "moveIntoGroup"
            [ test "囲いの中へ入れる" <|
                \_ ->
                    DslEdit.moveIntoGroup "b"
                        (Just "g")
                        (String.join "\n" [ "group g {", "    box a", "}", "box b" ])
                        |> Expect.equal
                            (String.join "\n" [ "group g {", "    box b", "    box a", "}" ])
            , test "囲いから外へ出す" <|
                \_ ->
                    DslEdit.moveIntoGroup "a"
                        Nothing
                        (String.join "\n" [ "group g {", "    box a", "    box b", "}" ])
                        |> Expect.equal
                            (String.join "\n" [ "group g {", "    box b", "}", "box a" ])
            , test "ラベルや寸法を落とさない" <|
                \_ ->
                    DslEdit.moveIntoGroup "b"
                        (Just "g")
                        (String.join "\n"
                            [ "group g {", "}", "box b \"B 機\" 220x120 : blue" ]
                        )
                        |> Expect.equal
                            (String.join "\n"
                                [ "group g {", "    box b \"B 機\" 220x120 : blue", "}" ]
                            )
            , test "見つからなければ何もしない" <|
                \_ ->
                    DslEdit.moveIntoGroup "zzz" (Just "g") sample
                        |> Expect.equal sample
            ]
        , describe "setNodeSize"
            [ test "寸法を後から付ける" <|
                \_ ->
                    DslEdit.setNodeSize "a" (Just ( 220, 120 )) "box a"
                        |> Expect.equal "box a 220x120"
            , test "ラベルや色を落とさない" <|
                \_ ->
                    DslEdit.setNodeSize "a" (Just ( 200, 100 )) "box a \"A 機\" w=3 fill=gray : blue"
                        |> Expect.equal "box a \"A 機\" 200x100 w=3 fill=gray : blue"
            , test "小数は丸めて書く" <|
                \_ ->
                    DslEdit.setNodeSize "a" (Just ( 199.6, 100.2 )) "box a"
                        |> Expect.equal "box a 200x100"
            , test "関係のない行は触らない" <|
                \_ ->
                    DslEdit.setNodeSize "zzz" (Just ( 100, 100 )) sample
                        |> Expect.equal sample
            ]
        , describe "setNodeOn"
            [ test "付ける相手を名指しする" <|
                \_ ->
                    DslEdit.setNodeOn "p1" "sw" "port p1 \"1\""
                        |> Expect.equal "port p1 \"1\" on=sw"
            , test "別の相手へ付け替える" <|
                \_ ->
                    DslEdit.setNodeOn "p1" "sw2" "port p1 \"1\" on=sw1"
                        |> Expect.equal "port p1 \"1\" on=sw2"
            , test "空なら on= ごと消える" <|
                \_ ->
                    DslEdit.setNodeOn "p1" "" "port p1 \"1\" on=sw1"
                        |> Expect.equal "port p1 \"1\""
            , test "他の指定は残る" <|
                \_ ->
                    DslEdit.setNodeOn "p1" "sw" "port p1 \"1\" at=l mount=out : blue"
                        |> Expect.equal "port p1 \"1\" at=l on=sw mount=out : blue"
            ]
        , describe "setNodeAt"
            [ test "乗せる辺を指定する" <|
                \_ ->
                    DslEdit.setNodeAt "p1" "l" "port p1 \"1\" on=sw"
                        |> Expect.equal "port p1 \"1\" at=l on=sw"
            , test "既定の下辺に戻すと at= ごと消える" <|
                \_ ->
                    DslEdit.setNodeAt "p1" "" "port p1 \"1\" at=t on=sw"
                        |> Expect.equal "port p1 \"1\" on=sw"
            ]
        , describe "uniqueId"
            [ test "空いている番号を探す" <|
                \_ ->
                    DslEdit.uniqueId "box" (Set.fromList [ "box1", "box2" ])
                        |> Expect.equal "box3"
            , test "何もなければ 1" <|
                \_ ->
                    DslEdit.uniqueId "box" Set.empty
                        |> Expect.equal "box1"
            ]
        ]
