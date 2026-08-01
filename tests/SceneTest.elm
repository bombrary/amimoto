module SceneTest exposing (suite)

import Dict
import Dsl
import Expect
import Scene
import Test exposing (Test, describe, test)


{-| DSL と配置から場面を組む。パースに失敗したら空の場面にして、
テストがその場で落ちるようにする。
-}
sceneOf : String -> List ( String, ( Float, Float ) ) -> Scene.Scene
sceneOf source layout =
    case Dsl.parse source of
        Ok graph ->
            Scene.build (Dict.fromList layout) graph

        Err _ ->
            Scene.build Dict.empty { nodes = [], edges = [] }


twoBoxes : Scene.Scene
twoBoxes =
    sceneOf "box a\nbox b" [ ( "a", ( 100, 100 ) ), ( "b", ( 700, 700 ) ) ]


{-| セグメント s の向き。帯が見つからなければ Nothing。
-}
orientationOf : String -> Maybe Bool
orientationOf source =
    sceneOf source [ ( "s", ( 400, 300 ) ) ]
        |> .bars
        |> Dict.get "s"
        |> Maybe.map .vertical


{-| セグメント s の名前の傾き。帯が見つからなければ Nothing。
-}
labelRotOf : String -> Maybe Float
labelRotOf source =
    sceneOf source [ ( "s", ( 400, 300 ) ) ]
        |> .bars
        |> Dict.get "s"
        |> Maybe.map .labelRot


{-| ノード a を 1 つぶら下げたセグメント s の矩形。

この配置では棒は最小幅まで広がるので、左端 240 / 右端 560。
名前の分だけここから外へ伸びる。

-}
barBoxOf : String -> Maybe Scene.Box
barBoxOf declaration =
    Scene.boxOf
        (sceneOf ("box a\n" ++ declaration ++ "\na -- s")
            [ ( "a", ( 400, 100 ) ), ( "s", ( 400, 300 ) ) ]
        )
        "s"


{-| 画像 logo の幅。高さは名前の分だけ下に伸びるので、形そのものの
大きさを見るなら幅の方が確か。
-}
imageWidthOf : String -> Maybe Float
imageWidthOf declaration =
    Scene.boxOf (sceneOf declaration [ ( "logo", ( 400, 300 ) ) ]) "logo"
        |> Maybe.map (\box -> box.maxX - box.minX)


{-| ポートの矩形。囲いや帯と違って形そのものを見る。
-}
portBoxOf : Scene.Scene -> String -> Maybe Scene.Box
portBoxOf scene id =
    Scene.boxOf scene id


{-| 下辺に口を 2 つ並べた囲い。中身の位置を固定して、枠が中身から
決まるところを揃えておく。
-}
groupWithPorts : Scene.Scene
groupWithPorts =
    sceneOf
        (String.join "\n"
            [ "group g \"まとまり\" {"
            , "    box a"
            , "    port p1 \"1\""
            , "    port p2 \"2\""
            , "}"
            ]
        )
        [ ( "a", ( 400, 200 ) ) ]


{-| 配置を書かず、自動配置だけで組んだ場面。
-}
autoScene : String -> Scene.Scene
autoScene source =
    case Dsl.parse source of
        Ok graph ->
            Scene.build (Scene.autoLayout graph) graph

        Err _ ->
            Scene.build Dict.empty { nodes = [], edges = [] }


suite : Test
suite =
    describe "Scene"
        [ describe "idsWithin"
            [ test "範囲に入ったものだけ返す" <|
                \_ ->
                    Scene.idsWithin twoBoxes ( 40, 40 ) ( 200, 200 )
                        |> Expect.equal [ "a" ]
            , test "逆向きに囲んでも同じ" <|
                \_ ->
                    Scene.idsWithin twoBoxes ( 200, 200 ) ( 40, 40 )
                        |> Expect.equal [ "a" ]
            , test "何にも触れなければ空" <|
                \_ ->
                    Scene.idsWithin twoBoxes ( 1200, 900 ) ( 1250, 950 )
                        |> Expect.equal []
            , test "囲いは枠で判定するので中身と一緒に入る" <|
                \_ ->
                    Scene.idsWithin
                        (sceneOf
                            (String.join "\n" [ "group g \"gw\" {", "box a", "}", "box b" ])
                            [ ( "a", ( 100, 100 ) ), ( "b", ( 700, 700 ) ) ]
                        )
                        ( 40, 40 )
                        ( 200, 200 )
                        |> Expect.equal [ "a", "g" ]
            , test "セグメントは棒の広がりで判定する" <|
                \_ ->
                    Scene.idsWithin
                        (sceneOf "box a\nsegment s\na -- s"
                            [ ( "a", ( 400, 100 ) ), ( "s", ( 400, 300 ) ) ]
                        )
                        ( 380, 290 )
                        ( 420, 310 )
                        |> Expect.equal [ "s" ]
            ]
        , describe "セグメントの向き"
            [ test "寸法のない帯は横向き" <|
                \_ ->
                    orientationOf "segment s"
                        |> Expect.equal (Just False)
            , test "横長の箱は横向き" <|
                \_ ->
                    orientationOf "segment s 300x80"
                        |> Expect.equal (Just False)
            , test "縦長の箱は縦向き" <|
                \_ ->
                    orientationOf "segment s 80x300"
                        |> Expect.equal (Just True)
            , test "正方形は横向きのまま" <|
                \_ ->
                    orientationOf "segment s 200x200"
                        |> Expect.equal (Just False)
            , test "dir=v なら線分でも縦向き" <|
                \_ ->
                    orientationOf "segment s dir=v"
                        |> Expect.equal (Just True)
            , test "dir=h は横向きのまま" <|
                \_ ->
                    orientationOf "segment s dir=h"
                        |> Expect.equal (Just False)
            , test "寸法を書いた帯は dir より縦横比が優先" <|
                \_ ->
                    orientationOf "segment s 300x80 dir=v"
                        |> Expect.equal (Just False)
            ]
        , describe "名前の傾き"
            [ test "線分の名前は既定で横書き" <|
                \_ ->
                    labelRotOf "segment s"
                        |> Expect.equal (Just 0)
            , test "縦長の箱の名前は帯に沿う" <|
                \_ ->
                    labelRotOf "segment s 80x300"
                        |> Expect.equal (Just -90)
            , test "rot= は自動判定より優先" <|
                \_ ->
                    labelRotOf "segment s 80x300 rot=0"
                        |> Expect.equal (Just 0)
            , test "線分にも傾きを付けられる" <|
                \_ ->
                    labelRotOf "segment s rot=-90"
                        |> Expect.equal (Just -90)
            ]
        , describe "セグメントの矩形"
            [ test "名前が左なら左だけ余白を取る" <|
                \_ ->
                    barBoxOf "segment s \"net\""
                        |> Maybe.map (\b -> ( b.minX < 240, b.maxX ))
                        |> Expect.equal (Just ( True, 560 ))
            , test "名前を右下に置いたら左右に余白は要らない" <|
                \_ ->
                    barBoxOf "segment s \"net\" at=br"
                        |> Maybe.map (\b -> ( b.minX, b.maxX ))
                        |> Expect.equal (Just ( 240, 560 ))
            , test "名前を右下に置くと下へ伸びる" <|
                \_ ->
                    barBoxOf "segment s \"net\" at=br"
                        |> Maybe.map .maxY
                        |> Expect.equal (Just 323)
            , test "名前を右に置いたら右に余白を取る" <|
                \_ ->
                    barBoxOf "segment s \"net\" at=r"
                        |> Maybe.map (\b -> ( b.minX, b.maxX > 560 ))
                        |> Expect.equal (Just ( 240, True ))
            , test "寸法を書いた帯は箱そのもの" <|
                \_ ->
                    barBoxOf "segment s \"net\" 200x60"
                        |> Expect.equal
                            (Just { minX = 300, minY = 270, maxX = 500, maxY = 330 })
            , test "縦向きなら矩形も縦に伸びる" <|
                \_ ->
                    barBoxOf "segment s \"net\" dir=v"
                        |> Maybe.map
                            (\b -> ( b.maxX - b.minX < 60, b.maxY - b.minY > 300 ))
                        |> Expect.equal (Just ( True, True ))
            , test "名前を縦にすると左の余白が減る" <|
                \_ ->
                    Maybe.map2 (\turned flat -> turned.minX > flat.minX)
                        (barBoxOf "segment s \"net\" rot=-90")
                        (barBoxOf "segment s \"net\"")
                        |> Expect.equal (Just True)
            , test "名前を縦にすると下へ伸びる" <|
                \_ ->
                    Maybe.map2 (\turned flat -> turned.maxY > flat.maxY)
                        (barBoxOf "segment s \"net\" rot=-90")
                        (barBoxOf "segment s \"net\"")
                        |> Expect.equal (Just True)
            ]
        , describe "寸法の吸着"
            [ test "近い候補があればその値になる" <|
                \_ ->
                    Scene.nearestWithin 8 [ 120, 200 ] 124
                        |> Expect.within (Expect.Absolute 0.001) 120
            , test "遠ければそのまま" <|
                \_ ->
                    Scene.nearestWithin 8 [ 120, 200 ] 160
                        |> Expect.within (Expect.Absolute 0.001) 160
            , test "複数届くなら一番近いもの" <|
                \_ ->
                    Scene.nearestWithin 20 [ 120, 130 ] 128
                        |> Expect.within (Expect.Absolute 0.001) 130
            , test "候補がなければそのまま" <|
                \_ ->
                    Scene.nearestWithin 8 [] 124
                        |> Expect.within (Expect.Absolute 0.001) 124
            , test "境界ちょうどは拾う" <|
                \_ ->
                    Scene.nearestWithin 8 [ 120 ] 128
                        |> Expect.within (Expect.Absolute 0.001) 120
            ]
        , describe "接続点の散らし"
            [ test "1 本だけなら中心のまま" <|
                \_ ->
                    Scene.spread 100 90 0 1
                        |> Expect.within (Expect.Absolute 0.001) 100
            , test "2 本なら中心の左右に分かれる" <|
                \_ ->
                    ( Scene.spread 100 90 0 2, Scene.spread 100 90 1 2 )
                        |> Expect.equal ( 82, 118 )
            , test "本数が増えても間隔は 36 を超えない" <|
                \_ ->
                    Scene.spread 100 1000 1 2
                        - Scene.spread 100 1000 0 2
                        |> Expect.within (Expect.Absolute 0.001) 36
            , test "狭い形なら間隔も狭まる" <|
                \_ ->
                    Scene.spread 100 10 1 2
                        - Scene.spread 100 10 0 2
                        |> Expect.within (Expect.Absolute 0.001) 14
            , test "奇数本なら真ん中が中心に戻る" <|
                \_ ->
                    Scene.spread 100 90 1 3
                        |> Expect.within (Expect.Absolute 0.001) 100
            ]
        , describe "画像"
            [ test "寸法を書かなければ既定の大きさ" <|
                \_ ->
                    imageWidthOf "image logo"
                        |> Expect.equal (Just 80)
            , test "寸法を書けばその幅になる" <|
                \_ ->
                    imageWidthOf "image logo 200x100"
                        |> Expect.equal (Just 200)
            ]
        , describe "自動配置"
            [ test "同じ段に来た帯は段を分ける" <|
                \_ ->
                    let
                        bars =
                            autoScene "box a\nsegment s1\nsegment s2\na -- s1\na -- s2"
                                |> .bars
                    in
                    case ( Dict.get "s1" bars, Dict.get "s2" bars ) of
                        ( Just first, Just second ) ->
                            Expect.notEqual first.top second.top

                        _ ->
                            Expect.fail "帯が置かれていない"
            , test "囲いの中身と外のものは横に離れる" <|
                \_ ->
                    let
                        scene =
                            autoScene "group g \"まとまり\" {\n    box in1\n    box in2\n}\nbox out\nin1 -- out"
                    in
                    case ( Scene.boxOf scene "g", Scene.boxOf scene "out" ) of
                        ( Just inside, Just outside ) ->
                            Expect.greaterThan outside.maxX inside.minX

                        _ ->
                            Expect.fail "図形が置かれていない"
            ]
        , describe "ポート"
            [ test "囲いの中に書けばその囲いの下辺に入る" <|
                \_ ->
                    case ( portBoxOf groupWithPorts "p1", Scene.boxOf groupWithPorts "g" ) of
                        ( Just opening, Just frame ) ->
                            Expect.all
                                [ \_ -> Expect.atMost frame.maxY opening.maxY
                                , \_ -> Expect.atLeast frame.minX opening.minX
                                ]
                                ()

                        _ ->
                            Expect.fail "ポートが置かれていない"
            , test "同じ辺のポート同士は重ならない" <|
                \_ ->
                    case ( portBoxOf groupWithPorts "p1", portBoxOf groupWithPorts "p2" ) of
                        ( Just first, Just second ) ->
                            Expect.lessThan second.minX first.maxX

                        _ ->
                            Expect.fail "ポートが置かれていない"
            , test "四角を on= で名指しすればその中に入る" <|
                \_ ->
                    let
                        scene =
                            sceneOf "box sw \"スイッチ\" 240x120\nport p1 \"1\" on=sw"
                                [ ( "sw", ( 400, 300 ) ), ( "p1", ( 0, 0 ) ) ]
                    in
                    case ( portBoxOf scene "p1", Scene.boxOf scene "sw" ) of
                        ( Just opening, Just parent ) ->
                            Expect.all
                                [ \_ -> Expect.atMost parent.maxY opening.maxY
                                , \_ -> Expect.atLeast parent.minY opening.minY
                                ]
                                ()

                        _ ->
                            Expect.fail "ポートが置かれていない"
            , test "mount=out なら辺をまたいで外へ出る" <|
                \_ ->
                    let
                        scene =
                            sceneOf "box sw 240x120\nport p1 \"1\" on=sw mount=out"
                                [ ( "sw", ( 400, 300 ) ), ( "p1", ( 0, 0 ) ) ]
                    in
                    case ( portBoxOf scene "p1", Scene.boxOf scene "sw" ) of
                        ( Just opening, Just parent ) ->
                            Expect.greaterThan parent.maxY opening.maxY

                        _ ->
                            Expect.fail "ポートが置かれていない"
            , test "at=l なら左辺に寄る" <|
                \_ ->
                    let
                        scene =
                            sceneOf "box sw 240x120\nport p1 \"1\" on=sw at=l"
                                [ ( "sw", ( 400, 300 ) ), ( "p1", ( 0, 0 ) ) ]
                    in
                    case ( portBoxOf scene "p1", Scene.boxOf scene "sw" ) of
                        ( Just opening, Just parent ) ->
                            Expect.within (Expect.Absolute 0.001) parent.minX opening.minX

                        _ ->
                            Expect.fail "ポートが置かれていない"
            , test "帯はポートを置いた後の位置まで伸びる" <|
                \_ ->
                    let
                        scene =
                            sceneOf
                                (String.join "\n"
                                    [ "cloud c"
                                    , "box sw 240x120"
                                    , "port p1 \"1\" on=sw"
                                    , "segment s"
                                    , "c -- s"
                                    , "p1 -- s"
                                    ]
                                )
                                [ ( "c", ( 180, 780 ) )
                                , ( "sw", ( 860, 740 ) )
                                , ( "s", ( 400, 420 ) )

                                -- 口は親の辺へ移るので、この座標は捨てられる。
                                -- 帯がこちらを見ていたら左に短く留まる。
                                , ( "p1", ( 0, 0 ) )
                                ]
                    in
                    case ( Dict.get "s" scene.bars, portBoxOf scene "p1" ) of
                        ( Just bar, Just opening ) ->
                            Expect.atLeast ((opening.minX + opening.maxX) / 2) bar.right

                        _ ->
                            Expect.fail "帯かポートが置かれていない"
            , test "並べきれない四角はポートの分だけ広がる" <|
                \_ ->
                    let
                        narrow =
                            sceneOf "box sw 60x60\nport p1 \"1\" on=sw\nport p2 \"2\" on=sw\nport p3 \"3\" on=sw"
                                [ ( "sw", ( 400, 300 ) ) ]
                    in
                    case Scene.boxOf narrow "sw" of
                        Just parent ->
                            Expect.greaterThan 60 (parent.maxX - parent.minX)

                        Nothing ->
                            Expect.fail "四角が置かれていない"
            ]
        ]
