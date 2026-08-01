module Scene exposing
    ( Bar
    , Box
    , GroupBox
    , LabelSpot
    , Placement
    , Scene
    , attachSide
    , autoLayout
    , barCenter
    , barLabelFontSize
    , barLabelLineHeight
    , barLabelSpot
    , boxOf
    , build
    , canvasHeight
    , canvasWidth
    , exportViewBox
    , handleAnchor
    , idsWithin
    , nearestWithin
    , spread
    )

{-| 図の幾何情報を一回だけ組み立てる。

セグメント（横棒）は自分の幅を持たない。ぶら下がるノードの左右端から毎回
導出するので、ノードを動かしても棒が自動で付いてくる。

配置未指定のノードは BFS の段数で自動配置する。ネットワーク図は外側から
内側へ層をなすことが多いので、これだけでかなりそれらしい初期配置になる。

-}

import Dict exposing (Dict)
import Dsl
import Set exposing (Set)
import Shape
import Text


type alias Point =
    ( Float, Float )


type alias Placement =
    { node : Dsl.Node
    , pos : Point
    , geom : Shape.Geom
    }


{-| セグメントの矩形と向き。

線分も厚みのない矩形として持つ——横向きなら top == bottom、
縦向きなら left == right。こうしておくと、描画も接続も
エクスポート範囲も「矩形の辺」で一様に書ける。

labelWidth / labelLines はセグメント名の一番長い行の幅と行数。名前が
棒からどれだけはみ出すかを labelAt と合わせて決めるのに使う。

boxed は寸法を書いて箱になっているか。vertical は「ぶら下がるものを
どちらから受けるか」。

-}
type alias Bar =
    { left : Float
    , right : Float
    , top : Float
    , bottom : Float
    , labelWidth : Float
    , labelLines : Int
    , color : String
    , weight : Float
    , linkWeight : Float
    , boxed : Bool
    , fill : String
    , vertical : Bool
    , labelAt : String
    , labelRot : Float
    }


{-| 棒の中心。線分でも箱でも同じ式で出る。
-}
barCenter : Bar -> Point
barCenter bar =
    ( (bar.left + bar.right) / 2, (bar.top + bar.bottom) / 2 )


{-| 囲いの矩形。中身の広がりから毎回導出するので、中のノードを動かせば
枠も付いてくる。
-}
type alias GroupBox =
    { left : Float
    , top : Float
    , right : Float
    , bottom : Float
    , color : String
    , weight : Float
    }


type alias Scene =
    { placements : Dict String Placement
    , bars : Dict String Bar
    , groups : Dict String GroupBox
    }


canvasWidth : Float
canvasWidth =
    1600


canvasHeight : Float
canvasHeight =
    1000


rowCenterX : Float
rowCenterX =
    620


rowSpacing : Float
rowSpacing =
    175


{-| 囲いの内外が入れ替わるところに入れる間。
-}
groupGap : Float
groupGap =
    80


rowTopY : Float
rowTopY =
    96


rowHeight : Float
rowHeight =
    128


barPadding : Float
barPadding =
    62


{-| 接続が 1～2 本しかないセグメントでも「線」ではなく「セグメント」に
見えるだけの長さを保証する。
-}
minBarWidth : Float
minBarWidth =
    320


barLabelFontSize : Float
barLabelFontSize =
    12


{-| 線分セグメントの名前の行送り。Canvas 側の描画と揃える。
-}
barLabelLineHeight : Float
barLabelLineHeight =
    15


build : Dict String Point -> Dsl.Graph -> Scene
build layout graph =
    let
        auto =
            autoLayout graph

        posOf node =
            case Dict.get node.id layout of
                Just p ->
                    p

                Nothing ->
                    Maybe.withDefault ( rowCenterX, rowTopY ) (Dict.get node.id auto)

        ports =
            List.filter (\n -> Shape.styleFor n.kind == Shape.PortStyle) graph.nodes

        bare =
            graph.nodes
                |> List.map
                    (\n ->
                        ( n.id
                        , { node = n, pos = posOf n, geom = Shape.geom n }
                        )
                    )
                |> Dict.fromList

        -- ポートを並べる前に、並べるだけの辺を親に確保させる。
        -- 四角の親はここで、囲いの親は枠を求めた後で広げる。
        loose =
            Dict.map (widenForPorts ports) bare

        -- 帯の長さはぶら下がるものの位置から決まり、ポートの位置は親の枠から
        -- 決まる。互いを見ているので一度では答えが出ない——先に置いてから測る。
        settle previous knownGroups =
            let
                placed =
                    List.foldl (placePort knownGroups previous ports) previous ports

                nextBars =
                    graph.nodes
                        |> List.filter (\n -> Shape.styleFor n.kind == Shape.SegmentStyle)
                        |> List.map (\n -> ( n.id, barFor placed graph n ))
                        |> Dict.fromList

                nextGroups =
                    graph.nodes
                        |> List.filter (\n -> Shape.styleFor n.kind == Shape.GroupStyle)
                        |> List.map (\n -> ( n.id, groupBoxFor placed nextBars graph n ))
                        |> Dict.fromList
                        |> Dict.map (stretchForPorts ports)
            in
            { placements = placed, bars = nextBars, groups = nextGroups }

        -- 一周目は四角に付いた口が決まる（四角の形は枠に依らない）。
        -- 二周目で、囲いの枠から決まる口も落ち着く。
        first =
            settle loose Dict.empty
    in
    settle first.placements first.groups


{-| ポートが付く相手。囲いの { } の中に書けば所属がそのまま相手に
なるが、on= で名指ししたらそちらが勝つ——四角に付けるときは囲いという
入れ物がないので、名前で言うしかない。
-}
portParentOf : Dsl.Node -> String
portParentOf node =
    if node.on /= "" then
        node.on

    else
        node.group


{-| ポートを乗せる辺。at= で t / b / l / r。書かなければ下辺。
-}
portSideOf : Dsl.Node -> String
portSideOf node =
    case node.at of
        "t" ->
            "t"

        "l" ->
            "l"

        "r" ->
            "r"

        _ ->
            "b"


{-| ポート同士の間と、両端に入れる隔て。
-}
portGap : Float
portGap =
    12


{-| 辺に沿った向きでのポートの大きさ。
-}
portSpan : Bool -> Dsl.Node -> Float
portSpan horizontal node =
    let
        g =
            Shape.geom node
    in
    if horizontal then
        g.halfWidth * 2

    else
        g.halfHeight * 2


{-| ある辺に並ぶポートが要る長さ。
-}
sideDemand : Bool -> List Dsl.Node -> Float
sideDemand horizontal siblings =
    case siblings of
        [] ->
            0

        _ ->
            List.sum (List.map (portSpan horizontal) siblings)
                + portGap
                * toFloat (List.length siblings + 1)


{-| 親が確保すべき幅と高さ。上下の辺が幅を、左右の辺が高さを決める。
-}
portDemand : List Dsl.Node -> String -> ( Float, Float )
portDemand ports parentId =
    let
        facing side =
            List.filter
                (\n -> portParentOf n == parentId && portSideOf n == side)
                ports
    in
    ( max (sideDemand True (facing "t")) (sideDemand True (facing "b"))
    , max (sideDemand False (facing "l")) (sideDemand False (facing "r"))
    )


{-| ポートを並べるには狭い四角を太らせる。囲いと違って中身から形が
決まらないので、ここで直に寸法を押し広げる。
-}
widenForPorts : List Dsl.Node -> String -> Placement -> Placement
widenForPorts ports id placement =
    case Shape.styleFor placement.node.kind of
        Shape.PortStyle ->
            placement

        Shape.GroupStyle ->
            placement

        _ ->
            let
                ( needWidth, needHeight ) =
                    portDemand ports id

                g =
                    placement.geom
            in
            { placement
                | geom =
                    { g
                        | halfWidth = max g.halfWidth (needWidth / 2)
                        , halfHeight = max g.halfHeight (needHeight / 2)
                    }
            }


{-| 囲いの方は中心を保ったまま外へ広げる。中身の位置を動かさずに
口を並べる場所だけを作る。
-}
stretchForPorts : List Dsl.Node -> String -> GroupBox -> GroupBox
stretchForPorts ports id box =
    let
        ( needWidth, needHeight ) =
            portDemand ports id

        ( left, right ) =
            widenTo needWidth box.left box.right

        ( top, bottom ) =
            widenTo needHeight box.top box.bottom
    in
    { box | left = left, right = right, top = top, bottom = bottom }


{-| ポートが乗る矩形。囲いなら枠、四角なら形そのもの。
-}
portParentRect : Dict String GroupBox -> Dict String Placement -> String -> Maybe Box
portParentRect groups placements id =
    case Dict.get id groups of
        Just g ->
            Just { minX = g.left, minY = g.top, maxX = g.right, maxY = g.bottom }

        Nothing ->
            Dict.get id placements
                |> Maybe.map
                    (\p ->
                        let
                            ( x, y ) =
                                p.pos
                        in
                        { minX = x - p.geom.halfWidth
                        , minY = y - p.geom.halfHeight
                        , maxX = x + p.geom.halfWidth
                        , maxY = y + p.geom.halfHeight
                        }
                    )


{-| 辺に沿った中心位置。余った分を等しく配って詰めるので、幅の違う
ポートが並んでも重ならない。
-}
portSlotCenter : Bool -> List Dsl.Node -> String -> Float -> Float -> Float
portSlotCenter horizontal siblings id start length =
    let
        gap =
            (length - List.sum (List.map (portSpan horizontal) siblings))
                / toFloat (List.length siblings + 1)

        walk rest cursor =
            case rest of
                [] ->
                    cursor

                n :: more ->
                    if n.id == id then
                        cursor + gap + portSpan horizontal n / 2

                    else
                        walk more (cursor + gap + portSpan horizontal n)
    in
    walk siblings start


{-| ポートは親の外殻に開いた口なので、指定された辺に乗せる。既定は
辺の内側に収め、mount=out なら辺をまたいで外へ半分出す。
-}
placePort : Dict String GroupBox -> Dict String Placement -> List Dsl.Node -> Dsl.Node -> Dict String Placement -> Dict String Placement
placePort groups anchors ports node acc =
    case portParentRect groups anchors (portParentOf node) of
        Nothing ->
            acc

        Just rect ->
            let
                side =
                    portSideOf node

                siblings =
                    List.filter
                        (\n ->
                            portParentOf n
                                == portParentOf node
                                && portSideOf n
                                == side
                        )
                        ports

                own =
                    Shape.geom node

                -- またがらせない限り、口は辺の内側に丸ごと入る。
                inset =
                    node.mount /= "out"

                alongX =
                    portSlotCenter True siblings node.id rect.minX (rect.maxX - rect.minX)

                alongY =
                    portSlotCenter False siblings node.id rect.minY (rect.maxY - rect.minY)

                pos =
                    case side of
                        "t" ->
                            ( alongX
                            , rect.minY
                                + (if inset then
                                    own.halfHeight

                                   else
                                    0
                                  )
                            )

                        "l" ->
                            ( rect.minX
                                + (if inset then
                                    own.halfWidth

                                   else
                                    0
                                  )
                            , alongY
                            )

                        "r" ->
                            ( rect.maxX
                                - (if inset then
                                    own.halfWidth

                                   else
                                    0
                                  )
                            , alongY
                            )

                        _ ->
                            ( alongX
                            , rect.maxY
                                - (if inset then
                                    own.halfHeight

                                   else
                                    0
                                  )
                            )
            in
            Dict.update node.id (Maybe.map (\p -> { p | pos = pos })) acc


barFor : Dict String Placement -> Dsl.Graph -> Dsl.Node -> Bar
barFor placements graph node =
    let
        ( ownX, ownY ) =
            Dict.get node.id placements
                |> Maybe.map .pos
                |> Maybe.withDefault ( rowCenterX, rowTopY )

        posOf id =
            Dict.get id placements |> Maybe.map .pos

        neighbours =
            List.filterMap
                (\e ->
                    if e.from == node.id then
                        posOf e.to

                    else if e.to == node.id then
                        posOf e.from

                    else
                        Nothing
                )
                graph.edges

        -- 棒の長さはぶら下がるものの広がりから。1 本も繋がっていなければ
        -- 自分の位置を中心に最小の長さで置く。
        spanOf values own =
            case ( List.minimum values, List.maximum values ) of
                ( Just lo, Just hi ) ->
                    widenTo minBarWidth (lo - barPadding) (hi + barPadding)

                _ ->
                    ( own - minBarWidth / 2, own + minBarWidth / 2 )

        -- 寸法を書いたセグメントは細い棒ではなく箱になる。寸法を指定したなら
        -- ぶら下がるものの広がりよりそちらを優先する——手で決めた形に意味がある。
        ( boxWidth, boxHeight ) =
            Maybe.withDefault ( 0, 0 ) node.size

        boxed =
            node.size /= Nothing

        -- 箱は縦横比で向きが決まる（ハンドルで引っ張れば変えられる）。
        -- 線分には比べる形がないので、そこだけは dir= で言うしかない。
        vertical =
            if boxed then
                boxHeight > boxWidth

            else
                node.dir == "v"

        ( ( left, right ), ( top, bottom ) ) =
            if boxed then
                ( ( ownX - boxWidth / 2, ownX + boxWidth / 2 )
                , ( ownY - boxHeight / 2, ownY + boxHeight / 2 )
                )

            else if vertical then
                ( ( ownX, ownX ), spanOf (List.map Tuple.second neighbours) ownY )

            else
                ( spanOf (List.map Tuple.first neighbours) ownX, ( ownY, ownY ) )

        labelRows =
            String.lines (Shape.displayText node)
    in
    { left = left
    , right = right
    , top = top
    , bottom = bottom
    , labelWidth =
        labelRows
            |> List.map (Text.estimateWidth barLabelFontSize)
            |> List.maximum
            |> Maybe.withDefault 0
    , labelLines = List.length labelRows
    , color = Shape.colorFor node.color
    , weight = (Shape.geom node).strokeWidth
    , linkWeight = Shape.linkWidthOf node
    , boxed = boxed
    , fill = Shape.fillFor node.fill
    , vertical = vertical
    , labelAt = node.at

    -- 傾きを書かなければ形から決める。縦向きの箱だけは横書きだと
    -- 幅から溢れるので、帯に沿わせて回す。
    , labelRot =
        case node.rot of
            Just deg ->
                deg

            Nothing ->
                if boxed && vertical then
                    -90

                else
                    0
    }


widenTo : Float -> Float -> Float -> ( Float, Float )
widenTo minWidth left right =
    let
        short =
            minWidth - (right - left)
    in
    if short <= 0 then
        ( left, right )

    else
        ( left - short / 2, right + short / 2 )


{-| 囲いの矩形を中身の広がりから求める。上にはラベル分の余白を多めに取る。
-}
groupBoxFor : Dict String Placement -> Dict String Bar -> Dsl.Graph -> Dsl.Node -> GroupBox
groupBoxFor placements bars graph node =
    let
        -- ポートは枠の上に乗る側なので、枠を決める側には入れない。
        -- 入れると、位置を枠から決めているのに枠がポートで広がることになる。
        memberBoxes =
            graph.nodes
                |> List.filter
                    (\n ->
                        n.group
                            == node.id
                            && Shape.styleFor n.kind
                            /= Shape.PortStyle
                    )
                |> List.filterMap (\n -> extentOf placements bars n.id)

        fallback =
            Dict.get node.id placements
                |> Maybe.map .pos
                |> Maybe.withDefault ( rowCenterX, rowTopY )

        stroke =
            (Shape.geom node).strokeWidth
    in
    case memberBoxes of
        [] ->
            let
                ( x, y ) =
                    fallback
            in
            { left = x - 90
            , top = y - 40
            , right = x + 90
            , bottom = y + 40
            , color = Shape.colorFor node.color
            , weight = stroke
            }

        first :: rest ->
            let
                merged =
                    List.foldl mergeBox first rest
            in
            { left = merged.minX - 22
            , top = merged.minY - 44
            , right = merged.maxX + 22
            , bottom = merged.maxY + 24
            , color = Shape.colorFor node.color
            , weight = stroke
            }


{-| セグメント 1 つが占める矩形。

箱になっているセグメントは名前が中に入るので、矩形は箱そのもの。
線分のときは名前が棒の外に出るので、出る側だけを広げる。
どちらに出るかは labelAt で決まるのに常に左を空けていたので、
囲いやエクスポート範囲に使われない余白ができていた。

-}
barBox : Bar -> Box
barBox bar =
    if bar.boxed then
        { minX = bar.left, minY = bar.top, maxX = bar.right, maxY = bar.bottom }

    else
        let
            room =
                barLabelRoom bar
        in
        { minX = bar.left - room.left
        , minY = bar.top - room.top
        , maxX = bar.right + room.right
        , maxY = bar.bottom + room.bottom
        }


{-| 線分セグメントの名前を添える位置。at= で選べる。

t / b / l / r は向きに依らず画面の上下左右として読む。棒に沿う向きへ
寄せるときは外側ではなく棒に沿って内側へ伸ばす——外に出すと
図の範囲が名前の分だけ広がってしまう。

-}
type alias LabelSpot =
    { x : Float
    , baseline : Float
    , anchor : String
    }


barLabelSpot : Bar -> Int -> LabelSpot
barLabelSpot bar rowCount =
    let
        ( cx, cy ) =
            barCenter bar

        -- 2 行目以降の分。上寄せのときはその分だけ上へ逃がす。
        rise =
            toFloat (rowCount - 1) * barLabelLineHeight
    in
    if bar.vertical then
        case bar.labelAt of
            "r" ->
                LabelSpot cx (bar.bottom + 22) "middle"

            "tl" ->
                LabelSpot (bar.left - 10) (bar.top + 14) "end"

            "tr" ->
                LabelSpot (bar.right + 10) (bar.top + 14) "start"

            "bl" ->
                LabelSpot (bar.left - 10) (bar.bottom - 4 - rise) "end"

            "br" ->
                LabelSpot (bar.right + 10) (bar.bottom - 4 - rise) "start"

            _ ->
                LabelSpot cx (bar.top - 10 - rise) "middle"

    else
        case bar.labelAt of
            "r" ->
                LabelSpot (bar.right + 10) (cy + 4 - rise / 2) "start"

            "tl" ->
                LabelSpot bar.left (cy - 9 - rise) "start"

            "tr" ->
                LabelSpot bar.right (cy - 9 - rise) "end"

            "bl" ->
                LabelSpot bar.left (cy + 19) "start"

            "br" ->
                LabelSpot bar.right (cy + 19) "end"

            _ ->
                LabelSpot (bar.left - 10) (cy + 4 - rise / 2) "end"


{-| 名前のかたまりが占める矩形。アンカー点を原点として測るので、
回してから図の座標へ戻せる。
-}
labelBlock : Bar -> String -> Box
labelBlock bar anchor =
    let
        ( x0, x1 ) =
            case anchor of
                "start" ->
                    ( 0, bar.labelWidth )

                "end" ->
                    ( negate bar.labelWidth, 0 )

                _ ->
                    ( negate bar.labelWidth / 2, bar.labelWidth / 2 )
    in
    { minX = x0
    , minY = -9
    , maxX = x1
    , maxY = toFloat (bar.labelLines - 1) * barLabelLineHeight + 4
    }


{-| 回した後の外接矩形。4 隅を回して端を取り直す。
-}
turnBox : Float -> Box -> Box
turnBox deg box =
    if deg == 0 then
        box

    else
        let
            angle =
                degrees deg

            turn ( x, y ) =
                ( x * cos angle - y * sin angle, x * sin angle + y * cos angle )

            corners =
                List.map turn
                    [ ( box.minX, box.minY )
                    , ( box.maxX, box.minY )
                    , ( box.minX, box.maxY )
                    , ( box.maxX, box.maxY )
                    ]

            span pick =
                let
                    values =
                        List.map pick corners
                in
                ( Maybe.withDefault 0 (List.minimum values)
                , Maybe.withDefault 0 (List.maximum values)
                )

            ( minX, maxX ) =
                span Tuple.first

            ( minY, maxY ) =
                span Tuple.second
        in
        { minX = minX, minY = minY, maxX = maxX, maxY = maxY }


{-| 線分セグメントの名前が棒からはみ出す量。

名前は at= で決まる位置に rot= で決まる角度で置かれる。回した後の
外接矩形と棒の辺を比べて、はみ出たぶんだけ余白を取る。

棒に垂直な向きにだけ下限を置く——名前が短くても、囲いの枠が
線に食い込むほど寄らないように。

-}
barLabelRoom : Bar -> { left : Float, right : Float, top : Float, bottom : Float }
barLabelRoom bar =
    let
        spot =
            barLabelSpot bar bar.labelLines

        block =
            turnBox bar.labelRot (labelBlock bar spot.anchor)

        thin =
            max 8 (bar.weight / 2 + 4)

        ( sideMin, endMin ) =
            if bar.vertical then
                ( thin, 0 )

            else
                ( 0, thin )
    in
    { left = max sideMin (bar.left - (spot.x + block.minX))
    , right = max sideMin ((spot.x + block.maxX) - bar.right)
    , top = max endMin (bar.top - (spot.baseline + block.minY))
    , bottom = max endMin ((spot.baseline + block.maxY) - bar.bottom)
    }


{-| ノード 1 つが占める矩形。セグメントは棒の広がりを使う。
-}
extentOf : Dict String Placement -> Dict String Bar -> String -> Maybe Box
extentOf placements bars id =
    case Dict.get id bars of
        Just bar ->
            Just (barBox bar)

        Nothing ->
            Dict.get id placements
                |> Maybe.map
                    (\p ->
                        let
                            ( x, y ) =
                                p.pos
                        in
                        { minX = x - p.geom.halfWidth
                        , minY = y - p.geom.halfHeight
                        , maxX = x + p.geom.halfWidth
                        , maxY = y + p.geom.halfHeight + p.geom.bottomExtra
                        }
                    )


{-| 接続ハンドルを置く位置。選択中のものの右外側に出す。
-}
handleAnchor : Scene -> String -> Maybe Point
handleAnchor scene id =
    case Dict.get id scene.groups of
        Just box ->
            Just ( box.right + 14, box.top + 16 )

        Nothing ->
            case Dict.get id scene.bars of
                Just bar ->
                    Just ( bar.right + 14, Tuple.second (barCenter bar) )

                Nothing ->
                    Dict.get id scene.placements
                        |> Maybe.map
                            (\p ->
                                let
                                    ( x, y ) =
                                        p.pos
                                in
                                ( x + p.geom.halfWidth + 14, y )
                            )


{-| ノードのどの辺からセグメントへ向かうか。同じ辺に来るもの同士が
重なるので、ここが散らしの単位になる。
-}
attachSide : Placement -> Bar -> String
attachSide p bar =
    let
        ( nx, ny ) =
            p.pos

        ( cx, cy ) =
            barCenter bar
    in
    if bar.vertical then
        if nx > cx then
            "right"

        else
            "left"

    else if ny > cy then
        "below"

    else
        "above"


{-| 候補のうち一番近いものが許容幅の中にあれば、その値に置き換える。
大きさを周りの図形に揃えるのに使う。
-}
nearestWithin : Float -> List Float -> Float -> Float
nearestWithin tolerance candidates value =
    candidates
        |> List.filter (\c -> abs (c - value) <= tolerance)
        |> List.sortBy (\c -> abs (c - value))
        |> List.head
        |> Maybe.withDefault value


{-| 同じ辺に複数来るときの散らし方。index 番目を total 本中の一つとして
中心の左右（または上下）に均等に並べる。辺からはみ出さないように
間隔には上限を置く。
-}
spread : Float -> Float -> Int -> Int -> Float
spread center half index total =
    if total <= 1 then
        center

    else
        let
            step =
                min 36 (half * 1.4 / toFloat (total - 1))

            span =
                step * toFloat (total - 1)
        in
        center - span / 2 + step * toFloat index


{-| その id が画面上で占める矩形。囲いは枠、セグメントは棒の広がりを使う。
-}
boxOf : Scene -> String -> Maybe Box
boxOf scene id =
    case Dict.get id scene.groups of
        Just g ->
            Just { minX = g.left, minY = g.top, maxX = g.right, maxY = g.bottom }

        Nothing ->
            extentOf scene.placements scene.bars id


{-| 囲んだ範囲に少しでも重なっているもの。中心が入ったかではなく重なりで
見るのは、大きな囲いや長いセグメントを全部囲まないと拾えないのは辛いから。
-}
idsWithin : Scene -> Point -> Point -> List String
idsWithin scene ( x1, y1 ) ( x2, y2 ) =
    let
        area =
            { minX = min x1 x2
            , minY = min y1 y2
            , maxX = max x1 x2
            , maxY = max y1 y2
            }

        touches box =
            (box.minX <= area.maxX)
                && (box.maxX >= area.minX)
                && (box.minY <= area.maxY)
                && (box.maxY >= area.minY)
    in
    Dict.keys scene.placements
        |> List.filter
            (\id ->
                case boxOf scene id of
                    Just box ->
                        touches box

                    Nothing ->
                        False
            )



-- AUTO LAYOUT


{-| グループが使う横の帯域。start は左端、width はもっとも混む段に
必要な幅。
-}
type alias Band =
    { start : Float
    , width : Float
    }


autoLayout : Dsl.Graph -> Dict String Point
autoLayout graph =
    let
        -- 囲いは自分の座標を使わないので、段を一つ無駄にしないよう除外する。
        placeable =
            List.filter (\n -> Shape.styleFor n.kind /= Shape.GroupStyle) graph.nodes

        ids =
            List.map .id placeable

        barIds =
            placeable
                |> List.filter (\n -> Shape.styleFor n.kind == Shape.SegmentStyle)
                |> List.map .id
                |> Set.fromList

        groups =
            graph.nodes
                |> List.map (\n -> ( n.id, n.group ))
                |> Dict.fromList

        groupOf id =
            Maybe.withDefault "" (Dict.get id groups)

        ranks =
            rankAll (adjacency graph) ids

        byRank =
            List.foldl
                (\id acc ->
                    let
                        r =
                            Maybe.withDefault 0 (Dict.get id ranks)
                    in
                    Dict.update r (\m -> Just (Maybe.withDefault [] m ++ [ id ])) acc
                )
                Dict.empty
                ids

        rows =
            Dict.toList byRank
                |> List.concatMap (splitBars (\id -> Set.member id barIds) << Tuple.second)

        bands =
            bandsFor groupOf rows
    in
    rows
        |> List.indexedMap (placeRow groupOf bands)
        |> List.concat
        |> Dict.fromList


{-| 一つの段を、帯が 1 本ずつになるよう割る。

線分セグメントは長さをぶら下がるものから導くので、横にずらしても
同じ場所に伸びてしまう——重なりを解くには段を分けるしかない。

-}
splitBars : (String -> Bool) -> List String -> List (List String)
splitBars isBar ids =
    let
        ( bars, others ) =
            List.partition isBar ids
    in
    case bars of
        [] ->
            [ others ]

        first :: rest ->
            (others ++ [ first ]) :: List.map List.singleton rest


{-| グループごとに横の帯域を確保する。

同じ囲いの仲間はどの段でも同じ帯域に入る。段ごとに幅を詰めると
段によって位置がずれ、縦に伸びた枠が別の段の外のノードを飲み込む。

-}
bandsFor : (String -> String) -> List (List String) -> Dict String Band
bandsFor groupOf rows =
    let
        widest =
            List.foldl
                (\row acc ->
                    Dict.foldl
                        (\g n inner ->
                            Dict.insert g (max n (Maybe.withDefault 0 (Dict.get g inner))) inner
                        )
                        acc
                        (countByGroup groupOf row)
                )
                Dict.empty
                rows

        total =
            max 0
                (Dict.foldl (\_ n acc -> acc + toFloat n * rowSpacing + groupGap) 0 widest - groupGap)

        step g n ( acc, x ) =
            ( Dict.insert g { start = x, width = toFloat n * rowSpacing } acc
            , x + toFloat n * rowSpacing + groupGap
            )
    in
    Dict.foldl step ( Dict.empty, rowCenterX - total / 2 ) widest
        |> Tuple.first


countByGroup : (String -> String) -> List String -> Dict String Int
countByGroup groupOf ids =
    List.foldl
        (\id acc -> Dict.update (groupOf id) (\m -> Just (1 + Maybe.withDefault 0 m)) acc)
        Dict.empty
        ids


{-| 一つの段を置く。グループごとに帯域の中央へ寄せるので、段によって
仲間の数が違っても囲いの横位置は動かない。
-}
placeRow : (String -> String) -> Dict String Band -> Int -> List String -> List ( String, Point )
placeRow groupOf bands row ids =
    let
        y =
            rowTopY + toFloat row * rowHeight

        byGroup =
            List.foldl
                (\id acc -> Dict.update (groupOf id) (\m -> Just (Maybe.withDefault [] m ++ [ id ])) acc)
                Dict.empty
                ids

        placeGroup g members =
            let
                band =
                    Maybe.withDefault { start = rowCenterX, width = 0 } (Dict.get g bands)

                used =
                    toFloat (List.length members) * rowSpacing

                left =
                    band.start + (band.width - used) / 2 + rowSpacing / 2
            in
            List.indexedMap
                (\i id -> ( id, ( left + toFloat i * rowSpacing, y ) ))
                members
    in
    Dict.foldl (\g members acc -> acc ++ placeGroup g members) [] byGroup


adjacency : Dsl.Graph -> Dict String (List String)
adjacency graph =
    List.foldl
        (\e acc -> addNeighbour e.from e.to (addNeighbour e.to e.from acc))
        Dict.empty
        graph.edges


addNeighbour : String -> String -> Dict String (List String) -> Dict String (List String)
addNeighbour from to acc =
    Dict.update from (\m -> Just (to :: Maybe.withDefault [] m)) acc


rankAll : Dict String (List String) -> List String -> Dict String Int
rankAll adj ids =
    List.foldl
        (\id ranks ->
            if Dict.member id ranks then
                ranks

            else
                let
                    base =
                        1 + Maybe.withDefault -1 (List.maximum (Dict.values ranks))
                in
                bfs adj [ id ] base (Dict.insert id base ranks)
        )
        Dict.empty
        ids


bfs : Dict String (List String) -> List String -> Int -> Dict String Int -> Dict String Int
bfs adj frontier rank ranks =
    let
        next =
            frontier
                |> List.concatMap (\id -> Maybe.withDefault [] (Dict.get id adj))
                |> List.filter (\id -> not (Dict.member id ranks))
                |> dedupe
    in
    if List.isEmpty next then
        ranks

    else
        bfs adj
            next
            (rank + 1)
            (List.foldl (\id acc -> Dict.insert id (rank + 1) acc) ranks next)


dedupe : List String -> List String
dedupe list =
    List.foldl
        (\x ( seen, acc ) ->
            if Set.member x seen then
                ( seen, acc )

            else
                ( Set.insert x seen, x :: acc )
        )
        ( Set.empty, [] )
        list
        |> Tuple.second
        |> List.reverse



-- EXPORT


type alias Box =
    { minX : Float, minY : Float, maxX : Float, maxY : Float }


{-| 中身に合わせて切り抜いた viewBox。キャンバスの余白ごと貼らないようにする。
-}
exportViewBox : Scene -> String
exportViewBox scene =
    let
        nodeBoxes =
            scene.placements
                |> Dict.values
                |> List.filterMap
                    (\p ->
                        if p.geom.style == Shape.SegmentStyle then
                            Nothing

                        else
                            let
                                ( x, y ) =
                                    p.pos
                            in
                            Just
                                { minX = x - p.geom.halfWidth
                                , minY = y - p.geom.halfHeight
                                , maxX = x + p.geom.halfWidth
                                , maxY = y + p.geom.halfHeight + p.geom.bottomExtra
                                }
                    )

        barBoxes =
            List.map barBox (Dict.values scene.bars)

        groupBoxes =
            scene.groups
                |> Dict.values
                |> List.map
                    (\g ->
                        { minX = g.left, minY = g.top, maxX = g.right, maxY = g.bottom }
                    )

        boxes =
            nodeBoxes ++ barBoxes ++ groupBoxes

        pad =
            26
    in
    case boxes of
        [] ->
            "0 0 400 300"

        first :: rest ->
            let
                merged =
                    List.foldl mergeBox first rest

                x0 =
                    max 0 (merged.minX - pad)

                y0 =
                    max 0 (merged.minY - pad)

                x1 =
                    min canvasWidth (merged.maxX + pad)

                y1 =
                    min canvasHeight (merged.maxY + pad)
            in
            String.join " "
                (List.map String.fromFloat [ x0, y0, max 1 (x1 - x0), max 1 (y1 - y0) ])


mergeBox : Box -> Box -> Box
mergeBox a b =
    { minX = min a.minX b.minX
    , minY = min a.minY b.minY
    , maxX = max a.maxX b.maxX
    , maxY = max a.maxY b.maxY
    }
