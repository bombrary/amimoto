module Shape exposing
    ( Geom
    , Style(..)
    , acceptsSize
    , colorFor
    , defaultBarColor
    , defaultLineColor
    , displayText
    , draft
    , fillFor
    , geom
    , linkWidthOf
    , sansFamily
    , sizeFromDrag
    , styleFor
    , textColorOn
    , view
    )

{-| ノード種別から「形」と「寸法」を決める。

寸法（geom）と描画（view）を同じところに置いているのは、エッジの接続位置や
エクスポート範囲の計算が実際の見た目とずれないようにするため。

物理構成図（アイコン + 下にラベル）から論理構成図（箱・雲・セグメント）までを
同じモデルで扱う。

-}

import Dsl
import Icons
import Svg exposing (Svg)
import Svg.Attributes as SA
import Text


type Style
    = IconStyle
    | BoxStyle
    | CloudStyle
    | SegmentStyle
    | GroupStyle
    | PortStyle
    | ImageStyle


type alias Geom =
    { halfWidth : Float
    , halfHeight : Float
    , bottomExtra : Float
    , lines : List String
    , style : Style
    , strokeWidth : Float
    , fill : String
    , textColor : String
    }


sansFamily : String
sansFamily =
    "Hiragino Sans, Noto Sans JP, sans-serif"


defaultBarColor : String
defaultBarColor =
    "#334155"


defaultLineColor : String
defaultLineColor =
    "#64748B"


{-| 名前付きの色だけを受け付ける。# はコメント開始なので生の 16 進表記は使えない。
未知の名前は "" に落として既定色扱いにする。
-}
colorFor : String -> String
colorFor name =
    case name of
        "blue" ->
            "#6C9BE8"

        "green" ->
            "#5FBE72"

        "red" ->
            "#EE7070"

        "orange" ->
            "#F0A04B"

        "purple" ->
            "#9B7EDE"

        "teal" ->
            "#4CB5AE"

        "yellow" ->
            "#E0B93C"

        "pink" ->
            "#E87EA1"

        "gray" ->
            "#94A3B8"

        _ ->
            ""


boxFontSize : Float
boxFontSize =
    12


cloudFontSize : Float
cloudFontSize =
    13


portFontSize : Float
portFontSize =
    12


lineHeight : Float
lineHeight =
    16


maxBoxWidth : Float
maxBoxWidth =
    150


{-| 外部画像の既定の一辺。形は常にこの矩形で、中身は縦横比を保って収まる。
-}
defaultImageSize : Float
defaultImageSize =
    80


{-| 画像の下に出す名前の分だけ、形の外へ伸びる高さ。
-}
imageLabelDrop : Float
imageLabelDrop =
    22


iconKinds : List String
iconKinds =
    [ "router", "switch", "firewall", "server", "pc", "storage" ]


styleFor : String -> Style
styleFor kind =
    if kind == "group" then
        GroupStyle

    else if kind == "segment" || kind == "bus" then
        SegmentStyle

    else if kind == "port" then
        PortStyle

    else if kind == "image" then
        ImageStyle

    else if kind == "cloud" || kind == "internet" then
        CloudStyle

    else if List.member kind iconKinds then
        IconStyle

    else
        BoxStyle


displayText : Dsl.Node -> String
displayText node =
    if node.label == "" then
        node.id

    else
        node.label


geom : Dsl.Node -> Geom
geom node =
    let
        content =
            displayText node

        stroke =
            strokeWidthOf node

        paint =
            fillOf node

        ink =
            textColorOn node.fill
    in
    case styleFor node.kind of
        SegmentStyle ->
            { halfWidth = 0
            , halfHeight = 2
            , bottomExtra = 0
            , lines = []
            , style = SegmentStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }

        GroupStyle ->
            -- 囲いの大きさは中身から導出するので、ここでは寸法を持たない。
            { halfWidth = 0
            , halfHeight = 0
            , bottomExtra = 0
            , lines = []
            , style = GroupStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }

        IconStyle ->
            { halfWidth = 28
            , halfHeight = 27
            , bottomExtra = 26
            , lines = []
            , style = IconStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }

        ImageStyle ->
            -- 中身は DSL の外（assets）にあるので、ここでは場所だけ決める。
            let
                ( minWidth, minHeight ) =
                    minSize node
            in
            { halfWidth = max minWidth defaultImageSize / 2
            , halfHeight = max minHeight defaultImageSize / 2
            , bottomExtra = imageLabelDrop
            , lines = []
            , style = ImageStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }

        PortStyle ->
            let
                ( minWidth, minHeight ) =
                    minSize node

                width =
                    max minWidth (Text.estimateWidth portFontSize content + 18)

                height =
                    max minHeight 28
            in
            { halfWidth = width / 2
            , halfHeight = height / 2
            , bottomExtra = 0
            , lines = [ content ]
            , style = PortStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }

        BoxStyle ->
            let
                ( minWidth, minHeight ) =
                    minSize node

                -- 幅を広く取ったなら、その内側いっぱいまで使って折り返す。
                lines =
                    Text.wrap (max maxBoxWidth minWidth - 18) boxFontSize content

                width =
                    max minWidth (max 92 (widest boxFontSize lines + 20))

                height =
                    max minHeight (max 46 (toFloat (List.length lines) * lineHeight + 20))
            in
            { halfWidth = width / 2
            , halfHeight = height / 2
            , bottomExtra = 0
            , lines = lines
            , style = BoxStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }

        CloudStyle ->
            let
                ( minWidth, minHeight ) =
                    minSize node

                lines =
                    Text.wrap (max 150 (minWidth - 52)) cloudFontSize content

                width =
                    max minWidth (max (Icons.cloudHalfWidth * 2) (widest cloudFontSize lines + 52))

                height =
                    max minHeight (Icons.cloudHalfHeight * 2)
            in
            { halfWidth = width / 2
            , halfHeight = height / 2
            , bottomExtra = 0
            , lines = lines
            , style = CloudStyle
            , strokeWidth = stroke
            , fill = paint
            , textColor = ink
            }


{-| 塗り用の色。線用（colorFor）より薄く取る――塗りつぶしの上に文字を
置くので、線と同じ濃さだと読めなくなる。gray と dark だけは意図的に濃い。
-}
fillFor : String -> String
fillFor name =
    case name of
        "white" ->
            "#ffffff"

        "light" ->
            "#F1F5F9"

        "gray" ->
            "#B6C2D1"

        "dark" ->
            "#595959"

        "blue" ->
            "#DCE9FA"

        "green" ->
            "#DAF2E0"

        "red" ->
            "#FBE0E0"

        "orange" ->
            "#FCEBD8"

        "purple" ->
            "#EADFF9"

        "teal" ->
            "#D7F0EE"

        "yellow" ->
            "#FAF3C8"

        "pink" ->
            "#FADCE6"

        _ ->
            ""


{-| 実際に塗る色。指定がないか未知の色名なら種別ごとの既定。
-}
fillOf : Dsl.Node -> String
fillOf node =
    case fillFor node.fill of
        "" ->
            if styleFor node.kind == CloudStyle then
                "#EAF2FB"

            else
                "#ffffff"

        hex ->
            hex


{-| 塗りが暗いときは文字を白にする。暗い地に濃い文字を重ねて、
読めない図を作らせないため。
-}
textColorOn : String -> String
textColorOn name =
    if name == "dark" then
        "#ffffff"

    else
        "#1E293B"


{-| 線の太さ。DSL で指定があればそれ、なければ種別ごとの既定。
アイコンは内部の線が組み合わさって形を作っているので、指定しても効かない。
-}
strokeWidthOf : Dsl.Node -> Float
strokeWidthOf node =
    case styleFor node.kind of
        IconStyle ->
            2

        SegmentStyle ->
            -- 帯のときは輪郭が帯そのものだが、箱になると塗りが面を担うので
            -- 輪郭は細い。どちらも w= を書けばそれが優先される。
            if node.size == Nothing then
                Maybe.withDefault (coloredOr node 3 9) node.weight

            else
                Maybe.withDefault 1.5 node.weight

        GroupStyle ->
            Maybe.withDefault 2 node.weight

        CloudStyle ->
            Maybe.withDefault 3 node.weight

        BoxStyle ->
            Maybe.withDefault 1.5 node.weight

        PortStyle ->
            Maybe.withDefault 1.5 node.weight

        ImageStyle ->
            -- 画像はそれ自体が絵なので、枠は w= を書いたときだけ出す。
            Maybe.withDefault 0 node.weight


{-| セグメントにぶら下がる線の太さ。link= があればそれ。
なければ、帯のときは帯の太さに揃える（線が吸い込まれて見える）が、
箱のときは枠と線が別物なので w= を流用せず既定に戻る。
-}
linkWidthOf : Dsl.Node -> Float
linkWidthOf node =
    case node.link of
        Just w ->
            w

        Nothing ->
            case ( node.size, node.weight ) of
                ( Nothing, Just w ) ->
                    w

                _ ->
                    coloredOr node 1.5 7


{-| ポートの塗り。fill= を書けばそれが優先。書かなければ、外殻に開いた
口だと一目で分かるよう橙色で置く。
-}
portPaint : Dsl.Node -> String
portPaint node =
    if node.fill == "" then
        "#fdba74"

    else
        fillFor node.fill


{-| 四角の角の丸み。shape=square で角を落とす。既定は角丸のままで、
四角以外（雲・セグメント・囲い）はここを通らない。
-}
cornerRadius : Dsl.Node -> String
cornerRadius node =
    if node.shape == "square" then
        "0"

    else
        "4"


coloredOr : Dsl.Node -> Float -> Float -> Float
coloredOr node plain colored =
    if colorFor node.color == "" then
        plain

    else
        colored


{-| DSL に書かれた寸法は**下限**として扱う。固定値にすると、ラベルを
長くしたときに文字が形からはみ出す。
-}
minSize : Dsl.Node -> ( Float, Float )
minSize node =
    Maybe.withDefault ( 0, 0 ) node.size


{-| なぞった大きさを寸法にできる種別か。アイコンは形が固定なので
持たせても意味がない。
-}
acceptsSize : String -> Bool
acceptsSize kind =
    case styleFor kind of
        BoxStyle ->
            True

        CloudStyle ->
            True

        -- 画像は元の縦横比が分からないので、なぞった矩形に収めてもらう。
        ImageStyle ->
            True

        -- 囲いは基本中身から決まるが、ポートを並べると下辺がすぐ埋まる。
        -- 下限を書ければ「もう少し広く」を手で指定できる。
        GroupStyle ->
            True

        -- 寸法を与えたセグメントは細い棒ではなく箱になる。ポートグループのよう
        -- に、面で見せたいが振る舞いはバス、というもののため。
        SegmentStyle ->
            True

        _ ->
            False


{-| ドラッグした矩形から寸法を作る。ほんの少ししか動かしていないときは
「クリックで置いた」と見なして寸法を付けない。
-}
sizeFromDrag : String -> ( Float, Float ) -> ( Float, Float ) -> Maybe ( Float, Float )
sizeFromDrag kind ( x1, y1 ) ( x2, y2 ) =
    let
        width =
            abs (x2 - x1)

        height =
            abs (y2 - y1)
    in
    if acceptsSize kind && width >= minDragSize && height >= minDragSize then
        Just ( width, height )

    else
        Nothing


minDragSize : Float
minDragSize =
    16


{-| 描画モードのゴースト用に、まだ DSL にないノードを仮に組み立てる。
ID はまだ決まっていないので種別名を入れておく。
-}
draft : String -> Maybe ( Float, Float ) -> Dsl.Node
draft kind size =
    { id = kind
    , kind = kind
    , label = ""
    , color = ""
    , group = ""
    , size = size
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


widest : Float -> List String -> Float
widest fontSize lines =
    List.map (Text.estimateWidth fontSize) lines
        |> List.maximum
        |> Maybe.withDefault 0


{-| 原点中心にノードを描く。セグメントは接続先に幅が依存するので
ここでは描かず、キャンバス側で横棒として描く。外部画像も同じ——
中身は DSL になく assets にあるので、それを持っているキャンバス側で描く。
-}
view : Dsl.Node -> Geom -> Svg msg
view node g =
    case g.style of
        SegmentStyle ->
            Svg.text ""

        GroupStyle ->
            Svg.text ""

        ImageStyle ->
            Svg.text ""

        IconStyle ->
            Svg.g [] (Icons.iconFor node.kind :: iconLabels node)

        PortStyle ->
            Svg.g []
                (Svg.rect
                    [ SA.x (f (negate g.halfWidth))
                    , SA.y (f (negate g.halfHeight))
                    , SA.width (f (g.halfWidth * 2))
                    , SA.height (f (g.halfHeight * 2))
                    , SA.fill (portPaint node)
                    , SA.stroke "#334155"
                    , SA.strokeWidth (f g.strokeWidth)
                    ]
                    []
                    :: textLines portFontSize 4 g.textColor g.lines
                )

        BoxStyle ->
            Svg.g []
                (Svg.rect
                    [ SA.x (f (negate g.halfWidth))
                    , SA.y (f (negate g.halfHeight))
                    , SA.width (f (g.halfWidth * 2))
                    , SA.height (f (g.halfHeight * 2))
                    , SA.rx (cornerRadius node)
                    , SA.fill g.fill
                    , SA.stroke "#334155"
                    , SA.strokeWidth (f g.strokeWidth)
                    ]
                    []
                    :: textLines boxFontSize 4 g.textColor g.lines
                )

        CloudStyle ->
            Svg.g []
                (Svg.g
                    [ SA.transform
                        ("scale("
                            ++ f (g.halfWidth / Icons.cloudHalfWidth)
                            ++ ","
                            ++ f (g.halfHeight / Icons.cloudHalfHeight)
                            ++ ")"
                        )
                    ]
                    [ Icons.cloudBody g.strokeWidth g.fill ]
                    :: textLines cloudFontSize 6 g.textColor g.lines
                )


iconLabels : Dsl.Node -> List (Svg msg)
iconLabels node =
    Svg.text_
        [ SA.y "46"
        , SA.textAnchor "middle"
        , SA.fontSize "13"
        , SA.fontFamily sansFamily
        , SA.fontWeight "600"
        , SA.fill "#1E293B"
        ]
        [ Svg.text (displayText node) ]
        :: (if node.label == "" then
                []

            else
                [ Svg.text_
                    [ SA.y "60"
                    , SA.textAnchor "middle"
                    , SA.fontSize "10"
                    , SA.fontFamily sansFamily
                    , SA.fill "#94A3B8"
                    ]
                    [ Svg.text node.id ]
                ]
           )


textLines : Float -> Float -> String -> List String -> List (Svg msg)
textLines fontSize baseline color lines =
    let
        count =
            List.length lines

        startY =
            baseline - (toFloat count - 1) * lineHeight / 2
    in
    List.indexedMap
        (\i line ->
            Svg.text_
                [ SA.y (f (startY + toFloat i * lineHeight))
                , SA.textAnchor "middle"
                , SA.fontSize (f fontSize)
                , SA.fontFamily sansFamily
                , SA.fill color
                ]
                [ Svg.text line ]
        )
        lines


f : Float -> String
f =
    String.fromFloat
