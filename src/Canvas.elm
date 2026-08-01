module Canvas exposing (Config, Connecting, Drawing, Editing, labelEditId, view)

{-| 図本体の SVG 描画。

セグメントに繋がるエッジは垂直に落とし、注記（IP など）は棒のノード側に
置く。ノード同士のエッジは直線で、中央ラベルと両端の注記を持てる。

-}

import Dict
import Dsl
import File exposing (File)
import Html
import Html.Attributes as HA
import Html.Events as HE
import Json.Decode as JD
import Scene exposing (Scene)
import Shape
import Svg exposing (Svg)
import Svg.Attributes as SA
import Text


{-| 接続ドラッグ中の状態。from が起点、tip が今の線の先、
over はカーソルが乗っている接続先候補。
-}
type alias Connecting =
    { from : String
    , tip : ( Float, Float )
    , over : Maybe String
    }


{-| 描画モードでなぞっている最中の状態。
-}
type alias Drawing =
    { kind : String
    , from : ( Float, Float )
    , to : ( Float, Float )
    }


{-| ダブルクリックで開いているラベル入力。text は確定前の下書きで、
この間 DSL はまだ書き換わらない。
-}
type alias Editing =
    { id : String
    , text : String
    }


type alias Config msg =
    { onDragStart : String -> Bool -> msg
    , onMarqueeStart : Float -> Float -> Bool -> msg
    , onConnectStart : String -> msg
    , onResizeStart : String -> msg
    , onFilesDrop : Float -> Float -> List File -> msg
    , onDragOver : msg
    , onHover : Maybe String -> msg
    , onLabelEdit : String -> msg
    , onLabelInput : String -> msg
    , onLabelCommit : msg
    , onLabelCancel : msg
    , onEdgeSelect : Dsl.Edge -> msg
    , editing : Maybe Editing
    , selectedEdge : Maybe ( String, String )
    , sizeMatches : List String
    , dragging : Maybe String
    , connecting : Maybe Connecting
    , marquee : Maybe ( ( Float, Float ), ( Float, Float ) )
    , drawing : Maybe Drawing
    , placing : Bool
    , selected : List String
    , scene : Scene
    , graph : Dsl.Graph

    -- 外部画像の中身。ノード id から data URI へ。DSL には重すぎるので
    -- テキストとは別の層で持ち回す。
    , assets : Dict.Dict String String
    }


accentColor : String
accentColor =
    "#F59E0B"


isSelected : Config msg -> String -> Bool
isSelected config id =
    List.member id config.selected


{-| 選択中か、接続ドラッグの着地点になっているか。どちらも同じ枠で示す。
-}
isMarked : Config msg -> String -> Bool
isMarked config id =
    isSelected config id || (Maybe.andThen .over config.connecting == Just id)


{-| 接続ドラッグ中だけ hover を拾う。普段は付けないので、カーソルを
動かしただけでメッセージが飛ぶことはない。
-}
hoverAttrs : Config msg -> String -> List (Svg.Attribute msg)
hoverAttrs config id =
    case config.connecting of
        Just c ->
            if c.from == id then
                []

            else
                [ HE.onMouseOver (config.onHover (Just id))
                , HE.onMouseOut (config.onHover Nothing)
                ]

        Nothing ->
            []


{-| 接続の層。選択中のものの右に出るハンドルと、引いている最中の線。
-}
viewOverlay : Config msg -> List (Svg msg)
viewOverlay config =
    case config.drawing of
        Just d ->
            drawGhost d

        Nothing ->
            viewSelectionLayer config


{-| 置こうとしているものを実寸で見せる。なぞった範囲そのものではなく
「実際にこう置かれる」姿を出すので、大きさを持てない種別（セグメント・
囲い・アイコン）ではそれがその場で伝わる。
-}
drawGhost : Drawing -> List (Svg msg)
drawGhost d =
    let
        ( x1, y1 ) =
            d.from

        ( x2, y2 ) =
            d.to

        node =
            Shape.draft d.kind (Shape.sizeFromDrag d.kind d.from d.to)
    in
    [ Svg.g [ SA.class "editor-only", SA.pointerEvents "none" ]
        [ Svg.rect
            [ SA.x (f (min x1 x2))
            , SA.y (f (min y1 y2))
            , SA.width (f (abs (x2 - x1)))
            , SA.height (f (abs (y2 - y1)))
            , SA.fill "none"
            , SA.stroke accentColor
            , SA.strokeWidth "1"
            , SA.strokeDasharray "4 3"
            ]
            []
        , Svg.g
            [ SA.transform
                ("translate(" ++ f ((x1 + x2) / 2) ++ "," ++ f ((y1 + y2) / 2) ++ ")")
            , SA.opacity "0.6"
            ]
            [ Shape.view node (Shape.geom node) ]
        ]
    ]


viewSelectionLayer : Config msg -> List (Svg msg)
viewSelectionLayer config =
    case ( config.connecting, config.marquee ) of
        ( Just c, _ ) ->
            rubberBand config c

        ( Nothing, Just area ) ->
            [ marqueeBox area ]

        ( Nothing, Nothing ) ->
            -- ハンドルは 1 つだけ選んでいるときだけ。複数選んでいるときは
            -- まとめて動かしたいので、つかむ先が増えると邪魔になる。
            case config.selected of
                [ id ] ->
                    List.filterMap identity
                        [ resizeHandle config id, connectHandle config id ]

                _ ->
                    []


marqueeBox : ( ( Float, Float ), ( Float, Float ) ) -> Svg msg
marqueeBox ( ( x1, y1 ), ( x2, y2 ) ) =
    Svg.rect
        [ SA.x (f (min x1 x2))
        , SA.y (f (min y1 y2))
        , SA.width (f (abs (x2 - x1)))
        , SA.height (f (abs (y2 - y1)))
        , SA.fill accentColor
        , SA.fillOpacity "0.08"
        , SA.stroke accentColor
        , SA.strokeWidth "1"
        , SA.strokeDasharray "4 3"
        , SA.class "editor-only"
        , SA.pointerEvents "none"
        ]
        []


{-| 右下の □。大きさを持てる種別（箱と雲）にだけ出す。右中央の ○ は接続なので、
形を分けてつかみ違えられるようにしている。
-}
resizeHandle : Config msg -> String -> Maybe (Svg msg)
resizeHandle config id =
    let
        resizable =
            List.any
                (\n -> n.id == id && Shape.acceptsSize n.kind)
                config.graph.nodes
    in
    if not resizable then
        Nothing

    else
        Scene.boxOf config.scene id
            |> Maybe.map
                (\box ->
                    Svg.rect
                        [ SA.x (f (box.maxX - 5))
                        , SA.y (f (box.maxY - 5))
                        , SA.width "10"
                        , SA.height "10"
                        , SA.rx "2"
                        , SA.fill "#ffffff"
                        , SA.stroke accentColor
                        , SA.strokeWidth "2"
                        , SA.cursor "nwse-resize"
                        , SA.class "editor-only"
                        , onMouseDown (config.onResizeStart id)
                        ]
                        []
                )


connectHandle : Config msg -> String -> Maybe (Svg msg)
connectHandle config id =
    Scene.handleAnchor config.scene id
        |> Maybe.map
            (\( x, y ) ->
                Svg.g [ SA.class "editor-only" ]
                    [ Svg.circle
                        [ SA.cx (f x)
                        , SA.cy (f y)
                        , SA.r "7"
                        , SA.fill "#ffffff"
                        , SA.stroke accentColor
                        , SA.strokeWidth "2"
                        , SA.cursor "crosshair"
                        , onMouseDown (config.onConnectStart id)
                        ]
                        []
                    , Svg.circle
                        [ SA.cx (f x)
                        , SA.cy (f y)
                        , SA.r "2.5"
                        , SA.fill accentColor
                        , SA.pointerEvents "none"
                        ]
                        []
                    ]
            )


{-| 引いている最中の線。着地点が決まっていないうちは破線にして、
「まだ繋がっていない」ことを見せる。
-}
rubberBand : Config msg -> Connecting -> List (Svg msg)
rubberBand config c =
    case Scene.handleAnchor config.scene c.from of
        Nothing ->
            []

        Just ( x, y ) ->
            let
                ( tx, ty ) =
                    c.tip

                dash =
                    if c.over == Nothing then
                        "6 4"

                    else
                        "none"
            in
            [ Svg.g [ SA.class "editor-only", SA.pointerEvents "none" ]
                [ Svg.line
                    [ SA.x1 (f x)
                    , SA.y1 (f y)
                    , SA.x2 (f tx)
                    , SA.y2 (f ty)
                    , SA.stroke accentColor
                    , SA.strokeWidth "2"
                    , SA.strokeDasharray dash
                    ]
                    []
                , Svg.circle
                    [ SA.cx (f tx)
                    , SA.cy (f ty)
                    , SA.r "4"
                    , SA.fill accentColor
                    ]
                    []
                ]
            ]


{-| 選択中の目印。形そのものの色を変えるとセグメントの色分けが潰れるので、
周りに破線の枠を重ねる。
-}
selectionBox : Float -> Float -> Float -> Float -> Svg msg
selectionBox left top width height =
    Svg.rect
        [ SA.x (f left)
        , SA.y (f top)
        , SA.width (f width)
        , SA.height (f height)
        , SA.rx "6"
        , SA.fill "none"
        , SA.stroke accentColor
        , SA.strokeWidth "2"
        , SA.strokeDasharray "5 3"
        , SA.class "editor-only"
        ]
        []


lineColor : String
lineColor =
    Shape.defaultLineColor


barColor : String
barColor =
    Shape.defaultBarColor


barLabelFontSize : Float
barLabelFontSize =
    Scene.barLabelFontSize


barLabelLineHeight : Float
barLabelLineHeight =
    Scene.barLabelLineHeight


{-| 囲いの名前の字の大きさと、枠の左上からの寄せ。ラベル入力欄を
同じ位置に重ねるので、描画と同じ値を見ないとずれる。
-}
groupLabelFontSize : Float
groupLabelFontSize =
    14


groupLabelLeft : Float
groupLabelLeft =
    14


groupLabelBaseline : Float
groupLabelBaseline =
    26


{-| 注記を線の横に逸らすための半幅。
-}
linkHalfWidth : Float -> Float
linkHalfWidth weight =
    weight / 2


strokeOf : String -> String
strokeOf color =
    if color == "" then
        lineColor

    else
        color


view : Config msg -> Svg msg
view config =
    Svg.svg
        [ SA.width (f Scene.canvasWidth)
        , SA.height (f Scene.canvasHeight)
        , SA.viewBox ("0 0 " ++ f Scene.canvasWidth ++ " " ++ f Scene.canvasHeight)
        , SA.id "diagram"
        , HA.attribute "data-export-viewbox" (Scene.exportViewBox config.scene)
        , onDragOver config.onDragOver
        , onFilesDrop config.onFilesDrop
        ]
        (gridDefs
            :: background config
            :: gridOverlay
            -- 描く順は DSL の宣言順。後に書いたものが前に出るので、
            -- 前面・背面の入れ替えは行を動かすことになる。
            -- エッジだけは先に描いて、線が形の下に潜るようにする。
            :: (viewEdges config
                    ++ viewShapes config
                    ++ viewOverlay config
                    ++ sizeGuides config
                    ++ labelEditor config
               )
        )


{-| 大きさを変えている間、寸法が揃った相手を破線で囲う。吸い付いた
先が見えないと、揃ったのかたまたま近いだけなのか分からない。
-}
sizeGuides : Config msg -> List (Svg msg)
sizeGuides config =
    config.sizeMatches
        |> List.filterMap (Scene.boxOf config.scene)
        |> List.map
            (\box ->
                Svg.rect
                    [ SA.x (f (box.minX - 3))
                    , SA.y (f (box.minY - 3))
                    , SA.width (f (box.maxX - box.minX + 6))
                    , SA.height (f (box.maxY - box.minY + 6))
                    , SA.fill "none"
                    , SA.stroke accentColor
                    , SA.strokeWidth "1.5"
                    , SA.strokeDasharray "5 4"
                    , SA.class "editor-only"
                    , SA.pointerEvents "none"
                    ]
                    []
            )


{-| ダブルクリックで開くラベル入力。SVG の中に HTML を置くので、
図の座標系にそのまま乗る——画面座標への換算を持たなくて済む。

置き場所は「今その名前が出ている場所」。真ん中に大きな枠を出すと、
囲いのように名前が左上にあるものでは別物を書いている気分になる。

-}
labelEditor : Config msg -> List (Svg msg)
labelEditor config =
    case Maybe.andThen (\e -> Maybe.map (Tuple.pair e) (labelSlotFor config e)) config.editing of
        Nothing ->
            []

        Just ( editing, slot ) ->
            [ Svg.node "foreignObject"
                [ SA.x (f slot.x)
                , SA.y (f slot.y)
                , SA.width (f slot.width)
                , SA.height (f slot.height)
                , SA.class "editor-only"
                ]
                [ Html.textarea
                    [ HA.class "label-edit"
                    , HA.id labelEditId
                    , HA.value editing.text
                    , HA.style "font-size" (f slot.fontSize ++ "px")
                    , HA.style "text-align" slot.align
                    , HE.onInput config.onLabelInput
                    , HE.onBlur config.onLabelCommit
                    , onLabelKey config.onLabelCommit config.onLabelCancel
                    ]
                    []
                ]
            ]


{-| 入力欄の置き場所。x / y は左上。
-}
type alias LabelSlot =
    { x : Float
    , y : Float
    , width : Float
    , height : Float
    , align : String
    , fontSize : Float
    }


{-| 入力欄の枠と内側の余白。今ラベルが出ている位置に文字がそのまま
乗るよう、この分だけ外へずらす。
-}
editorInsetX : Float
editorInsetX =
    9


editorInsetY : Float
editorInsetY =
    7


slotHeight : Float -> Int -> Float
slotHeight fontSize rows =
    toFloat rows * fontSize * 1.5 + editorInsetY * 2


{-| 文字の左端と 1 行目のベースラインを合わせる置き方。
-}
startSlot : Float -> Int -> ( Float, Float ) -> Float -> LabelSlot
startSlot fontSize rows ( tx, baseline ) width =
    { x = tx - editorInsetX
    , y = baseline - fontSize * 1.05 - editorInsetY
    , width = width
    , height = slotHeight fontSize rows
    , align = "left"
    , fontSize = fontSize
    }


endSlot : Float -> Int -> ( Float, Float ) -> Float -> LabelSlot
endSlot fontSize rows ( tx, baseline ) width =
    { x = tx + editorInsetX - width
    , y = baseline - fontSize * 1.05 - editorInsetY
    , width = width
    , height = slotHeight fontSize rows
    , align = "right"
    , fontSize = fontSize
    }


centerSlot : Float -> Int -> ( Float, Float ) -> Float -> LabelSlot
centerSlot fontSize rows ( cx, cy ) width =
    let
        height =
            slotHeight fontSize rows
    in
    { x = cx - width / 2
    , y = cy - height / 2
    , width = width
    , height = height
    , align = "center"
    , fontSize = fontSize
    }


{-| 今その名前が描かれている場所に入力欄を重ねる。
-}
labelSlotFor : Config msg -> Editing -> Maybe LabelSlot
labelSlotFor config editing =
    let
        rows =
            max 1 (List.length (String.lines editing.text))
    in
    case Dict.get editing.id config.scene.groups of
        Just box ->
            Just
                (startSlot groupLabelFontSize
                    rows
                    ( box.left + groupLabelLeft, box.top + groupLabelBaseline )
                    (clamp 120 300 (box.right - box.left - groupLabelLeft * 2))
                )

        Nothing ->
            case Dict.get editing.id config.scene.bars of
                Just bar ->
                    Just (barSlot bar rows editing.text)

                Nothing ->
                    Maybe.map (nodeSlot rows) (Dict.get editing.id config.scene.placements)


{-| セグメントの名前。箱なら中央、線分なら at= で決まる棒の脇。
-}
barSlot : Scene.Bar -> Int -> String -> LabelSlot
barSlot bar rows content =
    if bar.boxed then
        centerSlot groupLabelFontSize
            rows
            (Scene.barCenter bar)
            (max 120 (bar.right - bar.left - 12))

    else
        let
            spot =
                Scene.barLabelSpot bar rows

            widest =
                String.lines content
                    |> List.map (Text.estimateWidth barLabelFontSize)
                    |> List.maximum
                    |> Maybe.withDefault 0

            width =
                max 120 (widest + 44)
        in
        if spot.anchor == "end" then
            endSlot barLabelFontSize rows ( spot.x, spot.baseline ) width

        else
            startSlot barLabelFontSize rows ( spot.x, spot.baseline ) width


{-| ノードの名前は形の中央。アイコンだけは形の下に出るのでそちらへ。
-}
nodeSlot : Int -> Scene.Placement -> LabelSlot
nodeSlot rows p =
    let
        ( x, y ) =
            p.pos

        width =
            max 120 (p.geom.halfWidth * 2 - 8)
    in
    if p.geom.style == Shape.IconStyle then
        centerSlot 13 rows ( x, y + 42 ) width

    else
        centerSlot 13 rows ( x, y ) width


{-| 開いた直後に焦点を当てるための id。Main からも同じ名を使う。
-}
labelEditId : String
labelEditId =
    "amimoto-label-edit"


{-| Enter で確定、Escape で取り消し。改行を入れたいときは Shift+Enter。
ラベルは 2 行以上になることがあるので、改行を捨てられない。
-}
onLabelKey : msg -> msg -> Svg.Attribute msg
onLabelKey commit cancel =
    HE.custom "keydown"
        (JD.map2 Tuple.pair (JD.field "key" JD.string) (JD.field "shiftKey" JD.bool)
            |> JD.andThen
                (\( key, shift ) ->
                    if key == "Enter" && not shift then
                        JD.succeed { message = commit, stopPropagation = True, preventDefault = True }

                    else if key == "Escape" then
                        JD.succeed { message = cancel, stopPropagation = True, preventDefault = True }

                    else
                        JD.fail "このキーは拾わない"
                )
        )


{-| ダブルクリック。選択やドラッグと重ならないように止める。
-}
onDoubleClick : msg -> Svg.Attribute msg
onDoubleClick msg =
    HE.custom "dblclick"
        (JD.succeed
            { message = msg
            , stopPropagation = True
            , preventDefault = True
            }
        )



-- GROUPS


{-| 囲い・セグメント・ノードを種別で分けず、宣言順に一列で描く。
種別ごとの層にしていた頃は、箱が常に帯の前に出てしまって
重ね方を選べなかった。
-}
viewShapes : Config msg -> List (Svg msg)
viewShapes config =
    List.filterMap (viewShape config) config.graph.nodes


viewShape : Config msg -> Dsl.Node -> Maybe (Svg msg)
viewShape config node =
    case Dict.get node.id config.scene.groups of
        Just box ->
            Just (viewGroup config node box)

        Nothing ->
            case Dict.get node.id config.scene.bars of
                Just bar ->
                    Just (viewBar config node bar)

                Nothing ->
                    viewNode config node


viewGroup : Config msg -> Dsl.Node -> Scene.GroupBox -> Svg msg
viewGroup config node box =
    let
        stroke =
            strokeOf box.color

        -- 囲いは中身を抱えているので、塗りを指定されたときだけ塗る。
        paint =
            case Shape.fillFor node.fill of
                "" ->
                    "none"

                hex ->
                    hex

        width =
            box.right - box.left

        height =
            box.bottom - box.top
    in
    Svg.g (hoverAttrs config node.id)
        ([ Svg.rect
            [ SA.x (f box.left)
            , SA.y (f box.top)
            , SA.width (f width)
            , SA.height (f height)
            , SA.rx "4"
            , SA.fill paint
            , SA.stroke stroke
            , SA.strokeWidth (f box.weight)
            ]
            []

         -- 枠線の上だけをつかめる。中はノードを拾いたいので塗りつぶさない。
         , Svg.rect
            [ SA.x (f box.left)
            , SA.y (f box.top)
            , SA.width (f width)
            , SA.height (f height)
            , SA.rx "4"
            , SA.fill "none"
            , SA.stroke "transparent"
            , SA.strokeWidth "14"
            , SA.class "editor-only"
            , SA.cursor (cursorFor config node.id)
            , onGrab (config.onDragStart node.id)
            , onDoubleClick (config.onLabelEdit node.id)
            ]
            []
         , Svg.text_
            [ SA.x (f (box.left + groupLabelLeft))
            , SA.y (f (box.top + groupLabelBaseline))
            , SA.textAnchor "start"
            , SA.fontSize (f groupLabelFontSize)
            , SA.fontFamily Shape.sansFamily
            , SA.fill stroke
            , SA.cursor (cursorFor config node.id)
            , onGrab (config.onDragStart node.id)
            , onDoubleClick (config.onLabelEdit node.id)
            ]
            [ Svg.text (Shape.displayText node) ]
         ]
            ++ (if isMarked config node.id then
                    -- 囲いは自分の寸法を持たない。選択の目印をノード側に
                    -- 任せると 12x12 に潰れてしまうので、ここで枠に沿わせる。
                    [ selectionBox (box.left - 6) (box.top - 6) (width + 12) (height + 12) ]

                else
                    []
               )
        )


gridDefs : Svg msg
gridDefs =
    Svg.defs []
        [ Svg.pattern
            [ SA.id "amimoto-grid"
            , SA.width "20"
            , SA.height "20"
            , SA.patternUnits "userSpaceOnUse"
            ]
            [ Svg.path
                [ SA.d "M 20 0 L 0 0 0 20"
                , SA.fill "none"
                , SA.stroke "#E5E7EB"
                , SA.strokeWidth "1"
                ]
                []
            ]
        ]


background : Config msg -> Svg msg
background config =
    Svg.rect
        [ SA.width "100%"
        , SA.height "100%"
        , SA.fill "#ffffff"
        , SA.cursor
            (if config.placing then
                "crosshair"

             else
                "default"
            )
        , onMarquee config.onMarqueeStart
        ]
        []


{-| 落とされたファイルと、落とした場所を一緒に拾う。座標は範囲選択と
同じく offset —— SVG の viewBox は等倍なので、そのまま図の座標になる。
-}
onFilesDrop : (Float -> Float -> List File -> msg) -> Svg.Attribute msg
onFilesDrop toMsg =
    HE.custom "drop"
        (JD.map3
            (\x y files ->
                { message = toMsg x y files
                , stopPropagation = True
                , preventDefault = True
                }
            )
            (JD.field "offsetX" JD.float)
            (JD.field "offsetY" JD.float)
            (JD.at [ "dataTransfer", "files" ] (JD.list File.decoder))
        )


{-| dragover で既定の動作を止めないと、drop そのものが届かない。
ブラウザがそのファイルを開いてしまって、編集中の図が飛ぶ。
-}
onDragOver : msg -> Svg.Attribute msg
onDragOver msg =
    HE.custom "dragover"
        (JD.succeed
            { message = msg
            , stopPropagation = False
            , preventDefault = True
            }
        )


{-| 背景を押した位置。SVG は viewBox と width / height を 1 : 1 にしてあるので、
背景の矩形を基準にした offset をそのままユーザー座標として使える。
-}
onMarquee : (Float -> Float -> Bool -> msg) -> Svg.Attribute msg
onMarquee toMsg =
    HE.custom "mousedown"
        (JD.map3
            (\x y shift ->
                { message = toMsg x y shift
                , stopPropagation = True
                , preventDefault = True
                }
            )
            (JD.field "offsetX" JD.float)
            (JD.field "offsetY" JD.float)
            (JD.field "shiftKey" JD.bool)
        )


{-| 方眼は見せるだけ。ここが mousedown を横取りすると背景の範囲選択が
始まらなくなる。
-}
gridOverlay : Svg msg
gridOverlay =
    Svg.rect
        [ SA.width "100%"
        , SA.height "100%"
        , SA.fill "url(#amimoto-grid)"
        , SA.class "editor-only"
        , SA.pointerEvents "none"
        ]
        []



-- SEGMENTS


viewBar : Config msg -> Dsl.Node -> Scene.Bar -> Svg msg
viewBar config node bar =
    if bar.boxed then
        viewBarBox config node bar

    else
        viewBarLine config node bar


{-| 寸法を持ったセグメント。見た目は箱だが、繋いだものが辺に落ちる
のは変わらない——「ここに紐づいている」を面で見せるための形。
-}
viewBarBox : Config msg -> Dsl.Node -> Scene.Bar -> Svg msg
viewBarBox config node bar =
    let
        ( centerX, centerY ) =
            Scene.barCenter bar

        width =
            bar.right - bar.left

        height =
            bar.bottom - bar.top

        -- 傾きは Scene が決める。縦向きの箱は既定で帯に沿う——横書きだと
        -- 幅から溢れるので、回せば長い名前でも中に収まって読める。
        labelTurn =
            if bar.labelRot == 0 then
                []

            else
                [ SA.transform
                    ("rotate("
                        ++ f bar.labelRot
                        ++ " "
                        ++ f centerX
                        ++ " "
                        ++ f centerY
                        ++ ")"
                    )
                ]

        paint =
            if bar.fill == "" then
                "#ffffff"

            else
                bar.fill
    in
    Svg.g
        (SA.cursor (cursorFor config node.id)
            :: onGrab (config.onDragStart node.id)
            :: onDoubleClick (config.onLabelEdit node.id)
            :: hoverAttrs config node.id
        )
        [ Svg.rect
            [ SA.x (f bar.left)
            , SA.y (f bar.top)
            , SA.width (f width)
            , SA.height (f height)
            , SA.rx "2"
            , SA.fill paint
            , SA.stroke (barStrokeOf bar.color)
            , SA.strokeWidth (f bar.weight)
            ]
            []
        , Svg.text_
            (SA.x (f centerX)
                :: SA.y (f (centerY + 5))
                :: SA.textAnchor "middle"
                :: SA.fontSize (f groupLabelFontSize)
                :: SA.fontFamily Shape.sansFamily
                :: SA.fill (Shape.textColorOn node.fill)
                :: SA.pointerEvents "none"
                :: labelTurn
            )
            [ Svg.text (Shape.displayText node) ]
        , if isMarked config node.id then
            selectionBox (bar.left - 6) (bar.top - 6) (width + 12) (height + 12)

          else
            Svg.text ""
        ]


{-| 寸法のないセグメント。太い線 1 本で描く。

線の両端は矩形の対角そのもの——横向きなら top == bottom、
縦向きなら left == right なので、向きで場合分けせずに同じ式で引ける。

-}
viewBarLine : Config msg -> Dsl.Node -> Scene.Bar -> Svg msg
viewBarLine config node bar =
    let
        -- 選択の目印は棒をまたぐ幅で。細い線に沿わせると掴みどころがない。
        marker =
            if bar.vertical then
                selectionBox (bar.left - 12) (bar.top - 6) 24 (bar.bottom - bar.top + 12)

            else
                selectionBox (bar.left - 6) (bar.top - 12) (bar.right - bar.left + 12) 24

        ends =
            [ SA.x1 (f bar.left)
            , SA.y1 (f bar.top)
            , SA.x2 (f bar.right)
            , SA.y2 (f bar.bottom)
            ]
    in
    Svg.g
        (SA.cursor (cursorFor config node.id)
            :: onGrab (config.onDragStart node.id)
            :: onDoubleClick (config.onLabelEdit node.id)
            :: hoverAttrs config node.id
        )
        [ if isMarked config node.id then
            marker

          else
            Svg.text ""
        , Svg.line
            (ends
                ++ [ SA.stroke "transparent"
                   , SA.strokeWidth "16"
                   , SA.class "editor-only"
                   ]
            )
            []
        , Svg.line
            (ends
                ++ [ SA.stroke (barStrokeOf bar.color)
                   , SA.strokeWidth (f bar.weight)
                   , SA.strokeLinecap "round"
                   ]
            )
            []

        -- 名前は棒の外側。棒の上に載せると、ぶら下がるノードの
        -- インターフェース注記と同じ行になって衝突する。
        , Svg.g [] (barLabel bar (Shape.displayText node))
        ]


barStrokeOf : String -> String
barStrokeOf color =
    if color == "" then
        barColor

    else
        color


{-| 線分セグメントの名前。置き場所は Scene が決め、rot= の分だけ
アンカー点を中心に回す。行は回した中で普通に積む。
-}
barLabel : Scene.Bar -> String -> List (Svg msg)
barLabel bar content =
    let
        rows =
            String.lines content

        spot =
            Scene.barLabelSpot bar (List.length rows)

        turn =
            if bar.labelRot == 0 then
                []

            else
                [ SA.transform
                    ("rotate("
                        ++ f bar.labelRot
                        ++ " "
                        ++ f spot.x
                        ++ " "
                        ++ f spot.baseline
                        ++ ")"
                    )
                ]
    in
    [ Svg.g turn
        (List.indexedMap
            (\i row ->
                Svg.text_
                    [ SA.x (f spot.x)
                    , SA.y (f (spot.baseline + toFloat i * barLabelLineHeight))
                    , SA.textAnchor spot.anchor
                    , SA.fontSize (f barLabelFontSize)
                    , SA.fontFamily Shape.sansFamily
                    , SA.fill barColor
                    ]
                    [ Svg.text row ]
            )
            rows
        )
    ]



-- EDGES


viewEdges : Config msg -> List (Svg msg)
viewEdges config =
    let
        slots =
            attachmentSlots config
    in
    List.indexedMap
        (\i edge -> viewEdge config (Maybe.withDefault ( 0, 1 ) (Dict.get i slots)) edge)
        config.graph.edges


viewEdge : Config msg -> ( Int, Int ) -> Dsl.Edge -> Svg msg
viewEdge config slot edge =
    let
        selected =
            config.selectedEdge == Just ( edge.from, edge.to )

        attrs =
            [ onMouseDown (config.onEdgeSelect edge), SA.cursor "pointer" ]
    in
    case ( Dict.get edge.from config.scene.placements, Dict.get edge.to config.scene.placements ) of
        ( Just a, Just b ) ->
            case ( Dict.get edge.from config.scene.bars, Dict.get edge.to config.scene.bars ) of
                ( Just barA, Nothing ) ->
                    -- from が帯、to がノード。注記はそれぞれの端に分けて置く。
                    attachment attrs
                        selected
                        slot
                        b
                        barA
                        { node = edge.toLabel, bar = edge.fromLabel, mid = edge.label }

                ( Nothing, Just barB ) ->
                    attachment attrs
                        selected
                        slot
                        a
                        barB
                        { node = edge.fromLabel, bar = edge.toLabel, mid = edge.label }

                _ ->
                    straight attrs selected config a b edge

        _ ->
            Svg.text ""


{-| 同じ辺から何本出るかを数えて、各接続に「何本目 / 全部で何本」を配る。
宣言順に振るので、DSL を書き換えない限り並びは変わらない。
-}
attachmentSlots : Config msg -> Dict.Dict Int ( Int, Int )
attachmentSlots config =
    let
        keyed =
            List.filterMap identity
                (List.indexedMap
                    (\i edge -> Maybe.map (\key -> ( i, key )) (slotKeyFor config edge))
                    config.graph.edges
                )

        totals =
            List.foldl
                (\( _, key ) acc ->
                    Dict.insert key (1 + Maybe.withDefault 0 (Dict.get key acc)) acc
                )
                Dict.empty
                keyed

        assign ( i, key ) ( seen, acc ) =
            let
                taken =
                    Maybe.withDefault 0 (Dict.get key seen)
            in
            ( Dict.insert key (taken + 1) seen
            , Dict.insert i ( taken, Maybe.withDefault 1 (Dict.get key totals) ) acc
            )
    in
    Tuple.second (List.foldl assign ( Dict.empty, Dict.empty ) keyed)


{-| 「どのノードの、どの辺か」。ここが同じ接続同士がぶつかる。
-}
slotKeyFor : Config msg -> Dsl.Edge -> Maybe String
slotKeyFor config edge =
    let
        keyOf id bar =
            Maybe.map
                (\p -> id ++ "|" ++ Scene.attachSide p bar)
                (Dict.get id config.scene.placements)
    in
    case ( Dict.get edge.from config.scene.bars, Dict.get edge.to config.scene.bars ) of
        ( Just barA, Nothing ) ->
            keyOf edge.to barA

        ( Nothing, Just barB ) ->
            keyOf edge.from barB

        _ ->
            Nothing


{-| 細い線でもつまめるように、透明な太い線を重ねる。選んでいる間は
そこに色を乗せて、どの接続を触っているかを見せる。
-}
hitStroke : Bool -> String
hitStroke selected =
    if selected then
        accentColor

    else
        "transparent"


hitLine : Bool -> ( Float, Float ) -> ( Float, Float ) -> Svg msg
hitLine selected ( x1, y1 ) ( x2, y2 ) =
    Svg.line
        [ SA.x1 (f x1)
        , SA.y1 (f y1)
        , SA.x2 (f x2)
        , SA.y2 (f y2)
        , SA.stroke (hitStroke selected)
        , SA.strokeWidth "14"
        , SA.strokeOpacity "0.35"
        , SA.class "editor-only"
        ]
        []


hitPolyline : Bool -> List ( Float, Float ) -> Svg msg
hitPolyline selected corners =
    Svg.polyline
        [ SA.points (String.join " " (List.map (\( x, y ) -> f x ++ "," ++ f y) corners))
        , SA.fill "none"
        , SA.stroke (hitStroke selected)
        , SA.strokeWidth "14"
        , SA.strokeOpacity "0.35"
        , SA.class "editor-only"
        ]
        []


{-| セグメントへ落ちる線に添える文字。node は機器側、bar は帯側、
mid は線そのものにかかるラベル。同じ場所に重なってはどれの話か
分からないので、別々に持つ。
-}
type alias Notes =
    { node : String
    , bar : String
    , mid : String
    }


{-| セグメントへの接続。向きで受ける辺が変わる。
-}
attachment : List (Svg.Attribute msg) -> Bool -> ( Int, Int ) -> Scene.Placement -> Scene.Bar -> Notes -> Svg msg
attachment attrs selected slot p bar notes =
    if bar.vertical then
        sideAttachment attrs selected slot p bar notes

    else
        dropAttachment attrs selected slot p bar notes


{-| 横向きセグメントへの接続。ノードの真上か真下に垂直に落とす。
-}
dropAttachment : List (Svg.Attribute msg) -> Bool -> ( Int, Int ) -> Scene.Placement -> Scene.Bar -> Notes -> Svg msg
dropAttachment attrs selected ( index, total ) p bar notes =
    let
        ( cx, ny ) =
            p.pos

        -- 同じ辺に複数落ちるなら、中心を振り分けて重なりを防ぐ。
        nx =
            Scene.spread cx p.geom.halfWidth index total

        below =
            ny > Tuple.second (Scene.barCenter bar)

        -- 箱になっているセグメントには、中心線ではなく辺で受ける。
        -- 中まで入り込むと、塗りの上に線が乗って汚く見える。
        edgeY =
            if below then
                bar.bottom

            else
                bar.top

        startY =
            if below then
                ny - p.geom.halfHeight

            else
                ny + p.geom.halfHeight

        -- 帯側の注記は帯の辺の外、機器側の注記は機器の辺の外。
        -- 両方を帯の側に置くと、帯の名前と重なって読めなくなる。
        barNoteY =
            if below then
                edgeY + 18

            else
                edgeY - 10

        nodeNoteY =
            if below then
                startY - 8

            else
                startY + 18

        noteX =
            nx + linkHalfWidth bar.linkWeight + 5

        -- 線そのもののラベルは両端から等しく離れた真ん中に。
        midY =
            (startY + edgeY) / 2
    in
    Svg.g attrs
        (hitLine selected ( nx, startY ) ( nx, edgeY )
            :: Svg.line
                [ SA.x1 (f nx)
                , SA.y1 (f startY)
                , SA.x2 (f nx)
                , SA.y2 (f edgeY)
                , SA.stroke (strokeOf bar.color)
                , SA.strokeWidth (f bar.linkWeight)
                ]
                []
            :: (noteLabel notes.bar ( noteX, barNoteY ) "start"
                    ++ noteLabel notes.node ( noteX, nodeNoteY ) "start"
                    ++ noteLabel notes.mid ( noteX, midY ) "start"
               )
        )


{-| 縦向きセグメントへの接続。左右の辺で水平に受ける。
-}
sideAttachment : List (Svg.Attribute msg) -> Bool -> ( Int, Int ) -> Scene.Placement -> Scene.Bar -> Notes -> Svg msg
sideAttachment attrs selected ( index, total ) p bar notes =
    let
        ( nx, cy ) =
            p.pos

        -- 縦向きも同じ。こちらは上下に振り分ける。
        ny =
            Scene.spread cy p.geom.halfHeight index total

        onRight =
            nx > Tuple.first (Scene.barCenter bar)

        edgeX =
            if onRight then
                bar.right

            else
                bar.left

        startX =
            if onRight then
                nx - p.geom.halfWidth

            else
                nx + p.geom.halfWidth

        -- 注記は線の上。帯側は帯から離れる側へ、機器側は機器から
        -- 離れる側へ逃がす。両方を帯の側に寄せると重なる。
        ( barNoteX, barAnchor ) =
            if onRight then
                ( edgeX + 10, "start" )

            else
                ( edgeX - 10, "end" )

        ( nodeNoteX, nodeAnchor ) =
            if onRight then
                ( startX - 10, "end" )

            else
                ( startX + 10, "start" )

        noteY =
            ny - linkHalfWidth bar.linkWeight - 5

        -- 線そのもののラベルは両端から等しく離れた真ん中に。
        midX =
            (startX + edgeX) / 2
    in
    Svg.g attrs
        (hitLine selected ( startX, ny ) ( edgeX, ny )
            :: Svg.line
                [ SA.x1 (f startX)
                , SA.y1 (f ny)
                , SA.x2 (f edgeX)
                , SA.y2 (f ny)
                , SA.stroke (strokeOf bar.color)
                , SA.strokeWidth (f bar.linkWeight)
                ]
                []
            :: (noteLabel notes.bar ( barNoteX, noteY ) barAnchor
                    ++ noteLabel notes.node ( nodeNoteX, noteY ) nodeAnchor
                    ++ noteLabel notes.mid ( midX, noteY ) "middle"
               )
        )


straight : List (Svg.Attribute msg) -> Bool -> Config msg -> Scene.Placement -> Scene.Placement -> Dsl.Edge -> Svg msg
straight attrs selected config a b edge =
    let
        ( ax, ay ) =
            anchorOf config edge.from a

        ( bx, by ) =
            anchorOf config edge.to b

        midY =
            (ay + by) / 2

        -- 縦に降りてから横へ渡す。図は上下に層をなすので、斜めより
        -- 直角の方が「どの層から来た線か」を目で追いやすい。
        -- 既に縦か横に揃っているなら折らずに一本で繋ぐ。
        corners =
            if abs (bx - ax) < 1 || abs (by - ay) < 1 then
                [ ( ax, ay ), ( bx, by ) ]

            else
                [ ( ax, ay ), ( ax, midY ), ( bx, midY ), ( bx, by ) ]

        downward =
            if by > ay then
                1

            else
                -1
    in
    Svg.g attrs
        (hitPolyline selected corners
            :: Svg.polyline
                [ SA.points (String.join " " (List.map (\( x, y ) -> f x ++ "," ++ f y) corners))
                , SA.fill "none"
                , SA.stroke lineColor
                , SA.strokeWidth "2"
                ]
                []
            :: noteLabel edge.label ( (ax + bx) / 2 + 5, midY - 5 ) "start"
            ++ noteLabel edge.fromLabel ( ax + 6, ay + downward * 20 ) "start"
            ++ noteLabel edge.toLabel ( bx + 6, by - downward * 20 ) "start"
        )


{-| セグメント同士を繋ぐときは、保存された座標ではなく棒の中心を使う。
-}
anchorOf : Config msg -> String -> Scene.Placement -> ( Float, Float )
anchorOf config id p =
    case Dict.get id config.scene.bars of
        Just bar ->
            Scene.barCenter bar

        Nothing ->
            p.pos


noteLabel : String -> ( Float, Float ) -> String -> List (Svg msg)
noteLabel content ( x, y ) anchor =
    if content == "" then
        []

    else
        [ Svg.text_
            [ SA.x (f x)
            , SA.y (f y)
            , SA.textAnchor anchor
            , SA.fontSize "11"
            , SA.fontFamily Shape.sansFamily
            , SA.fill "#475569"
            , SA.stroke "#ffffff"
            , SA.strokeWidth "3"
            , HA.style "paint-order" "stroke"
            ]
            [ Svg.text content ]
        ]



-- NODES


viewNode : Config msg -> Dsl.Node -> Maybe (Svg msg)
viewNode config node =
    case Dict.get node.id config.scene.placements of
        Nothing ->
            Nothing

        Just p ->
            -- セグメントは横棒として、囲いは枠として別に描いている。
            -- ここで描くと、寸法を持たない分だけ潰れた目印が二重に出る。
            if p.geom.style == Shape.SegmentStyle || p.geom.style == Shape.GroupStyle then
                Nothing

            else
                let
                    ( x, y ) =
                        p.pos
                in
                Just
                    (Svg.g
                        (SA.transform ("translate(" ++ f x ++ "," ++ f y ++ ")")
                            :: SA.cursor (cursorFor config node.id)
                            :: onGrab (config.onDragStart node.id)
                            :: onDoubleClick (config.onLabelEdit node.id)
                            :: hoverAttrs config node.id
                        )
                        (shapeBody config node p.geom
                            :: (if isMarked config node.id then
                                    [ selectionBox
                                        (negate p.geom.halfWidth - 6)
                                        (negate p.geom.halfHeight - 6)
                                        (p.geom.halfWidth * 2 + 12)
                                        (p.geom.halfHeight * 2 + p.geom.bottomExtra + 12)
                                    ]

                                else
                                    []
                               )
                        )
                    )


{-| 形の本体。外部画像だけは中身が DSL の外（assets）にあるので、
それを持っているここで組み立てる。ほかは Shape に任せる。
-}
shapeBody : Config msg -> Dsl.Node -> Shape.Geom -> Svg msg
shapeBody config node g =
    if g.style == Shape.ImageStyle then
        imageBody config node g

    else
        Shape.view node g


{-| 画像は原点中心の矩形に、縦横比を保ったまま収める。まだ読み込まれて
いないときは、そこに何かがある印として破線の枠だけ置く。
-}
imageBody : Config msg -> Dsl.Node -> Shape.Geom -> Svg msg
imageBody config node g =
    let
        box =
            [ SA.x (f (negate g.halfWidth))
            , SA.y (f (negate g.halfHeight))
            , SA.width (f (g.halfWidth * 2))
            , SA.height (f (g.halfHeight * 2))
            ]

        frame extra =
            Svg.rect (box ++ SA.fill "none" :: extra) []

        body =
            case Dict.get node.id config.assets of
                Just src ->
                    Svg.image
                        (box
                            ++ [ SA.xlinkHref src
                               , SA.preserveAspectRatio "xMidYMid meet"
                               ]
                        )
                        []
                        :: (if g.strokeWidth > 0 then
                                [ frame
                                    [ SA.stroke "#334155"
                                    , SA.strokeWidth (f g.strokeWidth)
                                    ]
                                ]

                            else
                                []
                           )

                Nothing ->
                    [ frame [ SA.stroke "#CBD5E1", SA.strokeDasharray "5 4" ] ]
    in
    Svg.g [] (body ++ imageLabel node g)


{-| 画像の名前は形の下に置く。機器アイコンと同じ並びにして、
図の中で扱いが揃うようにしている。
-}
imageLabel : Dsl.Node -> Shape.Geom -> List (Svg msg)
imageLabel node g =
    [ Svg.text_
        [ SA.y (f (g.halfHeight + 16))
        , SA.textAnchor "middle"
        , SA.fontSize "13"
        , SA.fontFamily Shape.sansFamily
        , SA.fontWeight "600"
        , SA.fill "#1E293B"
        ]
        [ Svg.text (Shape.displayText node) ]
    ]


cursorFor : Config msg -> String -> String
cursorFor config id =
    if config.dragging == Just id then
        "grabbing"

    else
        "grab"


{-| Shift を一緒に拾う。選択の追加・解除に使う。
-}
onGrab : (Bool -> msg) -> Svg.Attribute msg
onGrab toMsg =
    HE.custom "mousedown"
        (JD.map
            (\shift ->
                { message = toMsg shift
                , stopPropagation = True
                , preventDefault = True
                }
            )
            (JD.field "shiftKey" JD.bool)
        )


onMouseDown : msg -> Svg.Attribute msg
onMouseDown msg =
    HE.custom "mousedown"
        (JD.succeed
            { message = msg
            , stopPropagation = True
            , preventDefault = True
            }
        )


f : Float -> String
f =
    String.fromFloat
