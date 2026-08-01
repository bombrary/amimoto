port module Main exposing (main)

{-| amimoto — ネットワーク図エディタ。

設計の要点:

  - トポロジーは DSL テキストが正、配置は layout (Dict id (x, y)) が正。
  - キャンバスは最初から SVG で描画するので、見たままがエクスポート結果になる。
  - undo/redo は Doc のスナップショット履歴。連続するテキスト編集は 1 手にまとめる。

-}

import Browser
import Browser.Dom
import Browser.Events
import Canvas
import Dict exposing (Dict)
import Dsl
import DslEdit
import File exposing (File)
import File.Download as Download
import File.Select as Select
import Html exposing (Html, button, details, div, input, label, li, option, p, pre, select, span, summary, text, textarea, ul)
import Html.Attributes as HA
import Html.Events as HE
import Json.Decode as JD
import Json.Encode as JE
import Process
import Scene
import Set exposing (Set)
import Shape
import Task



-- PORTS


port persist : String -> Cmd msg


port shareUrl : String -> Cmd msg


port exportSvg : String -> Cmd msg


{-| Ctrl+V で貼られた画像。paste は document 全体で拾うしかなく、
Browser.Events にはその口がないので JS 側から送ってもらう。
-}
port imagePasted : (PastedImage -> msg) -> Sub msg


{-| 白紙に戻したときに URL の #d=... も落とす。残しておくと、
リロードした瞬間に消したはずの図が生き返る。
-}
port clearHash : () -> Cmd msg



-- MODEL


type alias Point =
    ( Float, Float )


{-| クリップボードから届いた画像。name はファイル名があればそれ、
スクリーンショットのように名前がないときは JS 側で付けてくる。
-}
type alias PastedImage =
    { name : String
    , dataUrl : String
    }


{-| 保存される全て。トポロジーは dsl、配置は layout、落とされた
画像の中身は assets——この 3 つで図が完全に決まる。undo は
このスナップショットを積むので、画像の追加もそのまま戻せる。
-}
type alias Doc =
    { dsl : String
    , layout : Dict String Point
    , snap : Bool
    , assets : Dict String String
    }


type EditKind
    = TextEdit
    | PropEdit
    | MoveEdit
    | OtherEdit


{-| 動かしても見た目が変わらない軸。
-}
type Axis
    = XAxis
    | YAxis


{-| targets は同時に動くノード。囲いをつかんだときは中身全部が入る。

moved は「つかんだ後に実際に動いたか」。動かなければクリック（選択）と
解釈する。docBefore は移動を一手として undo するためのスナップショット。

lockedAxis は動かしても図が変わらない軸——線分セグメントは長さを
ぶら下がるものから毎回導くので、伸びる向きには動かせない。

-}
type alias Drag =
    { nodeId : String
    , targets : List String
    , lockedAxis : Maybe Axis
    , shift : Bool
    , moved : Bool
    , torn : Bool
    , docBefore : Doc
    }


{-| 背景をドラッグして範囲を囲んでいる状態。base は Shift で足すときの元の選択。
moved が False のまま離したら「何もないところを押した」と見なす。
-}
type alias Marquee =
    { origin : Point
    , current : Point
    , base : List String
    , moved : Bool
    }


{-| 右下の □ を引っ張って大きさを変えている状態。左上を固定したいので
起点の左上と、そこからの幅・高さを持つ。moved は履歴を 1 回だけ積むため。
-}
type alias Resizing =
    { id : String
    , left : Float
    , top : Float
    , width : Float
    , height : Float
    , moved : Bool
    , docBefore : Doc
    }


type alias Model =
    { doc : Doc
    , past : List Doc
    , future : List Doc
    , lastEdit : EditKind
    , graph : Dsl.Graph
    , errors : List Dsl.ParseError
    , drag : Maybe Drag
    , connecting : Maybe Canvas.Connecting
    , marquee : Maybe Marquee
    , resizing : Maybe Resizing
    , tool : Maybe String
    , drawing : Maybe Canvas.Drawing
    , selected : List String
    , editing : Maybe Canvas.Editing
    , selectedEdge : Maybe Dsl.Edge
    , notice : Maybe String

    -- 図を広く見たいときに左右のパネルを畳む。undo の対象にはしない——
    -- 見え方の話であって、図そのものは変わらないから。
    , showEditor : Bool
    , showProps : Bool
    }


gridSize : Float
gridSize =
    20


{-| ハンドルで縮められる下限。これより小さくしても形は中身に合わせて
広がるので、ハンドルと見た目がずれるだけになる。
-}
minResize : Float
minResize =
    40


defaultDsl : String
defaultDsl =
    """# amimoto — テキストで繋いで、キャンバスで並べる
# a と -- の間に書いた語は、その端の注記（IP など）になる。

box web1 "web-1"
box web2 "web-2"
segment front "frontend\\n10.0.0.0/24" : blue

group host "ホスト" {
    box app2 "app-2"
    box app1 "app-1"
    segment br0 "" : red
}

segment back "backend" : green
box db "database"

web1 .11 -- front
web2 .12 -- front
app2 .21 -- front
app1 .22 -- front
app2 -- br0
app1 -- br0
app2 -- back
app1 -- back
db -- back
"""


helpText : String
helpText =
    """種別 id "ラベル"     ノードを作る
種別 id1 id2 ...     まとめて作る
a -- b               繋ぐ
a .1 -- b .2         端の注記（IP など）
a -- b : "1G"        線の中央ラベル
# コメント

種別 id "ラベル" : blue   色付き（太い帯になる）
種別 id 220x120        最小の大きさ（box・cloud・image）
種別 id w=3            線の太さ（アイコンには効かない）
segment s dir=v        線分を縦に立てる（既定は横）
segment s at=tr        線分の名前の位置（l/r/tl/tr/bl/br）
segment s rot=-90      名前の傾き（度）。rot=0 で必ず横書き
group gw "名前" { ... }  囲う
port p1 "1" on=sw      四角に口を付ける（囲いの中なら不要）
port p1 "1" at=l       口を乗せる辺（t/b/l/r、既定は下）
port p1 "1" mount=out  辺をまたがせる（既定は内側）
"a\\nb"               ラベルを改行

種別:
  box      四角（既定・未知の語もこれ）
  cloud    雲（internet も同じ）
  segment  セグメントの横棒
  group    囲い（{ } で中身を書く）
  port     口（囲いや四角の辺に並ぶ）
  router switch firewall
  server pc storage    機器アイコン
  image    画像（キャンバスに落とすか Ctrl+V）

色: blue green red orange
    purple teal yellow pink gray"""


defaultDoc : Doc
defaultDoc =
    { dsl = defaultDsl
    , layout = Dict.empty
    , snap = True
    , assets = Dict.empty
    }


{-| 「新規」で始める白紙。グリッド吸着の入切だけは今の設定を引き継ぐ——
描き方の好みは図を変えても変わらないはずだから。
-}
emptyDoc : Doc
emptyDoc =
    { dsl = ""
    , layout = Dict.empty
    , snap = True
    , assets = Dict.empty
    }


emptyGraph : Dsl.Graph
emptyGraph =
    { nodes = [], edges = [] }


init : JD.Value -> ( Model, Cmd Msg )
init flags =
    let
        docFrom key =
            JD.decodeValue (JD.field key JD.string) flags
                |> Result.toMaybe
                |> Maybe.andThen (\s -> JD.decodeString docDecoder s |> Result.toMaybe)

        doc =
            case docFrom "fromUrl" of
                Just d ->
                    d

                Nothing ->
                    Maybe.withDefault defaultDoc (docFrom "stored")

        base =
            { doc = defaultDoc
            , past = []
            , future = []
            , lastEdit = OtherEdit
            , graph = emptyGraph
            , errors = []
            , drag = Nothing
            , connecting = Nothing
            , marquee = Nothing
            , resizing = Nothing
            , tool = Nothing
            , drawing = Nothing
            , selected = []
            , editing = Nothing
            , selectedEdge = Nothing
            , notice = Nothing
            , showEditor = True
            , showProps = True
            }
    in
    ( restoreDoc doc base, Cmd.none )



-- UPDATE


type Msg
    = DslChanged String
    | DragStart String Bool
    | SelectTool String
    | DrawMove Float Float
    | DrawEnd
    | ConnectSelected
    | DisconnectSelected
    | GroupSelected
    | UngroupSelected
    | RaiseSelected
    | LowerSelected
    | DeleteSelected
    | ClearSelection
    | ConnectStart String
    | ConnectMove Float Float
    | ConnectEnd
    | HoverNode (Maybe String)
    | MarqueeStart Float Float Bool
    | MarqueeMove Float Float
    | MarqueeEnd
    | ResizeStart String
    | ResizeMove Float Float
    | ResizeEnd
    | SetKind String
    | SetLabel String
    | SetColor String
    | SetFill String
    | SetWeight String
    | SetLink String
    | SetShape String
    | SetAt String
    | SetDir String
    | SetOn String
    | SetMount String
    | SetRot String
    | BeginLabelEdit String
    | LabelEditInput String
    | CommitLabelEdit
    | CancelLabelEdit
    | SelectEdge Dsl.Edge
    | SetEdgeFromLabel String
    | SetEdgeToLabel String
    | SetEdgeMidLabel String
    | DragMove Float Float Bool
    | DragEnd
    | NewDoc
    | ToggleSnap Bool
    | ToggleEditor
    | ToggleProps
    | ResetLayout
    | Undo
    | Redo
    | SaveJson
    | LoadJsonRequested
    | JsonFileSelected File
    | JsonLoaded String
    | FilesDropped Float Float (List File)
    | ImageDropped Float Float String String
    | ImagePasted PastedImage
    | ExportSvgClicked String
    | ShareClicked
    | ClearNotice
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( newModel, cmd ) =
            updateInner msg model

        persistCmd =
            if newModel.doc /= model.doc && newModel.drag == Nothing then
                persist (encodeDoc newModel.doc)

            else
                Cmd.none
    in
    ( newModel, Cmd.batch [ cmd, persistCmd ] )


updateInner : Msg -> Model -> ( Model, Cmd Msg )
updateInner msg model =
    case msg of
        DslChanged textValue ->
            ( setDsl textValue (pushHistory TextEdit model), Cmd.none )

        DragStart nodeId shift ->
            let
                scene =
                    sceneOf model

                targets =
                    dragTargets model nodeId
            in
            -- ここではまだ何も変えない。動かせば移動、動かさなければ選択と
            -- 解釈するので、履歴を積むのは最初の DragMove まで待つ。
            ( { model
                | selectedEdge = Nothing
                , drag =
                    Just
                        { nodeId = nodeId
                        , targets = targets
                        , lockedAxis =
                            if List.length targets == 1 then
                                lockedAxisOf scene nodeId

                            else
                                Nothing
                        , shift = shift
                        , moved = False
                        , torn = False
                        , docBefore = model.doc
                        }
              }
            , Cmd.none
            )

        SelectTool kind ->
            -- 同じチップをもう一度押したら解除。
            ( { model
                | tool =
                    if model.tool == Just kind then
                        Nothing

                    else
                        Just kind
                , connecting = Nothing
              }
            , Cmd.none
            )

        DrawMove dx dy ->
            let
                stretch d =
                    let
                        ( x, y ) =
                            d.to
                    in
                    { d | to = ( x + dx, y + dy ) }
            in
            ( { model | drawing = Maybe.map stretch model.drawing }, Cmd.none )

        DrawEnd ->
            case model.drawing of
                Nothing ->
                    ( model, Cmd.none )

                Just d ->
                    -- 一つ置いたらモードを抜ける。抜け忘れて意図せず二つ目を
                    -- 置いてしまう方が困る。
                    ( placeNode d { model | drawing = Nothing, tool = Nothing }
                    , Cmd.none
                    )

        ConnectSelected ->
            case model.selected of
                [ a, b ] ->
                    ( setDsl (DslEdit.addEdge a b model.doc.dsl) (pushHistory OtherEdit model)
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        DisconnectSelected ->
            case model.selected of
                [ a, b ] ->
                    ( setDsl (DslEdit.removeEdge a b model.doc.dsl) (pushHistory OtherEdit model)
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        GroupSelected ->
            case List.filter (canGroup model) model.selected of
                [] ->
                    ( model, Cmd.none )

                members ->
                    ( Tuple.second (groupUp members model), Cmd.none )

        RaiseSelected ->
            ( restackSelected DslEdit.bringToFront model, Cmd.none )

        LowerSelected ->
            ( restackSelected DslEdit.sendToBack model, Cmd.none )

        UngroupSelected ->
            case List.filter (\id -> groupOf model id /= "") model.selected of
                [] ->
                    ( model, Cmd.none )

                leaving ->
                    ( leaveGroups leaving (pushHistory OtherEdit model), Cmd.none )

        DeleteSelected ->
            case model.selectedEdge of
                -- 接続線を選んでいるならそれを切る。選べるものには同じキーが
                -- 効いてほしい——線だけ別のボタンを探させるのは不揃い。
                Just edge ->
                    ( setDsl (DslEdit.removeEdge edge.from edge.to model.doc.dsl)
                        (pushHistory OtherEdit { model | selectedEdge = Nothing })
                    , Cmd.none
                    )

                Nothing ->
                    if List.isEmpty model.selected then
                        ( model, Cmd.none )

                    else
                        let
                            newDsl =
                                List.foldl (removeOne model) model.doc.dsl model.selected

                            m =
                                setDsl newDsl (pushHistory OtherEdit model)
                        in
                        ( { m | selected = [] }, Cmd.none )

        ClearSelection ->
            -- Esc は「今やっていることをやめる」。配置モードも抜ける。
            ( { model | selected = [], selectedEdge = Nothing, connecting = Nothing, tool = Nothing }, Cmd.none )

        ConnectStart id ->
            case Scene.handleAnchor (sceneOf model) id of
                Just anchor ->
                    ( { model | connecting = Just { from = id, tip = anchor, over = Nothing } }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        ConnectMove dx dy ->
            let
                slide c =
                    let
                        ( x, y ) =
                            c.tip
                    in
                    { c | tip = ( x + dx, y + dy ) }
            in
            ( { model | connecting = Maybe.map slide model.connecting }, Cmd.none )

        ConnectEnd ->
            case model.connecting of
                Nothing ->
                    ( model, Cmd.none )

                Just c ->
                    case c.over of
                        Just target ->
                            let
                                m =
                                    setDsl (DslEdit.addEdge c.from target model.doc.dsl)
                                        (pushHistory OtherEdit model)
                            in
                            -- 起点は選んだままにする。セグメントから何本も引くときに
                            -- ハンドルがその場に残っていた方が続けやすい。
                            ( { m | connecting = Nothing, selected = [ c.from ] }, Cmd.none )

                        Nothing ->
                            ( { model | connecting = Nothing }, Cmd.none )

        HoverNode target ->
            ( { model | connecting = Maybe.map (\c -> { c | over = target }) model.connecting }
            , Cmd.none
            )

        MarqueeStart x y shift ->
            case model.tool of
                -- 配置モード中の背景ドラッグは範囲選択ではなく描画。
                Just kind ->
                    ( { model
                        | connecting = Nothing
                        , drawing = Just { kind = kind, from = ( x, y ), to = ( x, y ) }
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( { model
                        | connecting = Nothing
                        , marquee =
                            Just
                                { origin = ( x, y )
                                , current = ( x, y )
                                , base =
                                    if shift then
                                        model.selected

                                    else
                                        []
                                , moved = False
                                }
                      }
                    , Cmd.none
                    )

        MarqueeMove dx dy ->
            case model.marquee of
                Nothing ->
                    ( model, Cmd.none )

                Just m ->
                    let
                        ( x, y ) =
                            m.current

                        grown =
                            { m | current = ( x + dx, y + dy ), moved = True }
                    in
                    -- 囲っている途中でも選択を更新する。何が入るかを
                    -- 手を離す前に見せたい。
                    ( { model | marquee = Just grown, selected = markedBy model grown }
                    , Cmd.none
                    )

        MarqueeEnd ->
            case model.marquee of
                Nothing ->
                    ( model, Cmd.none )

                Just m ->
                    if m.moved then
                        ( { model | marquee = Nothing }, Cmd.none )

                    else
                        -- 囲まずに離したなら「何もないところを押した」。
                        ( { model | marquee = Nothing, selected = m.base }, Cmd.none )

        ResizeStart id ->
            case Scene.boxOf (sceneOf model) id of
                Just box ->
                    ( { model
                        | resizing =
                            Just
                                { id = id
                                , left = box.minX
                                , top = box.minY
                                , width = box.maxX - box.minX
                                , height = box.maxY - box.minY
                                , moved = False
                                , docBefore = model.doc
                                }
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        ResizeMove dx dy ->
            case model.resizing of
                Nothing ->
                    ( model, Cmd.none )

                Just r ->
                    let
                        started =
                            if r.moved then
                                model

                            else
                                { model
                                    | past = r.docBefore :: model.past
                                    , future = []
                                    , lastEdit = OtherEdit
                                }

                        doc =
                            started.doc

                        -- 目分量で「だいたい同じ」にすると、並べたときに数ピクセル
                        -- ずれる。近い寸法の図形があればそれに合わせる。
                        ( width, height ) =
                            snapSize doc.snap
                                (sceneOf started)
                                r.id
                                ( max minResize (r.width + dx)
                                , max minResize (r.height + dy)
                                )

                        -- 左上を固定するには、中心を幅・高さの半分だけずらす。
                        withCenter =
                            { doc
                                | layout =
                                    Dict.insert r.id
                                        ( r.left + width / 2, r.top + height / 2 )
                                        doc.layout
                            }
                    in
                    ( setDsl (DslEdit.setNodeSize r.id (Just ( width, height )) doc.dsl)
                        { started
                            | doc = withCenter
                            , resizing = Just { r | width = width, height = height, moved = True }
                        }
                    , Cmd.none
                    )

        ResizeEnd ->
            ( { model | resizing = Nothing }, persist (encodeDoc model.doc) )

        SetKind value ->
            ( editProps (\p -> { p | kind = value }) model, Cmd.none )

        SetLabel value ->
            ( editProps (\p -> { p | label = value }) model, Cmd.none )

        SetColor value ->
            ( editProps (\p -> { p | color = value }) model, Cmd.none )

        SetFill value ->
            ( editProps (\p -> { p | fill = value }) model, Cmd.none )

        SetWeight value ->
            -- 空の選択肢は「既定に戻す」。行から w= ごと消える。
            ( editProps (\p -> { p | weight = String.toFloat value }) model, Cmd.none )

        SetLink value ->
            ( editProps (\p -> { p | link = String.toFloat value }) model, Cmd.none )

        SetShape value ->
            ( editProps (\p -> { p | shape = value }) model, Cmd.none )

        SetAt value ->
            ( editProps (\p -> { p | at = value }) model, Cmd.none )

        SetDir value ->
            ( editProps (\p -> { p | dir = value }) model, Cmd.none )

        SetOn value ->
            -- 空の選択肢は「囲いの所属に任せる」。行から on= ごと消える。
            ( editProps (\p -> { p | on = value }) model, Cmd.none )

        SetMount value ->
            ( editProps (\p -> { p | mount = value }) model, Cmd.none )

        SetRot value ->
            -- 空の選択肢は「自動に戻す」。行から rot= ごと消える。
            ( editProps (\p -> { p | rot = String.toFloat value }) model, Cmd.none )

        BeginLabelEdit id ->
            case nodeById model id of
                Nothing ->
                    ( model, Cmd.none )

                Just node ->
                    ( { model | editing = Just { id = id, text = node.label } }
                    , Task.attempt (\_ -> NoOp) (Browser.Dom.focus Canvas.labelEditId)
                    )

        LabelEditInput value ->
            ( { model | editing = Maybe.map (\e -> { e | text = value }) model.editing }
            , Cmd.none
            )

        CommitLabelEdit ->
            case model.editing of
                Nothing ->
                    ( model, Cmd.none )

                Just editing ->
                    ( setLabelOf editing.id editing.text { model | editing = Nothing }
                    , Cmd.none
                    )

        CancelLabelEdit ->
            ( { model | editing = Nothing }, Cmd.none )

        SelectEdge edge ->
            -- ノードと接続は同時に選ばない。プロパティ欄は一つしかないので、
            -- 両方選べるとどちらを直しているのか分からなくなる。
            ( { model | selectedEdge = Just edge, selected = [], editing = Nothing }
            , Cmd.none
            )

        SetEdgeFromLabel value ->
            ( editEdge (\e -> { e | fromLabel = value }) model, Cmd.none )

        SetEdgeToLabel value ->
            ( editEdge (\e -> { e | toLabel = value }) model, Cmd.none )

        SetEdgeMidLabel value ->
            ( editEdge (\e -> { e | label = value }) model, Cmd.none )

        DragMove dx dy shiftNow ->
            case model.drag of
                Nothing ->
                    ( model, Cmd.none )

                Just d ->
                    let
                        -- Shift はつかむ前でもつかんだ後でもよい。押された瞬間に
                        -- 一度だけ引き剥がし、以降は普通のドラッグに戻る。
                        tearingOff =
                            shiftNow && not d.torn

                        pinned =
                            if d.moved then
                                model

                            else
                                pinTargets d
                                    { model
                                        | past = d.docBefore :: model.past
                                        , future = []
                                        , lastEdit = MoveEdit
                                    }

                        started =
                            if tearingOff then
                                leaveGroups d.targets pinned

                            else
                                pinned

                        doc =
                            started.doc

                        move ( x, y ) =
                            ( if d.lockedAxis == Just XAxis then
                                x

                              else
                                clamp 40 (Scene.canvasWidth - 40) (x + dx)
                            , if d.lockedAxis == Just YAxis then
                                y

                              else
                                clamp 40 (Scene.canvasHeight - 40) (y + dy)
                            )
                    in
                    ( { started
                        | doc =
                            { doc
                                | layout =
                                    List.foldl
                                        (\id acc -> Dict.update id (Maybe.map move) acc)
                                        doc.layout
                                        d.targets
                            }
                        , drag = Just { d | moved = True, torn = d.torn || tearingOff }
                      }
                    , Cmd.none
                    )

        DragEnd ->
            case model.drag of
                Nothing ->
                    ( model, Cmd.none )

                Just d ->
                    if not d.moved then
                        -- つかんだだけで動かさなかったなら選択。
                        ( { model | drag = Nothing, selected = clickSelect d model.selected }
                        , Cmd.none
                        )

                    else
                        let
                            doc =
                                model.doc

                            newLayout =
                                if doc.snap then
                                    List.foldl
                                        (\id acc -> Dict.update id (Maybe.map snapPoint) acc)
                                        doc.layout
                                        d.targets

                                else
                                    doc.layout

                            newDoc =
                                { doc | layout = newLayout }

                            settled =
                                dropIntoGroups d { model | drag = Nothing, doc = newDoc }
                        in
                        ( settled
                        , persist (encodeDoc settled.doc)
                        )

        ToggleSnap value ->
            let
                m =
                    pushHistory OtherEdit model

                doc =
                    m.doc
            in
            ( { m | doc = { doc | snap = value } }, Cmd.none )

        NewDoc ->
            -- 白紙に戻す。undo で戻せるので確認は取らない。URL の #d=... も
            -- 落とさないと、リロードで消したはずの図が戻ってくる。
            let
                m =
                    restoreDoc
                        { emptyDoc | snap = model.doc.snap }
                        (pushHistory OtherEdit model)
            in
            ( { m | selected = [], selectedEdge = Nothing, editing = Nothing }
            , clearHash ()
            )

        ToggleEditor ->
            ( { model | showEditor = not model.showEditor }, Cmd.none )

        ToggleProps ->
            ( { model | showProps = not model.showProps }, Cmd.none )

        ResetLayout ->
            let
                m =
                    pushHistory OtherEdit model

                doc =
                    m.doc

                ( m2, cmd ) =
                    withNotice "自動配置に戻したよ" m
            in
            ( { m2 | doc = { doc | layout = Dict.empty } }, cmd )

        Undo ->
            case model.past of
                [] ->
                    ( model, Cmd.none )

                prev :: rest ->
                    ( restoreDoc prev
                        { model
                            | past = rest
                            , future = model.doc :: model.future
                            , lastEdit = OtherEdit
                        }
                    , Cmd.none
                    )

        Redo ->
            case model.future of
                [] ->
                    ( model, Cmd.none )

                next :: rest ->
                    ( restoreDoc next
                        { model
                            | past = model.doc :: model.past
                            , future = rest
                            , lastEdit = OtherEdit
                        }
                    , Cmd.none
                    )

        SaveJson ->
            ( model, Download.string "network-diagram.json" "application/json" (encodeDoc model.doc) )

        LoadJsonRequested ->
            ( model, Select.file [ "application/json" ] JsonFileSelected )

        JsonFileSelected file ->
            ( model, Task.perform JsonLoaded (File.toString file) )

        JsonLoaded content ->
            case JD.decodeString docDecoder content of
                Ok doc ->
                    ( restoreDoc doc (pushHistory OtherEdit model), Cmd.none )

                Err _ ->
                    withNotice "JSON の読み込みに失敗した…形式を確認してね" model

        FilesDropped x y files ->
            -- 受けるのは画像だけ、一度に 1 枚。まとめて落とされても重なった
            -- 場所に散らばるだけなので、置く位置は都度選んでもらう。
            case List.filter isImageFile files of
                file :: _ ->
                    ( model
                    , Task.perform
                        (ImageDropped x y (baseName (File.name file)))
                        (File.toUrl file)
                    )

                [] ->
                    withNotice "置けるのは画像だけ（SVGや PNG など）" model

        ImageDropped x y name dataUrl ->
            ( placeImage x y name dataUrl model, Cmd.none )

        ImagePasted image ->
            -- 中身が空なら、URL を貼られて取りに行って失敗したとき。
            if image.dataUrl == "" then
                withNotice "その URL からは画像を取り込めなかった" model

            else
                -- 貼り付けには「ここ」がないので、決め打ちの場所に置いて選択状態にする。
                let
                    ( x, y ) =
                        freeSpot model.doc.layout pasteSpot
                in
                ( placeImage x y (baseName image.name) image.dataUrl model, Cmd.none )

        ExportSvgClicked mode ->
            let
                message =
                    if mode == "download" then
                        "SVG をダウンロードしたよ"

                    else
                        "SVG をクリップボードにコピーしたよ"

                ( m, cmd ) =
                    withNotice message model
            in
            ( m, Cmd.batch [ exportSvg mode, cmd ] )

        ShareClicked ->
            let
                ( m, cmd ) =
                    withNotice "共有 URL をクリップボードにコピーしたよ" model
            in
            ( m, Cmd.batch [ shareUrl (encodeDoc model.doc), cmd ] )

        ClearNotice ->
            ( { model | notice = Nothing }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


sceneOf : Model -> Scene.Scene
sceneOf model =
    Scene.build model.doc.layout model.graph


existingIds : Model -> Set String
existingIds model =
    Set.fromList (List.map .id model.graph.nodes)


isGroup : Model -> String -> Bool
isGroup model id =
    model.graph.nodes
        |> List.any (\n -> n.id == id && Shape.styleFor n.kind == Shape.GroupStyle)


isPort : Model -> String -> Bool
isPort model id =
    model.graph.nodes
        |> List.any (\n -> n.id == id && Shape.styleFor n.kind == Shape.PortStyle)


{-| 囲いは中身ごと消すと失うものが大きいので、枠だけ外す。
-}
removeOne : Model -> String -> String -> String
removeOne model id source =
    if isGroup model id then
        DslEdit.removeGroupWrapper id source

    else
        DslEdit.removeNode id source


{-| 自動配置のままのノードを、動かし始めた瞬間の位置で layout に固定する。
-}
pinTargets : Drag -> Model -> Model
pinTargets d model =
    let
        scene =
            sceneOf model

        doc =
            model.doc

        pinned =
            List.foldl
                (\id acc ->
                    case Dict.get id scene.placements of
                        Just p ->
                            Dict.insert id p.pos acc

                        Nothing ->
                            acc
                )
                doc.layout
                d.targets
    in
    { model | doc = { doc | layout = pinned } }


{-| なぞり終えた場所にノードを置く。中心を矩形の真ん中に取り、layout へ
直接固定する――固定しないと自動配置に流されて、置いた場所から動いてしまう。
-}
placeNode : Canvas.Drawing -> Model -> Model
placeNode d model =
    if d.kind == "group" then
        placeGroup d model

    else
        placeShape d model


{-| 囲いは「置く」より「囲う」——なぞった矩形に重なったものがそのまま中身に
なる。大きさは中身から導かれるので、中身が決まらないと果も決まらない。
-}
placeGroup : Canvas.Drawing -> Model -> Model
placeGroup d model =
    let
        members =
            Scene.idsWithin (sceneOf model) d.from d.to
                |> List.filter (canGroup model)

        ( newId, m ) =
            groupUp members model

        ( x1, y1 ) =
            d.from

        ( x2, y2 ) =
            d.to

        doc =
            m.doc
    in
    -- 中身が空のときだけこの座標が使われる。中身があれば無視される。
    { m
        | doc =
            { doc
                | layout =
                    Dict.insert newId
                        ( (x1 + x2) / 2, (y1 + y2) / 2 )
                        doc.layout
            }
    }


{-| 選んだものを新しい囲いに入れる。中身が空でも囲いは作る——
先に枠だけ置いて、あとから中身を入れたいこともある。
-}
groupUp : List String -> Model -> ( String, Model )
groupUp members model =
    let
        newId =
            DslEdit.uniqueId "group" (existingIds model)

        newDsl =
            DslEdit.addGroup { id = newId, label = "", members = members } model.doc.dsl

        m =
            setDsl newDsl (pushHistory OtherEdit model)
    in
    ( newId, { m | selected = [ newId ] } )


{-| 囲いに入れられるか。囲い自身は入れ子未対応なので除く。すでにどこかの
囲いにいるものも、二重に括ると DSL が壊れるので除く。
-}
canGroup : Model -> String -> Bool
canGroup model id =
    List.any
        (\n ->
            n.id
                == id
                && n.group
                == ""
                && Shape.styleFor n.kind
                /= Shape.GroupStyle
        )
        model.graph.nodes


{-| 落とされたのが画像か。ここで弾いておかないと、PDF でも zip でも
中身の出ない箱が図に増えてしまう。
-}
isImageFile : File -> Bool
isImageFile file =
    String.startsWith "image/" (File.mime file)


{-| ファイル名から拡張子を落として名前にする。拡張子がなければそのまま。
-}
baseName : String -> String
baseName name =
    case List.reverse (String.split "." name) of
        _ :: rest ->
            if List.isEmpty rest then
                name

            else
                String.join "." (List.reverse rest)

        [] ->
            name


{-| 貼り付けた画像を置く場所。ドロップと違って「ここ」がないので、
最初に目に入る左上寄りに出す。
-}
pasteSpot : Point
pasteSpot =
    ( 240, 160 )


{-| その場所に既に何かがいるなら斜めにずらす。続けて貼ったときに
完全に重なって、下の 1 枚が見えなくなるのを避けるため。
-}
freeSpot : Dict String Point -> Point -> Point
freeSpot layout spot =
    if List.member spot (Dict.values layout) then
        freeSpot layout (Tuple.mapBoth ((+) 24) ((+) 24) spot)

    else
        spot


{-| 落とされた画像を、落とされた場所に置く。中身は DSL には重すぎるので
assets に入れ、テキストには image の 1 行だけを足す。
-}
placeImage : Float -> Float -> String -> String -> Model -> Model
placeImage x y name dataUrl model =
    let
        newId =
            DslEdit.uniqueId "image" (existingIds model)

        newDsl =
            DslEdit.addNode
                { kind = "image"
                , id = newId
                , label = name
                , size = Nothing
                }
                model.doc.dsl

        m =
            setDsl newDsl (pushHistory OtherEdit model)

        doc =
            m.doc
    in
    { m
        | selected = [ newId ]
        , doc =
            { doc
                | layout =
                    Dict.insert newId
                        (if doc.snap then
                            snapPoint ( x, y )

                         else
                            ( x, y )
                        )
                        doc.layout
                , assets = Dict.insert newId dataUrl doc.assets
            }
    }


placeShape : Canvas.Drawing -> Model -> Model
placeShape d model =
    let
        ( x1, y1 ) =
            d.from

        ( x2, y2 ) =
            d.to

        newId =
            DslEdit.uniqueId d.kind (existingIds model)

        newDsl =
            DslEdit.addNode
                { kind = d.kind
                , id = newId
                , label = ""
                , size = Shape.sizeFromDrag d.kind d.from d.to
                }
                model.doc.dsl

        m =
            setDsl newDsl (pushHistory OtherEdit model)

        doc =
            m.doc

        center =
            ( (x1 + x2) / 2, (y1 + y2) / 2 )
    in
    { m
        | selected = [ newId ]
        , doc =
            { doc
                | layout =
                    Dict.insert newId
                        (if doc.snap then
                            snapPoint center

                         else
                            center
                        )
                        doc.layout
            }
    }


{-| Shift を押している間に囲いの中で離したものを、その囲いの中身にする。

Shift は「所属を編集する」合図。押した瞬間に一度引き剥がし、離した先が
囲いの中ならそこへ入る。外なら無所属のまま。Shift なしはただの移動で、
囲いの上を通っても何も起きない——うっかり入る事故をなくすため。

判定は離した時点の箱で一度に取る。1 つ入れるたびに囲いが広がるので、
順に見ていくと隣にいただけのものまで巻き込む。

-}
dropIntoGroups : Drag -> Model -> Model
dropIntoGroups d model =
    if isGroup model d.nodeId || not d.torn then
        -- 囲いをつかんだときは中身ごと動かしているだけ。Shift なしも同じく、
        -- 位置だけが変わって所属はそのまま。
        model

    else
        let
            scene =
                sceneOf model

            -- ポートは四角や雲にも付くので、囲いだけでなく覆っている図形を見る。
            -- 口は自分で位置を持てないから、落とした場所は「どの辺に寄せるか」
            -- として拾う——そうしないとドラッグの細かい位置が捨てられる。
            hostFor id spot =
                if isPort model id then
                    portHostAt model scene id spot
                        |> Maybe.map
                            (\( host, intoGroup ) ->
                                { id = host
                                , intoGroup = intoGroup
                                , side =
                                    Scene.boxOf scene host
                                        |> Maybe.map (\b -> nearestSide b spot)
                                        |> Maybe.withDefault ""
                                }
                            )

                else
                    groupAt scene spot
                        |> Maybe.map
                            (\gid -> { id = gid, intoGroup = True, side = "" })

            landing id =
                if groupOf model id /= "" then
                    Nothing

                else
                    Dict.get id model.doc.layout
                        |> Maybe.andThen (hostFor id)
                        |> Maybe.map (\host -> ( id, host ))

            arrivals =
                List.filterMap landing d.targets

            -- 囲いは { } の中へ行を移し、四角は on= で名指しする。
            -- at= を触るのはポートのときだけ——セグメントの at= は
            -- 名前の置き場所で、意味が違う。
            settle ( id, host ) acc =
                let
                    moved =
                        if host.intoGroup then
                            setDsl (DslEdit.moveIntoGroup id (Just host.id) acc.doc.dsl) acc

                        else
                            setDsl (DslEdit.setNodeOn id host.id acc.doc.dsl) acc
                in
                if isPort model id then
                    setDsl (DslEdit.setNodeAt id host.side moved.doc.dsl) moved

                else
                    moved
        in
        List.foldl settle model arrivals


{-| 選択中のものを前面または背面へ。選んだ順に処理するので、
複数選んでいても互いの前後は保たれる。
-}
restackSelected : (String -> String -> String) -> Model -> Model
restackSelected move model =
    case model.selected of
        [] ->
            model

        ids ->
            List.foldl
                (\id acc -> setDsl (move id acc.doc.dsl) acc)
                (pushHistory OtherEdit model)
                ids


{-| 動かしても図が変わらない軸。

線分のセグメントは伸びる向きの両端をぶら下がるものから毎回導出するので、
その向きに動かしても見た目が変わらない。寸法を書いて箱にしたものは
自分で形を持っているので、どちらにも動かせる。

-}
lockedAxisOf : Scene.Scene -> String -> Maybe Axis
lockedAxisOf scene id =
    case Dict.get id scene.bars of
        Just bar ->
            if bar.boxed then
                Nothing

            else if bar.vertical then
                Just YAxis

            else
                Just XAxis

        Nothing ->
            Nothing


{-| 親から引き剥がす。囲いの中身なら外へ出し、四角に付いたポートなら
on= を外す。どちらも属していなければそのまま。

ポートは親がいる間位置を親の辺から取るので、ここで外しておかないと
ドラッグしても手元についてこない。

-}
leaveGroups : List String -> Model -> Model
leaveGroups ids model =
    List.foldl
        (\id acc ->
            let
                left =
                    if groupOf acc id /= "" then
                        setDsl (DslEdit.moveIntoGroup id Nothing acc.doc.dsl) acc

                    else
                        acc
            in
            if onOf left id /= "" then
                setDsl (DslEdit.setNodeOn id "" left.doc.dsl) left

            else
                left
        )
        model
        ids


{-| その点を含む囲い。重なっていれば最初の 1 つ。
-}
groupAt : Scene.Scene -> Point -> Maybe String
groupAt scene ( x, y ) =
    Dict.toList scene.groups
        |> List.filter
            (\( _, b ) ->
                x >= b.left && x <= b.right && y >= b.top && y <= b.bottom
            )
        |> List.head
        |> Maybe.map Tuple.first


groupOf : Model -> String -> String
groupOf model id =
    model.graph.nodes
        |> List.filter (\n -> n.id == id)
        |> List.head
        |> Maybe.map .group
        |> Maybe.withDefault ""


{-| ポートが名指ししている相手。名指ししていなければ空。
-}
onOf : Model -> String -> String
onOf model id =
    model.graph.nodes
        |> List.filter (\n -> n.id == id)
        |> List.head
        |> Maybe.map .on
        |> Maybe.withDefault ""


{-| 口を乗せられる種別か。アイコンは形が固定で、口を並べるために
広げると絵が歪むので除く。
-}
canHostPort : String -> Bool
canHostPort kind =
    case Shape.styleFor kind of
        Shape.BoxStyle ->
            True

        Shape.CloudStyle ->
            True

        Shape.GroupStyle ->
            True

        _ ->
            False


{-| 落とした点から一番近い辺。下辺は既定なので空を返し、行に at= を
書かずに済ませる。

図形の真ん中に落としてもどれかの辺には寄る——口は必ず辺に乗るものだから、
「どこにも寄らない」という答えはない。

-}
nearestSide : Scene.Box -> Point -> String
nearestSide box ( x, y ) =
    [ ( "t", y - box.minY )
    , ( "", box.maxY - y )
    , ( "l", x - box.minX )
    , ( "r", box.maxX - x )
    ]
        |> List.sortBy Tuple.second
        |> List.head
        |> Maybe.map Tuple.first
        |> Maybe.withDefault ""


{-| その点を覆っている、口を乗せられる図形。囲いより内側のものを先に見る
——囲いの中の四角に落としたなら、囲いではなく四角に付けたいはず。
-}
portHostAt : Model -> Scene.Scene -> String -> Point -> Maybe ( String, Bool )
portHostAt model scene self ( x, y ) =
    let
        covering =
            model.graph.nodes
                |> List.filter (\n -> n.id /= self && canHostPort n.kind)
                |> List.filterMap
                    (\n ->
                        Scene.boxOf scene n.id
                            |> Maybe.andThen
                                (\b ->
                                    if x >= b.minX && x <= b.maxX && y >= b.minY && y <= b.maxY then
                                        Just ( n.id, Shape.styleFor n.kind == Shape.GroupStyle )

                                    else
                                        Nothing
                                )
                    )
    in
    case List.filter (\( _, isGroupHost ) -> not isGroupHost) covering of
        inner :: _ ->
            Just inner

        [] ->
            List.head covering


{-| 一緒に動かすもの。選択中のものをつかんだら選択中を全部、
そうでなければつかんだものだけ。中身のある囲いは位置を中身から
導いているので、囲いをつかんだら中身に置き換える。
-}
dragTargets : Model -> String -> List String
dragTargets model nodeId =
    let
        scene =
            sceneOf model

        membersOf id =
            List.filterMap
                (\n ->
                    if n.group == id then
                        Just n.id

                    else
                        Nothing
                )
                model.graph.nodes

        expand id =
            if Dict.member id scene.groups then
                case membersOf id of
                    -- 中身が空なら囲い自身が座標を持っている。置き換えると
                    -- 動かす先がゼロ個になって、つかめるのに動かなくなる。
                    [] ->
                        [ id ]

                    members ->
                        members

            else
                [ id ]

        picked =
            if List.member nodeId model.selected then
                model.selected

            else
                [ nodeId ]
    in
    dedupe (List.concatMap expand picked)


{-| 囲った範囲に入ったもの。Shift のときは元の選択に足す。
-}
markedBy : Model -> Marquee -> List String
markedBy model m =
    dedupe (m.base ++ Scene.idsWithin (sceneOf model) m.origin m.current)


{-| 順番を保ったまま重複を落とす。囲いとその中身を両方選んだときに
同じものを二重に動かさないため。
-}
dedupe : List String -> List String
dedupe ids =
    List.foldl
        (\id acc ->
            if List.member id acc then
                acc

            else
                acc ++ [ id ]
        )
        []
        ids


clickSelect : Drag -> List String -> List String
clickSelect d selected =
    if d.shift then
        if List.member d.nodeId selected then
            List.filter (\id -> id /= d.nodeId) selected

        else
            selected ++ [ d.nodeId ]

    else
        [ d.nodeId ]


{-| プロパティパネルの対象。複数選んでいるときは何も出さない。
-}
selectedNode : Model -> Maybe Dsl.Node
selectedNode model =
    case model.selected of
        [ id ] ->
            List.head (List.filter (\n -> n.id == id) model.graph.nodes)

        _ ->
            Nothing


{-| 今寸法が揃っている相手。吸い付いたことが見えないと、
揃ったのかたまたま近いだけなのか分からない。
-}
sizeMatchesOf : Model -> List String
sizeMatchesOf model =
    case model.resizing of
        Nothing ->
            []

        Just r ->
            sceneOf model
                |> .placements
                |> Dict.toList
                |> List.filterMap
                    (\( id, p ) ->
                        if id /= r.id && (sameSize (p.geom.halfWidth * 2) r.width || sameSize (p.geom.halfHeight * 2) r.height) then
                            Just id

                        else
                            Nothing
                    )


sameSize : Float -> Float -> Bool
sameSize a b =
    abs (a - b) < 0.5


{-| 寸法がこの距離まで近づいたら同じ値にする。広すぎると意図した
微調整ができなくなり、狭すぎると拾えない。
-}
sizeSnapDistance : Float
sizeSnapDistance =
    8


{-| 他の図形と同じ幅・高さに吸い付かせる。幅と高さは別々に見る——
「幅だけ揃えたい」ことが普通にある。

グリッド吸着を切っているときはこちらも切る。吸着を切るのは
「目分量で置きたい」ときだから。

-}
snapSize : Bool -> Scene.Scene -> String -> ( Float, Float ) -> ( Float, Float )
snapSize enabled scene id ( width, height ) =
    if not enabled then
        ( width, height )

    else
        let
            others =
                scene.placements
                    |> Dict.toList
                    |> List.filterMap
                        (\( otherId, p ) ->
                            if otherId == id then
                                Nothing

                            else
                                Just ( p.geom.halfWidth * 2, p.geom.halfHeight * 2 )
                        )
        in
        ( Scene.nearestWithin sizeSnapDistance (List.map Tuple.first others) width
        , Scene.nearestWithin sizeSnapDistance (List.map Tuple.second others) height
        )


{-| 図の上でダブルクリックされたノード。選択とは別に引くのは、
選ばずに直接ラベルを書き換えられるようにするため。
-}
nodeById : Model -> String -> Maybe Dsl.Node
nodeById model id =
    List.head (List.filter (\n -> n.id == id) model.graph.nodes)


{-| ラベルだけを書き戻す。他の項目は元の行からそのまま引き継ぐ。
-}
setLabelOf : String -> String -> Model -> Model
setLabelOf id text model =
    case nodeById model id of
        Nothing ->
            model

        Just node ->
            setDsl
                (DslEdit.setNodeProps id
                    { kind = node.kind
                    , label = text
                    , color = node.color
                    , weight = node.weight
                    , link = node.link
                    , shape = node.shape
                    , at = node.at
                    , dir = node.dir
                    , rot = node.rot
                    , fill = node.fill
                    , on = node.on
                    , mount = node.mount
                    }
                    model.doc.dsl
                )
                (pushHistory PropEdit model)


{-| 選んでいる接続の注記を 1 項目だけ差し替える。手元の selectedEdge も
同時に更新する——これが入力欄の表示値になる。
-}
editEdge : (Dsl.Edge -> Dsl.Edge) -> Model -> Model
editEdge change model =
    case model.selectedEdge of
        Nothing ->
            model

        Just edge ->
            let
                next =
                    change edge
            in
            setDsl
                (DslEdit.setEdgeLabels edge.from
                    edge.to
                    { fromLabel = next.fromLabel
                    , toLabel = next.toLabel
                    , label = next.label
                    }
                    model.doc.dsl
                )
                (pushHistory PropEdit { model | selectedEdge = Just next })


{-| 選択中のノードのプロパティを 1 項目だけ差し替える。
-}
editProps : (DslEdit.Props -> DslEdit.Props) -> Model -> Model
editProps change model =
    case selectedNode model of
        Nothing ->
            model

        Just node ->
            let
                props =
                    change
                        { kind = node.kind
                        , label = node.label
                        , color = node.color
                        , weight = node.weight
                        , link = node.link
                        , shape = node.shape
                        , at = node.at
                        , dir = node.dir
                        , rot = node.rot
                        , fill = node.fill
                        , on = node.on
                        , mount = node.mount
                        }
            in
            setDsl (DslEdit.setNodeProps node.id props model.doc.dsl)
                (pushHistory PropEdit model)


withNotice : String -> Model -> ( Model, Cmd Msg )
withNotice message model =
    ( { model | notice = Just message }
    , Task.perform (\_ -> ClearNotice) (Process.sleep 2500)
    )


{-| 連続する同種の細かい編集（テキスト入力、プロパティの打ち直し）は
1 手にまとめる。1 文字ごとに undo が刻まれると使いものにならない。
-}
pushHistory : EditKind -> Model -> Model
pushHistory kind model =
    if model.lastEdit == kind && (kind == TextEdit || kind == PropEdit) then
        model

    else
        { model | past = model.doc :: model.past, future = [], lastEdit = kind }


setDsl : String -> Model -> Model
setDsl textValue model =
    let
        doc =
            model.doc

        newDoc =
            { doc | dsl = textValue }
    in
    case Dsl.parse textValue of
        Ok graph ->
            let
                ids =
                    Set.fromList (List.map .id graph.nodes)
            in
            { model
                | doc = newDoc
                , graph = graph
                , errors = []

                -- 消えたノードを選んだままにしない。存在しない ID を相手に
                -- 接続を作ると、その場でパースエラーになってしまう。
                , selected = List.filter (\id -> Set.member id ids) model.selected
            }

        Err errors ->
            -- エラー中は直前の正常なグラフを描き続ける
            { model | doc = newDoc, errors = errors }


restoreDoc : Doc -> Model -> Model
restoreDoc doc model =
    case Dsl.parse doc.dsl of
        Ok graph ->
            { model | doc = doc, graph = graph, errors = [] }

        Err errors ->
            { model | doc = doc, errors = errors }


snapPoint : Point -> Point
snapPoint ( x, y ) =
    ( toFloat (round (x / gridSize)) * gridSize
    , toFloat (round (y / gridSize)) * gridSize
    )



-- CODEC


encodeDoc : Doc -> String
encodeDoc doc =
    JE.encode 0 <|
        JE.object
            [ ( "version", JE.int 1 )
            , ( "dsl", JE.string doc.dsl )
            , ( "layout"
              , JE.dict identity (\( x, y ) -> JE.list JE.float [ x, y ]) doc.layout
              )
            , ( "snap", JE.bool doc.snap )
            , ( "assets", JE.dict identity JE.string doc.assets )
            ]


{-| assets は後から加わったので、ないファイルもそのまま読めるようにする。
-}
docDecoder : JD.Decoder Doc
docDecoder =
    JD.map4 Doc
        (JD.field "dsl" JD.string)
        (JD.oneOf [ JD.field "layout" (JD.dict pointDecoder), JD.succeed Dict.empty ])
        (JD.oneOf [ JD.field "snap" JD.bool, JD.succeed True ])
        (JD.oneOf [ JD.field "assets" (JD.dict JD.string), JD.succeed Dict.empty ])


pointDecoder : JD.Decoder Point
pointDecoder =
    JD.list JD.float
        |> JD.andThen
            (\values ->
                case values of
                    [ x, y ] ->
                        JD.succeed ( x, y )

                    _ ->
                        JD.fail "座標は [x, y] 形式"
            )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ pointerSubs model
        , Browser.Events.onKeyDown keyDecoder
        , imagePasted ImagePasted
        ]


{-| ドラッグ中だけ document 全体の mousemove を拾う。位置は movement の
累積で追うので、SVG の座標系へ変換する必要がない。
-}
pointerSubs : Model -> Sub Msg
pointerSubs model =
    if model.drag /= Nothing then
        dragPointer

    else if model.resizing /= Nothing then
        pointerFor ResizeMove ResizeEnd

    else if model.connecting /= Nothing then
        pointerFor ConnectMove ConnectEnd

    else if model.drawing /= Nothing then
        pointerFor DrawMove DrawEnd

    else if model.marquee /= Nothing then
        pointerFor MarqueeMove MarqueeEnd

    else
        Sub.none


{-| ドラッグ中だけは Shift の今の状態も毎回拾う。つかむ前に押しても、
つかんでから押しても、同じように囲いから引き剥がせるように。
-}
dragPointer : Sub Msg
dragPointer =
    Sub.batch
        [ Browser.Events.onMouseMove
            (JD.map3 DragMove
                (JD.field "movementX" JD.float)
                (JD.field "movementY" JD.float)
                (JD.field "shiftKey" JD.bool)
            )
        , Browser.Events.onMouseUp (JD.succeed DragEnd)
        ]


pointerFor : (Float -> Float -> Msg) -> Msg -> Sub Msg
pointerFor onMove onEnd =
    Sub.batch
        [ Browser.Events.onMouseMove
            (JD.map2 onMove
                (JD.field "movementX" JD.float)
                (JD.field "movementY" JD.float)
            )
        , Browser.Events.onMouseUp (JD.succeed onEnd)
        ]


keyDecoder : JD.Decoder Msg
keyDecoder =
    JD.map5 chooseKey
        (JD.field "key" JD.string)
        (JD.field "ctrlKey" JD.bool)
        (JD.field "metaKey" JD.bool)
        (JD.field "shiftKey" JD.bool)
        (JD.oneOf [ JD.at [ "target", "tagName" ] JD.string, JD.succeed "" ])


{-| 入力欄に文字を打っている最中は、図のショートカットを割り込ませない。
Delete も Ctrl+Z もその欄のものとして扱う。
-}
chooseKey : String -> Bool -> Bool -> Bool -> String -> Msg
chooseKey key ctrl meta shift tagName =
    let
        mod =
            ctrl || meta
    in
    if List.member tagName [ "TEXTAREA", "INPUT", "SELECT" ] then
        NoOp

    else if mod && (key == "z" || key == "Z") then
        if shift then
            Redo

        else
            Undo

    else if mod && (key == "y" || key == "Y") then
        Redo

    else if key == "Delete" || key == "Backspace" then
        DeleteSelected

    else if key == "Escape" then
        ClearSelection

    else
        NoOp



-- VIEW


view : Model -> Html Msg
view model =
    div [ HA.class "app" ]
        [ viewToolbar model
        , viewPalette model
        , div [ HA.class "main" ]
            [ viewEditorSide model
            , div [ HA.class "canvas-pane" ]
                [ Canvas.view
                    { onDragStart = DragStart
                    , onMarqueeStart = MarqueeStart
                    , onConnectStart = ConnectStart
                    , onResizeStart = ResizeStart
                    , onFilesDrop = FilesDropped
                    , onDragOver = NoOp
                    , onHover = HoverNode
                    , onLabelEdit = BeginLabelEdit
                    , onLabelInput = LabelEditInput
                    , onLabelCommit = CommitLabelEdit
                    , onLabelCancel = CancelLabelEdit
                    , editing = model.editing
                    , onEdgeSelect = SelectEdge
                    , sizeMatches = sizeMatchesOf model
                    , selectedEdge = Maybe.map (\e -> ( e.from, e.to )) model.selectedEdge
                    , dragging = Maybe.map .nodeId model.drag
                    , connecting = model.connecting
                    , marquee = Maybe.map (\m -> ( m.origin, m.current )) model.marquee
                    , drawing = model.drawing
                    , placing = model.tool /= Nothing
                    , selected = model.selected
                    , scene = sceneOf model
                    , graph = model.graph
                    , assets = model.doc.assets
                    }
                ]
            , viewPropsSide model
            ]
        , viewNotice model.notice
        ]


paletteKinds : List ( String, String )
paletteKinds =
    [ ( "box", "四角" )
    , ( "cloud", "雲" )
    , ( "segment", "セグメント" )
    , ( "group", "囲い" )
    , ( "port", "ポート" )
    , ( "router", "ルーター" )
    , ( "switch", "スイッチ" )
    , ( "firewall", "FW" )
    , ( "server", "サーバー" )
    , ( "pc", "PC" )
    , ( "storage", "ストレージ" )
    ]


viewPalette : Model -> Html Msg
viewPalette model =
    div [ HA.class "palette" ]
        (span [ HA.class "palette-label" ] [ text "描く" ]
            :: List.map (viewToolChip model.tool) paletteKinds
            ++ [ div [ HA.class "spacer" ] [], viewPaletteStatus model ]
        )


{-| チップはボタンではなくモードのトグル。押しただけでは何も増えない。
-}
viewToolChip : Maybe String -> ( String, String ) -> Html Msg
viewToolChip tool ( kind, name ) =
    button
        [ HA.class "chip"
        , HA.classList [ ( "active", tool == Just kind ) ]
        , HE.onClick (SelectTool kind)
        ]
        [ text name ]


viewPaletteStatus : Model -> Html Msg
viewPaletteStatus model =
    case model.tool of
        Just "group" ->
            span [ HA.class "hint" ]
                [ text "囲いを作る中。囲みたいものをドラッグでなぞる。Esc でやめる" ]

        Just kind ->
            span [ HA.class "hint" ]
                [ text (kindLabel kind ++ " を配置中。キャンバスをドラッグかクリック。Esc でやめる") ]

        Nothing ->
            viewSelectionActions model


kindLabel : String -> String
kindLabel kind =
    paletteKinds
        |> List.filter (\( k, _ ) -> k == kind)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault kind


viewSelectionActions : Model -> Html Msg
viewSelectionActions model =
    case model.selected of
        [] ->
            span [ HA.class "hint" ]
                [ text "背景をドラッグで範囲選択。Shift+クリックで足し引き、Shift+ドラッグで囲いの出し入れ" ]

        [ one ] ->
            span [ HA.class "actions" ]
                [ span [ HA.class "sel" ] [ text one ]
                , stackButtons
                , ungroupButton model [ one ]
                , button [ HE.onClick DeleteSelected ] [ text (deleteLabel model one) ]
                ]

        [ a, b ] ->
            span [ HA.class "actions" ]
                [ span [ HA.class "sel" ] [ text (a ++ " ～ " ++ b) ]
                , if DslEdit.hasEdge a b model.doc.dsl then
                    button [ HE.onClick DisconnectSelected ] [ text "切断" ]

                  else
                    button [ HE.onClick ConnectSelected ] [ text "接続" ]
                , groupButton model [ a, b ]
                , stackButtons
                , ungroupButton model [ a, b ]
                , button [ HE.onClick DeleteSelected ] [ text "削除" ]
                ]

        ids ->
            span [ HA.class "actions" ]
                [ span [ HA.class "sel" ] [ text (String.fromInt (List.length ids) ++ " 件選択") ]
                , groupButton model ids
                , stackButtons
                , ungroupButton model ids
                , button [ HE.onClick DeleteSelected ] [ text "まとめて削除" ]
                , span [ HA.class "hint" ] [ text "どれかをつかむとまとめて動く" ]
                ]


deleteLabel : Model -> String -> String
deleteLabel model id =
    if isGroup model id then
        "囲いを外す"

    else
        "削除"


propColors : List ( String, String )
propColors =
    [ ( "", "なし" )
    , ( "blue", "青" )
    , ( "green", "緑" )
    , ( "red", "赤" )
    , ( "orange", "橙" )
    , ( "purple", "紫" )
    , ( "teal", "青緑" )
    , ( "yellow", "黄" )
    , ( "pink", "桃" )
    , ( "gray", "灰" )
    ]


{-| 塗りの選択肢。線の色（propColors）と同じ名前でも塗りは薄く出る。
地として使う白・薄グレー・濃グレーを先頭に置く。
-}
propFills : List ( String, String )
propFills =
    [ ( "", "なし" )
    , ( "white", "白" )
    , ( "light", "薄グレー" )
    , ( "gray", "グレー" )
    , ( "dark", "濃グレー" )
    , ( "blue", "青" )
    , ( "green", "緑" )
    , ( "red", "赤" )
    , ( "orange", "橙" )
    , ( "purple", "紫" )
    , ( "teal", "青緑" )
    , ( "yellow", "黄" )
    , ( "pink", "桃" )
    ]


{-| 輪郭の太さ。セグメントを箱として使うときに「枠なし」が欲しいので
0 を入れてある。
-}
propWeights : List ( String, String )
propWeights =
    [ ( "", "既定" )
    , ( "0", "0 なし" )
    , ( "1", "1 とても細い" )
    , ( "2", "2 細い" )
    , ( "3", "3 標準" )
    , ( "5", "5 太い" )
    , ( "8", "8 とても太い" )
    , ( "12", "12 帯" )
    ]


{-| セグメントに落ちる線の太さ。線は消せないので 0 は入れない。
-}
propLinks : List ( String, String )
propLinks =
    [ ( "", "既定" )
    , ( "1", "1 とても細い" )
    , ( "2", "2 細い" )
    , ( "3", "3 標準" )
    , ( "5", "5 太い" )
    , ( "8", "8 とても太い" )
    , ( "12", "12 帯" )
    ]


{-| Maybe Float を select の値に直す。未指定は空文字列で「既定」に当たる。
-}
weightValue : Maybe Float -> String
weightValue weight =
    case weight of
        Just w ->
            if w == toFloat (round w) then
                String.fromInt (round w)

            else
                String.fromFloat w

        Nothing ->
            ""


{-| 接続を選んでいるときの欄。端の注記（IP やポート）と、線の中央に
置くラベルを直せる。
-}
viewEdgeProperties : Dsl.Edge -> Html Msg
viewEdgeProperties edge =
    div [ HA.class "props" ]
        [ propsHead (edge.from ++ " — " ++ edge.to)
        , label [ HA.class "field" ]
            [ span [] [ text (edge.from ++ " 側の注記") ]
            , input [ HA.value edge.fromLabel, HE.onInput SetEdgeFromLabel, HA.placeholder "10.0.0.1 など" ] []
            ]
        , label [ HA.class "field" ]
            [ span [] [ text (edge.to ++ " 側の注記") ]
            , input [ HA.value edge.toLabel, HE.onInput SetEdgeToLabel, HA.placeholder "10.0.0.2 など" ] []
            ]
        , label [ HA.class "field" ]
            [ span [] [ text "線のラベル" ]
            , input [ HA.value edge.label, HE.onInput SetEdgeMidLabel, HA.placeholder "1G など" ] []
            ]
        , p [ HA.class "props-hint" ]
            [ text "端の注記はその機器側に、線のラベルは真ん中に出る。Delete で切断、Esc で選択解除。" ]
        ]


viewProperties : Model -> Html Msg
viewProperties model =
    case model.selectedEdge of
        Just edge ->
            viewEdgeProperties edge

        Nothing ->
            viewNodeProperties model


{-| 選択中のノードの見た目を直す欄。ここでの変更は DSL の該当行に書き戻る。
-}
viewNodeProperties : Model -> Html Msg
viewNodeProperties model =
    case selectedNode model of
        Nothing ->
            text ""

        Just node ->
            div [ HA.class "props" ]
                [ propsHead node.id
                , label [ HA.class "field" ]
                    [ span [] [ text "種別" ]
                    , select [ HE.onInput SetKind ] (optionsOf paletteKinds node.kind)
                    ]
                , label [ HA.class "field" ]
                    [ span [] [ text "ラベル" ]
                    , textarea
                        [ HA.rows 2
                        , HA.value node.label
                        , HE.onInput SetLabel
                        , HA.placeholder "改行もそのまま入る"
                        ]
                        []
                    ]
                , label [ HA.class "field" ]
                    [ span [] [ text "色" ]
                    , swatchPicker SetColor Shape.colorFor propColors node.color
                    ]
                , shapeField node
                , portParentField model node
                , portSideField node
                , portMountField node
                , dirField node
                , labelSpotField node
                , rotField node
                , label [ HA.class "field" ]
                    [ span [] [ text "塗り" ]
                    , swatchPicker SetFill Shape.fillFor propFills node.fill
                    ]
                , label [ HA.class "field" ]
                    [ span [] [ text "枠の太さ" ]
                    , select [ HE.onInput SetWeight ]
                        (optionsOf propWeights (weightValue node.weight))
                    ]
                , linkField node
                , p [ HA.class "props-hint" ] [ text (propsHint node) ]
                ]


{-| 形を選べるのは四角だけ。アイコンは形が固定で、雲・セグメント・
囲いはそれ自体が形なので、切り替えても意味がない。
-}
shapeField : Dsl.Node -> Html Msg
shapeField node =
    if Shape.styleFor node.kind == Shape.BoxStyle then
        label [ HA.class "field" ]
            [ span [] [ text "形" ]
            , select [ HE.onInput SetShape ] (optionsOf propShapes node.shape)
            ]

    else
        text ""


{-| 四角の形。空文字列が既定の角丸で、そのときは行に何も書かない。
-}
propShapes : List ( String, String )
propShapes =
    [ ( "", "角丸" )
    , ( "square", "直角" )
    ]


{-| 選んでいるものに合わせた一行の手引き。ポートは大きさも位置も
親から決まるので、普通の図形とはできることが違う。
-}
propsHint : Dsl.Node -> String
propsHint node =
    if Shape.styleFor node.kind == Shape.PortStyle then
        "Shift+ドラッグで付け替え。離した位置で相手と辺が決まる。Delete で削除。"

    else
        "右の ○ からドラッグで接続。右下の □ で大きさ。Delete で削除、Esc で選択解除。"


{-| ポートを付ける相手。囲いの中に置いたならその囲いに付くので、
選ばないのが既定。四角に付けるときだけ名指しする。
-}
portParentField : Model -> Dsl.Node -> Html Msg
portParentField model node =
    if Shape.styleFor node.kind == Shape.PortStyle then
        label [ HA.class "field" ]
            [ span [] [ text "付ける相手" ]
            , select [ HE.onInput SetOn ] (optionsOf (portParents model node) node.on)
            ]

    else
        text ""


{-| 口を乗せられるもの。自分と他のポートは除く。
-}
portParents : Model -> Dsl.Node -> List ( String, String )
portParents model node =
    let
        inherited =
            if node.group == "" then
                "（なし）"

            else
                node.group ++ "（囲いの所属）"
    in
    ( "", inherited )
        :: (model.graph.nodes
                |> List.filter
                    (\n ->
                        n.id
                            /= node.id
                            && Shape.styleFor n.kind
                            /= Shape.PortStyle
                            && Shape.styleFor n.kind
                            /= Shape.SegmentStyle
                    )
                |> List.map (\n -> ( n.id, n.id ))
           )


{-| 口を乗せる辺。セグメントの名前の位置と同じ at= を使う——
どちらも「形のどこに寄せるか」だから。
-}
portSideField : Dsl.Node -> Html Msg
portSideField node =
    if Shape.styleFor node.kind == Shape.PortStyle then
        label [ HA.class "field" ]
            [ span [] [ text "辺" ]
            , select [ HE.onInput SetAt ] (optionsOf propPortSides node.at)
            ]

    else
        text ""


propPortSides : List ( String, String )
propPortSides =
    [ ( "", "下" )
    , ( "t", "上" )
    , ( "l", "左" )
    , ( "r", "右" )
    ]


{-| 辺の内側に収めるか、またいで外へ出すか。
-}
portMountField : Dsl.Node -> Html Msg
portMountField node =
    if Shape.styleFor node.kind == Shape.PortStyle then
        label [ HA.class "field" ]
            [ span [] [ text "収まり" ]
            , select [ HE.onInput SetMount ] (optionsOf propPortMounts node.mount)
            ]

    else
        text ""


propPortMounts : List ( String, String )
propPortMounts =
    [ ( "", "内側" )
    , ( "out", "辺をまたぐ" )
    ]


{-| 寸法を持たないセグメント。向きと名前の位置を選べるのはこれだけ。
-}
isLineSegment : Dsl.Node -> Bool
isLineSegment node =
    Shape.styleFor node.kind == Shape.SegmentStyle && node.size == Nothing


{-| 向きを選べるのは線分のセグメントだけ。寸法を持った帯は縦横比で
向きが決まるので、ハンドルで引っ張れば変えられる。
-}
dirField : Dsl.Node -> Html Msg
dirField node =
    if isLineSegment node then
        label [ HA.class "field" ]
            [ span [] [ text "向き" ]
            , select [ HE.onInput SetDir ] (optionsOf propDirs node.dir)
            ]

    else
        text ""


{-| 線分の向き。空文字列がこれまで通りの横。
-}
propDirs : List ( String, String )
propDirs =
    [ ( "", "横" )
    , ( "v", "縦" )
    ]


{-| 名前の置き場所を選べるのは線分のセグメントだけ。寸法を持った帯は
箱なので、名前は中に入る。
-}
labelSpotField : Dsl.Node -> Html Msg
labelSpotField node =
    if isLineSegment node then
        label [ HA.class "field" ]
            [ span [] [ text "名前の位置" ]
            , select [ HE.onInput SetAt ] (optionsOf (propLabelSpots node.dir) node.at)
            ]

    else
        text ""


{-| 棒に沿った名前の置き場所。at= の値は同じでも棒の向きで見え方が
変わるので、選択肢の名前はそれに合わせる。空文字列が既定。
-}
propLabelSpots : String -> List ( String, String )
propLabelSpots dir =
    if dir == "v" then
        [ ( "", "上" )
        , ( "r", "下" )
        , ( "tl", "上の左" )
        , ( "tr", "上の右" )
        , ( "bl", "下の左" )
        , ( "br", "下の右" )
        ]

    else
        [ ( "", "左" )
        , ( "r", "右" )
        , ( "tl", "左上" )
        , ( "tr", "右上" )
        , ( "bl", "左下" )
        , ( "br", "右下" )
        ]


{-| 名前の傾き。線分でも箱でもセグメントなら選べる。
-}
rotField : Dsl.Node -> Html Msg
rotField node =
    if Shape.styleFor node.kind == Shape.SegmentStyle then
        label [ HA.class "field" ]
            [ span [] [ text "名前の傾き" ]
            , select [ HE.onInput SetRot ] (optionsOf propRots (weightValue node.rot))
            ]

    else
        text ""


{-| 名前の傾き（度）。空文字列は「自動」——縦向きの帯だけ棒に沿い、
あとは横書きになる。DSL には rot= で任意の角度を書けるので、
ここにはよく使うものだけ並べる。
-}
propRots : List ( String, String )
propRots =
    [ ( "", "自動" )
    , ( "0", "横書き" )
    , ( "-90", "縦（下から上）" )
    , ( "90", "縦（上から下）" )
    , ( "-45", "斜め" )
    ]


{-| 接続の太さはセグメントにしか意味がない。他の種別で出すと
「効かない欄」になるので見せない。
-}
linkField : Dsl.Node -> Html Msg
linkField node =
    if Shape.styleFor node.kind == Shape.SegmentStyle then
        label [ HA.class "field" ]
            [ span [] [ text "接続の太さ" ]
            , select [ HE.onInput SetLink ]
                (optionsOf propLinks (weightValue node.link))
            ]

    else
        text ""


{-| 重なり順の上下。重なっていないときも出す——重なる前に
順番を整えておきたいことがある。
-}
stackButtons : Html Msg
stackButtons =
    span []
        [ button [ HE.onClick RaiseSelected, HA.title "前面へ" ] [ text "↑" ]
        , button [ HE.onClick LowerSelected, HA.title "背面へ" ] [ text "↓" ]
        ]


{-| 囲いの中にいるものを選んでいるときだけ出す。中身を外へドラッグしても
囲いが追従してしまうので、抜けるにはこのボタンが要る。
-}
ungroupButton : Model -> List String -> Html Msg
ungroupButton model ids =
    if List.any (\id -> groupOf model id /= "") ids then
        button [ HE.onClick UngroupSelected ] [ text "囲いから出す" ]

    else
        text ""


{-| 囲めるものがあるときだけ出す。既に囲いの中にいるものや囲い自身しか
選んでいないなら、押しても何も起きないので見せない。
-}
groupButton : Model -> List String -> Html Msg
groupButton model ids =
    if List.any (canGroup model) ids then
        button [ HE.onClick GroupSelected ] [ text "囲う" ]

    else
        text ""


{-| 今の値が選択肢にないとき（DSL に直接書いた種別など）は、それを
先頭に足しておく。黙って別の値にすり替わったように見せないため。
-}
optionsOf : List ( String, String ) -> String -> List (Html Msg)
optionsOf choices current =
    let
        listed =
            if List.any (\( value, _ ) -> value == current) choices then
                choices

            else
                ( current, current ) :: choices
    in
    List.map
        (\( value, name ) ->
            option [ HA.value value, HA.selected (value == current) ] [ text name ]
        )
        listed


{-| 色を選ぶ欄。select を使わないのは、option の背景色が OS 描画の
ドロップダウンでは無視されるから——名前だけ並んでも選べない。
チップを並べれば、閉じていても全部の色が見える。
-}
swatchPicker : (String -> Msg) -> (String -> String) -> List ( String, String ) -> String -> Html Msg
swatchPicker toMsg paintOf choices current =
    div [ HA.class "swatches" ]
        (List.map
            (\( value, name ) ->
                button
                    [ HA.class "swatch"
                    , HA.classList
                        [ ( "active", value == current )
                        , ( "none", paintOf value == "" )
                        ]
                    , HA.title name
                    , HA.style "background-color" (swatchPaint (paintOf value))
                    , HE.onClick (toMsg value)
                    ]
                    []
            )
            choices
        )


{-| 「なし」は塗る色がないので白地にして、斜線でそれと分かるようにする。
-}
swatchPaint : String -> String
swatchPaint paint =
    if paint == "" then
        "#ffffff"

    else
        paint


viewToolbar : Model -> Html Msg
viewToolbar model =
    div [ HA.class "toolbar" ]
        [ div [ HA.class "title" ] [ text "amimoto 網元" ]
        , button [ HE.onClick NewDoc, HA.title "白紙に戻す（元に戻すで取り消せる）" ] [ text "新規" ]
        , button [ HE.onClick Undo, HA.disabled (List.isEmpty model.past) ] [ text "↶ 元に戻す" ]
        , button [ HE.onClick Redo, HA.disabled (List.isEmpty model.future) ] [ text "↷ やり直す" ]
        , button [ HE.onClick ResetLayout ] [ text "自動配置" ]
        , label [ HA.class "snap-toggle" ]
            [ input [ HA.type_ "checkbox", HA.checked model.doc.snap, HE.onCheck ToggleSnap ] []
            , text "グリッド吸着"
            ]
        , div [ HA.class "spacer" ] []
        , button [ HE.onClick SaveJson ] [ text "JSON 保存" ]
        , button [ HE.onClick LoadJsonRequested ] [ text "JSON 読込" ]
        , button [ HE.onClick (ExportSvgClicked "download") ] [ text "SVG ダウンロード" ]
        , button [ HE.onClick (ExportSvgClicked "clipboard") ] [ text "SVG コピー" ]
        , button [ HE.onClick ShareClicked ] [ text "URL 共有" ]
        ]


{-| 左のテキスト欄。畳んでいるときは細い帯だけ残して、幅を図に譲る。
-}
viewEditorSide : Model -> Html Msg
viewEditorSide model =
    if model.showEditor then
        viewEditor model

    else
        collapsedRail "left" "テキスト" "›" ToggleEditor


{-| 右のプロパティ欄。選ばれているものがなければ帯も出さない——
中身のない帯が残っても邪魔なだけ。
-}
viewPropsSide : Model -> Html Msg
viewPropsSide model =
    if selectedNode model == Nothing && model.selectedEdge == Nothing then
        text ""

    else if model.showProps then
        viewProperties model

    else
        collapsedRail "right" "プロパティ" "‹" ToggleProps


{-| 畳んだパネルの代わりに残す細い帯。帯ごと押せば開く。
-}
collapsedRail : String -> String -> String -> Msg -> Html Msg
collapsedRail side name arrow msg =
    button
        [ HA.class ("rail rail-" ++ side)
        , HE.onClick msg
        , HA.title (name ++ "を開く")
        ]
        [ span [ HA.class "rail-arrow" ] [ text arrow ]
        , span [ HA.class "rail-label" ] [ text name ]
        ]


{-| プロパティ欄の見出し。選択中の名前と、畳むボタン。
-}
propsHead : String -> Html Msg
propsHead name =
    div [ HA.class "props-head" ]
        [ span [ HA.class "props-title" ] [ text name ]
        , button
            [ HA.class "pane-fold", HE.onClick ToggleProps, HA.title "プロパティを畳む" ]
            [ text "›" ]
        ]


viewEditor : Model -> Html Msg
viewEditor model =
    div [ HA.class "editor" ]
        [ div [ HA.class "pane-head" ]
            [ span [] [ text "テキスト" ]
            , button
                [ HA.class "pane-fold", HE.onClick ToggleEditor, HA.title "テキストを畳む" ]
                [ text "‹" ]
            ]
        , textarea
            [ HA.value model.doc.dsl
            , HE.onInput DslChanged
            , HA.spellcheck False
            , HA.placeholder "box a \"ラベル\"\na -- b"
            ]
            []
        , if List.isEmpty model.errors then
            text ""

          else
            ul [ HA.class "errors" ]
                (List.map
                    (\e -> li [] [ text ("行 " ++ String.fromInt e.line ++ ": " ++ e.message) ])
                    model.errors
                )
        , details [ HA.class "help" ]
            [ summary [] [ text "書き方" ]
            , pre [] [ text helpText ]
            ]
        ]


viewNotice : Maybe String -> Html Msg
viewNotice notice =
    case notice of
        Nothing ->
            text ""

        Just message ->
            div [ HA.class "toast" ] [ text message ]



-- MAIN


main : Program JD.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }
