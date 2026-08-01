module DslEdit exposing
    ( Props
    , addEdge
    , addGroup
    , addNode
    , bringToFront
    , hasEdge
    , moveIntoGroup
    , removeEdge
    , removeGroupWrapper
    , removeNode
    , sendToBack
    , setEdgeLabels
    , setNodeAt
    , setNodeOn
    , setNodeProps
    , setNodeSize
    , uniqueId
    )

{-| GUI の操作を DSL テキストへ書き戻す。

グラフから全文を再生成するのではなく、**該当する行だけを足し引きする**。
こうしないとコメント・並び順・手で書いた整形が全部消える。DSL テキストは
あくまで人が書くもので、GUI はそこへの入力手段の一つという位置づけ。

-}

import Dsl
import Set exposing (Set)


{-| プロパティパネルで直せる項目。寸法はここに入れず、元の行から
引き継ぐ――大きさはキャンバスで描いて決めるものだから。
-}
type alias Props =
    { kind : String
    , label : String
    , color : String
    , weight : Maybe Float
    , link : Maybe Float
    , shape : String
    , at : String
    , dir : String
    , rot : Maybe Float
    , fill : String
    , on : String
    , mount : String
    }


{-| ノード宣言を追加する。最初のエッジ行の手前に入れて、
「宣言が上、接続が下」という普通の書き方を崩さない。
-}
addNode : { kind : String, id : String, label : String, size : Maybe ( Float, Float ) } -> String -> String
addNode spec source =
    let
        lines =
            String.lines source

        text suffix =
            declText
                { kind = spec.kind, label = spec.label, color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                spec.size
                spec.id
                suffix
    in
    insertAt (declarationInsertIndex lines) [ text "" ] lines


{-| 選んだノードをまとめて囲う。宣言行を元の位置から抜き、
`group id { ... }` の中へ移す。囲いだけはテキストを手で書き換えないと
作れなかったのを、GUI だけで閉じるための口。

囲いは最初のメンバーがいた場所に入る——遠くに飛ばすと、もとの
並びを読んでいた人が見失う。members が空なら中身のない囲いになる。

-}
addGroup : { id : String, label : String, members : List String } -> String -> String
addGroup spec source =
    let
        step raw ( kept, taken, mark ) =
            let
                ( keepLines, takeLines ) =
                    splitMembers spec.members raw
            in
            ( kept ++ keepLines
            , taken ++ takeLines
            , case ( mark, takeLines ) of
                ( Nothing, _ :: _ ) ->
                    Just (List.length kept)

                _ ->
                    mark
            )

        ( keptLines, takenDecls, firstHit ) =
            List.foldl step ( [], [], Nothing ) (String.lines source)

        header =
            declText
                { kind = "group", label = spec.label, color = "", weight = Nothing, link = Nothing, shape = "", at = "", dir = "", rot = Nothing, fill = "", on = "", mount = "" }
                Nothing
                spec.id
                " {"

        block =
            (header :: List.map (\d -> "    " ++ d) takenDecls) ++ [ "}" ]
    in
    insertAt
        (Maybe.withDefault (declarationInsertIndex keptLines) firstHit)
        block
        keptLines


{-| 1 行から、囲いへ移す宣言と元の位置に残す行を分ける。
まとめ宣言ならその id だけを抜いて、残りは元の行に留める。
-}
splitMembers : List String -> String -> ( List String, List String )
splitMembers members raw =
    case Dsl.classifyLine raw of
        Dsl.NodeLine n ->
            let
                moved id =
                    declText (propsOf n) n.size id ""
            in
            case List.partition (\id -> List.member id members) n.ids of
                ( [], _ ) ->
                    ( [ raw ], [] )

                ( moving, [] ) ->
                    ( [], List.map moved moving )

                ( moving, staying ) ->
                    ( [ mergedDecl n staying ], List.map moved moving )

        _ ->
            ( [ raw ], [] )


{-| ノードを囲いの中へ移す（Just gid）か、外へ出す（Nothing）。
宣言行を元の位置から抜いて、行き先へ差し込む。

囲いは中身から大きさを導くので、「中に置いた」と「中身である」は別。
前者はこの関数を通してはじめて後者になる。

-}
moveIntoGroup : String -> Maybe String -> String -> String
moveIntoGroup id target source =
    let
        step raw ( kept, taken ) =
            let
                ( keepLines, takeLines ) =
                    splitMembers [ id ] raw
            in
            ( kept ++ keepLines, taken ++ takeLines )

        ( keptLines, takenDecls ) =
            List.foldl step ( [], [] ) (String.lines source)
    in
    case takenDecls of
        [] ->
            source

        decl :: _ ->
            case target of
                Just gid ->
                    insertAt (afterGroupOpen gid keptLines) [ "    " ++ decl ] keptLines

                Nothing ->
                    insertAt (declarationInsertIndex keptLines) [ decl ] keptLines


{-| 重なり順を入れ替える。描画は宣言順なので、前面へ出すとは
宣言を後ろへ、背面へ退けるとは前へ動かすこと。

囲いの中にいるものはその囲いの中での順番になる——括りを跨いで
飛ばすと、所属まで変わってしまう。

-}
bringToFront : String -> String -> String
bringToFront id source =
    restack id True source


sendToBack : String -> String -> String
sendToBack id source =
    restack id False source


restack : String -> Bool -> String -> String
restack id toFront source =
    let
        lines =
            String.lines source

        ( kept, taken ) =
            List.foldl
                (\raw ( k, t ) ->
                    let
                        ( keepLines, takeLines ) =
                            splitMembers [ id ] raw
                    in
                    ( k ++ keepLines, t ++ takeLines )
                )
                ( [], [] )
                lines
    in
    case ( taken, enclosingGroup id lines ) of
        ( [], _ ) ->
            source

        ( decl :: _, Just gid ) ->
            -- 囲いの中での前後。括りの内側に留める。
            if toFront then
                insertAt (groupCloseIndex gid kept) [ "    " ++ decl ] kept

            else
                insertAt (afterGroupOpen gid kept) [ "    " ++ decl ] kept

        ( decl :: _, Nothing ) ->
            if toFront then
                insertAt (declarationInsertIndex kept) [ decl ] kept

            else
                insertAt (firstDeclarationIndex kept) [ decl ] kept


{-| その id を抱えている囲いの id。抱えられていなければ Nothing。
-}
enclosingGroup : String -> List String -> Maybe String
enclosingGroup id lines =
    List.foldl
        (\raw ( current, found ) ->
            case Dsl.classifyLine raw of
                Dsl.GroupOpenLine n ->
                    ( List.head n.ids, found )

                Dsl.GroupCloseLine ->
                    ( Nothing, found )

                Dsl.NodeLine n ->
                    if List.member id n.ids then
                        ( current, current )

                    else
                        ( current, found )

                _ ->
                    ( current, found )
        )
        ( Nothing, Nothing )
        lines
        |> Tuple.second


{-| `group gid {` に対応する `}` の行。見つからなければ末尾。
-}
groupCloseIndex : String -> List String -> Int
groupCloseIndex gid lines =
    let
        opened =
            afterGroupOpen gid lines

        rest =
            List.drop opened lines
    in
    rest
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, raw ) -> Dsl.classifyLine raw == Dsl.GroupCloseLine)
        |> List.head
        |> Maybe.map (\( i, _ ) -> opened + i)
        |> Maybe.withDefault (List.length lines)


{-| 最初の宣言行。先頭のコメントや空行は跨ぎ越す。
-}
firstDeclarationIndex : List String -> Int
firstDeclarationIndex lines =
    lines
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( _, raw ) ->
                case Dsl.classifyLine raw of
                    Dsl.NodeLine _ ->
                        True

                    Dsl.GroupOpenLine _ ->
                        True

                    _ ->
                        False
            )
        |> List.head
        |> Maybe.map Tuple.first
        |> Maybe.withDefault 0


{-| `group gid {` の次の行。見つからなければ末尾。
-}
afterGroupOpen : String -> List String -> Int
afterGroupOpen gid lines =
    lines
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( _, raw ) ->
                case Dsl.classifyLine raw of
                    Dsl.GroupOpenLine n ->
                        List.member gid n.ids

                    _ ->
                        False
            )
        |> List.head
        |> Maybe.map (\( i, _ ) -> i + 1)
        |> Maybe.withDefault (List.length lines)


addEdge : String -> String -> String -> String
addEdge from to source =
    if hasEdge from to source then
        source

    else
        let
            lines =
                String.lines source
        in
        insertAt (lastNonBlankIndex lines + 1) [ from ++ " -- " ++ to ] lines


hasEdge : String -> String -> String -> Bool
hasEdge from to source =
    String.lines source
        |> List.any (\raw -> isEdgeBetween from to (Dsl.classifyLine raw))


removeEdge : String -> String -> String -> String
removeEdge from to source =
    String.lines source
        |> List.filter (\raw -> not (isEdgeBetween from to (Dsl.classifyLine raw)))
        |> String.join "\n"


isEdgeBetween : String -> String -> Dsl.LineKind -> Bool
isEdgeBetween from to kind =
    case kind of
        Dsl.EdgeLine e ->
            (e.from == from && e.to == to) || (e.from == to && e.to == from)

        _ ->
            False


{-| エッジの注記だけを差し替える。向きを見て照合するのは、
どちらの端の注記かが from / to で決まるから。
-}
setEdgeLabels : String -> String -> { fromLabel : String, toLabel : String, label : String } -> String -> String
setEdgeLabels from to labels source =
    String.lines source
        |> List.map
            (\raw ->
                case Dsl.classifyLine raw of
                    Dsl.EdgeLine e ->
                        if e.from == from && e.to == to then
                            indentOf raw
                                ++ edgeText
                                    { e
                                        | fromLabel = labels.fromLabel
                                        , toLabel = labels.toLabel
                                        , label = labels.label
                                    }

                        else
                            raw

                    _ ->
                        raw
            )
        |> String.join "\n"


{-| エッジ行を組み直す。端の注記は IP やポート番号などの短い語が多いので、
空白を含まなければ引用符を付けない。中央ラベルは帯域などの句になるので
常に囲む。
-}
edgeText : Dsl.Edge -> String
edgeText edge =
    let
        centerPart =
            if edge.label == "" then
                ""

            else
                " : \"" ++ escapeLabel edge.label ++ "\""
    in
    edge.from
        ++ notePart edge.fromLabel
        ++ " -- "
        ++ edge.to
        ++ notePart edge.toLabel
        ++ centerPart


notePart : String -> String
notePart note =
    if note == "" then
        ""

    else if String.any (\c -> c == ' ' || c == '"' || c == ':') note then
        " \"" ++ escapeLabel note ++ "\""

    else
        " " ++ note


{-| 行頭の空白。書き戻すときに字下げを崩さない。
-}
indentOf : String -> String
indentOf raw =
    String.left (String.length raw - String.length (String.trimLeft raw)) raw


{-| ノードと、そのノードに触れているエッジを消す。
「種別 id1 id2」のようにまとめて宣言されている場合は、その id だけを抜く。
-}
removeNode : String -> String -> String
removeNode id source =
    String.lines source
        |> List.filterMap (rewriteForRemoval id)
        |> String.join "\n"


rewriteForRemoval : String -> String -> Maybe String
rewriteForRemoval id raw =
    case Dsl.classifyLine raw of
        Dsl.EdgeLine e ->
            if e.from == id || e.to == id then
                Nothing

            else
                Just raw

        Dsl.NodeLine n ->
            if not (List.member id n.ids) then
                Just raw

            else
                case List.filter (\other -> other /= id) n.ids of
                    [] ->
                        Nothing

                    remaining ->
                        Just (mergedDecl n remaining)

        _ ->
            Just raw


{-| 選択中のノードの種別・ラベル・色を差し替える。

まとめ宣言（`server web1 web2`）の中の 1 つを編集したときは、その id を
元の行から抜いて専用の行を立てる。ラベルは 1 つの ID にしか付けられないから。

-}
setNodeProps : String -> Props -> String -> String
setNodeProps id props source =
    rewriteDecl id (\n -> ( props, n.size )) source


{-| 寸法だけを差し替える。ハンドルを引っ張って大きさを変えたときに使う。
種別・ラベル・色・太さ・塗りは元の行からそのまま引き継ぐ。
-}
setNodeSize : String -> Maybe ( Float, Float ) -> String -> String
setNodeSize id size source =
    rewriteDecl id (\n -> ( propsOf n, size )) source


{-| ポートを乗せる辺だけを差し替える。空文字列で at= ごと消える。
-}
setNodeAt : String -> String -> String -> String
setNodeAt id spot source =
    rewriteDecl id
        (\n ->
            let
                props =
                    propsOf n
            in
            ( { props | at = spot }, n.size )
        )
        source


{-| ポートを付ける相手だけを差し替える。空文字列で on= ごと消える。
四角への付け替えは囲いのように行を移す必要がないので、
属性を書き換えるだけで済む。
-}
setNodeOn : String -> String -> String -> String
setNodeOn id owner source =
    rewriteDecl id
        (\n ->
            let
                props =
                    propsOf n
            in
            ( { props | on = owner }, n.size )
        )
        source


propsOf : Dsl.LineNode -> Props
propsOf n =
    { kind = n.kind
    , label = n.label
    , color = n.color
    , weight = n.weight
    , link = n.link
    , shape = n.shape
    , at = n.at
    , dir = n.dir
    , rot = n.rot
    , fill = n.fill
    , on = n.on
    , mount = n.mount
    }


{-| 宣言行を書き換える。decide は元の行を見て、新しいプロパティと
寸法を返す。どちらを差し替える場合もここを通る。
-}
rewriteDecl : String -> (Dsl.LineNode -> ( Props, Maybe ( Float, Float ) )) -> String -> String
rewriteDecl id decide source =
    String.lines source
        |> List.concatMap (rewriteDeclLine id decide)
        |> String.join "\n"


rewriteDeclLine : String -> (Dsl.LineNode -> ( Props, Maybe ( Float, Float ) )) -> String -> List String
rewriteDeclLine id decide raw =
    case Dsl.classifyLine raw of
        Dsl.NodeLine n ->
            if not (List.member id n.ids) then
                [ raw ]

            else
                let
                    ( props, size ) =
                        decide n
                in
                case List.filter (\other -> other /= id) n.ids of
                    [] ->
                        [ declText props size id "" ]

                    remaining ->
                        [ mergedDecl n remaining, declText props size id "" ]

        Dsl.GroupOpenLine n ->
            if List.member id n.ids then
                let
                    ( props, size ) =
                        decide n
                in
                [ declText { props | kind = "group" } size id " {" ]

            else
                [ raw ]

        _ ->
            [ raw ]


declText : Props -> Maybe ( Float, Float ) -> String -> String -> String
declText props size id suffix =
    let
        labelPart =
            if props.label == "" then
                ""

            else
                " \"" ++ escapeLabel props.label ++ "\""

        weightPart =
            case props.weight of
                Just w ->
                    " w=" ++ trimZero w

                Nothing ->
                    ""

        linkPart =
            case props.link of
                Just w ->
                    " link=" ++ trimZero w

                Nothing ->
                    ""

        shapePart =
            if props.shape == "" then
                ""

            else
                " shape=" ++ props.shape

        atPart =
            if props.at == "" then
                ""

            else
                " at=" ++ props.at

        dirPart =
            if props.dir == "" then
                ""

            else
                " dir=" ++ props.dir

        rotPart =
            case props.rot of
                Just deg ->
                    " rot=" ++ trimZero deg

                Nothing ->
                    ""

        fillPart =
            if props.fill == "" then
                ""

            else
                " fill=" ++ props.fill

        onPart =
            if props.on == "" then
                ""

            else
                " on=" ++ props.on

        -- 既定の in は書かない。属性が溜まると行が読みにくくなる。
        mountPart =
            if props.mount == "" || props.mount == "in" then
                ""

            else
                " mount=" ++ props.mount

        colorPart =
            if props.color == "" then
                ""

            else
                " : " ++ props.color
    in
    props.kind ++ " " ++ id ++ labelPart ++ sizeText size ++ weightPart ++ linkPart ++ shapePart ++ atPart ++ dirPart ++ rotPart ++ fillPart ++ onPart ++ mountPart ++ colorPart ++ suffix


{-| 3 を「3」と書き、1.5 は「1.5」のまま残す。
-}
trimZero : Float -> String
trimZero value =
    if value == toFloat (round value) then
        String.fromInt (round value)

    else
        String.fromFloat value


{-| まとめ宣言から一部を抜いた行。寸法は宣言全体にかかるので残す。
-}
mergedDecl : Dsl.LineNode -> List String -> String
mergedDecl n ids =
    String.join " " (n.kind :: ids) ++ sizeText n.size


{-| 寸法は整数で書く。ドラッグの結果をそのまま出すと、
小数点以下が DSL に並んで読みにくい。
-}
sizeText : Maybe ( Float, Float ) -> String
sizeText size =
    case size of
        Just ( w, h ) ->
            " " ++ String.fromInt (round w) ++ "x" ++ String.fromInt (round h)

        Nothing ->
            ""


{-| 引用符の中にそのまま書けない文字を戻す。
-}
escapeLabel : String -> String
escapeLabel label =
    label
        |> String.replace "\\" "\\\\"
        |> String.replace "\"" "\\\""
        |> String.replace "\n" "\\n"


{-| 囲いを外す。中身を消すと失うものが大きいので、枠だけを取る。
-}
removeGroupWrapper : String -> String -> String
removeGroupWrapper id source =
    let
        lines =
            String.lines source

        step raw ( inside, kept ) =
            case Dsl.classifyLine raw of
                Dsl.GroupOpenLine n ->
                    if List.member id n.ids then
                        ( True, kept )

                    else
                        ( inside, raw :: kept )

                Dsl.GroupCloseLine ->
                    if inside then
                        ( False, kept )

                    else
                        ( inside, raw :: kept )

                _ ->
                    ( inside, raw :: kept )
    in
    List.foldl step ( False, [] ) lines
        |> Tuple.second
        |> List.reverse
        |> String.join "\n"


{-| prefix1, prefix2 ... のうち空いている最初の ID。
-}
uniqueId : String -> Set String -> String
uniqueId prefix taken =
    let
        go n =
            let
                candidate =
                    prefix ++ String.fromInt n
            in
            if Set.member candidate taken then
                go (n + 1)

            else
                candidate
    in
    go 1



-- LINE HELPERS


{-| トップレベルの最初のエッジ行。囲いの中は数えない（宣言を
囲いの内側に洩れ込ませないため）。
-}
declarationInsertIndex : List String -> Int
declarationInsertIndex lines =
    let
        step ( i, raw ) ( depth, found ) =
            case found of
                Just _ ->
                    ( depth, found )

                Nothing ->
                    case Dsl.classifyLine raw of
                        Dsl.GroupOpenLine _ ->
                            ( depth + 1, Nothing )

                        Dsl.GroupCloseLine ->
                            ( depth - 1, Nothing )

                        Dsl.EdgeLine _ ->
                            if depth <= 0 then
                                ( depth, Just i )

                            else
                                ( depth, Nothing )

                        _ ->
                            ( depth, Nothing )
    in
    case Tuple.second (List.foldl step ( 0, Nothing ) (List.indexedMap Tuple.pair lines)) of
        Just i ->
            i

        Nothing ->
            lastNonBlankIndex lines + 1


lastNonBlankIndex : List String -> Int
lastNonBlankIndex lines =
    List.indexedMap Tuple.pair lines
        |> List.filter (\( _, raw ) -> String.trim raw /= "")
        |> List.map Tuple.first
        |> List.maximum
        |> Maybe.withDefault -1


insertAt : Int -> List String -> List String -> String
insertAt index newLines lines =
    String.join "\n" (List.take index lines ++ newLines ++ List.drop index lines)
