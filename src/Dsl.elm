module Dsl exposing (Edge, Graph, LineKind(..), LineNode, Node, ParseError, classifyLine, parse)

{-| ネットワーク図を定義するテキスト DSL のパーサー。

文法:

    # コメント
    router r1 "コアルーター"     -- 種別 ID "ラベル"
    server web1 web2             -- まとめて宣言（ラベルなし）
    segment lan "10.0.0.0/24" : blue
                                 -- : の後ろは色
    box a "ラベル" 220x120       -- 最小の大きさ（中身が大きければ広がる）
    box a w=3                    -- 線の太さ
    box a fill=gray              -- 塗り
    group host "ホスト" {         -- 囲いを開く
        box app1 "app-1"
    }
    r1 -- web1 : "1G"            -- エッジ（中央ラベル任意）
    r1 .1 -- lan                 -- 端点ラベル（IP ・ポートなど）

トポロジー（何と何が繋がるか）はこの DSL が正となり、
配置（どこに置くか）はキャンバス側の layout が正となる。

-}

import Set exposing (Set)


{-| size は「220x120」と書いたときの**最小の**大きさ。書かなければ
中身から決まるし、中身がそれより大きくなったら広がる。指定を固定値に
すると、ラベルを長くしたときに文字が箱からはみ出す。
-}
type alias Node =
    { id : String
    , kind : String
    , label : String
    , color : String
    , group : String
    , size : Maybe ( Float, Float )
    , weight : Maybe Float
    , link : Maybe Float
    , shape : String
    , at : String
    , dir : String
    , rot : Maybe Float
    , fill : String

    -- ポートが付く相手（on=）。囲いの { } の中なら所属から決まるが、
    -- 四角に付けるときは名指しする。
    , on : String

    -- 辺の内側に収めるか（既定）、辺をまたがせるか（mount=out）。
    , mount : String
    }


{-| fromLabel / toLabel はそれぞれの端に添える注記。論理構成図で
セグメントにぶら下がる機器の IP や転送ポートを書くのに使う。
label は線の中央に置くラベル（帯域など）。
-}
type alias Edge =
    { from : String
    , fromLabel : String
    , to : String
    , toLabel : String
    , label : String
    }


type alias Graph =
    { nodes : List Node
    , edges : List Edge
    }


type alias ParseError =
    { line : Int
    , message : String
    }


type Token
    = Word String
    | Quoted String
    | Dashes
    | Colon
    | LBrace
    | RBrace


type LineDecl
    = NodeDecl (List Node)
    | EdgeDecl Edge
    | OpenGroup Node
    | CloseGroup


type alias State =
    { group : String
    , depth : Int
    , nodes : List Node
    , edges : List ( Int, Edge )
    , errors : List ParseError
    , ids : Set String
    }


initState : State
initState =
    { group = ""
    , depth = 0
    , nodes = []
    , edges = []
    , errors = []
    , ids = Set.empty
    }


parse : String -> Result (List ParseError) Graph
parse source =
    let
        lines =
            String.lines source

        final =
            lines
                |> List.indexedMap (\i raw -> ( i + 1, raw ))
                |> List.foldl step initState

        unclosed =
            if final.depth > 0 then
                [ ParseError (List.length lines) "閉じていない { がある" ]

            else
                []

        edgeErrors =
            List.concatMap
                (\( n, e ) ->
                    List.filterMap
                        (\endpoint ->
                            if Set.member endpoint final.ids then
                                Nothing

                            else
                                Just (ParseError n ("未定義のノード: " ++ endpoint))
                        )
                        [ e.from, e.to ]
                )
                (List.reverse final.edges)

        allErrors =
            List.sortBy .line (List.reverse final.errors ++ unclosed ++ edgeErrors)
    in
    if List.isEmpty allErrors then
        Ok
            { nodes = List.reverse final.nodes
            , edges = List.map Tuple.second (List.reverse final.edges)
            }

    else
        Err allErrors


step : ( Int, String ) -> State -> State
step ( lineNo, raw ) state =
    case tokenize raw of
        Err msg ->
            addError lineNo msg state

        Ok [] ->
            state

        Ok tokens ->
            case parseLine tokens of
                Err msg ->
                    addError lineNo msg state

                Ok decl ->
                    apply lineNo decl state


apply : Int -> LineDecl -> State -> State
apply lineNo decl state =
    case decl of
        NodeDecl ns ->
            addNodes lineNo (List.map (\n -> { n | group = state.group }) ns) state

        EdgeDecl e ->
            { state | edges = ( lineNo, e ) :: state.edges }

        OpenGroup g ->
            if state.depth > 0 then
                addError lineNo "グループの入れ子はまだ対応していない" state

            else
                addNodes lineNo
                    [ { g | group = "" } ]
                    { state | group = g.id, depth = 1 }

        CloseGroup ->
            if state.depth == 0 then
                addError lineNo "対応する { がない }" state

            else
                { state | group = "", depth = 0 }


addNodes : Int -> List Node -> State -> State
addNodes lineNo nodes state =
    List.foldl
        (\n st ->
            if Set.member n.id st.ids then
                addError lineNo ("ID が重複している: " ++ n.id) st

            else
                { st | ids = Set.insert n.id st.ids, nodes = n :: st.nodes }
        )
        state
        nodes


addError : Int -> String -> State -> State
addError lineNo message state =
    { state | errors = ParseError lineNo message :: state.errors }



-- LINES


{-| 行から取り出した宣言の中身。プロパティを書き換えるときに、
変えない項目をそのまま戻せるよう全部持っておく。
-}
type alias LineNode =
    { kind : String
    , ids : List String
    , label : String
    , color : String
    , size : Maybe ( Float, Float )
    , weight : Maybe Float
    , link : Maybe Float
    , shape : String
    , at : String
    , dir : String
    , rot : Maybe Float
    , fill : String

    -- ポートが付く相手（on=）。囲いの { } の中なら所属から決まるが、
    -- 四角に付けるときは名指しする。
    , on : String

    -- 辺の内側に収めるか（既定）、辺をまたがせるか（mount=out）。
    , mount : String
    }


{-| 1 行が何を表しているか。GUI の操作を DSL テキストへ書き戻すときに、
全体を再生成せずに該当行だけを足し引きするために使う。
-}
type LineKind
    = NodeLine LineNode
    | EdgeLine Edge
    | GroupOpenLine LineNode
    | GroupCloseLine
    | BlankLine
    | UnknownLine


classifyLine : String -> LineKind
classifyLine raw =
    case tokenize raw of
        Err _ ->
            UnknownLine

        Ok [] ->
            BlankLine

        Ok tokens ->
            case parseLine tokens of
                Err _ ->
                    UnknownLine

                Ok CloseGroup ->
                    GroupCloseLine

                Ok (OpenGroup n) ->
                    GroupOpenLine (lineNodeOf [ n ])

                Ok (EdgeDecl e) ->
                    EdgeLine e

                Ok (NodeDecl ns) ->
                    if List.isEmpty ns then
                        UnknownLine

                    else
                        NodeLine (lineNodeOf ns)


lineNodeOf : List Node -> LineNode
lineNodeOf nodes =
    case nodes of
        [] ->
            { kind = ""
            , ids = []
            , label = ""
            , color = ""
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

        first :: _ ->
            { kind = first.kind
            , ids = List.map .id nodes
            , label = first.label
            , color = first.color
            , size = first.size
            , weight = first.weight
            , link = first.link
            , shape = first.shape
            , at = first.at
            , dir = first.dir
            , rot = first.rot
            , fill = first.fill
            , on = first.on
            , mount = first.mount
            }


parseLine : List Token -> Result String LineDecl
parseLine tokens =
    if tokens == [ RBrace ] then
        Ok CloseGroup

    else if List.member Dashes tokens then
        parseEdge tokens

    else
        case List.reverse tokens of
            LBrace :: restReversed ->
                parseGroupOpen (List.reverse restReversed)

            _ ->
                parseNode tokens


parseGroupOpen : List Token -> Result String LineDecl
parseGroupOpen tokens =
    case parseNode tokens of
        Ok (NodeDecl [ n ]) ->
            if n.kind == "group" then
                Ok (OpenGroup n)

            else
                Err "{ で囲いを開けるのは group だけ"

        _ ->
            Err "囲いは「group id \"ラベル\" {」の形式で書く"


edgeSyntaxHelp : String
edgeSyntaxHelp =
    "エッジは「a -- b」「a .1 -- b .2」「a -- b : \"1G\"」の形式で書く"


parseEdge : List Token -> Result String LineDecl
parseEdge tokens =
    let
        ( bodyTokens, labelTokens ) =
            case splitOn Colon tokens of
                Just ( before, after ) ->
                    ( before, after )

                Nothing ->
                    ( tokens, [] )
    in
    case splitOn Dashes bodyTokens of
        Nothing ->
            Err edgeSyntaxHelp

        Just ( leftTokens, rightTokens ) ->
            Result.map3
                (\( a, aLabel ) ( b, bLabel ) center ->
                    EdgeDecl
                        { from = a
                        , fromLabel = aLabel
                        , to = b
                        , toLabel = bLabel
                        , label = center
                        }
                )
                (parseEndpoint leftTokens)
                (parseEndpoint rightTokens)
                (parseExtra edgeSyntaxHelp labelTokens)


parseEndpoint : List Token -> Result String ( String, String )
parseEndpoint tokens =
    case tokens of
        [ Word id ] ->
            Ok ( id, "" )

        [ Word id, Word note ] ->
            Ok ( id, note )

        [ Word id, Quoted note ] ->
            Ok ( id, note )

        _ ->
            Err edgeSyntaxHelp


{-| 「: の後ろの 1 語」。エッジでは中央ラベル、ノードでは色になる。
-}
parseExtra : String -> List Token -> Result String String
parseExtra help tokens =
    case tokens of
        [] ->
            Ok ""

        [ Quoted s ] ->
            Ok s

        [ Word s ] ->
            Ok s

        _ ->
            Err help


splitOn : Token -> List Token -> Maybe ( List Token, List Token )
splitOn target tokens =
    let
        go acc rest =
            case rest of
                [] ->
                    Nothing

                t :: more ->
                    if t == target then
                        Just ( List.reverse acc, more )

                    else
                        go (t :: acc) more
    in
    go [] tokens


nodeSyntaxHelp : String
nodeSyntaxHelp =
    "ノード宣言は「種別 id」「種別 id \"ラベル\"」「種別 id1 id2 ...」の形式で書く"


parseNode : List Token -> Result String LineDecl
parseNode tokens =
    let
        ( bodyTokens, colorTokens ) =
            case splitOn Colon tokens of
                Just ( before, after ) ->
                    ( before, after )

                Nothing ->
                    ( tokens, [] )
    in
    Result.map2
        (\nodes color -> NodeDecl (List.map (\n -> { n | color = color }) nodes))
        (parseNodeBody bodyTokens)
        (parseExtra "色は「: blue」のように書く" colorTokens)


parseNodeBody : List Token -> Result String (List Node)
parseNodeBody tokens =
    case tokens of
        (Word kind) :: afterKind ->
            let
                ( size, afterSize ) =
                    extractWord parseSize afterKind

                ( weight, afterWeight ) =
                    extractWord parseWeight afterSize

                ( link, afterLink ) =
                    extractWord parseLink afterWeight

                ( shapeName, afterShape ) =
                    extractWord parseShape afterLink

                ( labelSpot, afterAt ) =
                    extractWord parseAt afterShape

                ( direction, afterDir ) =
                    extractWord parseDir afterAt

                ( rotation, afterRot ) =
                    extractWord parseRot afterDir

                ( fillName, afterFill ) =
                    extractWord parseFill afterRot

                ( onName, afterOn ) =
                    extractWord parseOn afterFill

                ( mountName, rest ) =
                    extractWord parseMount afterOn
            in
            case rest of
                [] ->
                    Err ("ノード宣言には ID が要る: " ++ kind)

                [ Word id, Quoted label ] ->
                    Ok
                        [ { id = id
                          , kind = kind
                          , label = label
                          , color = ""
                          , group = ""
                          , size = size
                          , weight = weight
                          , link = link
                          , shape = Maybe.withDefault "" shapeName
                          , at = Maybe.withDefault "" labelSpot
                          , dir = Maybe.withDefault "" direction
                          , rot = rotation
                          , fill = Maybe.withDefault "" fillName
                          , on = Maybe.withDefault "" onName
                          , mount = Maybe.withDefault "" mountName
                          }
                        ]

                _ ->
                    let
                        ids =
                            List.filterMap
                                (\t ->
                                    case t of
                                        Word w ->
                                            Just w

                                        _ ->
                                            Nothing
                                )
                                rest
                    in
                    if List.length ids == List.length rest then
                        Ok
                            (List.map
                                (\id ->
                                    { id = id
                                    , kind = kind
                                    , label = ""
                                    , color = ""
                                    , group = ""
                                    , size = size
                                    , weight = weight
                                    , link = link
                                    , shape = Maybe.withDefault "" shapeName
                                    , at = Maybe.withDefault "" labelSpot
                                    , dir = Maybe.withDefault "" direction
                                    , rot = rotation
                                    , fill = Maybe.withDefault "" fillName
                                    , on = Maybe.withDefault "" onName
                                    , mount = Maybe.withDefault "" mountName
                                    }
                                )
                                ids
                            )

                    else
                        Err nodeSyntaxHelp

        _ ->
            Err "行の先頭はノード種別かエッジ定義にする"


{-| 形で見分けて 1 つだけ抜き出す。位置ではなく形で判断するので、
ラベルの前でも後ろでも書ける。
-}
extractWord : (String -> Maybe a) -> List Token -> ( Maybe a, List Token )
extractWord match tokens =
    let
        pick token ( found, kept ) =
            case ( found, token ) of
                ( Nothing, Word w ) ->
                    case match w of
                        Just value ->
                            ( Just value, kept )

                        Nothing ->
                            ( found, token :: kept )

                _ ->
                    ( found, token :: kept )
    in
    List.foldl pick ( Nothing, [] ) tokens
        |> Tuple.mapSecond List.reverse


{-| 「w=3」で輪郭の太さ。= は ID に使わないので、ID と紛れない。
0 を許すのは「枠線なし」を書けるようにするため。
-}
parseWeight : String -> Maybe Float
parseWeight word =
    if String.startsWith "w=" word then
        nonNegativeNumber (String.dropLeft 2 word)

    else
        Nothing


{-| 「link=4」で、そこに落ちる接続線の太さ。帯の輪郭（w=）と別に
持つのは、箱になったセグメントで「枠は細く、線は太く」を書きたいから。
-}
parseLink : String -> Maybe Float
parseLink word =
    if String.startsWith "link=" word then
        positiveNumber (String.dropLeft 5 word)

    else
        Nothing


{-| 「shape=square」で四角の角を落とす。既定は角丸で、そのときは
属性ごと行から消える。形は種別ではなく見た目なので、box のまま切り替える。
-}
parseShape : String -> Maybe String
parseShape word =
    if String.startsWith "shape=" word then
        case String.dropLeft 6 word of
            "" ->
                Nothing

            name ->
                Just name

    else
        Nothing


{-| 「at=tr」でセグメント名の置き場所。l / r / tl / tr / bl / br を取る。
線分のどこに名前を添えるかは図の込み具合で変わるので、形ではなく
属性で持つ。
-}
parseAt : String -> Maybe String
parseAt word =
    if String.startsWith "at=" word then
        case String.dropLeft 3 word of
            "" ->
                Nothing

            spot ->
                Just spot

    else
        Nothing


{-| 「dir=v」で線分セグメントの向き。既定は横（h）で、v なら縦に立つ。
寸法を書いた帯は縦横比で向きが決まるので、この属性が効くのは線分だけ。
-}
parseDir : String -> Maybe String
parseDir word =
    if String.startsWith "dir=" word then
        case String.dropLeft 4 word of
            "" ->
                Nothing

            value ->
                Just value

    else
        Nothing


{-| 「on=sw」でポートを付ける相手を名指しする。囲いの { } の中に
書けば所属から決まるので、四角に付けるときだけ必要になる。
-}
parseOn : String -> Maybe String
parseOn word =
    if String.startsWith "on=" word then
        case String.dropLeft 3 word of
            "" ->
                Nothing

            value ->
                Just value

    else
        Nothing


{-| 「mount=out」でポートを辺の上にまたがらせる。既定は in で、
親の内側に収まる——枠からはみ出さない方が図として落ち着く。
-}
parseMount : String -> Maybe String
parseMount word =
    if String.startsWith "mount=" word then
        case String.dropLeft 6 word of
            "" ->
                Nothing

            value ->
                Just value

    else
        Nothing


{-| 「rot=-90」でセグメント名の傾き（度、正が時計回り）。書かなければ
形から自動で決まる——縦向きの帯だけ棒に沿って回る。rot=0 と書けば
自動判定を押しのけて必ず横書きにできる。
-}
parseRot : String -> Maybe Float
parseRot word =
    if String.startsWith "rot=" word then
        String.toFloat (String.dropLeft 4 word)

    else
        Nothing


{-| 「fill=gray」で塗り。色名は Shape 側のパレットで解釈する。
-}
parseFill : String -> Maybe String
parseFill word =
    if String.startsWith "fill=" word then
        case String.dropLeft 5 word of
            "" ->
                Nothing

            name ->
                Just name

    else
        Nothing


{-| 「220x120」で大きさ。
-}
parseSize : String -> Maybe ( Float, Float )
parseSize word =
    case String.split "x" word of
        [ w, h ] ->
            Maybe.map2 Tuple.pair (positiveNumber w) (positiveNumber h)

        _ ->
            Nothing


positiveNumber : String -> Maybe Float
positiveNumber text =
    case String.toFloat text of
        Just value ->
            if value > 0 then
                Just value

            else
                Nothing

        Nothing ->
            Nothing


{-| 太さだけは 0 に意味がある（描かない）ので、大きさとは別のパーサを使う。
-}
nonNegativeNumber : String -> Maybe Float
nonNegativeNumber text =
    case String.toFloat text of
        Just value ->
            if value >= 0 then
                Just value

            else
                Nothing

        Nothing ->
            Nothing



-- TOKENIZE


tokenize : String -> Result String (List Token)
tokenize line =
    tokenizeHelp (String.toList line) []


tokenizeHelp : List Char -> List Token -> Result String (List Token)
tokenizeHelp chars acc =
    case chars of
        [] ->
            Ok (List.reverse acc)

        c :: rest ->
            if c == ' ' || c == '\t' || c == '\u{000D}' then
                tokenizeHelp rest acc

            else if c == '#' then
                Ok (List.reverse acc)

            else if c == ':' then
                tokenizeHelp rest (Colon :: acc)

            else if c == '{' then
                tokenizeHelp rest (LBrace :: acc)

            else if c == '}' then
                tokenizeHelp rest (RBrace :: acc)

            else if c == '"' then
                case takeQuoted rest [] of
                    Ok ( s, remaining ) ->
                        tokenizeHelp remaining (Quoted s :: acc)

                    Err e ->
                        Err e

            else
                let
                    ( word, remaining ) =
                        takeWord chars []
                in
                if word == "--" then
                    tokenizeHelp remaining (Dashes :: acc)

                else
                    tokenizeHelp remaining (Word word :: acc)


{-| \\n で改行を入れられる。セグメント名にネットワーク名と IP を
2 行で書きたいことが多い。
-}
takeQuoted : List Char -> List Char -> Result String ( String, List Char )
takeQuoted chars acc =
    case chars of
        [] ->
            Err "閉じていない引用符がある"

        '\\' :: escaped :: rest ->
            let
                decoded =
                    case escaped of
                        'n' ->
                            '\n'

                        't' ->
                            '\t'

                        other ->
                            other
            in
            takeQuoted rest (decoded :: acc)

        c :: rest ->
            if c == '"' then
                Ok ( String.fromList (List.reverse acc), rest )

            else
                takeQuoted rest (c :: acc)


takeWord : List Char -> List Char -> ( String, List Char )
takeWord chars acc =
    case chars of
        [] ->
            ( String.fromList (List.reverse acc), [] )

        c :: rest ->
            if isDelimiter c then
                ( String.fromList (List.reverse acc), chars )

            else
                takeWord rest (c :: acc)


isDelimiter : Char -> Bool
isDelimiter c =
    c == ' ' || c == '\t' || c == ':' || c == '"' || c == '#' || c == '{' || c == '}' || c == '\u{000D}'
