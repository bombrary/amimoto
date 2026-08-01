module Icons exposing (cloudBody, cloudHalfHeight, cloudHalfWidth, iconFor)

{-| 物理機器の SVG アイコンと、中にラベルを入れられる雲の本体。
どれも原点中心に描く。
-}

import Html.Attributes as HA
import Svg exposing (Svg)
import Svg.Attributes as SA


iconFor : String -> Svg msg
iconFor kind =
    case kind of
        "router" ->
            router

        "switch" ->
            switch

        "firewall" ->
            firewall

        "server" ->
            server

        "pc" ->
            pc

        "storage" ->
            storage

        _ ->
            generic kind


whiteStroke : List (Svg.Attribute msg)
whiteStroke =
    [ SA.stroke "#ffffff"
    , SA.strokeWidth "2.5"
    , SA.fill "none"
    , SA.strokeLinecap "round"
    , SA.strokeLinejoin "round"
    ]


router : Svg msg
router =
    Svg.g []
        [ Svg.circle [ SA.r "26", SA.fill "#3B82C4", SA.stroke "#2A5F92", SA.strokeWidth "2" ] []
        , Svg.path (SA.d "M -12 12 L 12 -12 M 12 -12 L 4 -12 M 12 -12 L 12 -4 M -12 12 L -4 12 M -12 12 L -12 4" :: whiteStroke) []
        , Svg.path (SA.d "M -12 -12 L 12 12 M 12 12 L 4 12 M 12 12 L 12 4 M -12 -12 L -4 -12 M -12 -12 L -12 -4" :: whiteStroke) []
        ]


switch : Svg msg
switch =
    Svg.g []
        [ Svg.rect [ SA.x "-26", SA.y "-16", SA.width "52", SA.height "32", SA.rx "6", SA.fill "#2FA36B", SA.stroke "#1F7A4D", SA.strokeWidth "2" ] []
        , Svg.path (SA.d "M -16 -6 L 14 -6 M 14 -6 L 8 -11 M 14 -6 L 8 -1" :: whiteStroke) []
        , Svg.path (SA.d "M 16 6 L -14 6 M -14 6 L -8 1 M -14 6 L -8 11" :: whiteStroke) []
        ]


firewall : Svg msg
firewall =
    Svg.g []
        [ Svg.rect [ SA.x "-26", SA.y "-20", SA.width "52", SA.height "40", SA.rx "4", SA.fill "#D9534F", SA.stroke "#A93A37", SA.strokeWidth "2" ] []
        , Svg.path [ SA.d "M -26 -7 H 26 M -26 7 H 26 M -9 -20 V -7 M 9 -7 V 7 M -9 7 V 20", SA.stroke "#ffffff", SA.strokeWidth "2", SA.fill "none" ] []
        ]


server : Svg msg
server =
    Svg.g []
        [ Svg.rect [ SA.x "-18", SA.y "-26", SA.width "36", SA.height "52", SA.rx "4", SA.fill "#5B6FA8", SA.stroke "#42517E", SA.strokeWidth "2" ] []
        , Svg.line [ SA.x1 "-18", SA.y1 "-10", SA.x2 "18", SA.y2 "-10", SA.stroke "#ffffff", SA.strokeWidth "2" ] []
        , Svg.line [ SA.x1 "-18", SA.y1 "6", SA.x2 "18", SA.y2 "6", SA.stroke "#ffffff", SA.strokeWidth "2" ] []
        , Svg.circle [ SA.cx "-10", SA.cy "-18", SA.r "2.5", SA.fill "#A7F3D0" ] []
        , Svg.circle [ SA.cx "-10", SA.cy "-2", SA.r "2.5", SA.fill "#A7F3D0" ] []
        , Svg.circle [ SA.cx "-10", SA.cy "14", SA.r "2.5", SA.fill "#FDE68A" ] []
        ]


pc : Svg msg
pc =
    Svg.g []
        [ Svg.rect [ SA.x "-22", SA.y "-20", SA.width "44", SA.height "30", SA.rx "3", SA.fill "#4B5563", SA.stroke "#333A45", SA.strokeWidth "2" ] []
        , Svg.rect [ SA.x "-18", SA.y "-16", SA.width "36", SA.height "22", SA.fill "#BFDBFE" ] []
        , Svg.rect [ SA.x "-5", SA.y "10", SA.width "10", SA.height "7", SA.fill "#4B5563" ] []
        , Svg.rect [ SA.x "-14", SA.y "17", SA.width "28", SA.height "4", SA.rx "2", SA.fill "#4B5563" ] []
        ]


storage : Svg msg
storage =
    Svg.g []
        [ Svg.path [ SA.d "M -16 -16 V 16 A 16 6 0 0 0 16 16 V -16", SA.fill "#C08A3E", SA.stroke "#94682C", SA.strokeWidth "2" ] []
        , Svg.ellipse [ SA.cy "-16", SA.rx "16", SA.ry "6", SA.fill "#D9A55C", SA.stroke "#94682C", SA.strokeWidth "2" ] []
        ]


generic : String -> Svg msg
generic kind =
    Svg.g []
        [ Svg.rect [ SA.x "-26", SA.y "-18", SA.width "52", SA.height "36", SA.rx "8", SA.fill "#9AA0A6", SA.stroke "#6B7076", SA.strokeWidth "2" ] []
        , Svg.text_
            [ SA.textAnchor "middle"
            , SA.dy "4"
            , SA.fontSize "11"
            , SA.fill "#ffffff"
            , SA.fontFamily "sans-serif"
            ]
            [ Svg.text (String.left 8 kind) ]
        ]



-- CLOUD


cloudHalfWidth : Float
cloudHalfWidth =
    46


cloudHalfHeight : Float
cloudHalfHeight =
    30


{-| 重なる円と矩形で雲を作る。そのままだと内部の線が見えてしまうので、
線付きを描いてから同じ形を塗りつぶし、外周だけを残す。
横に伸ばしても線幅が崩れないよう vector-effect を付けている。
-}
cloudBody : Float -> String -> Svg msg
cloudBody strokeWidth fillColor =
    let
        shape extra =
            [ Svg.circle (SA.cx "-26" :: SA.cy "8" :: SA.r "20" :: SA.fill fillColor :: extra) []
            , Svg.circle (SA.cx "-4" :: SA.cy "-4" :: SA.r "26" :: SA.fill fillColor :: extra) []
            , Svg.circle (SA.cx "22" :: SA.cy "6" :: SA.r "22" :: SA.fill fillColor :: extra) []
            , Svg.rect (SA.x "-46" :: SA.y "8" :: SA.width "92" :: SA.height "22" :: SA.rx "11" :: SA.fill fillColor :: extra) []
            ]
    in
    Svg.g []
        [ Svg.g []
            (shape
                [ SA.stroke "#5B7CA6"
                , SA.strokeWidth (String.fromFloat strokeWidth)
                , HA.attribute "vector-effect" "non-scaling-stroke"
                ]
            )
        , Svg.g [] (shape [])
        ]
