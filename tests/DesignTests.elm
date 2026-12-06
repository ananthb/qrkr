module DesignTests exposing (tests)

import Expect
import Json.Decode
import Qrkr.Design as Design exposing (..)
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "design model"
        [ test "default design has an empty query" <|
            \_ ->
                Design.toQuery Design.default |> Expect.equal ""
        , test "default query round trip" <|
            \_ ->
                Design.default
                    |> Design.toQuery
                    |> Design.fromQuery
                    |> Expect.equal (Ok Design.default)
        , test "fully populated query round trip" <|
            \_ ->
                populated
                    |> Design.toQuery
                    |> Design.fromQuery
                    |> Expect.equal (Ok populated)
        , test "JSON round trip uses the same canonical model" <|
            \_ ->
                populated
                    |> Design.designEncoder
                    |> Json.Decode.decodeValue Design.designDecoder
                    |> Expect.equal (Ok populated)
        , test "a leading question mark is optional" <|
            \_ ->
                Design.fromQuery "?size=128&ecc=h"
                    |> Expect.equal (Ok { default | size = 128, ecc = H })
        , test "invalid numeric and enum input is an error" <|
            \_ ->
                Expect.all
                    [ \_ -> Design.fromQuery "size=nope" |> Expect.err
                    , \_ -> Design.fromQuery "body=unknown" |> Expect.err
                    , \_ -> Design.fromQuery "ecc=unknown" |> Expect.err
                    , \_ -> Design.fromQuery "fg=%ZZ" |> Expect.err
                    ]
                    ()
        , test "hostile values fall back or clamp safely" <|
            \_ ->
                case Design.fromQuery "size=999999999999999999999999999&margin=-999999999999999999999999999&logoAspect=0&fg=javascript%3Aalert(1)&eyeBallColor=%23zzz&logo=javascript%3Aalert(1)" of
                    Err error ->
                        Expect.fail error

                    Ok design ->
                        Expect.all
                            [ \_ -> Expect.equal 4096 design.size
                            , \_ -> Expect.equal 0 design.margin
                            , \_ -> Expect.equal 1.0 design.logoAspect
                            , \_ -> Expect.equal Design.default.fg design.fg
                            , \_ -> Expect.equal Nothing design.eyeBallColor
                            , \_ -> Expect.equal Nothing design.logo
                            ]
                            ()
        , test "SVG data URIs and HTTP logos are dropped" <|
            \_ ->
                { default | logo = Just "data:image/svg+xml;base64,PHN2Zz4=" }
                    |> Design.canonical
                    |> .logo
                    |> Expect.equal Nothing
        , test "allowed logo sources survive canonicalization" <|
            \_ ->
                [ "data:image/png;base64,AAAA"
                , "data:image/jpeg;base64,AAAA"
                , "data:image/webp;base64,AAAA"
                , "data:image/gif;base64,AAAA"
                , "https://example.com/logo.png"
                ]
                    |> List.map (\logo -> (Design.canonical { default | logo = Just logo }).logo)
                    |> Expect.equal (List.map Just [ "data:image/png;base64,AAAA", "data:image/jpeg;base64,AAAA", "data:image/webp;base64,AAAA", "data:image/gif;base64,AAAA", "https://example.com/logo.png" ])
        , test "canonical clamps every numeric range" <|
            \_ ->
                { default
                    | size = 1
                    , margin = 99
                    , gradientAngle = -1
                    , logoSize = 100
                    , logoMargin = -5
                    , logoAspect = -2
                }
                    |> Design.canonical
                    |> Expect.equal
                        { default
                            | size = 64
                            , margin = 16
                            , gradientAngle = 0
                            , logoSize = 35
                            , logoMargin = 0
                            , logoAspect = 1.0
                        }
        , test "equivalent queries with different order, hex case, and defaults produce the same canonical query" <|
            \_ ->
                let
                    a =
                        Design.fromQuery "fg=%23ff0000&body=dots"
                            |> Result.map (Design.canonical >> Design.toQuery)

                    b =
                        Design.fromQuery "body=dots&size=512&bg=%23ffffff&fg=%23FF0000"
                            |> Result.map (Design.canonical >> Design.toQuery)
                in
                Expect.all
                    [ \_ -> Expect.equal a b
                    , \_ -> Expect.equal (Ok "body=dots&fg=%23FF0000") a
                    ]
                    ()
        , test "contrast warnings detect low contrast" <|
            \_ ->
                Expect.all
                    [ \_ -> Design.contrastWarning { default | fg = "#111111", bg = "#FFFFFF" } |> Expect.equal False
                    , \_ -> Design.contrastWarning { default | fg = "#777777", bg = "#888888" } |> Expect.equal True
                    , \_ -> Design.contrastWarning { default | gradient = LinearGradient, fg = "#111111", fg2 = "#FFFFFF", bg = "#FFFFFF" } |> Expect.equal True
                    ]
                    ()
        ]


populated : Design
populated =
    { size = 1024
    , ecc = H
    , margin = 8
    , body = ClassyRound
    , eyeFrame = EyeLeaf
    , eyeBall = BallStar
    , fg = "#123456"
    , fg2 = "#ABCDEF"
    , gradient = RadialGradient
    , gradientAngle = 270
    , eyeFrameColor = Just "#ABC"
    , eyeBallColor = Just "blue"
    , bg = "#01020304"
    , bgTransparent = True
    , logo = Just "https://example.com/logo.png?a=1&b=2"
    , logoSize = 30
    , logoMargin = 3
    , logoShape = LogoCircle
    , logoBg = "#FEFEFE"
    , logoExcavate = False
    , logoAspect = 1.5
    , frame = FrameBanner
    , frameText = "Scan & win"
    , frameColor = "#222222"
    , frameTextColor = "#EEEEEE"
    }
