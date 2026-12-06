module SvgTests exposing (tests)

import Expect exposing (Expectation)
import Qrkr.Design as Design
    exposing
        ( Design
        , DotShape(..)
        , EyeBallShape(..)
        , EyeFrameShape(..)
        , FrameStyle(..)
        , GradientType(..)
        , LogoShape(..)
        )
import Qrkr.Svg as Svg
import Set
import Test exposing (Test, describe, test)


sampleData : String
sampleData =
    "https://qrkr.example/hello-world"


defaultDesign : Design
defaultDesign =
    Design.default


tests : Test
tests =
    describe "SVG renderer"
        [ describe "error propagation"
            [ test "propagates encoder error for over-capacity data" <|
                \_ ->
                    Svg.render { data = String.repeat 4000 "x", design = defaultDesign }
                        |> Expect.equal (Err "content too long")
            ]
        , describe "default render"
            [ test "produces valid SVG with matching dimensions, xmlns, viewBox, and paths" <|
                \_ ->
                    case Svg.render { data = sampleData, design = defaultDesign } of
                        Err err ->
                            Expect.fail err

                        Ok result ->
                            Expect.all
                                [ \r -> Expect.equal 512 r.width
                                , \r -> Expect.equal 512 r.height
                                , \r -> expectContains "<svg xmlns=\"http://www.w3.org/2000/svg\"" r.svg
                                , \r -> expectContains "width=\"512\" height=\"512\"" r.svg
                                , \r -> expectContains "viewBox=\"0 0 512 512\"" r.svg
                                , \r -> expectContains "<path d=\"" r.svg
                                , \r -> Expect.equal True (String.endsWith "</svg>" r.svg)
                                , \r -> expectNotContains "NaN" r.svg
                                , \r -> expectNotContains "Infinity" r.svg
                                , \r -> expectNotContains "e-" r.svg
                                , \r -> expectNotContains "e+" r.svg
                                ]
                                result
            , test "clamps size via Design.canonical" <|
                \_ ->
                    case Svg.render { data = sampleData, design = { defaultDesign | size = 10 } } of
                        Err err ->
                            Expect.fail err

                        Ok result ->
                            Expect.all
                                [ \r -> Expect.equal 64 r.width
                                , \r -> Expect.equal 64 r.height
                                , \r -> expectContains "viewBox=\"0 0 64 64\"" r.svg
                                ]
                                result
            ]
        , describe "background"
            [ test "solid background renders a full-canvas rect" <|
                \_ ->
                    renderOk { defaultDesign | bg = "#F0F0F0", bgTransparent = False }
                        (\r -> expectContains "<rect x=\"0\" y=\"0\" width=\"512\" height=\"512\" fill=\"#F0F0F0\"/>" r.svg)
            , test "transparent background omits the background rect" <|
                \_ ->
                    renderOk { defaultDesign | bg = "#F0F0F0", bgTransparent = True }
                        (\r -> expectNotContains "fill=\"#F0F0F0\"" r.svg)
            ]
        , describe "body dot shapes"
            [ test "all 11 DotShapes render valid SVGs and are mutually distinct" <|
                \_ ->
                    let
                        shapes =
                            [ Square
                            , Round
                            , ExtraRound
                            , Dots
                            , Classy
                            , ClassyRound
                            , Diamond
                            , Star
                            , BarsH
                            , BarsV
                            , Smooth
                            ]

                        rendered =
                            List.map
                                (\shape -> Svg.render { data = sampleData, design = { defaultDesign | body = shape } })
                                shapes
                    in
                    case collectResults rendered of
                        Err err ->
                            Expect.fail err

                        Ok results ->
                            let
                                svgs =
                                    List.map .svg results

                                uniqueCount =
                                    svgs |> Set.fromList |> Set.size
                            in
                            Expect.all
                                [ \_ -> Expect.equal (List.length shapes) uniqueCount
                                , \_ ->
                                    results
                                        |> List.all (\r -> String.contains "<path d=\"M" r.svg && not (String.contains "NaN" r.svg))
                                        |> Expect.equal True
                                ]
                                ()
            ]
        , describe "eye frame shapes"
            [ test "all 6 EyeFrameShapes render valid SVGs and are mutually distinct" <|
                \_ ->
                    let
                        shapes =
                            [ EyeSquare
                            , EyeRound
                            , EyeExtraRound
                            , EyeCircle
                            , EyeLeaf
                            , EyeDot
                            ]

                        rendered =
                            List.map
                                (\shape -> Svg.render { data = sampleData, design = { defaultDesign | eyeFrame = shape } })
                                shapes
                    in
                    case collectResults rendered of
                        Err err ->
                            Expect.fail err

                        Ok results ->
                            let
                                uniqueCount =
                                    results |> List.map .svg |> Set.fromList |> Set.size
                            in
                            Expect.all
                                [ \_ -> Expect.equal (List.length shapes) uniqueCount
                                , \_ ->
                                    results
                                        |> List.all (\r -> String.contains "fill-rule=\"evenodd\"" r.svg)
                                        |> Expect.equal True
                                ]
                                ()
            ]
        , describe "eye ball shapes"
            [ test "all 7 EyeBallShapes render valid SVGs and are mutually distinct" <|
                \_ ->
                    let
                        shapes =
                            [ BallSquare
                            , BallRound
                            , BallCircle
                            , BallClassy
                            , BallDot
                            , BallDiamond
                            , BallStar
                            ]

                        rendered =
                            List.map
                                (\shape -> Svg.render { data = sampleData, design = { defaultDesign | eyeBall = shape } })
                                shapes
                    in
                    case collectResults rendered of
                        Err err ->
                            Expect.fail err

                        Ok results ->
                            let
                                uniqueCount =
                                    results |> List.map .svg |> Set.fromList |> Set.size
                            in
                            Expect.equal (List.length shapes) uniqueCount
            ]
        , describe "gradients and custom eye colors"
            [ test "Solid omits defs gradient and uses fg directly" <|
                \_ ->
                    renderOk { defaultDesign | gradient = Solid, fg = "#223344", fg2 = "#556677" }
                        (\r ->
                            Expect.all
                                [ \svg -> expectNotContains "<linearGradient" svg
                                , \svg -> expectNotContains "<radialGradient" svg
                                , \svg -> expectContains "fill=\"#223344\"" svg
                                ]
                                r.svg
                        )
            , test "LinearGradient emits userSpaceOnUse linearGradient and responds to gradientAngle" <|
                \_ ->
                    let
                        d0 =
                            { defaultDesign | gradient = LinearGradient, fg = "#112233", fg2 = "#445566", gradientAngle = 0 }

                        d90 =
                            { d0 | gradientAngle = 90 }
                    in
                    case ( Svg.render { data = sampleData, design = d0 }, Svg.render { data = sampleData, design = d90 } ) of
                        ( Ok r0, Ok r90 ) ->
                            Expect.all
                                [ \_ -> expectContains "<linearGradient id=\"qrkr-grad\" gradientUnits=\"userSpaceOnUse\"" r0.svg
                                , \_ -> expectContains "stop-color=\"#112233\"" r0.svg
                                , \_ -> expectContains "stop-color=\"#445566\"" r0.svg
                                , \_ -> expectContains "fill=\"url(#qrkr-grad)\"" r0.svg
                                , \_ -> Expect.notEqual r0.svg r90.svg
                                ]
                                ()

                        _ ->
                            Expect.fail "expected both linear gradient renders to succeed"
            , test "RadialGradient emits userSpaceOnUse radialGradient" <|
                \_ ->
                    renderOk { defaultDesign | gradient = RadialGradient, fg = "#AA0000", fg2 = "#0000AA" }
                        (\r ->
                            Expect.all
                                [ \svg -> expectContains "<radialGradient id=\"qrkr-grad\" gradientUnits=\"userSpaceOnUse\"" svg
                                , \svg -> expectContains "stop-color=\"#AA0000\"" svg
                                , \svg -> expectContains "stop-color=\"#0000AA\"" svg
                                , \svg -> expectContains "fill=\"url(#qrkr-grad)\"" svg
                                ]
                                r.svg
                        )
            , test "custom eyeFrameColor and eyeBallColor override body fill" <|
                \_ ->
                    renderOk
                        { defaultDesign
                            | fg = "#111111"
                            , eyeFrameColor = Just "#CC0000"
                            , eyeBallColor = Just "#00AA00"
                        }
                        (\r ->
                            Expect.all
                                [ \svg -> expectContains "fill=\"#CC0000\" fill-rule=\"evenodd\"" svg
                                , \svg -> expectContains "fill=\"#00AA00\"" svg
                                ]
                                r.svg
                        )
            ]
        , describe "logo rendering and excavation"
            [ test "renders image element with preserveAspectRatio and XML-escapes href" <|
                \_ ->
                    let
                        href =
                            "https://example.com/logo.png?a=1&b=\"2\"<tag>'q'"
                    in
                    renderOk { defaultDesign | logo = Just href }
                        (\r ->
                            Expect.all
                                [ \svg -> expectContains "<image href=\"https://example.com/logo.png?a=1&amp;b=&quot;2&quot;&lt;tag&gt;&#39;q&#39;\"" svg
                                , \svg -> expectContains "preserveAspectRatio=\"xMidYMid meet\"" svg
                                , \svg -> expectNotContains "<tag>" svg
                                ]
                                r.svg
                        )
            , test "excavation reduces rendered body modules while preserving finder patterns" <|
                \_ ->
                    let
                        base =
                            { defaultDesign
                                | body = Square
                                , logo = Just "https://example.com/logo.png"
                                , logoSize = 30
                                , logoMargin = 2
                                , logoShape = LogoNone
                            }

                        withExcavate =
                            { base | logoExcavate = True }

                        withoutExcavate =
                            { base | logoExcavate = False }
                    in
                    case ( Svg.render { data = sampleData, design = withExcavate }, Svg.render { data = sampleData, design = withoutExcavate } ) of
                        ( Ok exc, Ok full ) ->
                            Expect.all
                                [ \_ ->
                                    Expect.lessThan
                                        (countOccurrences "Z" full.svg)
                                        (countOccurrences "Z" exc.svg)
                                , \_ -> expectContains "fill-rule=\"evenodd\"" exc.svg
                                ]
                                ()

                        _ ->
                            Expect.fail "expected both logo renders to succeed"
            , test "LogoNone omits plate and clipPath" <|
                \_ ->
                    renderOk
                        { defaultDesign
                            | logo = Just "https://example.com/logo.png"
                            , logoShape = LogoNone
                            , logoBg = "#ABCDEF"
                        }
                        (\r ->
                            Expect.all
                                [ \svg -> expectNotContains "#ABCDEF" svg
                                , \svg -> expectNotContains "qrkr-logo-clip" svg
                                ]
                                r.svg
                        )
            , test "LogoSquare renders square plate without clipPath" <|
                \_ ->
                    renderOk
                        { defaultDesign
                            | logo = Just "https://example.com/logo.png"
                            , logoShape = LogoSquare
                            , logoBg = "#ABCDEF"
                        }
                        (\r ->
                            Expect.all
                                [ \svg -> expectContains "fill=\"#ABCDEF\"/>" svg
                                , \svg -> expectNotContains "qrkr-logo-clip" svg
                                ]
                                r.svg
                        )
            , test "LogoRound renders rounded plate and clipPath" <|
                \_ ->
                    renderOk
                        { defaultDesign
                            | logo = Just "https://example.com/logo.png"
                            , logoShape = LogoRound
                            , logoBg = "#ABCDEF"
                        }
                        (\r ->
                            Expect.all
                                [ \svg -> expectContains "fill=\"#ABCDEF\"/>" svg
                                , \svg -> expectContains "<clipPath id=\"qrkr-logo-clip\"><rect" svg
                                , \svg -> expectContains "clip-path=\"url(#qrkr-logo-clip)\"" svg
                                ]
                                r.svg
                        )
            , test "LogoCircle renders circle plate and circle clipPath" <|
                \_ ->
                    renderOk
                        { defaultDesign
                            | logo = Just "https://example.com/logo.png"
                            , logoShape = LogoCircle
                            , logoBg = "#ABCDEF"
                        }
                        (\r ->
                            Expect.all
                                [ \svg -> expectContains "<circle " svg
                                , \svg -> expectContains "fill=\"#ABCDEF\"/>" svg
                                , \svg -> expectContains "<clipPath id=\"qrkr-logo-clip\"><circle" svg
                                , \svg -> expectContains "clip-path=\"url(#qrkr-logo-clip)\"" svg
                                ]
                                r.svg
                        )
            ]
        , describe "frames"
            [ test "NoFrame keeps square dimensions" <|
                \_ ->
                    renderOk { defaultDesign | frame = NoFrame, frameText = "SCAN ME" }
                        (\r ->
                            Expect.all
                                [ \_ -> Expect.equal r.width r.height
                                , \_ -> expectNotContains "<text " r.svg
                                ]
                                ()
                        )
            , test "FrameSquare, FrameRounded, and FrameBanner expand height and match viewBox" <|
                \_ ->
                    let
                        styles =
                            [ FrameSquare, FrameRounded, FrameBanner ]

                        rendered =
                            List.map
                                (\style ->
                                    Svg.render
                                        { data = sampleData
                                        , design =
                                            { defaultDesign
                                                | frame = style
                                                , frameText = "SCAN ME"
                                                , frameColor = "#123456"
                                                , frameTextColor = "#FEDCBA"
                                            }
                                        }
                                )
                                styles
                    in
                    case collectResults rendered of
                        Err err ->
                            Expect.fail err

                        Ok results ->
                            let
                                uniqueCount =
                                    results |> List.map .svg |> Set.fromList |> Set.size
                            in
                            Expect.all
                                [ \_ -> Expect.equal 3 uniqueCount
                                , \_ ->
                                    results
                                        |> List.all
                                            (\r ->
                                                r.height
                                                    > r.width
                                                    && String.contains
                                                        ("viewBox=\"0 0 "
                                                            ++ String.fromInt r.width
                                                            ++ " "
                                                            ++ String.fromInt r.height
                                                            ++ "\""
                                                        )
                                                        r.svg
                                                    && String.contains "SCAN ME" r.svg
                                                    && String.contains "#123456" r.svg
                                                    && String.contains "#FEDCBA" r.svg
                                            )
                                        |> Expect.equal True
                                ]
                                ()
            , test "XML-escapes hostile frameText to prevent injection" <|
                \_ ->
                    let
                        hostile =
                            "<script>alert(\"x\" & 'y')</script>"
                    in
                    renderOk { defaultDesign | frame = FrameBanner, frameText = hostile }
                        (\r ->
                            Expect.all
                                [ \svg -> expectNotContains "<script>" svg
                                , \svg -> expectContains "&lt;script&gt;alert(&quot;x&quot; &amp; &#39;y&#39;)&lt;/script&gt;" svg
                                ]
                                r.svg
                        )
            ]
        ]


renderOk : Design -> ({ svg : String, width : Int, height : Int } -> Expectation) -> Expectation
renderOk design check =
    case Svg.render { data = sampleData, design = design } of
        Err err ->
            Expect.fail err

        Ok result ->
            check result


expectContains : String -> String -> Expectation
expectContains needle haystack =
    if String.contains needle haystack then
        Expect.pass

    else
        Expect.fail ("Expected SVG to contain: " ++ needle)


expectNotContains : String -> String -> Expectation
expectNotContains needle haystack =
    if String.contains needle haystack then
        Expect.fail ("Expected SVG NOT to contain: " ++ needle)

    else
        Expect.pass


countOccurrences : String -> String -> Int
countOccurrences needle haystack =
    List.length (String.split needle haystack) - 1


collectResults : List (Result String a) -> Result String (List a)
collectResults list =
    List.foldr
        (\item acc ->
            case ( item, acc ) of
                ( Ok v, Ok vs ) ->
                    Ok (v :: vs)

                ( Err e, _ ) ->
                    Err e

                ( _, Err e ) ->
                    Err e
        )
        (Ok [])
        list
