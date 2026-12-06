module Qrkr.Svg exposing (render)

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
import Qrkr.Qr as Qr exposing (Matrix)


render : { data : String, design : Design } -> Result String { svg : String, width : Int, height : Int }
render { data, design } =
    let
        canonical =
            Design.canonical design
    in
    Qr.encode { text = data, ecc = canonical.ecc }
        |> Result.map (\qr -> renderMatrix canonical qr.matrix)


type alias Layout =
    { canvasW : Int
    , canvasH : Int
    , qrBoxX : Float
    , qrBoxY : Float
    , qrBoxSize : Float
    , qrOriginX : Float
    , qrOriginY : Float
    , qrMatrixPx : Float
    , cell : Float
    , footerH : Int
    , borderW : Float
    }


type alias LogoRect =
    { href : String
    , centerX : Float
    , centerY : Float
    , imgX : Float
    , imgY : Float
    , imgW : Float
    , imgH : Float
    , boxX : Float
    , boxY : Float
    , boxW : Float
    , boxH : Float
    }


computeLayout : Design -> Int -> Layout
computeLayout design matrixSize =
    let
        w =
            toFloat design.size

        frameBox =
            case design.frame of
                NoFrame ->
                    { canvasH = design.size
                    , qrBoxX = 0
                    , qrBoxY = 0
                    , qrBoxSize = w
                    , footerH = 0
                    , borderW = 0
                    }

                FrameSquare ->
                    let
                        border =
                            max 2.0 (w * 0.03)

                        footer =
                            max 24 (round (w * 0.18))
                    in
                    { canvasH = design.size + footer
                    , qrBoxX = border
                    , qrBoxY = border
                    , qrBoxSize = w - 2 * border
                    , footerH = footer
                    , borderW = border
                    }

                FrameRounded ->
                    let
                        border =
                            max 2.0 (w * 0.03)

                        footer =
                            max 24 (round (w * 0.18))
                    in
                    { canvasH = design.size + footer
                    , qrBoxX = border
                    , qrBoxY = border
                    , qrBoxSize = w - 2 * border
                    , footerH = footer
                    , borderW = border
                    }

                FrameBanner ->
                    let
                        footer =
                            max 28 (round (w * 0.2))
                    in
                    { canvasH = design.size + footer
                    , qrBoxX = 0
                    , qrBoxY = 0
                    , qrBoxSize = w
                    , footerH = footer
                    , borderW = 0
                    }

        totalModules =
            toFloat (matrixSize + 2 * design.margin)

        cell =
            frameBox.qrBoxSize / totalModules

        qrOriginX =
            frameBox.qrBoxX + toFloat design.margin * cell

        qrOriginY =
            frameBox.qrBoxY + toFloat design.margin * cell

        qrMatrixPx =
            toFloat matrixSize * cell
    in
    { canvasW = design.size
    , canvasH = frameBox.canvasH
    , qrBoxX = frameBox.qrBoxX
    , qrBoxY = frameBox.qrBoxY
    , qrBoxSize = frameBox.qrBoxSize
    , qrOriginX = qrOriginX
    , qrOriginY = qrOriginY
    , qrMatrixPx = qrMatrixPx
    , cell = cell
    , footerH = frameBox.footerH
    , borderW = frameBox.borderW
    }


computeLogoRect : Design -> Layout -> Maybe LogoRect
computeLogoRect design layout =
    design.logo
        |> Maybe.map
            (\href ->
                let
                    maxDim =
                        layout.qrMatrixPx * (toFloat design.logoSize / 100)

                    ( imgW, imgH ) =
                        if design.logoAspect >= 1 then
                            ( maxDim, maxDim / design.logoAspect )

                        else
                            ( maxDim * design.logoAspect, maxDim )

                    centerX =
                        layout.qrOriginX + layout.qrMatrixPx / 2

                    centerY =
                        layout.qrOriginY + layout.qrMatrixPx / 2

                    imgX =
                        centerX - imgW / 2

                    imgY =
                        centerY - imgH / 2

                    pad =
                        toFloat design.logoMargin * layout.cell
                in
                { href = href
                , centerX = centerX
                , centerY = centerY
                , imgX = imgX
                , imgY = imgY
                , imgW = imgW
                , imgH = imgH
                , boxX = imgX - pad
                , boxY = imgY - pad
                , boxW = imgW + 2 * pad
                , boxH = imgH + 2 * pad
                }
            )


renderMatrix : Design -> Matrix -> { svg : String, width : Int, height : Int }
renderMatrix design matrix =
    let
        n =
            matrix.size

        layout =
            computeLayout design n

        maybeLogo =
            computeLogoRect design layout

        bodyFill =
            case design.gradient of
                Solid ->
                    escapeXml design.fg

                LinearGradient ->
                    "url(#qrkr-grad)"

                RadialGradient ->
                    "url(#qrkr-grad)"

        eyeFrameFill =
            design.eyeFrameColor
                |> Maybe.map escapeXml
                |> Maybe.withDefault bodyFill

        eyeBallFill =
            design.eyeBallColor
                |> Maybe.map escapeXml
                |> Maybe.withDefault bodyFill

        defs =
            renderDefs design layout maybeLogo

        background =
            renderBackground design layout

        frameUnderlay =
            renderFrameUnderlay design layout

        body =
            renderBody design layout matrix maybeLogo bodyFill

        eyes =
            renderEyes design layout n eyeFrameFill eyeBallFill

        logo =
            maybeLogo
                |> Maybe.map (renderLogo design)
                |> Maybe.withDefault ""

        frameOverlay =
            renderFrameOverlay design layout

        wStr =
            String.fromInt layout.canvasW

        hStr =
            String.fromInt layout.canvasH

        svg =
            "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\""
                ++ wStr
                ++ "\" height=\""
                ++ hStr
                ++ "\" viewBox=\"0 0 "
                ++ wStr
                ++ " "
                ++ hStr
                ++ "\">"
                ++ defs
                ++ background
                ++ frameUnderlay
                ++ body
                ++ eyes
                ++ logo
                ++ frameOverlay
                ++ "</svg>"
    in
    { svg = svg, width = layout.canvasW, height = layout.canvasH }


renderDefs : Design -> Layout -> Maybe LogoRect -> String
renderDefs design layout maybeLogo =
    let
        gradDef =
            case design.gradient of
                Solid ->
                    ""

                LinearGradient ->
                    let
                        cx =
                            layout.qrOriginX + layout.qrMatrixPx / 2

                        cy =
                            layout.qrOriginY + layout.qrMatrixPx / 2

                        half =
                            layout.qrMatrixPx / 2

                        rad =
                            degrees (toFloat design.gradientAngle)

                        dx =
                            cos rad * half

                        dy =
                            sin rad * half
                    in
                    "<linearGradient id=\"qrkr-grad\" gradientUnits=\"userSpaceOnUse\" x1=\""
                        ++ fmt (cx - dx)
                        ++ "\" y1=\""
                        ++ fmt (cy - dy)
                        ++ "\" x2=\""
                        ++ fmt (cx + dx)
                        ++ "\" y2=\""
                        ++ fmt (cy + dy)
                        ++ "\"><stop offset=\"0%\" stop-color=\""
                        ++ escapeXml design.fg
                        ++ "\"/><stop offset=\"100%\" stop-color=\""
                        ++ escapeXml design.fg2
                        ++ "\"/></linearGradient>"

                RadialGradient ->
                    let
                        cx =
                            layout.qrOriginX + layout.qrMatrixPx / 2

                        cy =
                            layout.qrOriginY + layout.qrMatrixPx / 2

                        r =
                            layout.qrMatrixPx * 0.71
                    in
                    "<radialGradient id=\"qrkr-grad\" gradientUnits=\"userSpaceOnUse\" cx=\""
                        ++ fmt cx
                        ++ "\" cy=\""
                        ++ fmt cy
                        ++ "\" r=\""
                        ++ fmt r
                        ++ "\"><stop offset=\"0%\" stop-color=\""
                        ++ escapeXml design.fg
                        ++ "\"/><stop offset=\"100%\" stop-color=\""
                        ++ escapeXml design.fg2
                        ++ "\"/></radialGradient>"

        logoClipDef =
            case maybeLogo of
                Nothing ->
                    ""

                Just rect ->
                    case design.logoShape of
                        LogoNone ->
                            ""

                        LogoSquare ->
                            ""

                        LogoRound ->
                            let
                                rx =
                                    min rect.imgW rect.imgH * 0.15
                            in
                            "<clipPath id=\"qrkr-logo-clip\"><rect x=\""
                                ++ fmt rect.imgX
                                ++ "\" y=\""
                                ++ fmt rect.imgY
                                ++ "\" width=\""
                                ++ fmt rect.imgW
                                ++ "\" height=\""
                                ++ fmt rect.imgH
                                ++ "\" rx=\""
                                ++ fmt rx
                                ++ "\" ry=\""
                                ++ fmt rx
                                ++ "\"/></clipPath>"

                        LogoCircle ->
                            let
                                r =
                                    min rect.imgW rect.imgH / 2
                            in
                            "<clipPath id=\"qrkr-logo-clip\"><circle cx=\""
                                ++ fmt rect.centerX
                                ++ "\" cy=\""
                                ++ fmt rect.centerY
                                ++ "\" r=\""
                                ++ fmt r
                                ++ "\"/></clipPath>"

        content =
            gradDef ++ logoClipDef
    in
    if content == "" then
        ""

    else
        "<defs>" ++ content ++ "</defs>"


renderBackground : Design -> Layout -> String
renderBackground design layout =
    if design.bgTransparent then
        ""

    else
        let
            w =
                toFloat layout.canvasW

            h =
                toFloat layout.canvasH

            fill =
                escapeXml design.bg
        in
        case design.frame of
            FrameRounded ->
                let
                    rx =
                        w * 0.06
                in
                "<rect x=\"0\" y=\"0\" width=\""
                    ++ fmt w
                    ++ "\" height=\""
                    ++ fmt h
                    ++ "\" rx=\""
                    ++ fmt rx
                    ++ "\" ry=\""
                    ++ fmt rx
                    ++ "\" fill=\""
                    ++ fill
                    ++ "\"/>"

            _ ->
                "<rect x=\"0\" y=\"0\" width=\""
                    ++ fmt w
                    ++ "\" height=\""
                    ++ fmt h
                    ++ "\" fill=\""
                    ++ fill
                    ++ "\"/>"


renderFrameUnderlay : Design -> Layout -> String
renderFrameUnderlay design layout =
    let
        w =
            toFloat layout.canvasW

        h =
            toFloat layout.canvasH

        color =
            escapeXml design.frameColor
    in
    case design.frame of
        NoFrame ->
            ""

        FrameSquare ->
            let
                half =
                    layout.borderW / 2

                footerY =
                    w
            in
            "<rect x=\""
                ++ fmt half
                ++ "\" y=\""
                ++ fmt half
                ++ "\" width=\""
                ++ fmt (w - layout.borderW)
                ++ "\" height=\""
                ++ fmt (h - layout.borderW)
                ++ "\" fill=\"none\" stroke=\""
                ++ color
                ++ "\" stroke-width=\""
                ++ fmt layout.borderW
                ++ "\"/><rect x=\"0\" y=\""
                ++ fmt footerY
                ++ "\" width=\""
                ++ fmt w
                ++ "\" height=\""
                ++ fmt (toFloat layout.footerH)
                ++ "\" fill=\""
                ++ color
                ++ "\"/>"

        FrameRounded ->
            let
                half =
                    layout.borderW / 2

                rx =
                    w * 0.06

                footerY =
                    w

                footerH =
                    toFloat layout.footerH

                footerPath =
                    roundedRectPath 0 footerY w footerH 0 0 rx rx
            in
            "<rect x=\""
                ++ fmt half
                ++ "\" y=\""
                ++ fmt half
                ++ "\" width=\""
                ++ fmt (w - layout.borderW)
                ++ "\" height=\""
                ++ fmt (h - layout.borderW)
                ++ "\" rx=\""
                ++ fmt rx
                ++ "\" ry=\""
                ++ fmt rx
                ++ "\" fill=\"none\" stroke=\""
                ++ color
                ++ "\" stroke-width=\""
                ++ fmt layout.borderW
                ++ "\"/><path d=\""
                ++ footerPath
                ++ "\" fill=\""
                ++ color
                ++ "\"/>"

        FrameBanner ->
            let
                footerH =
                    toFloat layout.footerH

                gap =
                    footerH * 0.14

                pillX =
                    w * 0.06

                pillW =
                    w - 2 * pillX

                pillY =
                    w + gap

                pillH =
                    footerH - gap * 1.4

                rx =
                    pillH * 0.35

                triHalf =
                    min (pillW * 0.08) (gap * 1.1)

                cx =
                    w / 2

                pointer =
                    polygonPath
                        [ ( cx, w )
                        , ( cx + triHalf, pillY + 1 )
                        , ( cx - triHalf, pillY + 1 )
                        ]
            in
            "<path d=\""
                ++ pointer
                ++ "\" fill=\""
                ++ color
                ++ "\"/><rect x=\""
                ++ fmt pillX
                ++ "\" y=\""
                ++ fmt pillY
                ++ "\" width=\""
                ++ fmt pillW
                ++ "\" height=\""
                ++ fmt pillH
                ++ "\" rx=\""
                ++ fmt rx
                ++ "\" ry=\""
                ++ fmt rx
                ++ "\" fill=\""
                ++ color
                ++ "\"/>"


renderFrameOverlay : Design -> Layout -> String
renderFrameOverlay design layout =
    if design.frame == NoFrame || design.frameText == "" then
        ""

    else
        let
            w =
                toFloat layout.canvasW

            footerH =
                toFloat layout.footerH

            textY =
                case design.frame of
                    FrameBanner ->
                        let
                            gap =
                                footerH * 0.14

                            pillY =
                                w + gap

                            pillH =
                                footerH - gap * 1.4
                        in
                        pillY + pillH / 2

                    _ ->
                        w + footerH / 2

            charCount =
                max 1 (String.length design.frameText)

            maxFontByHeight =
                footerH * 0.48

            maxFontByWidth =
                (w * 0.82) / (toFloat charCount * 0.62)

            fontSize =
                max 8 (min maxFontByHeight maxFontByWidth)
        in
        "<text x=\""
            ++ fmt (w / 2)
            ++ "\" y=\""
            ++ fmt textY
            ++ "\" fill=\""
            ++ escapeXml design.frameTextColor
            ++ "\" font-family=\"system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif\" font-size=\""
            ++ fmt fontSize
            ++ "\" font-weight=\"700\" text-anchor=\"middle\" dominant-baseline=\"central\">"
            ++ escapeXml design.frameText
            ++ "</text>"


isInFinder : Int -> Int -> Int -> Bool
isInFinder n row col =
    (row < 7 && col < 7)
        || (row < 7 && col >= n - 7)
        || (row >= n - 7 && col < 7)


isExcavated : Design -> Layout -> Maybe LogoRect -> Int -> Int -> Bool
isExcavated design layout maybeLogo row col =
    if not design.logoExcavate then
        False

    else
        case maybeLogo of
            Nothing ->
                False

            Just rect ->
                let
                    mx =
                        layout.qrOriginX + toFloat col * layout.cell

                    my =
                        layout.qrOriginY + toFloat row * layout.cell
                in
                case design.logoShape of
                    LogoCircle ->
                        let
                            cx =
                                mx + layout.cell / 2

                            cy =
                                my + layout.cell / 2

                            dx =
                                cx - rect.centerX

                            dy =
                                cy - rect.centerY

                            r =
                                max rect.boxW rect.boxH / 2 + layout.cell * 0.5
                        in
                        dx * dx + dy * dy < r * r

                    _ ->
                        mx
                            + layout.cell
                            > rect.boxX
                            && mx
                            < rect.boxX
                            + rect.boxW
                            && my
                            + layout.cell
                            > rect.boxY
                            && my
                            < rect.boxY
                            + rect.boxH


renderBody : Design -> Layout -> Matrix -> Maybe LogoRect -> String -> String
renderBody design layout matrix maybeLogo fill =
    let
        n =
            matrix.size

        isDark row col =
            row
                >= 0
                && row
                < n
                && col
                >= 0
                && col
                < n
                && not (isInFinder n row col)
                && not (isExcavated design layout maybeLogo row col)
                && Qr.moduleAt row col matrix

        segments =
            case design.body of
                BarsH ->
                    renderHorizontalBars layout n isDark

                BarsV ->
                    renderVerticalBars layout n isDark

                _ ->
                    renderModulePaths design layout maybeLogo n isDark

        d =
            String.concat segments
    in
    if d == "" then
        ""

    else
        "<path d=\"" ++ d ++ "\" fill=\"" ++ fill ++ "\"/>"


renderHorizontalBars : Layout -> Int -> (Int -> Int -> Bool) -> List String
renderHorizontalBars layout n isDark =
    let
        cell =
            layout.cell

        vInset =
            cell * 0.08

        barH =
            cell - 2 * vInset

        r =
            barH * 0.45

        collectRow row col acc =
            if col >= n then
                acc

            else if isDark row col then
                let
                    endCol =
                        findRunEnd col

                    findRunEnd c =
                        if c + 1 < n && isDark row (c + 1) then
                            findRunEnd (c + 1)

                        else
                            c

                    x =
                        layout.qrOriginX + toFloat col * cell

                    y =
                        layout.qrOriginY + toFloat row * cell + vInset

                    w =
                        toFloat (endCol - col + 1) * cell

                    seg =
                        roundedRectPath x y w barH r r r r
                in
                collectRow row (endCol + 1) (seg :: acc)

            else
                collectRow row (col + 1) acc
    in
    List.foldl (\row acc -> collectRow row 0 acc) [] (List.range 0 (n - 1))
        |> List.reverse


renderVerticalBars : Layout -> Int -> (Int -> Int -> Bool) -> List String
renderVerticalBars layout n isDark =
    let
        cell =
            layout.cell

        hInset =
            cell * 0.08

        barW =
            cell - 2 * hInset

        r =
            barW * 0.45

        collectCol col row acc =
            if row >= n then
                acc

            else if isDark row col then
                let
                    endRow =
                        findRunEnd row

                    findRunEnd rIdx =
                        if rIdx + 1 < n && isDark (rIdx + 1) col then
                            findRunEnd (rIdx + 1)

                        else
                            rIdx

                    x =
                        layout.qrOriginX + toFloat col * cell + hInset

                    y =
                        layout.qrOriginY + toFloat row * cell

                    h =
                        toFloat (endRow - row + 1) * cell

                    seg =
                        roundedRectPath x y barW h r r r r
                in
                collectCol col (endRow + 1) (seg :: acc)

            else
                collectCol col (row + 1) acc
    in
    List.foldl (\col acc -> collectCol col 0 acc) [] (List.range 0 (n - 1))
        |> List.reverse


renderModulePaths : Design -> Layout -> Maybe LogoRect -> Int -> (Int -> Int -> Bool) -> List String
renderModulePaths design layout maybeLogo n isDark =
    let
        cell =
            layout.cell

        stepCell row col acc =
            let
                x =
                    layout.qrOriginX + toFloat col * cell

                y =
                    layout.qrOriginY + toFloat row * cell
            in
            if isDark row col then
                modulePath design.body isDark row col x y cell :: acc

            else if design.body == Smooth && not (isInFinder n row col) && not (isExcavated design layout maybeLogo row col) then
                smoothFillets isDark row col x y cell acc

            else
                acc
    in
    List.foldl
        (\row rowAcc ->
            List.foldl (\col colAcc -> stepCell row col colAcc) rowAcc (List.range 0 (n - 1))
        )
        []
        (List.range 0 (n - 1))
        |> List.reverse


modulePath : DotShape -> (Int -> Int -> Bool) -> Int -> Int -> Float -> Float -> Float -> String
modulePath shape isDark row col x y cell =
    case shape of
        Square ->
            rectPath x y cell cell

        Round ->
            let
                top =
                    isDark (row - 1) col

                right =
                    isDark row (col + 1)

                bottom =
                    isDark (row + 1) col

                left =
                    isDark row (col - 1)

                r =
                    cell * 0.35

                rTL =
                    if not top && not left then
                        r

                    else
                        0

                rTR =
                    if not top && not right then
                        r

                    else
                        0

                rBR =
                    if not bottom && not right then
                        r

                    else
                        0

                rBL =
                    if not bottom && not left then
                        r

                    else
                        0
            in
            roundedRectPath x y cell cell rTL rTR rBR rBL

        ExtraRound ->
            let
                top =
                    isDark (row - 1) col

                right =
                    isDark row (col + 1)

                bottom =
                    isDark (row + 1) col

                left =
                    isDark row (col - 1)

                r =
                    cell * 0.5

                rTL =
                    if not top && not left then
                        r

                    else
                        0

                rTR =
                    if not top && not right then
                        r

                    else
                        0

                rBR =
                    if not bottom && not right then
                        r

                    else
                        0

                rBL =
                    if not bottom && not left then
                        r

                    else
                        0
            in
            roundedRectPath x y cell cell rTL rTR rBR rBL

        Dots ->
            circlePath (x + cell / 2) (y + cell / 2) (cell * 0.44)

        Classy ->
            let
                top =
                    isDark (row - 1) col

                right =
                    isDark row (col + 1)

                bottom =
                    isDark (row + 1) col

                left =
                    isDark row (col - 1)

                r =
                    cell * 0.48

                rTL =
                    if not top && not left then
                        r

                    else
                        0

                rBR =
                    if not bottom && not right then
                        r

                    else
                        0
            in
            roundedRectPath x y cell cell rTL 0 rBR 0

        ClassyRound ->
            let
                top =
                    isDark (row - 1) col

                right =
                    isDark row (col + 1)

                bottom =
                    isDark (row + 1) col

                left =
                    isDark row (col - 1)

                rMajor =
                    cell * 0.5

                rMinor =
                    cell * 0.22

                rTL =
                    if not top && not left then
                        rMajor

                    else
                        0

                rTR =
                    if not top && not right then
                        rMinor

                    else
                        0

                rBR =
                    if not bottom && not right then
                        rMajor

                    else
                        0

                rBL =
                    if not bottom && not left then
                        rMinor

                    else
                        0
            in
            roundedRectPath x y cell cell rTL rTR rBR rBL

        Diamond ->
            let
                cx =
                    x + cell / 2

                cy =
                    y + cell / 2

                r =
                    cell * 0.49
            in
            polygonPath
                [ ( cx, cy - r )
                , ( cx + r, cy )
                , ( cx, cy + r )
                , ( cx - r, cy )
                ]

        Star ->
            starPoints 4 (x + cell / 2) (y + cell / 2) (cell * 0.5) (cell * 0.24)
                |> polygonPath

        Smooth ->
            let
                top =
                    isDark (row - 1) col

                right =
                    isDark row (col + 1)

                bottom =
                    isDark (row + 1) col

                left =
                    isDark row (col - 1)

                r =
                    cell * 0.45

                rTL =
                    if not top && not left then
                        r

                    else
                        0

                rTR =
                    if not top && not right then
                        r

                    else
                        0

                rBR =
                    if not bottom && not right then
                        r

                    else
                        0

                rBL =
                    if not bottom && not left then
                        r

                    else
                        0
            in
            roundedRectPath x y cell cell rTL rTR rBR rBL

        BarsH ->
            rectPath x y cell cell

        BarsV ->
            rectPath x y cell cell


smoothFillets : (Int -> Int -> Bool) -> Int -> Int -> Float -> Float -> Float -> List String -> List String
smoothFillets isDark row col x y cell acc =
    let
        top =
            isDark (row - 1) col

        right =
            isDark row (col + 1)

        bottom =
            isDark (row + 1) col

        left =
            isDark row (col - 1)

        r =
            cell * 0.3

        addIf cond seg list =
            if cond then
                seg :: list

            else
                list

        tl =
            "M"
                ++ fmt x
                ++ " "
                ++ fmt (y + r)
                ++ "L"
                ++ fmt x
                ++ " "
                ++ fmt y
                ++ "L"
                ++ fmt (x + r)
                ++ " "
                ++ fmt y
                ++ "A"
                ++ fmt r
                ++ " "
                ++ fmt r
                ++ " 0 0 0 "
                ++ fmt x
                ++ " "
                ++ fmt (y + r)
                ++ "Z"

        tr =
            "M"
                ++ fmt (x + cell - r)
                ++ " "
                ++ fmt y
                ++ "L"
                ++ fmt (x + cell)
                ++ " "
                ++ fmt y
                ++ "L"
                ++ fmt (x + cell)
                ++ " "
                ++ fmt (y + r)
                ++ "A"
                ++ fmt r
                ++ " "
                ++ fmt r
                ++ " 0 0 0 "
                ++ fmt (x + cell - r)
                ++ " "
                ++ fmt y
                ++ "Z"

        br =
            "M"
                ++ fmt (x + cell)
                ++ " "
                ++ fmt (y + cell - r)
                ++ "L"
                ++ fmt (x + cell)
                ++ " "
                ++ fmt (y + cell)
                ++ "L"
                ++ fmt (x + cell - r)
                ++ " "
                ++ fmt (y + cell)
                ++ "A"
                ++ fmt r
                ++ " "
                ++ fmt r
                ++ " 0 0 0 "
                ++ fmt (x + cell)
                ++ " "
                ++ fmt (y + cell - r)
                ++ "Z"

        bl =
            "M"
                ++ fmt (x + r)
                ++ " "
                ++ fmt (y + cell)
                ++ "L"
                ++ fmt x
                ++ " "
                ++ fmt (y + cell)
                ++ "L"
                ++ fmt x
                ++ " "
                ++ fmt (y + cell - r)
                ++ "A"
                ++ fmt r
                ++ " "
                ++ fmt r
                ++ " 0 0 0 "
                ++ fmt (x + r)
                ++ " "
                ++ fmt (y + cell)
                ++ "Z"
    in
    acc
        |> addIf (top && left && isDark (row - 1) (col - 1)) tl
        |> addIf (top && right && isDark (row - 1) (col + 1)) tr
        |> addIf (bottom && right && isDark (row + 1) (col + 1)) br
        |> addIf (bottom && left && isDark (row + 1) (col - 1)) bl


renderEyes : Design -> Layout -> Int -> String -> String -> String
renderEyes design layout n frameFill ballFill =
    let
        positions =
            [ ( 0, 0 )
            , ( 0, n - 7 )
            , ( n - 7, 0 )
            ]

        framePath =
            positions
                |> List.map (\( row, col ) -> eyeFramePath design.eyeFrame layout row col)
                |> String.concat

        ballPath =
            positions
                |> List.map (\( row, col ) -> eyeBallPath design.eyeBall layout row col)
                |> String.concat
    in
    "<path d=\""
        ++ framePath
        ++ "\" fill=\""
        ++ frameFill
        ++ "\" fill-rule=\"evenodd\"/><path d=\""
        ++ ballPath
        ++ "\" fill=\""
        ++ ballFill
        ++ "\"/>"


eyeFramePath : EyeFrameShape -> Layout -> Int -> Int -> String
eyeFramePath shape layout row col =
    let
        cell =
            layout.cell

        x =
            layout.qrOriginX + toFloat col * cell

        y =
            layout.qrOriginY + toFloat row * cell

        outer =
            7 * cell

        inner =
            5 * cell
    in
    case shape of
        EyeSquare ->
            rectPath x y outer outer
                ++ rectPath (x + cell) (y + cell) inner inner

        EyeRound ->
            let
                rOut =
                    1.5 * cell

                rIn =
                    0.85 * cell
            in
            roundedRectPath x y outer outer rOut rOut rOut rOut
                ++ roundedRectPath (x + cell) (y + cell) inner inner rIn rIn rIn rIn

        EyeExtraRound ->
            let
                rOut =
                    2.4 * cell

                rIn =
                    1.6 * cell
            in
            roundedRectPath x y outer outer rOut rOut rOut rOut
                ++ roundedRectPath (x + cell) (y + cell) inner inner rIn rIn rIn rIn

        EyeCircle ->
            let
                cx =
                    x + 3.5 * cell

                cy =
                    y + 3.5 * cell
            in
            circlePath cx cy (3.5 * cell)
                ++ circlePath cx cy (2.5 * cell)

        EyeLeaf ->
            let
                rOut =
                    2.5 * cell

                rOutSharp =
                    0.3 * cell

                rIn =
                    1.7 * cell

                rInSharp =
                    0.15 * cell
            in
            roundedRectPath x y outer outer rOut rOutSharp rOut rOutSharp
                ++ roundedRectPath (x + cell) (y + cell) inner inner rIn rInSharp rIn rInSharp

        EyeDot ->
            let
                r =
                    cell * 0.45

                ringCells =
                    List.range 0 6
                        |> List.concatMap
                            (\dr ->
                                List.range 0 6
                                    |> List.filterMap
                                        (\dc ->
                                            if dr == 0 || dr == 6 || dc == 0 || dc == 6 then
                                                Just
                                                    (circlePath
                                                        (x + (toFloat dc + 0.5) * cell)
                                                        (y + (toFloat dr + 0.5) * cell)
                                                        r
                                                    )

                                            else
                                                Nothing
                                        )
                            )
            in
            String.concat ringCells


eyeBallPath : EyeBallShape -> Layout -> Int -> Int -> String
eyeBallPath shape layout row col =
    let
        cell =
            layout.cell

        x =
            layout.qrOriginX + toFloat (col + 2) * cell

        y =
            layout.qrOriginY + toFloat (row + 2) * cell

        s =
            3 * cell

        cx =
            x + 1.5 * cell

        cy =
            y + 1.5 * cell
    in
    case shape of
        BallSquare ->
            rectPath x y s s

        BallRound ->
            let
                r =
                    0.75 * cell
            in
            roundedRectPath x y s s r r r r

        BallCircle ->
            circlePath cx cy (1.5 * cell)

        BallClassy ->
            let
                r =
                    1.2 * cell
            in
            roundedRectPath x y s s r 0 r 0

        BallDot ->
            let
                r =
                    0.44 * cell
            in
            List.range 0 2
                |> List.concatMap
                    (\dr ->
                        List.range 0 2
                            |> List.map
                                (\dc ->
                                    circlePath
                                        (x + (toFloat dc + 0.5) * cell)
                                        (y + (toFloat dr + 0.5) * cell)
                                        r
                                )
                    )
                |> String.concat

        BallDiamond ->
            let
                r =
                    1.5 * cell
            in
            polygonPath
                [ ( cx, cy - r )
                , ( cx + r, cy )
                , ( cx, cy + r )
                , ( cx - r, cy )
                ]

        BallStar ->
            starPoints 5 cx cy (1.5 * cell) (0.72 * cell)
                |> polygonPath


renderLogo : Design -> LogoRect -> String
renderLogo design rect =
    let
        plate =
            case design.logoShape of
                LogoNone ->
                    ""

                LogoSquare ->
                    "<rect x=\""
                        ++ fmt rect.boxX
                        ++ "\" y=\""
                        ++ fmt rect.boxY
                        ++ "\" width=\""
                        ++ fmt rect.boxW
                        ++ "\" height=\""
                        ++ fmt rect.boxH
                        ++ "\" fill=\""
                        ++ escapeXml design.logoBg
                        ++ "\"/>"

                LogoRound ->
                    let
                        rx =
                            min rect.boxW rect.boxH * 0.18
                    in
                    "<rect x=\""
                        ++ fmt rect.boxX
                        ++ "\" y=\""
                        ++ fmt rect.boxY
                        ++ "\" width=\""
                        ++ fmt rect.boxW
                        ++ "\" height=\""
                        ++ fmt rect.boxH
                        ++ "\" rx=\""
                        ++ fmt rx
                        ++ "\" ry=\""
                        ++ fmt rx
                        ++ "\" fill=\""
                        ++ escapeXml design.logoBg
                        ++ "\"/>"

                LogoCircle ->
                    let
                        r =
                            max rect.boxW rect.boxH / 2
                    in
                    "<circle cx=\""
                        ++ fmt rect.centerX
                        ++ "\" cy=\""
                        ++ fmt rect.centerY
                        ++ "\" r=\""
                        ++ fmt r
                        ++ "\" fill=\""
                        ++ escapeXml design.logoBg
                        ++ "\"/>"

        clipAttr =
            case design.logoShape of
                LogoRound ->
                    " clip-path=\"url(#qrkr-logo-clip)\""

                LogoCircle ->
                    " clip-path=\"url(#qrkr-logo-clip)\""

                _ ->
                    ""

        image =
            "<image href=\""
                ++ escapeXml rect.href
                ++ "\" x=\""
                ++ fmt rect.imgX
                ++ "\" y=\""
                ++ fmt rect.imgY
                ++ "\" width=\""
                ++ fmt rect.imgW
                ++ "\" height=\""
                ++ fmt rect.imgH
                ++ "\" preserveAspectRatio=\"xMidYMid meet\""
                ++ clipAttr
                ++ "/>"
    in
    plate ++ image


rectPath : Float -> Float -> Float -> Float -> String
rectPath x y w h =
    "M"
        ++ fmt x
        ++ " "
        ++ fmt y
        ++ "L"
        ++ fmt (x + w)
        ++ " "
        ++ fmt y
        ++ "L"
        ++ fmt (x + w)
        ++ " "
        ++ fmt (y + h)
        ++ "L"
        ++ fmt x
        ++ " "
        ++ fmt (y + h)
        ++ "Z"


roundedRectPath : Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> String
roundedRectPath x y w h rawTL rawTR rawBR rawBL =
    let
        maxR =
            min (w / 2) (h / 2)

        rTL =
            clamp 0 maxR rawTL

        rTR =
            clamp 0 maxR rawTR

        rBR =
            clamp 0 maxR rawBR

        rBL =
            clamp 0 maxR rawBL

        arc r tx ty =
            if r > 0 then
                "A" ++ fmt r ++ " " ++ fmt r ++ " 0 0 1 " ++ fmt tx ++ " " ++ fmt ty

            else
                ""
    in
    "M"
        ++ fmt (x + rTL)
        ++ " "
        ++ fmt y
        ++ "L"
        ++ fmt (x + w - rTR)
        ++ " "
        ++ fmt y
        ++ arc rTR (x + w) (y + rTR)
        ++ "L"
        ++ fmt (x + w)
        ++ " "
        ++ fmt (y + h - rBR)
        ++ arc rBR (x + w - rBR) (y + h)
        ++ "L"
        ++ fmt (x + rBL)
        ++ " "
        ++ fmt (y + h)
        ++ arc rBL x (y + h - rBL)
        ++ "L"
        ++ fmt x
        ++ " "
        ++ fmt (y + rTL)
        ++ arc rTL (x + rTL) y
        ++ "Z"


circlePath : Float -> Float -> Float -> String
circlePath cx cy r =
    "M"
        ++ fmt (cx - r)
        ++ " "
        ++ fmt cy
        ++ "A"
        ++ fmt r
        ++ " "
        ++ fmt r
        ++ " 0 1 0 "
        ++ fmt (cx + r)
        ++ " "
        ++ fmt cy
        ++ "A"
        ++ fmt r
        ++ " "
        ++ fmt r
        ++ " 0 1 0 "
        ++ fmt (cx - r)
        ++ " "
        ++ fmt cy
        ++ "Z"


polygonPath : List ( Float, Float ) -> String
polygonPath points =
    case points of
        [] ->
            ""

        ( x0, y0 ) :: rest ->
            "M"
                ++ fmt x0
                ++ " "
                ++ fmt y0
                ++ (rest
                        |> List.map (\( x, y ) -> "L" ++ fmt x ++ " " ++ fmt y)
                        |> String.concat
                   )
                ++ "Z"


starPoints : Int -> Float -> Float -> Float -> Float -> List ( Float, Float )
starPoints spikes cx cy outerR innerR =
    let
        total =
            spikes * 2

        step =
            2 * pi / toFloat total
    in
    List.range 0 (total - 1)
        |> List.map
            (\index ->
                let
                    angle =
                        -pi / 2 + toFloat index * step

                    r =
                        if modBy 2 index == 0 then
                            outerR

                        else
                            innerR
                in
                ( cx + cos angle * r, cy + sin angle * r )
            )


fmt : Float -> String
fmt raw =
    if isNaN raw || isInfinite raw then
        "0"

    else
        let
            scaled =
                round (raw * 100)
        in
        if scaled == 0 then
            "0"

        else
            let
                sign =
                    if scaled < 0 then
                        "-"

                    else
                        ""

                absScaled =
                    abs scaled

                whole =
                    absScaled // 100

                frac =
                    modBy 100 absScaled
            in
            if frac == 0 then
                sign ++ String.fromInt whole

            else if modBy 10 frac == 0 then
                sign ++ String.fromInt whole ++ "." ++ String.fromInt (frac // 10)

            else if frac < 10 then
                sign ++ String.fromInt whole ++ ".0" ++ String.fromInt frac

            else
                sign ++ String.fromInt whole ++ "." ++ String.fromInt frac


escapeXml : String -> String
escapeXml value =
    value
        |> String.replace "&" "&amp;"
        |> String.replace "<" "&lt;"
        |> String.replace ">" "&gt;"
        |> String.replace "\"" "&quot;"
        |> String.replace "'" "&#39;"
