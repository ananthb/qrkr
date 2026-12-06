module Qrkr.Design exposing (..)

import Dict exposing (Dict)
import Json.Decode
import Json.Encode
import String
import Url


type Ecc
    = L
    | M
    | Q
    | H


type DotShape
    = Square
    | Round
    | ExtraRound
    | Dots
    | Classy
    | ClassyRound
    | Diamond
    | Star
    | BarsH
    | BarsV
    | Smooth


type EyeFrameShape
    = EyeSquare
    | EyeRound
    | EyeExtraRound
    | EyeCircle
    | EyeLeaf
    | EyeDot


type EyeBallShape
    = BallSquare
    | BallRound
    | BallCircle
    | BallClassy
    | BallDot
    | BallDiamond
    | BallStar


type GradientType
    = Solid
    | LinearGradient
    | RadialGradient


type LogoShape
    = LogoNone
    | LogoSquare
    | LogoRound
    | LogoCircle


type FrameStyle
    = NoFrame
    | FrameSquare
    | FrameRounded
    | FrameBanner


type alias Design =
    { size : Int
    , ecc : Ecc
    , margin : Int
    , body : DotShape
    , eyeFrame : EyeFrameShape
    , eyeBall : EyeBallShape
    , fg : String
    , fg2 : String
    , gradient : GradientType
    , gradientAngle : Int
    , eyeFrameColor : Maybe String
    , eyeBallColor : Maybe String
    , bg : String
    , bgTransparent : Bool
    , logo : Maybe String
    , logoSize : Int
    , logoMargin : Int
    , logoShape : LogoShape
    , logoBg : String
    , logoExcavate : Bool
    , logoAspect : Float
    , frame : FrameStyle
    , frameText : String
    , frameColor : String
    , frameTextColor : String
    }


default : Design
default =
    { size = 512
    , ecc = M
    , margin = 4
    , body = Smooth
    , eyeFrame = EyeExtraRound
    , eyeBall = BallRound
    , fg = "#111111"
    , fg2 = "#111111"
    , gradient = Solid
    , gradientAngle = 45
    , eyeFrameColor = Nothing
    , eyeBallColor = Nothing
    , bg = "#FFFFFF"
    , bgTransparent = False
    , logo = Nothing
    , logoSize = 22
    , logoMargin = 1
    , logoShape = LogoRound
    , logoBg = "#FFFFFF"
    , logoExcavate = True
    , logoAspect = 1.0
    , frame = NoFrame
    , frameText = ""
    , frameColor = "#111111"
    , frameTextColor = "#FFFFFF"
    }


eccFromString : String -> Ecc
eccFromString value =
    case String.toUpper (String.trim value) of
        "L" ->
            L

        "Q" ->
            Q

        "H" ->
            H

        _ ->
            M


eccToString : Ecc -> String
eccToString ecc =
    case ecc of
        L ->
            "L"

        M ->
            "M"

        Q ->
            "Q"

        H ->
            "H"


dotShapeFromString : String -> Maybe DotShape
dotShapeFromString value =
    case String.toLower value of
        "square" ->
            Just Square

        "rounded" ->
            Just Round

        "extra-rounded" ->
            Just ExtraRound

        "dots" ->
            Just Dots

        "classy" ->
            Just Classy

        "classy-rounded" ->
            Just ClassyRound

        "diamond" ->
            Just Diamond

        "star" ->
            Just Star

        "bars-h" ->
            Just BarsH

        "bars-v" ->
            Just BarsV

        "smooth" ->
            Just Smooth

        _ ->
            Nothing


dotShapeToString : DotShape -> String
dotShapeToString shape =
    case shape of
        Square ->
            "square"

        Round ->
            "rounded"

        ExtraRound ->
            "extra-rounded"

        Dots ->
            "dots"

        Classy ->
            "classy"

        ClassyRound ->
            "classy-rounded"

        Diamond ->
            "diamond"

        Star ->
            "star"

        BarsH ->
            "bars-h"

        BarsV ->
            "bars-v"

        Smooth ->
            "smooth"


eyeFrameFromString : String -> Maybe EyeFrameShape
eyeFrameFromString value =
    case String.toLower value of
        "square" ->
            Just EyeSquare

        "rounded" ->
            Just EyeRound

        "extra-rounded" ->
            Just EyeExtraRound

        "circle" ->
            Just EyeCircle

        "leaf" ->
            Just EyeLeaf

        "dot" ->
            Just EyeDot

        _ ->
            Nothing


eyeFrameToString : EyeFrameShape -> String
eyeFrameToString shape =
    case shape of
        EyeSquare ->
            "square"

        EyeRound ->
            "rounded"

        EyeExtraRound ->
            "extra-rounded"

        EyeCircle ->
            "circle"

        EyeLeaf ->
            "leaf"

        EyeDot ->
            "dot"


eyeBallFromString : String -> Maybe EyeBallShape
eyeBallFromString value =
    case String.toLower value of
        "square" ->
            Just BallSquare

        "rounded" ->
            Just BallRound

        "circle" ->
            Just BallCircle

        "classy" ->
            Just BallClassy

        "dot" ->
            Just BallDot

        "diamond" ->
            Just BallDiamond

        "star" ->
            Just BallStar

        _ ->
            Nothing


eyeBallToString : EyeBallShape -> String
eyeBallToString shape =
    case shape of
        BallSquare ->
            "square"

        BallRound ->
            "rounded"

        BallCircle ->
            "circle"

        BallClassy ->
            "classy"

        BallDot ->
            "dot"

        BallDiamond ->
            "diamond"

        BallStar ->
            "star"


gradientFromString : String -> Maybe GradientType
gradientFromString value =
    case String.toLower value of
        "solid" ->
            Just Solid

        "linear" ->
            Just LinearGradient

        "radial" ->
            Just RadialGradient

        _ ->
            Nothing


gradientToString : GradientType -> String
gradientToString gradient =
    case gradient of
        Solid ->
            "solid"

        LinearGradient ->
            "linear"

        RadialGradient ->
            "radial"


logoShapeFromString : String -> Maybe LogoShape
logoShapeFromString value =
    case String.toLower value of
        "none" ->
            Just LogoNone

        "square" ->
            Just LogoSquare

        "rounded" ->
            Just LogoRound

        "circle" ->
            Just LogoCircle

        _ ->
            Nothing


logoShapeToString : LogoShape -> String
logoShapeToString shape =
    case shape of
        LogoNone ->
            "none"

        LogoSquare ->
            "square"

        LogoRound ->
            "rounded"

        LogoCircle ->
            "circle"


frameFromString : String -> Maybe FrameStyle
frameFromString value =
    case String.toLower value of
        "none" ->
            Just NoFrame

        "square" ->
            Just FrameSquare

        "rounded" ->
            Just FrameRounded

        "banner" ->
            Just FrameBanner

        _ ->
            Nothing


frameToString : FrameStyle -> String
frameToString frame =
    case frame of
        NoFrame ->
            "none"

        FrameSquare ->
            "square"

        FrameRounded ->
            "rounded"

        FrameBanner ->
            "banner"


canonical : Design -> Design
canonical design =
    { size = clamp 64 4096 design.size
    , ecc = design.ecc
    , margin = clamp 0 16 design.margin
    , body = design.body
    , eyeFrame = design.eyeFrame
    , eyeBall = design.eyeBall
    , fg = normalizeColor default.fg design.fg
    , fg2 = normalizeColor default.fg2 design.fg2
    , gradient = design.gradient
    , gradientAngle = clamp 0 359 design.gradientAngle
    , eyeFrameColor = normalizeMaybeColor design.eyeFrameColor
    , eyeBallColor = normalizeMaybeColor design.eyeBallColor
    , bg = normalizeColor default.bg design.bg
    , bgTransparent = design.bgTransparent
    , logo = Maybe.andThen validLogo design.logo
    , logoSize = clamp 10 35 design.logoSize
    , logoMargin = clamp 0 4 design.logoMargin
    , logoShape = design.logoShape
    , logoBg = normalizeColor default.logoBg design.logoBg
    , logoExcavate = design.logoExcavate
    , logoAspect = canonicalAspect design.logoAspect
    , frame = design.frame
    , frameText = design.frameText
    , frameColor = normalizeColor default.frameColor design.frameColor
    , frameTextColor = normalizeColor default.frameTextColor design.frameTextColor
    }


canonicalAspect : Float -> Float
canonicalAspect aspect =
    if isNaN aspect || isInfinite aspect || aspect <= 0 then
        default.logoAspect

    else
        clamp 0.05 20 aspect


validLogo : String -> Maybe String
validLogo value =
    let
        lower =
            String.toLower value

        validDataUri =
            List.any (\prefix -> String.startsWith prefix lower)
                [ "data:image/png;base64,"
                , "data:image/jpeg;base64,"
                , "data:image/webp;base64,"
                , "data:image/gif;base64,"
                ]
    in
    if validDataUri || String.startsWith "https://" lower then
        Just value

    else
        Nothing


normalizeMaybeColor : Maybe String -> Maybe String
normalizeMaybeColor value =
    case value of
        Nothing ->
            Nothing

        Just color ->
            if isValidColor color then
                Just (canonicalColor color)

            else
                Nothing


normalizeColor : String -> String -> String
normalizeColor fallback value =
    if isValidColor value then
        canonicalColor value

    else
        fallback


canonicalColor : String -> String
canonicalColor rawValue =
    let
        trimmed =
            String.trim rawValue
    in
    if String.startsWith "#" trimmed then
        String.toUpper trimmed

    else
        String.toLower trimmed


isValidColor : String -> Bool
isValidColor rawValue =
    let
        value =
            String.trim rawValue

        hexValid length =
            String.length value
                == length
                + 1
                && String.startsWith "#" value
                && String.all isHexDigit (String.dropLeft 1 value)
    in
    hexValid 3
        || hexValid 6
        || hexValid 8
        || List.member (String.toLower value) cssColorNames


isHexDigit : Char -> Bool
isHexDigit char =
    let
        code =
            Char.toCode char
    in
    (code >= Char.toCode '0' && code <= Char.toCode '9')
        || (code >= Char.toCode 'a' && code <= Char.toCode 'f')
        || (code >= Char.toCode 'A' && code <= Char.toCode 'F')


cssColorNames : List String
cssColorNames =
    [ "black"
    , "white"
    , "red"
    , "green"
    , "blue"
    , "yellow"
    , "cyan"
    , "magenta"
    , "gray"
    , "grey"
    , "orange"
    , "purple"
    , "transparent"
    ]


contrastWarning : Design -> Bool
contrastWarning design =
    let
        background =
            if design.bgTransparent then
                "#FFFFFF"

            else
                design.bg

        insufficient color =
            contrastRatio color background < 3
    in
    insufficient design.fg
        || (design.gradient /= Solid && insufficient design.fg2)


contrastRatio : String -> String -> Float
contrastRatio first second =
    case ( relativeLuminance first, relativeLuminance second ) of
        ( Just a, Just b ) ->
            (max a b + 0.05) / (min a b + 0.05)

        _ ->
            21


relativeLuminance : String -> Maybe Float
relativeLuminance color =
    colorChannels color
        |> Maybe.map
            (\( red, green, blue ) ->
                0.2126
                    * linearChannel red
                    + 0.7152
                    * linearChannel green
                    + 0.0722
                    * linearChannel blue
            )


linearChannel : Int -> Float
linearChannel channel =
    let
        value =
            toFloat channel / 255
    in
    if value <= 0.04045 then
        value / 12.92

    else
        ((value + 0.055) / 1.055) ^ 2.4


colorChannels : String -> Maybe ( Int, Int, Int )
colorChannels rawColor =
    let
        color =
            String.toLower (String.trim rawColor)

        fromHex red green blue =
            Maybe.map3 (\r g b -> ( r, g, b ))
                (hexToInt red)
                (hexToInt green)
                (hexToInt blue)
    in
    case String.toList color of
        '#' :: r :: g :: b :: [] ->
            fromHex (String.fromList [ r, r ]) (String.fromList [ g, g ]) (String.fromList [ b, b ])

        '#' :: r1 :: r2 :: g1 :: g2 :: b1 :: b2 :: [] ->
            fromHex (String.fromList [ r1, r2 ]) (String.fromList [ g1, g2 ]) (String.fromList [ b1, b2 ])

        '#' :: r1 :: r2 :: g1 :: g2 :: b1 :: b2 :: _ :: _ :: [] ->
            fromHex (String.fromList [ r1, r2 ]) (String.fromList [ g1, g2 ]) (String.fromList [ b1, b2 ])

        _ ->
            namedChannels color


namedChannels : String -> Maybe ( Int, Int, Int )
namedChannels color =
    case color of
        "black" ->
            Just ( 0, 0, 0 )

        "white" ->
            Just ( 255, 255, 255 )

        "red" ->
            Just ( 255, 0, 0 )

        "green" ->
            Just ( 0, 128, 0 )

        "blue" ->
            Just ( 0, 0, 255 )

        "yellow" ->
            Just ( 255, 255, 0 )

        "cyan" ->
            Just ( 0, 255, 255 )

        "magenta" ->
            Just ( 255, 0, 255 )

        "gray" ->
            Just ( 128, 128, 128 )

        "grey" ->
            Just ( 128, 128, 128 )

        "orange" ->
            Just ( 255, 165, 0 )

        "purple" ->
            Just ( 128, 0, 128 )

        "transparent" ->
            Just ( 255, 255, 255 )

        _ ->
            Nothing


hexToInt : String -> Maybe Int
hexToInt value =
    if value == "" || not (String.all isHexDigit value) then
        Nothing

    else
        Just (String.foldl (\char total -> total * 16 + hexDigitValue char) 0 value)


hexDigitValue : Char -> Int
hexDigitValue char =
    let
        code =
            Char.toCode char
    in
    if code <= Char.toCode '9' then
        code - Char.toCode '0'

    else if code >= Char.toCode 'a' then
        code - Char.toCode 'a' + 10

    else
        code - Char.toCode 'A' + 10


toQuery : Design -> String
toQuery rawDesign =
    let
        design =
            canonical rawDesign

        whenChanged value fallback encode =
            if value == fallback then
                Nothing

            else
                Just (encode value)

        stringChanged value fallback =
            whenChanged value fallback identity

        intChanged value fallback =
            whenChanged value fallback String.fromInt

        floatChanged value fallback =
            whenChanged value fallback String.fromFloat

        boolChanged value fallback =
            whenChanged value
                fallback
                (\flag ->
                    if flag then
                        "true"

                    else
                        "false"
                )

        maybeValue value =
            Maybe.map identity value

        fields =
            [ ( "size", intChanged design.size default.size )
            , ( "ecc", stringChanged (eccToString design.ecc) (eccToString default.ecc) )
            , ( "margin", intChanged design.margin default.margin )
            , ( "body", stringChanged (dotShapeToString design.body) (dotShapeToString default.body) )
            , ( "eyeFrame", stringChanged (eyeFrameToString design.eyeFrame) (eyeFrameToString default.eyeFrame) )
            , ( "eyeBall", stringChanged (eyeBallToString design.eyeBall) (eyeBallToString default.eyeBall) )
            , ( "fg", stringChanged design.fg default.fg )
            , ( "fg2", stringChanged design.fg2 default.fg2 )
            , ( "gradient", stringChanged (gradientToString design.gradient) (gradientToString default.gradient) )
            , ( "gradientAngle", intChanged design.gradientAngle default.gradientAngle )
            , ( "eyeFrameColor", maybeValue design.eyeFrameColor )
            , ( "eyeBallColor", maybeValue design.eyeBallColor )
            , ( "bg", stringChanged design.bg default.bg )
            , ( "transparent", boolChanged design.bgTransparent default.bgTransparent )
            , ( "logo", maybeValue design.logo )
            , ( "logoSize", intChanged design.logoSize default.logoSize )
            , ( "logoMargin", intChanged design.logoMargin default.logoMargin )
            , ( "logoShape", stringChanged (logoShapeToString design.logoShape) (logoShapeToString default.logoShape) )
            , ( "logoBg", stringChanged design.logoBg default.logoBg )
            , ( "logoExcavate", boolChanged design.logoExcavate default.logoExcavate )
            , ( "logoAspect", floatChanged design.logoAspect default.logoAspect )
            , ( "frame", stringChanged (frameToString design.frame) (frameToString default.frame) )
            , ( "frameText", stringChanged design.frameText default.frameText )
            , ( "frameColor", stringChanged design.frameColor default.frameColor )
            , ( "frameTextColor", stringChanged design.frameTextColor default.frameTextColor )
            ]
    in
    fields
        |> List.filterMap
            (\( key, value ) ->
                Maybe.map (\item -> Url.percentEncode key ++ "=" ++ Url.percentEncode item) value
            )
        |> String.join "&"


fromQuery : String -> Result String Design
fromQuery rawQuery =
    let
        withoutPrefix =
            if String.startsWith "?" rawQuery then
                String.dropLeft 1 rawQuery

            else
                rawQuery
    in
    withoutPrefix
        |> String.split "&"
        |> List.filter ((/=) "")
        |> List.foldl addQueryPair (Ok Dict.empty)
        |> Result.andThen designFromQueryDict


addQueryPair : String -> Result String (Dict String String) -> Result String (Dict String String)
addQueryPair pair result =
    case result of
        Err error ->
            Err error

        Ok values ->
            let
                ( rawKey, rawValue ) =
                    splitQueryPair pair
            in
            case ( decodeQueryComponent rawKey, decodeQueryComponent rawValue ) of
                ( Just key, Just value ) ->
                    Ok (Dict.insert key value values)

                _ ->
                    Err "Invalid percent encoding in query string"


splitQueryPair : String -> ( String, String )
splitQueryPair pair =
    case String.indexes "=" pair |> List.head of
        Just index ->
            ( String.left index pair, String.dropLeft (index + 1) pair )

        Nothing ->
            ( pair, "" )


decodeQueryComponent : String -> Maybe String
decodeQueryComponent value =
    Url.percentDecode (String.replace "+" " " value)


type alias QueryConversion =
    { queryKey : String
    , jsonKey : String
    , convert : String -> Result String Json.Encode.Value
    }


designFromQueryDict : Dict String String -> Result String Design
designFromQueryDict values =
    queryConversions
        |> List.foldl (convertQueryField values) (Ok [])
        |> Result.map (List.reverse >> Json.Encode.object)
        |> Result.andThen
            (Json.Decode.decodeValue designDecoder
                >> Result.mapError Json.Decode.errorToString
            )


convertQueryField : Dict String String -> QueryConversion -> Result String (List ( String, Json.Encode.Value )) -> Result String (List ( String, Json.Encode.Value ))
convertQueryField values conversion result =
    case ( result, Dict.get conversion.queryKey values ) of
        ( Ok fields, Just rawValue ) ->
            conversion.convert rawValue
                |> Result.map (\value -> ( conversion.jsonKey, value ) :: fields)
                |> Result.mapError (\error -> conversion.queryKey ++ ": " ++ error)

        _ ->
            result


queryConversions : List QueryConversion
queryConversions =
    [ QueryConversion "size" "size" queryInt
    , QueryConversion "ecc" "ecc" (queryEnum eccQueryValue)
    , QueryConversion "margin" "margin" queryInt
    , QueryConversion "body" "body" (queryEnum (dotShapeFromString >> Maybe.map dotShapeToString))
    , QueryConversion "eyeFrame" "eyeFrame" (queryEnum (eyeFrameFromString >> Maybe.map eyeFrameToString))
    , QueryConversion "eyeBall" "eyeBall" (queryEnum (eyeBallFromString >> Maybe.map eyeBallToString))
    , QueryConversion "fg" "fg" (Ok << Json.Encode.string)
    , QueryConversion "fg2" "fg2" (Ok << Json.Encode.string)
    , QueryConversion "gradient" "gradient" (queryEnum (gradientFromString >> Maybe.map gradientToString))
    , QueryConversion "gradientAngle" "gradientAngle" queryInt
    , QueryConversion "eyeFrameColor" "eyeFrameColor" (Ok << Json.Encode.string)
    , QueryConversion "eyeBallColor" "eyeBallColor" (Ok << Json.Encode.string)
    , QueryConversion "bg" "bg" (Ok << Json.Encode.string)
    , QueryConversion "transparent" "bgTransparent" queryBool
    , QueryConversion "logo" "logo" (Ok << Json.Encode.string)
    , QueryConversion "logoSize" "logoSize" queryInt
    , QueryConversion "logoMargin" "logoMargin" queryInt
    , QueryConversion "logoShape" "logoShape" (queryEnum (logoShapeFromString >> Maybe.map logoShapeToString))
    , QueryConversion "logoBg" "logoBg" (Ok << Json.Encode.string)
    , QueryConversion "logoExcavate" "logoExcavate" queryBool
    , QueryConversion "logoAspect" "logoAspect" queryFloat
    , QueryConversion "frame" "frame" (queryEnum (frameFromString >> Maybe.map frameToString))
    , QueryConversion "frameText" "frameText" (Ok << Json.Encode.string)
    , QueryConversion "frameColor" "frameColor" (Ok << Json.Encode.string)
    , QueryConversion "frameTextColor" "frameTextColor" (Ok << Json.Encode.string)
    ]


eccQueryValue : String -> Maybe String
eccQueryValue value =
    case String.toUpper (String.trim value) of
        "L" ->
            Just "L"

        "M" ->
            Just "M"

        "Q" ->
            Just "Q"

        "H" ->
            Just "H"

        _ ->
            Nothing


queryInt : String -> Result String Json.Encode.Value
queryInt value =
    case String.toInt value of
        Just parsed ->
            Ok (Json.Encode.int parsed)

        Nothing ->
            let
                digits =
                    if String.startsWith "-" value || String.startsWith "+" value then
                        String.dropLeft 1 value

                    else
                        value
            in
            if digits /= "" && String.all isNumericDigit digits then
                Ok
                    (Json.Encode.int
                        (if String.startsWith "-" value then
                            -1000000

                         else
                            1000000
                        )
                    )

            else
                Err "expected an integer"


isNumericDigit : Char -> Bool
isNumericDigit char =
    Char.toCode char >= Char.toCode '0' && Char.toCode char <= Char.toCode '9'


queryFloat : String -> Result String Json.Encode.Value
queryFloat value =
    String.toFloat value
        |> Maybe.map (Json.Encode.float >> Ok)
        |> Maybe.withDefault (Err "expected a number")


queryBool : String -> Result String Json.Encode.Value
queryBool value =
    case String.toLower value of
        "true" ->
            Ok (Json.Encode.bool True)

        "false" ->
            Ok (Json.Encode.bool False)

        "1" ->
            Ok (Json.Encode.bool True)

        "0" ->
            Ok (Json.Encode.bool False)

        _ ->
            Err "expected true or false"


queryEnum : (String -> Maybe String) -> String -> Result String Json.Encode.Value
queryEnum parser value =
    parser value
        |> Maybe.map (Json.Encode.string >> Ok)
        |> Maybe.withDefault (Err "unknown value")


designDecoder : Json.Decode.Decoder Design
designDecoder =
    Json.Decode.succeed Design
        |> apply (optionalField "size" Json.Decode.int default.size)
        |> apply (optionalField "ecc" (unionDecoder (eccFromString >> Just)) default.ecc)
        |> apply (optionalField "margin" Json.Decode.int default.margin)
        |> apply (optionalField "body" (unionDecoder dotShapeFromString) default.body)
        |> apply (optionalField "eyeFrame" (unionDecoder eyeFrameFromString) default.eyeFrame)
        |> apply (optionalField "eyeBall" (unionDecoder eyeBallFromString) default.eyeBall)
        |> apply (optionalField "fg" Json.Decode.string default.fg)
        |> apply (optionalField "fg2" Json.Decode.string default.fg2)
        |> apply (optionalField "gradient" (unionDecoder gradientFromString) default.gradient)
        |> apply (optionalField "gradientAngle" Json.Decode.int default.gradientAngle)
        |> apply (optionalMaybeField "eyeFrameColor")
        |> apply (optionalMaybeField "eyeBallColor")
        |> apply (optionalField "bg" Json.Decode.string default.bg)
        |> apply (optionalField "bgTransparent" Json.Decode.bool default.bgTransparent)
        |> apply (optionalMaybeField "logo")
        |> apply (optionalField "logoSize" Json.Decode.int default.logoSize)
        |> apply (optionalField "logoMargin" Json.Decode.int default.logoMargin)
        |> apply (optionalField "logoShape" (unionDecoder logoShapeFromString) default.logoShape)
        |> apply (optionalField "logoBg" Json.Decode.string default.logoBg)
        |> apply (optionalField "logoExcavate" Json.Decode.bool default.logoExcavate)
        |> apply (optionalField "logoAspect" Json.Decode.float default.logoAspect)
        |> apply (optionalField "frame" (unionDecoder frameFromString) default.frame)
        |> apply (optionalField "frameText" Json.Decode.string default.frameText)
        |> apply (optionalField "frameColor" Json.Decode.string default.frameColor)
        |> apply (optionalField "frameTextColor" Json.Decode.string default.frameTextColor)
        |> Json.Decode.map canonical


apply : Json.Decode.Decoder a -> Json.Decode.Decoder (a -> b) -> Json.Decode.Decoder b
apply value function =
    Json.Decode.map2 (\fn item -> fn item) function value


optionalField : String -> Json.Decode.Decoder a -> a -> Json.Decode.Decoder a
optionalField key decoder fallback =
    Json.Decode.oneOf
        [ Json.Decode.field key decoder
        , Json.Decode.succeed fallback
        ]


optionalMaybeField : String -> Json.Decode.Decoder (Maybe String)
optionalMaybeField key =
    Json.Decode.oneOf
        [ Json.Decode.field key (Json.Decode.nullable Json.Decode.string)
        , Json.Decode.succeed Nothing
        ]


unionDecoder : (String -> Maybe a) -> Json.Decode.Decoder a
unionDecoder parser =
    Json.Decode.string
        |> Json.Decode.andThen
            (\value ->
                case parser value of
                    Just parsed ->
                        Json.Decode.succeed parsed

                    Nothing ->
                        Json.Decode.fail "Unknown design option"
            )


designEncoder : Design -> Json.Encode.Value
designEncoder rawDesign =
    let
        design =
            canonical rawDesign

        maybeString value =
            Maybe.map Json.Encode.string value
                |> Maybe.withDefault Json.Encode.null
    in
    Json.Encode.object
        [ ( "size", Json.Encode.int design.size )
        , ( "ecc", Json.Encode.string (eccToString design.ecc) )
        , ( "margin", Json.Encode.int design.margin )
        , ( "body", Json.Encode.string (dotShapeToString design.body) )
        , ( "eyeFrame", Json.Encode.string (eyeFrameToString design.eyeFrame) )
        , ( "eyeBall", Json.Encode.string (eyeBallToString design.eyeBall) )
        , ( "fg", Json.Encode.string design.fg )
        , ( "fg2", Json.Encode.string design.fg2 )
        , ( "gradient", Json.Encode.string (gradientToString design.gradient) )
        , ( "gradientAngle", Json.Encode.int design.gradientAngle )
        , ( "eyeFrameColor", maybeString design.eyeFrameColor )
        , ( "eyeBallColor", maybeString design.eyeBallColor )
        , ( "bg", Json.Encode.string design.bg )
        , ( "bgTransparent", Json.Encode.bool design.bgTransparent )
        , ( "logo", maybeString design.logo )
        , ( "logoSize", Json.Encode.int design.logoSize )
        , ( "logoMargin", Json.Encode.int design.logoMargin )
        , ( "logoShape", Json.Encode.string (logoShapeToString design.logoShape) )
        , ( "logoBg", Json.Encode.string design.logoBg )
        , ( "logoExcavate", Json.Encode.bool design.logoExcavate )
        , ( "logoAspect", Json.Encode.float design.logoAspect )
        , ( "frame", Json.Encode.string (frameToString design.frame) )
        , ( "frameText", Json.Encode.string design.frameText )
        , ( "frameColor", Json.Encode.string design.frameColor )
        , ( "frameTextColor", Json.Encode.string design.frameTextColor )
        ]
