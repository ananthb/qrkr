module Qrkr.Utf8 exposing (toBytes)

{-| Hand-written UTF-8 encoding. Elm source strings can contain UTF-16
surrogate pairs, so pairs are combined before emitting four-byte sequences.
Unpaired surrogates are replaced with U+FFFD.
-}


toBytes : String -> List Int
toBytes value =
    let
        ( pending, reversed ) =
            String.foldl encodeChar ( Nothing, [] ) value

        finished =
            case pending of
                Just _ ->
                    addCodepoint 0xFFFD reversed

                Nothing ->
                    reversed
    in
    List.reverse finished


encodeChar : Char -> ( Maybe Int, List Int ) -> ( Maybe Int, List Int )
encodeChar char ( pending, reversed ) =
    let
        code =
            Char.toCode char

        withPending =
            case pending of
                Just _ ->
                    addCodepoint 0xFFFD reversed

                Nothing ->
                    reversed
    in
    if isHighSurrogate code then
        ( Just code, withPending )

    else if isLowSurrogate code then
        case pending of
            Just high ->
                ( Nothing, addCodepoint (combineSurrogates high code) reversed )

            Nothing ->
                ( Nothing, addCodepoint 0xFFFD reversed )

    else
        ( Nothing, addCodepoint code withPending )


isHighSurrogate : Int -> Bool
isHighSurrogate code =
    code >= 0xD800 && code <= 0xDBFF


isLowSurrogate : Int -> Bool
isLowSurrogate code =
    code >= 0xDC00 && code <= 0xDFFF


combineSurrogates : Int -> Int -> Int
combineSurrogates high low =
    0x00010000 + (high - 0xD800) * 0x0400 + (low - 0xDC00)


addCodepoint : Int -> List Int -> List Int
addCodepoint rawCode reversed =
    let
        code =
            if rawCode > 0x0010FFFF || isHighSurrogate rawCode || isLowSurrogate rawCode || rawCode < 0 then
                0xFFFD

            else
                rawCode

        bytes =
            if code <= 0x7F then
                [ code ]

            else if code <= 0x07FF then
                [ 0xC0 + code // 0x40
                , 0x80 + modBy 0x40 code
                ]

            else if code <= 0xFFFF then
                [ 0xE0 + code // 0x1000
                , 0x80 + modBy 0x40 (code // 0x40)
                , 0x80 + modBy 0x40 code
                ]

            else
                [ 0xF0 + code // 0x00040000
                , 0x80 + modBy 0x40 (code // 0x1000)
                , 0x80 + modBy 0x40 (code // 0x40)
                , 0x80 + modBy 0x40 code
                ]
    in
    List.foldl (\byte result -> byte :: result) reversed bytes
