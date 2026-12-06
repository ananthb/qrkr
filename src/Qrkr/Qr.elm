module Qrkr.Qr exposing (Matrix, Qr, encode, moduleAt, size)

import Array exposing (Array)
import Bitwise
import Qrkr.Design exposing (Ecc(..))
import Qrkr.Galois
import Qrkr.Tables
import Qrkr.Utf8


type alias Matrix =
    { size : Int
    , cells : Array Bool
    }


type alias Qr =
    { matrix : Matrix
    , version : Int
    , ecc : Ecc
    , mask : Int
    }


type Mode
    = Numeric
    | Alphanumeric
    | Byte


type alias WorkMatrix =
    Array (Maybe Bool)


encode : { text : String, ecc : Ecc } -> Result String Qr
encode { text, ecc } =
    let
        mode =
            detectMode text

        bytes =
            if mode == Byte then
                Qrkr.Utf8.toBytes text

            else
                []

        inputLength =
            if mode == Byte then
                List.length bytes

            else
                String.length text
    in
    case chooseVersion ecc mode inputLength 1 of
        Nothing ->
            Err "content too long"

        Just version ->
            let
                data =
                    createCodewords version ecc mode inputLength text bytes
                        |> Array.fromList

                static =
                    staticMatrix version

                mask =
                    chooseMask version ecc static data

                matrix =
                    buildMatrix version ecc static data mask False
            in
            Ok { matrix = matrix, version = version, ecc = ecc, mask = mask }


size : Matrix -> Int
size matrix =
    matrix.size


moduleAt : Int -> Int -> Matrix -> Bool
moduleAt row column matrix =
    if row < 0 || column < 0 || row >= matrix.size || column >= matrix.size then
        False

    else
        Array.get (row * matrix.size + column) matrix.cells
            |> Maybe.withDefault False


detectMode : String -> Mode
detectMode text =
    if String.all isNumeric text then
        Numeric

    else if String.all isAlphanumeric text then
        Alphanumeric

    else
        Byte


isNumeric : Char -> Bool
isNumeric char =
    let
        code =
            Char.toCode char
    in
    code >= 48 && code <= 57


isAlphanumeric : Char -> Bool
isAlphanumeric char =
    isNumeric char
        || (Char.toCode char >= 65 && Char.toCode char <= 90)
        || List.member char [ ' ', '$', '%', '*', '+', '-', '.', '/', ':' ]


chooseVersion : Ecc -> Mode -> Int -> Int -> Maybe Int
chooseVersion ecc mode inputLength version =
    if version > 40 then
        Nothing

    else if segmentBitLength version mode inputLength <= Qrkr.Tables.dataCodewords version ecc * 8 then
        Just version

    else
        chooseVersion ecc mode inputLength (version + 1)


segmentBitLength : Int -> Mode -> Int -> Int
segmentBitLength version mode inputLength =
    let
        countBits =
            characterCountBits version mode

        bodyBits =
            case mode of
                Numeric ->
                    (inputLength // 3)
                        * 10
                        + (case modBy 3 inputLength of
                            1 ->
                                4

                            2 ->
                                7

                            _ ->
                                0
                          )

                Alphanumeric ->
                    (inputLength // 2) * 11 + modBy 2 inputLength * 6

                Byte ->
                    inputLength * 8
    in
    4 + countBits + bodyBits


characterCountBits : Int -> Mode -> Int
characterCountBits version mode =
    case ( version < 10, version < 27, mode ) of
        ( True, _, Numeric ) ->
            10

        ( True, _, Alphanumeric ) ->
            9

        ( True, _, Byte ) ->
            8

        ( False, True, Numeric ) ->
            12

        ( False, True, Alphanumeric ) ->
            11

        ( False, True, Byte ) ->
            16

        ( False, False, Numeric ) ->
            14

        ( False, False, Alphanumeric ) ->
            13

        ( False, False, Byte ) ->
            16


type alias BitBuilder =
    { reversedBytes : List Int
    , current : Int
    , currentBits : Int
    , length : Int
    }


emptyBuilder : BitBuilder
emptyBuilder =
    { reversedBytes = [], current = 0, currentBits = 0, length = 0 }


put : Int -> Int -> BitBuilder -> BitBuilder
put value width builder =
    let
        loop remaining accumulated =
            if remaining < 0 then
                accumulated

            else
                loop (remaining - 1)
                    (putBit (Bitwise.and 1 (Bitwise.shiftRightZfBy remaining value) == 1) accumulated)
    in
    loop (width - 1) builder


putBit : Bool -> BitBuilder -> BitBuilder
putBit dark builder =
    let
        bit =
            if dark then
                1

            else
                0

        current =
            builder.current * 2 + bit
    in
    if builder.currentBits == 7 then
        { reversedBytes = current :: builder.reversedBytes
        , current = 0
        , currentBits = 0
        , length = builder.length + 1
        }

    else
        { builder
            | current = current
            , currentBits = builder.currentBits + 1
            , length = builder.length + 1
        }


createCodewords : Int -> Ecc -> Mode -> Int -> String -> List Int -> List Int
createCodewords version ecc mode inputLength text bytes =
    let
        capacity =
            Qrkr.Tables.dataCodewords version ecc

        withHeader =
            emptyBuilder
                |> put (modeBits mode) 4
                |> put inputLength (characterCountBits version mode)
                |> writeBody mode text bytes

        available =
            capacity * 8 - withHeader.length

        withTerminator =
            put 0 (min 4 available) withHeader

        aligned =
            alignBuilder withTerminator

        dataBytes =
            List.reverse aligned.reversedBytes

        paddingCount =
            capacity - List.length dataBytes

        padding =
            List.range 0 (paddingCount - 1)
                |> List.map
                    (\index ->
                        if modBy 2 index == 0 then
                            0xEC

                        else
                            0x11
                    )
    in
    interleaveBlocks version ecc (dataBytes ++ padding)


modeBits : Mode -> Int
modeBits mode =
    case mode of
        Numeric ->
            1

        Alphanumeric ->
            2

        Byte ->
            4


writeBody : Mode -> String -> List Int -> BitBuilder -> BitBuilder
writeBody mode text bytes builder =
    case mode of
        Numeric ->
            writeNumeric (String.toList text) builder

        Alphanumeric ->
            writeAlphanumeric (String.toList text) builder

        Byte ->
            List.foldl (\byte accumulated -> put byte 8 accumulated) builder bytes


writeNumeric : List Char -> BitBuilder -> BitBuilder
writeNumeric chars builder =
    case chars of
        first :: second :: third :: rest ->
            put (digit first * 100 + digit second * 10 + digit third) 10 builder
                |> writeNumeric rest

        [ first, second ] ->
            put (digit first * 10 + digit second) 7 builder

        [ first ] ->
            put (digit first) 4 builder

        [] ->
            builder


digit : Char -> Int
digit char =
    Char.toCode char - 48


writeAlphanumeric : List Char -> BitBuilder -> BitBuilder
writeAlphanumeric chars builder =
    case chars of
        first :: second :: rest ->
            put (alphanumericValue first * 45 + alphanumericValue second) 11 builder
                |> writeAlphanumeric rest

        [ first ] ->
            put (alphanumericValue first) 6 builder

        [] ->
            builder


alphanumericValue : Char -> Int
alphanumericValue char =
    if isNumeric char then
        digit char

    else if Char.toCode char >= 65 && Char.toCode char <= 90 then
        Char.toCode char - 65 + 10

    else
        case char of
            ' ' ->
                36

            '$' ->
                37

            '%' ->
                38

            '*' ->
                39

            '+' ->
                40

            '-' ->
                41

            '.' ->
                42

            '/' ->
                43

            ':' ->
                44

            _ ->
                0


alignBuilder : BitBuilder -> BitBuilder
alignBuilder builder =
    if builder.currentBits == 0 then
        builder

    else
        let
            padding =
                8 - builder.currentBits

            byte =
                Bitwise.shiftLeftBy padding builder.current
        in
        { reversedBytes = byte :: builder.reversedBytes
        , current = 0
        , currentBits = 0
        , length = builder.length + padding
        }


type alias EncodedBlock =
    { data : Array Int
    , error : Array Int
    , dataCount : Int
    , errorCount : Int
    }


interleaveBlocks : Int -> Ecc -> List Int -> List Int
interleaveBlocks version ecc dataBytes =
    let
        specifications =
            Qrkr.Tables.rsBlocks version ecc

        ( reversedBlocks, remaining ) =
            List.foldl (encodeBlock dataBytes) ( [], dataBytes ) specifications

        blocks =
            Array.fromList (List.reverse reversedBlocks)

        maxData =
            List.foldl (\block total -> max total block.dataCount) 0 (List.reverse reversedBlocks)

        maxError =
            List.foldl (\block total -> max total block.errorCount) 0 (List.reverse reversedBlocks)

        interleaved =
            List.foldl (interleaveDataAt blocks) [] (List.range 0 (maxData - 1))
                |> (\reversed -> List.foldl (interleaveErrorAt blocks) reversed (List.range 0 (maxError - 1)))
    in
    if remaining /= [] then
        []

    else
        List.reverse interleaved


encodeBlock : List Int -> Qrkr.Tables.RsBlock -> ( List EncodedBlock, List Int ) -> ( List EncodedBlock, List Int )
encodeBlock originalData specification ( blocks, remaining ) =
    let
        data =
            List.take specification.dataCount remaining

        rest =
            List.drop specification.dataCount remaining

        errorCount =
            specification.totalCount - specification.dataCount

        error =
            Qrkr.Galois.rsRemainder errorCount data

        block =
            { data = Array.fromList data
            , error = Array.fromList error
            , dataCount = specification.dataCount
            , errorCount = errorCount
            }
    in
    ( block :: blocks, rest )


interleaveDataAt : Array EncodedBlock -> Int -> List Int -> List Int
interleaveDataAt blocks index reversed =
    Array.foldl
        (\block result ->
            if index < block.dataCount then
                (Array.get index block.data |> Maybe.withDefault 0) :: result

            else
                result
        )
        reversed
        blocks


interleaveErrorAt : Array EncodedBlock -> Int -> List Int -> List Int
interleaveErrorAt blocks index reversed =
    Array.foldl
        (\block result ->
            if index < block.errorCount then
                (Array.get index block.error |> Maybe.withDefault 0) :: result

            else
                result
        )
        reversed
        blocks


staticMatrix : Int -> WorkMatrix
staticMatrix version =
    let
        dimension =
            version * 4 + 17
    in
    Array.repeat (dimension * dimension) Nothing
        |> placeFinder dimension 0 0
        |> placeFinder dimension (dimension - 7) 0
        |> placeFinder dimension 0 (dimension - 7)
        |> placeAlignmentPatterns version dimension
        |> placeTimingPatterns dimension


placeFinder : Int -> Int -> Int -> WorkMatrix -> WorkMatrix
placeFinder dimension row column matrix =
    List.foldl
        (\rowOffset rowMatrix ->
            List.foldl
                (\columnOffset cellMatrix ->
                    let
                        dark =
                            (rowOffset >= 0 && rowOffset <= 6 && (columnOffset == 0 || columnOffset == 6))
                                || (columnOffset >= 0 && columnOffset <= 6 && (rowOffset == 0 || rowOffset == 6))
                                || (rowOffset >= 2 && rowOffset <= 4 && columnOffset >= 2 && columnOffset <= 4)
                    in
                    setWork dimension (row + rowOffset) (column + columnOffset) dark cellMatrix
                )
                rowMatrix
                (List.range -1 7)
        )
        matrix
        (List.range -1 7)


placeAlignmentPatterns : Int -> Int -> WorkMatrix -> WorkMatrix
placeAlignmentPatterns version dimension matrix =
    let
        positions =
            Qrkr.Tables.alignmentPositions version
    in
    List.foldl
        (\row rowMatrix ->
            List.foldl
                (\column cellMatrix ->
                    if workAt dimension row column cellMatrix /= Nothing then
                        cellMatrix

                    else
                        placeAlignment dimension row column cellMatrix
                )
                rowMatrix
                positions
        )
        matrix
        positions


placeAlignment : Int -> Int -> Int -> WorkMatrix -> WorkMatrix
placeAlignment dimension row column matrix =
    List.foldl
        (\rowOffset rowMatrix ->
            List.foldl
                (\columnOffset cellMatrix ->
                    let
                        dark =
                            abs rowOffset == 2 || abs columnOffset == 2 || (rowOffset == 0 && columnOffset == 0)
                    in
                    setWork dimension (row + rowOffset) (column + columnOffset) dark cellMatrix
                )
                rowMatrix
                (List.range -2 2)
        )
        matrix
        (List.range -2 2)


placeTimingPatterns : Int -> WorkMatrix -> WorkMatrix
placeTimingPatterns dimension matrix =
    let
        vertical =
            List.foldl
                (\row result ->
                    if workAt dimension row 6 result == Nothing then
                        setWork dimension row 6 (modBy 2 row == 0) result

                    else
                        result
                )
                matrix
                (List.range 8 (dimension - 9))
    in
    List.foldl
        (\column result ->
            if workAt dimension 6 column result == Nothing then
                setWork dimension 6 column (modBy 2 column == 0) result

            else
                result
        )
        vertical
        (List.range 8 (dimension - 9))


buildMatrix : Int -> Ecc -> WorkMatrix -> Array Int -> Int -> Bool -> Matrix
buildMatrix version ecc static data mask test =
    let
        dimension =
            version * 4 + 17

        reserved =
            static
                |> placeFormatBits dimension ecc mask test
                |> (if version >= 7 then
                        placeVersionBits dimension version test

                    else
                        identity
                   )

        mapped =
            mapData dimension data mask reserved
    in
    { size = dimension
    , cells = Array.map (Maybe.withDefault False) mapped
    }


placeFormatBits : Int -> Ecc -> Int -> Bool -> WorkMatrix -> WorkMatrix
placeFormatBits dimension ecc mask test matrix =
    let
        bits =
            bchFormat ((eccBits ecc * 8) + mask)

        dark index =
            not test && Bitwise.and 1 (Bitwise.shiftRightZfBy index bits) == 1

        vertical =
            List.foldl
                (\index result ->
                    let
                        row =
                            if index < 6 then
                                index

                            else if index < 8 then
                                index + 1

                            else
                                dimension - 15 + index
                    in
                    setWork dimension row 8 (dark index) result
                )
                matrix
                (List.range 0 14)

        horizontal =
            List.foldl
                (\index result ->
                    let
                        column =
                            if index < 8 then
                                dimension - index - 1

                            else if index < 9 then
                                7

                            else
                                14 - index
                    in
                    setWork dimension 8 column (dark index) result
                )
                vertical
                (List.range 0 14)
    in
    setWork dimension (dimension - 8) 8 (not test) horizontal


eccBits : Ecc -> Int
eccBits ecc =
    case ecc of
        L ->
            1

        M ->
            0

        Q ->
            3

        H ->
            2


placeVersionBits : Int -> Int -> Bool -> WorkMatrix -> WorkMatrix
placeVersionBits dimension version test matrix =
    let
        bits =
            bchVersion version

        dark index =
            not test && Bitwise.and 1 (Bitwise.shiftRightZfBy index bits) == 1
    in
    List.foldl
        (\index result ->
            let
                first =
                    setWork dimension (index // 3) (modBy 3 index + dimension - 11) (dark index) result
            in
            setWork dimension (modBy 3 index + dimension - 11) (index // 3) (dark index) first
        )
        matrix
        (List.range 0 17)


bchFormat : Int -> Int
bchFormat data =
    let
        generator =
            0x0537

        remainder =
            bchRemainder (Bitwise.shiftLeftBy 10 data) generator
    in
    Bitwise.xor (Bitwise.or (Bitwise.shiftLeftBy 10 data) remainder) 0x5412


bchVersion : Int -> Int
bchVersion version =
    let
        generator =
            0x1F25

        remainder =
            bchRemainder (Bitwise.shiftLeftBy 12 version) generator
    in
    Bitwise.or (Bitwise.shiftLeftBy 12 version) remainder


bchRemainder : Int -> Int -> Int
bchRemainder data generator =
    let
        difference =
            bchDigit data - bchDigit generator
    in
    if difference >= 0 then
        bchRemainder (Bitwise.xor data (Bitwise.shiftLeftBy difference generator)) generator

    else
        data


bchDigit : Int -> Int
bchDigit data =
    if data == 0 then
        0

    else
        1 + bchDigit (Bitwise.shiftRightZfBy 1 data)


type alias MapState =
    { matrix : WorkMatrix
    , row : Int
    , direction : Int
    , byteIndex : Int
    , bitIndex : Int
    }


mapData : Int -> Array Int -> Int -> WorkMatrix -> WorkMatrix
mapData dimension data mask matrix =
    let
        initial =
            { matrix = matrix
            , row = dimension - 1
            , direction = -1
            , byteIndex = 0
            , bitIndex = 7
            }
    in
    mapColumns dimension data mask (dimension - 1) initial


mapColumns : Int -> Array Int -> Int -> Int -> MapState -> WorkMatrix
mapColumns dimension data mask column state =
    if column <= 0 then
        state.matrix

    else
        let
            actualColumn =
                if column == 6 then
                    5

                else
                    column

            mapped =
                mapRows dimension data mask actualColumn state
        in
        mapColumns dimension data mask (actualColumn - 2) mapped


mapRows : Int -> Array Int -> Int -> Int -> MapState -> MapState
mapRows dimension data mask column state =
    let
        placed =
            List.foldl
                (\offset result -> placeDataModule dimension data mask (column - offset) result)
                state
                [ 0, 1 ]

        nextRow =
            placed.row + placed.direction
    in
    if nextRow < 0 || nextRow >= dimension then
        { placed | direction = -placed.direction }

    else
        mapRows dimension data mask column { placed | row = nextRow }


placeDataModule : Int -> Array Int -> Int -> Int -> MapState -> MapState
placeDataModule dimension data mask column state =
    if workAt dimension state.row column state.matrix /= Nothing then
        state

    else
        let
            rawDark =
                case Array.get state.byteIndex data of
                    Just byte ->
                        Bitwise.and 1 (Bitwise.shiftRightZfBy state.bitIndex byte) == 1

                    Nothing ->
                        False

            dark =
                if maskApplies mask state.row column then
                    not rawDark

                else
                    rawDark

            nextBit =
                state.bitIndex - 1

            ( byteIndex, bitIndex ) =
                if nextBit == -1 then
                    ( state.byteIndex + 1, 7 )

                else
                    ( state.byteIndex, nextBit )
        in
        { state
            | matrix = setWork dimension state.row column dark state.matrix
            , byteIndex = byteIndex
            , bitIndex = bitIndex
        }


maskApplies : Int -> Int -> Int -> Bool
maskApplies mask row column =
    case mask of
        0 ->
            modBy 2 (row + column) == 0

        1 ->
            modBy 2 row == 0

        2 ->
            modBy 3 column == 0

        3 ->
            modBy 3 (row + column) == 0

        4 ->
            modBy 2 (row // 2 + column // 3) == 0

        5 ->
            modBy 2 (row * column) + modBy 3 (row * column) == 0

        6 ->
            modBy 2 (modBy 2 (row * column) + modBy 3 (row * column)) == 0

        _ ->
            modBy 2 (modBy 3 (row * column) + modBy 2 (row + column)) == 0


chooseMask : Int -> Ecc -> WorkMatrix -> Array Int -> Int
chooseMask version ecc static data =
    List.foldl
        (\mask ( bestMask, bestScore ) ->
            let
                score =
                    buildMatrix version ecc static data mask True
                        |> penalty
            in
            case bestScore of
                Nothing ->
                    ( mask, Just score )

                Just previous ->
                    if score < previous then
                        ( mask, Just score )

                    else
                        ( bestMask, bestScore )
        )
        ( 0, Nothing )
        (List.range 0 7)
        |> Tuple.first


penalty : Matrix -> Float
penalty matrix =
    let
        dimension =
            matrix.size

        darkCount =
            Array.foldl
                (\dark total ->
                    if dark then
                        total + 1

                    else
                        total
                )
                0
                matrix.cells

        ratio =
            abs (100 * toFloat darkCount / toFloat (dimension * dimension) - 50) / 5
    in
    toFloat (penaltyNeighbors matrix + penaltyBlocks matrix + penaltyFinderPatterns matrix)
        + ratio
        * 10


penaltyNeighbors : Matrix -> Int
penaltyNeighbors matrix =
    List.foldl
        (\row rowScore ->
            List.foldl
                (\column score ->
                    let
                        same =
                            sameNeighborCount matrix row column
                    in
                    if same > 5 then
                        score + 3 + same - 5

                    else
                        score
                )
                rowScore
                (List.range 0 (matrix.size - 1))
        )
        0
        (List.range 0 (matrix.size - 1))


sameNeighborCount : Matrix -> Int -> Int -> Int
sameNeighborCount matrix row column =
    let
        dark =
            moduleAt row column matrix
    in
    List.foldl
        (\rowOffset total ->
            List.foldl
                (\columnOffset count ->
                    let
                        otherRow =
                            row + rowOffset

                        otherColumn =
                            column + columnOffset
                    in
                    if
                        (rowOffset /= 0 || columnOffset /= 0)
                            && otherRow
                            >= 0
                            && otherRow
                            < matrix.size
                            && otherColumn
                            >= 0
                            && otherColumn
                            < matrix.size
                            && moduleAt otherRow otherColumn matrix
                            == dark
                    then
                        count + 1

                    else
                        count
                )
                total
                (List.range -1 1)
        )
        0
        (List.range -1 1)


penaltyBlocks : Matrix -> Int
penaltyBlocks matrix =
    List.foldl
        (\row rowScore ->
            List.foldl
                (\column score ->
                    let
                        values =
                            [ moduleAt row column matrix
                            , moduleAt (row + 1) column matrix
                            , moduleAt row (column + 1) matrix
                            , moduleAt (row + 1) (column + 1) matrix
                            ]

                        darkCount =
                            List.length (List.filter identity values)
                    in
                    if darkCount == 0 || darkCount == 4 then
                        score + 3

                    else
                        score
                )
                rowScore
                (List.range 0 (matrix.size - 2))
        )
        0
        (List.range 0 (matrix.size - 2))


penaltyFinderPatterns : Matrix -> Int
penaltyFinderPatterns matrix =
    let
        horizontal =
            List.foldl
                (\row total ->
                    List.foldl
                        (\column score ->
                            if hasFinderLikePattern matrix row column True then
                                score + 40

                            else
                                score
                        )
                        total
                        (List.range 0 (matrix.size - 7))
                )
                0
                (List.range 0 (matrix.size - 1))

        vertical =
            List.foldl
                (\column total ->
                    List.foldl
                        (\row score ->
                            if hasFinderLikePattern matrix row column False then
                                score + 40

                            else
                                score
                        )
                        total
                        (List.range 0 (matrix.size - 7))
                )
                0
                (List.range 0 (matrix.size - 1))
    in
    horizontal + vertical


hasFinderLikePattern : Matrix -> Int -> Int -> Bool -> Bool
hasFinderLikePattern matrix row column horizontal =
    let
        expected offset =
            offset == 0 || offset == 2 || offset == 3 || offset == 4 || offset == 6
    in
    List.all
        (\offset ->
            let
                actual =
                    if horizontal then
                        moduleAt row (column + offset) matrix

                    else
                        moduleAt (row + offset) column matrix
            in
            actual == expected offset
        )
        (List.range 0 6)


workAt : Int -> Int -> Int -> WorkMatrix -> Maybe Bool
workAt dimension row column matrix =
    if row < 0 || column < 0 || row >= dimension || column >= dimension then
        Nothing

    else
        Array.get (row * dimension + column) matrix
            |> Maybe.withDefault Nothing


setWork : Int -> Int -> Int -> Bool -> WorkMatrix -> WorkMatrix
setWork dimension row column dark matrix =
    if row < 0 || column < 0 || row >= dimension || column >= dimension then
        matrix

    else
        Array.set (row * dimension + column) (Just dark) matrix
