module Qrkr.Galois exposing (exp, generatorPolynomial, log, multiply, rsRemainder)

{-| GF(256) arithmetic for QR Reed-Solomon codes, using polynomial 0x11D.
-}

import Array exposing (Array)
import Bitwise


exp : Int -> Int
exp exponent =
    Array.get (modBy 255 exponent) expTable
        |> Maybe.withDefault 0


log : Int -> Int
log value =
    if value <= 0 then
        0

    else
        Array.get value logTable
            |> Maybe.withDefault 0


multiply : Int -> Int -> Int
multiply first second =
    if first == 0 || second == 0 then
        0

    else
        exp (log first + log second)


generatorPolynomial : Int -> List Int
generatorPolynomial degree =
    if degree <= 0 then
        [ 1 ]

    else
        List.foldl
            (\index polynomial -> polynomialMultiply polynomial [ 1, exp index ])
            [ 1 ]
            (List.range 0 (degree - 1))


polynomialMultiply : List Int -> List Int -> List Int
polynomialMultiply first second =
    let
        secondArray =
            Array.fromList second

        width =
            List.length first + List.length second - 1

        multiplyAt firstIndex coefficient ( secondIndex, result ) =
            let
                other =
                    Array.get secondIndex secondArray
                        |> Maybe.withDefault 0

                index =
                    firstIndex + secondIndex

                previous =
                    Array.get index result
                        |> Maybe.withDefault 0
            in
            ( secondIndex + 1
            , Array.set index (Bitwise.xor previous (multiply coefficient other)) result
            )
    in
    first
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( firstIndex, coefficient ) result ->
                List.foldl
                    (\secondIndex ( _, state ) -> multiplyAt firstIndex coefficient ( secondIndex, state ))
                    ( 0, result )
                    (List.range 0 (List.length second - 1))
                    |> Tuple.second
            )
            (Array.repeat width 0)
        |> Array.toList


rsRemainder : Int -> List Int -> List Int
rsRemainder degree dataCodewords =
    if degree <= 0 then
        []

    else
        let
            generator =
                Array.fromList (generatorPolynomial degree)
        in
        dataCodewords
            |> List.foldl (remainderStep degree generator) (Array.repeat degree 0)
            |> Array.toList


remainderStep : Int -> Array Int -> Int -> Array Int -> Array Int
remainderStep degree generator byte remainder =
    let
        factor =
            Bitwise.xor byte (arrayAt 0 remainder)

        shifted =
            List.foldl
                (\index result ->
                    Array.set index (arrayAt (index + 1) remainder) result
                )
                remainder
                (List.range 0 (degree - 1))
                |> Array.set (degree - 1) 0
    in
    if factor == 0 then
        shifted

    else
        List.foldl
            (\index result ->
                let
                    coefficient =
                        arrayAt (index + 1) generator
                in
                Array.set index
                    (Bitwise.xor (arrayAt index result) (multiply factor coefficient))
                    result
            )
            shifted
            (List.range 0 (degree - 1))


arrayAt : Int -> Array Int -> Int
arrayAt index array =
    Array.get index array
        |> Maybe.withDefault 0


expTable : Array Int
expTable =
    List.foldl
        (\index table ->
            let
                value =
                    Bitwise.xor
                        (Bitwise.xor (arrayAt (index - 4) table) (arrayAt (index - 5) table))
                        (Bitwise.xor (arrayAt (index - 6) table) (arrayAt (index - 8) table))
            in
            Array.push value table
        )
        (Array.fromList [ 1, 2, 4, 8, 16, 32, 64, 128 ])
        (List.range 8 255)


logTable : Array Int
logTable =
    List.foldl
        (\index table -> Array.set (exp index) index table)
        (Array.repeat 256 0)
        (List.range 0 254)
