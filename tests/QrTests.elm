module QrTests exposing (tests)

import Expect
import Fixtures exposing (Fixture)
import Qrkr.Design exposing (Ecc(..))
import Qrkr.Qr as Qr
import Qrkr.Utf8
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "QR encoder"
        [ describe "reference matrices"
            (List.map fixtureTest Fixtures.fixtures)
        , describe "version selection"
            [ test "17 byte-mode characters fit version 1 L" <|
                \_ ->
                    Expect.equal (Just 1) (encodedVersion L (String.repeat 17 "x"))
            , test "18 byte-mode characters need version 2 L" <|
                \_ ->
                    Expect.equal (Just 2) (encodedVersion L (String.repeat 18 "x"))
            , test "numeric mode selects the shortest version" <|
                \_ ->
                    Expect.equal (Just 1) (encodedVersion H "12345678901234567")
            , test "over-capacity content has the public error" <|
                \_ ->
                    Qr.encode { text = String.repeat 4000 "x", ecc = L }
                        |> Expect.equal (Err "content too long")
            ]
        , describe "UTF-8"
            [ test "ASCII" <|
                \_ ->
                    Expect.equal [ 65, 66, 67 ] (Qrkr.Utf8.toBytes "ABC")
            , test "two-byte sequence" <|
                \_ ->
                    Expect.equal [ 0xC3, 0xA9 ] (Qrkr.Utf8.toBytes "é")
            , test "three-byte sequence" <|
                \_ ->
                    Expect.equal [ 0xE4, 0xB8, 0x96 ] (Qrkr.Utf8.toBytes "世")
            , test "four-byte sequence from a surrogate pair" <|
                \_ ->
                    Expect.equal [ 0xF0, 0x9F, 0x98, 0x80 ] (Qrkr.Utf8.toBytes "😀")
            , test "mixed input" <|
                \_ ->
                    Expect.equal
                        [ 65, 0xC3, 0xA9, 0xE4, 0xB8, 0x96, 0xF0, 0x9F, 0x98, 0x80 ]
                        (Qrkr.Utf8.toBytes "Aé世😀")
            ]
        ]


encodedVersion : Ecc -> String -> Maybe Int
encodedVersion ecc text =
    Qr.encode { text = text, ecc = ecc }
        |> Result.map .version
        |> Result.toMaybe


fixtureTest : Fixture -> Test
fixtureTest fixture =
    test fixture.name <|
        \_ ->
            case Qr.encode { text = fixture.text, ecc = fixture.ecc } of
                Err error ->
                    Expect.fail error

                Ok qr ->
                    Expect.equal
                        { version = fixture.version
                        , mask = fixture.mask
                        , rows = fixture.rows
                        }
                        { version = qr.version
                        , mask = qr.mask
                        , rows = matrixRows qr.matrix
                        }


matrixRows : Qr.Matrix -> List String
matrixRows matrix =
    List.map
        (\row ->
            List.map
                (\column ->
                    if Qr.moduleAt row column matrix then
                        "1"

                    else
                        "0"
                )
                (List.range 0 (matrix.size - 1))
                |> String.concat
        )
        (List.range 0 (matrix.size - 1))
