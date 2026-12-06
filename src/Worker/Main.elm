port module Worker.Main exposing (main)

import Json.Decode as Decode
import Json.Encode as Encode
import Platform
import Qrkr.Design as Design exposing (Design)
import Qrkr.Svg as Svg


port request : (Encode.Value -> msg) -> Sub msg


port response : Encode.Value -> Cmd msg


type alias Model =
    ()


type Msg
    = Request Encode.Value


main : Program () Model Msg
main =
    Platform.worker
        { init = \_ -> ( (), Cmd.none )
        , update = update
        , subscriptions = \_ -> request Request
        }


update : Msg -> Model -> ( Model, Cmd Msg )
update (Request value) model =
    ( model, response (handleRequest value) )


handleRequest : Encode.Value -> Encode.Value
handleRequest value =
    case Decode.decodeValue (Decode.field "id" Decode.string) value of
        Err error ->
            errorReply "" (Decode.errorToString error)

        Ok id ->
            case Decode.decodeValue (Decode.field "kind" Decode.string) value of
                Err error ->
                    errorReply id (Decode.errorToString error)

                Ok kind ->
                    case kind of
                        "canonicalQuery" ->
                            handleCanonicalQuery id value

                        "renderQuery" ->
                            handleRenderQuery id value

                        "renderJson" ->
                            handleRenderJson id value

                        "echo" ->
                            okReply id (Encode.object [ ( "echo", value ) ])

                        _ ->
                            errorReply id ("Unknown request kind: " ++ kind)


handleCanonicalQuery : String -> Encode.Value -> Encode.Value
handleCanonicalQuery id value =
    case Decode.decodeValue (Decode.field "payload" canonicalQueryPayloadDecoder) value of
        Err error ->
            errorReply id (Decode.errorToString error)

        Ok { query } ->
            case Design.fromQuery query of
                Ok design ->
                    okReply id
                        (Encode.object
                            [ ( "canonicalQuery", Encode.string (Design.toQuery (Design.canonical design)) )
                            ]
                        )

                Err error ->
                    errorReply id error


handleRenderQuery : String -> Encode.Value -> Encode.Value
handleRenderQuery id value =
    case Decode.decodeValue (Decode.field "payload" renderQueryPayloadDecoder) value of
        Err error ->
            errorReply id (Decode.errorToString error)

        Ok { data, query } ->
            if String.isEmpty data then
                errorReply id "Missing 'data'"

            else
                case Design.fromQuery query of
                    Err error ->
                        errorReply id error

                    Ok rawDesign ->
                        let
                            design =
                                Design.canonical rawDesign
                        in
                        case Svg.render { data = data, design = design } of
                            Ok rendered ->
                                okReply id (encodeRenderResult (Design.toQuery design) rendered)

                            Err error ->
                                errorReply id error


handleRenderJson : String -> Encode.Value -> Encode.Value
handleRenderJson id value =
    case Decode.decodeValue (Decode.field "payload" renderJsonPayloadDecoder) value of
        Err error ->
            errorReply id (Decode.errorToString error)

        Ok { data, design } ->
            if String.isEmpty data then
                errorReply id "Missing 'data'"

            else
                let
                    canonicalDesign =
                        Design.canonical design
                in
                case Svg.render { data = data, design = canonicalDesign } of
                    Ok rendered ->
                        okReply id (encodeRenderResult (Design.toQuery canonicalDesign) rendered)

                    Err error ->
                        errorReply id error


canonicalQueryPayloadDecoder : Decode.Decoder { query : String }
canonicalQueryPayloadDecoder =
    Decode.map (\query -> { query = query })
        (Decode.field "query" Decode.string)


renderQueryPayloadDecoder : Decode.Decoder { data : String, query : String }
renderQueryPayloadDecoder =
    Decode.map2 (\data query -> { data = data, query = query })
        (Decode.field "data" Decode.string)
        (Decode.field "query" Decode.string)


renderJsonPayloadDecoder : Decode.Decoder { data : String, design : Design }
renderJsonPayloadDecoder =
    Decode.map2 (\data design -> { data = data, design = design })
        (Decode.field "data" Decode.string)
        optionalDesignDecoder


optionalDesignDecoder : Decode.Decoder Design
optionalDesignDecoder =
    Decode.maybe (Decode.field "design" Decode.value)
        |> Decode.andThen
            (\maybeDesignValue ->
                case maybeDesignValue of
                    Nothing ->
                        Decode.succeed Design.default

                    Just designValue ->
                        case Decode.decodeValue (Decode.null ()) designValue of
                            Ok () ->
                                Decode.succeed Design.default

                            Err _ ->
                                case Decode.decodeValue (Decode.keyValuePairs Decode.value) designValue of
                                    Ok _ ->
                                        case Decode.decodeValue Design.designDecoder designValue of
                                            Ok design ->
                                                Decode.succeed design

                                            Err error ->
                                                Decode.fail (Decode.errorToString error)

                                    Err _ ->
                                        Decode.fail "Expected 'design' to be an object"
            )


encodeRenderResult : String -> { svg : String, width : Int, height : Int } -> Encode.Value
encodeRenderResult canonicalQuery rendered =
    Encode.object
        [ ( "svg", Encode.string rendered.svg )
        , ( "width", Encode.int rendered.width )
        , ( "height", Encode.int rendered.height )
        , ( "canonicalQuery", Encode.string canonicalQuery )
        ]


okReply : String -> Encode.Value -> Encode.Value
okReply id payload =
    Encode.object
        [ ( "id", Encode.string id )
        , ( "ok", Encode.bool True )
        , ( "value", payload )
        , ( "error", Encode.string "" )
        ]


errorReply : String -> String -> Encode.Value
errorReply id message =
    Encode.object
        [ ( "id", Encode.string id )
        , ( "ok", Encode.bool False )
        , ( "value", Encode.null )
        , ( "error", Encode.string message )
        ]
