port module Ui.Main exposing (main)

import Browser
import Browser.Navigation as Nav
import Dict exposing (Dict)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Json.Encode as Encode
import Qrkr.Content as Content
import Qrkr.Design as Design
import Qrkr.Svg
import Url


port copyText : String -> Cmd msg


port saveSettings : Encode.Value -> Cmd msg


port logoLoaded : (Decode.Value -> msg) -> Sub msg


port fileSelected : Encode.Value -> Cmd msg


port downloadPng : Encode.Value -> Cmd msg


type DesignTab
    = StyleTab
    | ColorsTab
    | LogoTab
    | FrameTab


type CopiedKind
    = CopiedSvg
    | CopiedUrl Bool


type alias Model =
    { key : Nav.Key
    , origin : String
    , currentUrl : String
    , content : Content.Content
    , design : Design.Design
    , activeTab : DesignTab
    , logoName : Maybe String
    , logoUrlInput : String
    , copied : Maybe CopiedKind
    , previewExpanded : Bool
    }


type Msg
    = UrlRequested Browser.UrlRequest
    | UrlChanged Url.Url
    | FieldChanged String String
    | FieldToggled String Bool
    | SelectTab DesignTab
    | SizeChanged String
    | EccChanged Design.Ecc
    | MarginChanged String
    | BodyChanged Design.DotShape
    | EyeFrameChanged Design.EyeFrameShape
    | EyeBallChanged Design.EyeBallShape
    | GradientChanged Design.GradientType
    | FgChanged String
    | Fg2Changed String
    | GradientAngleChanged String
    | BgChanged String
    | BgTransparentToggled Bool
    | EyeFrameColorToggled Bool
    | EyeFrameColorChanged String
    | EyeBallColorToggled Bool
    | EyeBallColorChanged String
    | FileInputChanged Decode.Value
    | LogoLoaded Decode.Value
    | LogoUrlChanged String
    | ClearLogo
    | LogoSizeChanged String
    | LogoMarginChanged String
    | LogoShapeChanged Design.LogoShape
    | LogoBgChanged String
    | LogoExcavateToggled Bool
    | FrameChanged Design.FrameStyle
    | FrameTextChanged String
    | FrameColorChanged String
    | FrameTextColorChanged String
    | DownloadPng { svg : String, width : Int, height : Int }
    | CopySvg String
    | CopyApiUrl String Bool
    | TogglePreviewExpanded


main : Program Decode.Value Model Msg
main =
    Browser.application
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        , onUrlRequest = UrlRequested
        , onUrlChange = UrlChanged
        }



-- INIT & PERSISTENCE


type alias Flags =
    { origin : String
    , saved : Maybe SavedSettings
    }


type alias SavedSettings =
    { content : Content.Content
    , design : Design.Design
    }


defaultContent : Content.Content
defaultContent =
    { kind = Content.Url
    , fields = Dict.fromList [ ( "url", "https://example.com" ) ]
    }


init : Decode.Value -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init rawFlags url key =
    let
        flags =
            Decode.decodeValue flagsDecoder rawFlags
                |> Result.withDefault { origin = "", saved = Nothing }

        ( content, design, initCmd ) =
            case parseRoute url of
                Just ( routeContent, routeDesign ) ->
                    ( routeContent, routeDesign, Cmd.none )

                Nothing ->
                    let
                        ( resolvedContent, resolvedDesign ) =
                            case flags.saved of
                                Just saved ->
                                    ( saved.content, saved.design )

                                Nothing ->
                                    ( defaultContent, Design.default )

                        redirectUrl =
                            modelToUrl resolvedContent resolvedDesign
                    in
                    ( resolvedContent, resolvedDesign, Nav.replaceUrl key redirectUrl )

        ( logoName, logoUrlInput ) =
            logoUiState design
    in
    ( { key = key
      , origin = flags.origin
      , currentUrl = modelToUrl content design
      , content = content
      , design = design
      , activeTab = StyleTab
      , logoName = logoName
      , logoUrlInput = logoUrlInput
      , copied = Nothing
      , previewExpanded = False
      }
    , initCmd
    )


logoUiState : Design.Design -> ( Maybe String, String )
logoUiState design =
    case design.logo of
        Just logoVal ->
            if String.startsWith "https://" (String.toLower logoVal) then
                ( Nothing, logoVal )

            else
                ( Just "Uploaded image", "" )

        Nothing ->
            ( Nothing, "" )


flagsDecoder : Decode.Decoder Flags
flagsDecoder =
    Decode.map2 Flags
        (Decode.oneOf [ Decode.field "origin" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "saved" (Decode.nullable savedSettingsDecoder), Decode.succeed Nothing ])


savedSettingsDecoder : Decode.Decoder SavedSettings
savedSettingsDecoder =
    Decode.map2 SavedSettings
        (Decode.oneOf [ Decode.field "content" contentDecoder, Decode.succeed defaultContent ])
        (Decode.oneOf [ Decode.field "design" Design.designDecoder, Decode.succeed Design.default ])


contentDecoder : Decode.Decoder Content.Content
contentDecoder =
    Decode.map2 Content.Content
        (Decode.field "kind" Decode.string
            |> Decode.map (Content.kindFromString >> Maybe.withDefault Content.Url)
        )
        (Decode.oneOf [ Decode.field "fields" (Decode.dict Decode.string), Decode.succeed Dict.empty ])


encodeSettings : Model -> Encode.Value
encodeSettings model =
    Encode.object
        [ ( "content"
          , Encode.object
                [ ( "kind", Encode.string (Content.kindToString model.content.kind) )
                , ( "fields", Encode.dict identity Encode.string model.content.fields )
                ]
          )
        , ( "design", Design.designEncoder model.design )
        ]


urlPathAndQuery : Url.Url -> String
urlPathAndQuery url =
    let
        path =
            if url.path == "" then
                "/"

            else
                url.path
    in
    case url.query of
        Just query ->
            if String.trim query == "" then
                path

            else
                path ++ "?" ++ query

        Nothing ->
            path


isRootUrl : Url.Url -> Bool
isRootUrl url =
    let
        segments =
            url.path
                |> String.split "/"
                |> List.filter ((/=) "")

        hasQuery =
            url.query
                |> Maybe.map (String.trim >> (/=) "")
                |> Maybe.withDefault False
    in
    List.isEmpty segments && not hasQuery


parseRoute : Url.Url -> Maybe ( Content.Content, Design.Design )
parseRoute url =
    if isRootUrl url then
        Nothing

    else
        let
            segments =
                url.path
                    |> String.split "/"
                    |> List.filter ((/=) "")

            kind =
                List.head segments
                    |> Maybe.andThen Content.kindFromString
                    |> Maybe.withDefault Content.Url

            rawQuery =
                Maybe.withDefault "" url.query

            queryPairs =
                parseQueryDict rawQuery

            prefixedFields =
                Dict.foldl
                    (\k v acc ->
                        if String.startsWith "c_" k && String.length k > 2 then
                            Dict.insert (String.dropLeft 2 k) v acc

                        else
                            acc
                    )
                    Dict.empty
                    queryPairs

            content =
                if not (Dict.isEmpty prefixedFields) then
                    { kind = kind, fields = prefixedFields }

                else if List.isEmpty segments then
                    applyQueryContent queryPairs defaultContent

                else if kind == Content.Url then
                    defaultContent

                else
                    { kind = kind, fields = Dict.empty }

            design =
                Design.fromQuery rawQuery
                    |> Result.withDefault Design.default
        in
        Just ( content, design )


designQueryForUrl : Design.Design -> String
designQueryForUrl design =
    let
        urlDesign =
            case design.logo of
                Just logoVal ->
                    if String.startsWith "data:" (String.toLower logoVal) then
                        { design | logo = Nothing, logoAspect = Design.default.logoAspect }

                    else
                        design

                Nothing ->
                    design
    in
    Design.toQuery urlDesign


modelToUrl : Content.Content -> Design.Design -> String
modelToUrl content design =
    let
        designQuery =
            designQueryForUrl design

        contentParams =
            Content.fieldsFor content.kind
                |> List.filterMap
                    (\( key, _ ) ->
                        case Dict.get key content.fields of
                            Just value ->
                                if value == "" then
                                    Nothing

                                else if content.kind == Content.Wifi && key == "hidden" && value == "false" then
                                    Nothing

                                else if content.kind == Content.Wifi && key == "encryption" && value == "WPA" then
                                    Nothing

                                else
                                    Just ("c_" ++ Url.percentEncode key ++ "=" ++ Url.percentEncode value)

                            Nothing ->
                                Nothing
                    )

        queryParts =
            if designQuery == "" then
                contentParams

            else
                contentParams ++ [ designQuery ]

        path =
            "/" ++ Content.kindToString content.kind
    in
    if List.isEmpty queryParts then
        path

    else
        path ++ "?" ++ String.join "&" queryParts


parseQueryDict : String -> Dict String String
parseQueryDict rawSearch =
    let
        trimmed =
            if String.startsWith "?" rawSearch then
                String.dropLeft 1 rawSearch

            else
                rawSearch

        decodePart part =
            Url.percentDecode (String.replace "+" " " part)
                |> Maybe.withDefault part

        insertPair pair acc =
            case String.indexes "=" pair |> List.head of
                Just idx ->
                    Dict.insert
                        (decodePart (String.left idx pair))
                        (decodePart (String.dropLeft (idx + 1) pair))
                        acc

                Nothing ->
                    if pair == "" then
                        acc

                    else
                        Dict.insert (decodePart pair) "" acc
    in
    trimmed
        |> String.split "&"
        |> List.filter ((/=) "")
        |> List.foldl insertPair Dict.empty


applyQueryContent : Dict String String -> Content.Content -> Content.Content
applyQueryContent query baseContent =
    let
        maybeData =
            [ "data", "d", "text" ]
                |> List.filterMap (\k -> Dict.get k query)
                |> List.filter (\v -> String.trim v /= "")
                |> List.head
    in
    case maybeData of
        Just value ->
            let
                lower =
                    String.toLower (String.trim value)
            in
            if String.startsWith "http://" lower || String.startsWith "https://" lower then
                { kind = Content.Url
                , fields = Dict.insert "url" value baseContent.fields
                }

            else
                { kind = Content.Text
                , fields = Dict.insert "text" value baseContent.fields
                }

        Nothing ->
            baseContent



-- UPDATE


resetModel : Model -> ( Model, Cmd Msg )
resetModel model =
    let
        defaultUrl =
            modelToUrl defaultContent Design.default

        nextModel =
            { model
                | currentUrl = defaultUrl
                , content = defaultContent
                , design = Design.default
                , activeTab = StyleTab
                , logoName = Nothing
                , logoUrlInput = ""
                , copied = Nothing
                , previewExpanded = False
            }
    in
    ( nextModel
    , Cmd.batch
        [ saveSettings (encodeSettings nextModel)
        , Nav.replaceUrl nextModel.key defaultUrl
        ]
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        persist nextModel =
            let
                nextUrl =
                    modelToUrl nextModel.content nextModel.design

                syncedModel =
                    { nextModel | copied = Nothing, currentUrl = nextUrl }

                urlCmd =
                    if nextUrl /= model.currentUrl then
                        Nav.replaceUrl syncedModel.key nextUrl

                    else
                        Cmd.none
            in
            ( syncedModel
            , Cmd.batch
                [ saveSettings (encodeSettings syncedModel)
                , urlCmd
                ]
            )

        updateDesign fn =
            persist { model | design = fn model.design }

        updateField key value =
            let
                content =
                    model.content

                nextContent =
                    { content | fields = Dict.insert key value content.fields }
            in
            persist { model | content = nextContent }
    in
    case msg of
        UrlRequested urlRequest ->
            case urlRequest of
                Browser.Internal url ->
                    if isRootUrl url then
                        resetModel model

                    else
                        ( model, Nav.pushUrl model.key (Url.toString url) )

                Browser.External href ->
                    ( model, Nav.load href )

        UrlChanged url ->
            case parseRoute url of
                Nothing ->
                    resetModel model

                Just ( content, design ) ->
                    let
                        ( logoName, logoUrlInput ) =
                            logoUiState design

                        nextModel =
                            { model
                                | currentUrl = urlPathAndQuery url
                                , content = content
                                , design = design
                                , logoName = logoName
                                , logoUrlInput = logoUrlInput
                                , copied = Nothing
                            }
                    in
                    ( nextModel, saveSettings (encodeSettings nextModel) )

        FieldChanged key value ->
            updateField key value

        FieldToggled key checked ->
            updateField key
                (if checked then
                    "true"

                 else
                    "false"
                )

        SelectTab tab ->
            ( { model | activeTab = tab }, Cmd.none )

        SizeChanged raw ->
            case String.toInt raw of
                Just size ->
                    updateDesign (\d -> { d | size = clamp 128 2048 size })

                Nothing ->
                    ( model, Cmd.none )

        EccChanged ecc ->
            updateDesign (\d -> { d | ecc = ecc })

        MarginChanged raw ->
            case String.toInt raw of
                Just margin ->
                    updateDesign (\d -> { d | margin = clamp 0 16 margin })

                Nothing ->
                    ( model, Cmd.none )

        BodyChanged body ->
            updateDesign (\d -> { d | body = body })

        EyeFrameChanged shape ->
            updateDesign (\d -> { d | eyeFrame = shape })

        EyeBallChanged shape ->
            updateDesign (\d -> { d | eyeBall = shape })

        GradientChanged gradient ->
            updateDesign (\d -> { d | gradient = gradient })

        FgChanged color ->
            updateDesign (\d -> { d | fg = color })

        Fg2Changed color ->
            updateDesign (\d -> { d | fg2 = color })

        GradientAngleChanged raw ->
            case String.toInt raw of
                Just angle ->
                    updateDesign (\d -> { d | gradientAngle = clamp 0 359 angle })

                Nothing ->
                    ( model, Cmd.none )

        BgChanged color ->
            updateDesign (\d -> { d | bg = color })

        BgTransparentToggled transparent ->
            updateDesign (\d -> { d | bgTransparent = transparent })

        EyeFrameColorToggled enabled ->
            updateDesign
                (\d ->
                    { d
                        | eyeFrameColor =
                            if enabled then
                                Just (Maybe.withDefault d.fg d.eyeFrameColor)

                            else
                                Nothing
                    }
                )

        EyeFrameColorChanged color ->
            updateDesign (\d -> { d | eyeFrameColor = Just color })

        EyeBallColorToggled enabled ->
            updateDesign
                (\d ->
                    { d
                        | eyeBallColor =
                            if enabled then
                                Just (Maybe.withDefault d.fg d.eyeBallColor)

                            else
                                Nothing
                    }
                )

        EyeBallColorChanged color ->
            updateDesign (\d -> { d | eyeBallColor = Just color })

        FileInputChanged targetValue ->
            ( model, fileSelected targetValue )

        LogoLoaded rawValue ->
            case Decode.decodeValue logoLoadedDecoder rawValue of
                Ok loaded ->
                    let
                        aspect =
                            if loaded.height > 0 && loaded.width > 0 then
                                toFloat loaded.width / toFloat loaded.height

                            else
                                1.0

                        design =
                            model.design
                    in
                    persist
                        { model
                            | design =
                                { design
                                    | logo = Just loaded.dataUri
                                    , logoAspect = aspect
                                }
                            , logoName = Just loaded.name
                            , logoUrlInput = ""
                        }

                Err _ ->
                    ( model, Cmd.none )

        LogoUrlChanged raw ->
            let
                trimmed =
                    String.trim raw

                design =
                    model.design

                nextDesign =
                    if trimmed == "" then
                        case design.logo of
                            Just existing ->
                                if String.startsWith "https://" (String.toLower existing) then
                                    { design | logo = Nothing, logoAspect = 1.0 }

                                else
                                    design

                            Nothing ->
                                design

                    else if String.startsWith "https://" (String.toLower trimmed) then
                        { design | logo = Just trimmed, logoAspect = 1.0 }

                    else
                        design

                nextLogoName =
                    if String.startsWith "https://" (String.toLower trimmed) then
                        Nothing

                    else
                        model.logoName
            in
            persist
                { model
                    | logoUrlInput = raw
                    , design = nextDesign
                    , logoName = nextLogoName
                }

        ClearLogo ->
            let
                design =
                    model.design
            in
            persist
                { model
                    | design = { design | logo = Nothing, logoAspect = 1.0 }
                    , logoName = Nothing
                    , logoUrlInput = ""
                }

        LogoSizeChanged raw ->
            case String.toInt raw of
                Just size ->
                    updateDesign (\d -> { d | logoSize = clamp 10 35 size })

                Nothing ->
                    ( model, Cmd.none )

        LogoMarginChanged raw ->
            case String.toInt raw of
                Just margin ->
                    updateDesign (\d -> { d | logoMargin = clamp 0 4 margin })

                Nothing ->
                    ( model, Cmd.none )

        LogoShapeChanged shape ->
            updateDesign (\d -> { d | logoShape = shape })

        LogoBgChanged color ->
            updateDesign (\d -> { d | logoBg = color })

        LogoExcavateToggled excavate ->
            updateDesign (\d -> { d | logoExcavate = excavate })

        FrameChanged frame ->
            updateDesign (\d -> { d | frame = frame })

        FrameTextChanged text ->
            updateDesign (\d -> { d | frameText = text })

        FrameColorChanged color ->
            updateDesign (\d -> { d | frameColor = color })

        FrameTextColorChanged color ->
            updateDesign (\d -> { d | frameTextColor = color })

        DownloadPng rendered ->
            ( model
            , downloadPng
                (Encode.object
                    [ ( "svg", Encode.string rendered.svg )
                    , ( "width", Encode.int rendered.width )
                    , ( "height", Encode.int rendered.height )
                    , ( "filename", Encode.string "qrkr.png" )
                    ]
                )
            )

        CopySvg svg ->
            ( { model | copied = Just CopiedSvg }, copyText svg )

        CopyApiUrl url omittedInlineLogo ->
            ( { model | copied = Just (CopiedUrl omittedInlineLogo) }, copyText url )

        TogglePreviewExpanded ->
            ( { model | previewExpanded = not model.previewExpanded }, Cmd.none )


type alias LoadedLogo =
    { name : String
    , dataUri : String
    , width : Int
    , height : Int
    }


logoLoadedDecoder : Decode.Decoder LoadedLogo
logoLoadedDecoder =
    Decode.map4 LoadedLogo
        (Decode.field "name" Decode.string)
        (Decode.field "dataUri" Decode.string)
        (Decode.field "width" Decode.int)
        (Decode.field "height" Decode.int)


subscriptions : Model -> Sub Msg
subscriptions _ =
    logoLoaded LogoLoaded



-- VIEW


pageTitle : Content.ContentKind -> String
pageTitle kind =
    case kind of
        Content.Url ->
            "qrkr — QR code generator"

        _ ->
            let
                label =
                    allKinds
                        |> List.filter (\( k, _ ) -> k == kind)
                        |> List.head
                        |> Maybe.map Tuple.second
                        |> Maybe.withDefault "QR"
            in
            "qrkr — " ++ label ++ " QR code"


view : Model -> Browser.Document Msg
view model =
    let
        payloadResult =
            Content.payload model.content
    in
    { title = pageTitle model.content.kind
    , body =
        [ Html.div [ Attr.class "page" ]
            [ viewHeader
            , Html.main_ [ Attr.class "workspace" ]
                [ Html.div [ Attr.class "controls-column" ]
                    [ viewContentSection model.content model.design payloadResult
                    , viewDesignSection model
                    ]
                , viewPreviewPanel model payloadResult
                ]
            , viewFooter
            ]
        ]
    }


viewFooter : Html Msg
viewFooter =
    Html.footer [ Attr.class "site-footer" ]
        [ Html.p [ Attr.class "footer-note" ]
            [ Html.text "Brought to you by "
            , Html.a
                [ Attr.href "https://calculon.tech"
                , Attr.target "_blank"
                , Attr.rel "noopener noreferrer"
                ]
                [ Html.text "Calculon Tech" ]
            , Html.span [ Attr.class "footer-sep", Attr.attribute "aria-hidden" "true" ] [ Html.text " | " ]
            , Html.a
                [ Attr.href "https://github.com/ananthb/qrkr"
                , Attr.target "_blank"
                , Attr.rel "noopener noreferrer"
                ]
                [ Html.text "Source (AGPL-3.0)" ]
            ]
        ]


viewHeader : Html Msg
viewHeader =
    Html.header [ Attr.class "app-header" ]
        [ Html.a [ Attr.href "/", Attr.class "brand-link" ]
            [ Html.img
                [ Attr.src "/favicon.svg"
                , Attr.alt ""
                , Attr.class "brand-logo"
                , Attr.width 36
                , Attr.height 36
                ]
                []
            , Html.div [ Attr.class "brand" ]
                [ Html.h1 [] [ Html.text "qrkr" ]
                , Html.p [ Attr.class "tagline" ] [ Html.text "QR codes." ]
                ]
            ]
        , Html.a
            [ Attr.href "/"
            , Attr.class "btn btn-ghost"
            ]
            [ Html.text "Reset" ]
        ]



-- CONTENT EDITOR


allKinds : List ( Content.ContentKind, String )
allKinds =
    [ ( Content.Url, "URL" )
    , ( Content.Text, "Text" )
    , ( Content.Email, "Email" )
    , ( Content.Phone, "Phone" )
    , ( Content.WhatsApp, "WhatsApp" )
    , ( Content.Sms, "SMS" )
    , ( Content.Wifi, "Wi-Fi" )
    , ( Content.VCard, "vCard" )
    , ( Content.MeCard, "MeCard" )
    , ( Content.Geo, "Geo" )
    , ( Content.Event, "Event" )
    , ( Content.Bitcoin, "Bitcoin" )
    , ( Content.Solana, "Solana" )
    ]


viewContentSection : Content.Content -> Design.Design -> Result String String -> Html Msg
viewContentSection content design payloadResult =
    let
        designQuery =
            designQueryForUrl design
    in
    Html.section [ Attr.class "card" ]
        [ Html.h2 [ Attr.class "section-title" ] [ Html.text "Content" ]
        , Html.div [ Attr.class "kind-pills", Attr.attribute "role" "tablist", Attr.attribute "aria-label" "Content type" ]
            (List.map (viewKindPill content.kind designQuery) allKinds)
        , Html.div [ Attr.class "field-grid" ]
            (List.map (viewContentField content.kind content.fields) (Content.fieldsFor content.kind))
        , case payloadResult of
            Err error ->
                Html.p [ Attr.class "banner banner-error", Attr.attribute "role" "alert" ]
                    [ Html.text error ]

            Ok _ ->
                Html.text ""
        ]


viewKindPill : Content.ContentKind -> String -> ( Content.ContentKind, String ) -> Html Msg
viewKindPill activeKind designQuery ( kind, label ) =
    let
        isActive =
            activeKind == kind

        href =
            let
                path =
                    "/" ++ Content.kindToString kind
            in
            if designQuery == "" then
                path

            else
                path ++ "?" ++ designQuery
    in
    Html.a
        [ Attr.href href
        , Attr.classList [ ( "pill", True ), ( "is-active", isActive ) ]
        , Attr.attribute "role" "tab"
        , Attr.attribute "aria-selected"
            (if isActive then
                "true"

             else
                "false"
            )
        ]
        [ Html.text label ]


viewContentField : Content.ContentKind -> Dict String String -> ( String, String ) -> Html Msg
viewContentField kind fields ( key, label ) =
    let
        value =
            Dict.get key fields |> Maybe.withDefault ""
    in
    if kind == Content.Wifi && key == "encryption" then
        let
            selectedValue =
                if String.trim value == "" then
                    "WPA"

                else
                    value
        in
        Html.label [ Attr.class "field" ]
            [ Html.span [ Attr.class "field-label" ] [ Html.text label ]
            , Html.select
                [ Attr.class "input"
                , Attr.value selectedValue
                , Events.onInput (FieldChanged key)
                ]
                [ Html.option [ Attr.value "WPA", Attr.selected (selectedValue == "WPA") ] [ Html.text "WPA / WPA2" ]
                , Html.option [ Attr.value "WEP", Attr.selected (selectedValue == "WEP") ] [ Html.text "WEP" ]
                , Html.option [ Attr.value "nopass", Attr.selected (selectedValue == "nopass") ] [ Html.text "None (Open)" ]
                ]
            ]

    else if kind == Content.Wifi && key == "hidden" then
        let
            isHidden =
                String.toLower (String.trim value) == "true"
        in
        Html.label [ Attr.class "toggle-row field-full" ]
            [ Html.input
                [ Attr.type_ "checkbox"
                , Attr.checked isHidden
                , Events.onCheck (FieldToggled key)
                ]
                []
            , Html.span [] [ Html.text label ]
            ]

    else if List.member key [ "text", "body", "message", "notes" ] then
        Html.label [ Attr.class "field field-full" ]
            [ Html.span [ Attr.class "field-label" ] [ Html.text label ]
            , Html.textarea
                [ Attr.class "input textarea"
                , Attr.rows 3
                , Attr.value value
                , Attr.placeholder (placeholderFor kind key)
                , Events.onInput (FieldChanged key)
                ]
                []
            ]

    else
        let
            isFullWidth =
                List.member key [ "url", "to", "subject", "phone", "ssid", "address", "title", "location", "website", "street", "organization" ]
        in
        Html.label [ Attr.classList [ ( "field", True ), ( "field-full", isFullWidth ) ] ]
            [ Html.span [ Attr.class "field-label" ] [ Html.text label ]
            , Html.input
                [ Attr.class "input"
                , Attr.type_ (inputTypeFor kind key)
                , Attr.value value
                , Attr.placeholder (placeholderFor kind key)
                , Events.onInput (FieldChanged key)
                ]
                []
            ]


inputTypeFor : Content.ContentKind -> String -> String
inputTypeFor kind key =
    case ( kind, key ) of
        ( _, "url" ) ->
            "url"

        ( _, "website" ) ->
            "url"

        ( _, "to" ) ->
            "email"

        ( _, "email" ) ->
            "email"

        ( Content.Event, "start" ) ->
            "datetime-local"

        ( Content.Event, "end" ) ->
            "datetime-local"

        _ ->
            if String.startsWith "phone" key || String.startsWith "fax" key then
                "tel"

            else
                "text"


placeholderFor : Content.ContentKind -> String -> String
placeholderFor kind key =
    case ( kind, key ) of
        ( Content.Url, "url" ) ->
            "https://example.com"

        ( Content.Text, "text" ) ->
            "Enter any text..."

        ( Content.Email, "to" ) ->
            "hello@example.com"

        ( Content.Email, "subject" ) ->
            "Subject line"

        ( Content.Email, "body" ) ->
            "Message body"

        ( _, "phone" ) ->
            "+1 555 0100"

        ( Content.Sms, "message" ) ->
            "Text message"

        ( Content.WhatsApp, "message" ) ->
            "Pre-filled message"

        ( Content.Wifi, "ssid" ) ->
            "MyNetwork"

        ( Content.Wifi, "password" ) ->
            "Network password"

        ( Content.Geo, "lat" ) ->
            "37.7749"

        ( Content.Geo, "lng" ) ->
            "-122.4194"

        ( Content.Event, "title" ) ->
            "Team sync"

        ( Content.Event, "location" ) ->
            "Conference Room A"

        ( Content.Bitcoin, "address" ) ->
            "bc1q..."

        ( Content.Bitcoin, "amount" ) ->
            "0.001"

        ( Content.Bitcoin, "label" ) ->
            "Donation"

        ( Content.Solana, "address" ) ->
            "Recipient Solana address"

        ( Content.Solana, "amount" ) ->
            "0.5"

        ( Content.Solana, "splToken" ) ->
            "Optional SPL token mint address"

        ( Content.Solana, "label" ) ->
            "Store or recipient name"

        ( Content.Solana, "message" ) ->
            "Payment note"

        ( Content.Solana, "memo" ) ->
            "On-chain memo"

        ( Content.MeCard, "birthday" ) ->
            "YYYYMMDD"

        ( _, "email" ) ->
            "name@example.com"

        ( _, "website" ) ->
            "https://example.com"

        _ ->
            ""



-- DESIGN CONTROLS


viewDesignSection : Model -> Html Msg
viewDesignSection model =
    Html.section [ Attr.class "card" ]
        [ Html.h2 [ Attr.class "section-title" ] [ Html.text "Design" ]
        , Html.div [ Attr.class "tabs", Attr.attribute "role" "tablist", Attr.attribute "aria-label" "Design sections" ]
            [ viewTabButton model.activeTab StyleTab "Style"
            , viewTabButton model.activeTab ColorsTab "Colors"
            , viewTabButton model.activeTab LogoTab "Logo"
            , viewTabButton model.activeTab FrameTab "Frame"
            ]
        , Html.div [ Attr.class "tab-panel" ]
            [ case model.activeTab of
                StyleTab ->
                    viewStyleTab model.design

                ColorsTab ->
                    viewColorsTab model.design

                LogoTab ->
                    viewLogoTab model

                FrameTab ->
                    viewFrameTab model.design
            ]
        ]


viewTabButton : DesignTab -> DesignTab -> String -> Html Msg
viewTabButton activeTab tab label =
    let
        isActive =
            activeTab == tab
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.classList [ ( "tab-btn", True ), ( "is-active", isActive ) ]
        , Attr.attribute "role" "tab"
        , Attr.attribute "aria-selected"
            (if isActive then
                "true"

             else
                "false"
            )
        , Events.onClick (SelectTab tab)
        ]
        [ Html.text label ]


viewStyleTab : Design.Design -> Html Msg
viewStyleTab design =
    Html.div [ Attr.class "control-stack" ]
        [ viewRangeField "Size" (String.fromInt design.size ++ " px") 128 2048 32 design.size SizeChanged
        , viewRangeField "Quiet zone (margin)" (String.fromInt design.margin ++ " modules") 0 16 1 design.margin MarginChanged
        , viewOptionGroup "Error correction"
            "segmented"
            design.ecc
            EccChanged
            [ ( Design.L, "L (7%)" )
            , ( Design.M, "M (15%)" )
            , ( Design.Q, "Q (25%)" )
            , ( Design.H, "H (30%)" )
            ]
        , viewOptionGroup "Body dots"
            "option-grid"
            design.body
            BodyChanged
            [ ( Design.Square, "Square" )
            , ( Design.Round, "Rounded" )
            , ( Design.ExtraRound, "Extra rounded" )
            , ( Design.Dots, "Dots" )
            , ( Design.Classy, "Classy" )
            , ( Design.ClassyRound, "Classy rounded" )
            , ( Design.Diamond, "Diamond" )
            , ( Design.Star, "Star" )
            , ( Design.BarsH, "Bars H" )
            , ( Design.BarsV, "Bars V" )
            , ( Design.Smooth, "Smooth" )
            ]
        , viewOptionGroup "Eye frame"
            "option-grid"
            design.eyeFrame
            EyeFrameChanged
            [ ( Design.EyeSquare, "Square" )
            , ( Design.EyeRound, "Rounded" )
            , ( Design.EyeExtraRound, "Extra rounded" )
            , ( Design.EyeCircle, "Circle" )
            , ( Design.EyeLeaf, "Leaf" )
            , ( Design.EyeDot, "Dot" )
            ]
        , viewOptionGroup "Eye ball"
            "option-grid"
            design.eyeBall
            EyeBallChanged
            [ ( Design.BallSquare, "Square" )
            , ( Design.BallRound, "Rounded" )
            , ( Design.BallCircle, "Circle" )
            , ( Design.BallClassy, "Classy" )
            , ( Design.BallDot, "Dot" )
            , ( Design.BallDiamond, "Diamond" )
            , ( Design.BallStar, "Star" )
            ]
        ]


viewColorsTab : Design.Design -> Html Msg
viewColorsTab design =
    Html.div [ Attr.class "control-stack" ]
        [ viewOptionGroup "Foreground fill"
            "segmented"
            design.gradient
            GradientChanged
            [ ( Design.Solid, "Solid" )
            , ( Design.LinearGradient, "Linear" )
            , ( Design.RadialGradient, "Radial" )
            ]
        , Html.div [ Attr.class "color-grid" ]
            ([ viewColorField
                (if design.gradient == Design.Solid then
                    "Foreground"

                 else
                    "Gradient start"
                )
                design.fg
                "#111111"
                False
                FgChanged
             ]
                ++ (if design.gradient /= Design.Solid then
                        [ viewColorField "Gradient end" design.fg2 "#111111" False Fg2Changed ]

                    else
                        []
                   )
            )
        , if design.gradient /= Design.Solid then
            viewRangeField "Gradient angle" (String.fromInt design.gradientAngle ++ "°") 0 359 1 design.gradientAngle GradientAngleChanged

          else
            Html.text ""
        , Html.div [ Attr.class "divider" ] []
        , viewColorField "Background" design.bg "#FFFFFF" design.bgTransparent BgChanged
        , Html.label [ Attr.class "toggle-row" ]
            [ Html.input
                [ Attr.type_ "checkbox"
                , Attr.checked design.bgTransparent
                , Events.onCheck BgTransparentToggled
                ]
                []
            , Html.span [] [ Html.text "Transparent background" ]
            ]
        , Html.div [ Attr.class "divider" ] []
        , Html.div [ Attr.class "custom-eye-colors" ]
            [ Html.div [ Attr.class "custom-color-block" ]
                [ Html.label [ Attr.class "toggle-row" ]
                    [ Html.input
                        [ Attr.type_ "checkbox"
                        , Attr.checked (design.eyeFrameColor /= Nothing)
                        , Events.onCheck EyeFrameColorToggled
                        ]
                        []
                    , Html.span [] [ Html.text "Custom eye frame color" ]
                    ]
                , case design.eyeFrameColor of
                    Just color ->
                        viewColorField "Eye frame color" color design.fg False EyeFrameColorChanged

                    Nothing ->
                        Html.text ""
                ]
            , Html.div [ Attr.class "custom-color-block" ]
                [ Html.label [ Attr.class "toggle-row" ]
                    [ Html.input
                        [ Attr.type_ "checkbox"
                        , Attr.checked (design.eyeBallColor /= Nothing)
                        , Events.onCheck EyeBallColorToggled
                        ]
                        []
                    , Html.span [] [ Html.text "Custom eye ball color" ]
                    ]
                , case design.eyeBallColor of
                    Just color ->
                        viewColorField "Eye ball color" color design.fg False EyeBallColorChanged

                    Nothing ->
                        Html.text ""
                ]
            ]
        ]


viewLogoTab : Model -> Html Msg
viewLogoTab model =
    let
        design =
            model.design

        trimmedUrl =
            String.trim model.logoUrlInput

        invalidLogoUrl =
            trimmedUrl /= "" && not (String.startsWith "https://" (String.toLower trimmedUrl))
    in
    Html.div [ Attr.class "control-stack" ]
        [ Html.div [ Attr.class "logo-upload-row" ]
            [ Html.label [ Attr.class "file-upload-btn" ]
                [ Html.span [] [ Html.text "Upload image" ]
                , Html.input
                    [ Attr.type_ "file"
                    , Attr.accept "image/png,image/jpeg,image/webp,image/gif"
                    , Events.on "change" (Decode.at [ "target" ] Decode.value |> Decode.map FileInputChanged)
                    ]
                    []
                ]
            , case model.logoName of
                Just name ->
                    Html.span [ Attr.class "file-name" ] [ Html.text name ]

                Nothing ->
                    Html.span [ Attr.class "muted-hint" ] [ Html.text "PNG, JPEG, WebP, or GIF" ]
            , if design.logo /= Nothing then
                Html.button
                    [ Attr.type_ "button"
                    , Attr.class "btn btn-sm"
                    , Events.onClick ClearLogo
                    ]
                    [ Html.text "Clear logo" ]

              else
                Html.text ""
            ]
        , Html.label [ Attr.class "field" ]
            [ Html.span [ Attr.class "field-label" ] [ Html.text "Or HTTPS logo URL" ]
            , Html.input
                [ Attr.class "input"
                , Attr.type_ "url"
                , Attr.value model.logoUrlInput
                , Attr.placeholder "https://example.com/logo.png"
                , Events.onInput LogoUrlChanged
                ]
                []
            , if invalidLogoUrl then
                Html.span [ Attr.class "field-hint field-hint-error" ]
                    [ Html.text "Logo URL must start with https://" ]

              else
                Html.span [ Attr.class "field-hint" ]
                    [ Html.text "Tip: Use ECC Q or H when embedding a logo for better scan reliability." ]
            ]
        , viewRangeField "Logo size" (String.fromInt design.logoSize ++ "%") 10 35 1 design.logoSize LogoSizeChanged
        , viewRangeField "Logo padding" (String.fromInt design.logoMargin ++ " modules") 0 4 1 design.logoMargin LogoMarginChanged
        , viewOptionGroup "Logo frame shape"
            "segmented"
            design.logoShape
            LogoShapeChanged
            [ ( Design.LogoNone, "None" )
            , ( Design.LogoSquare, "Square" )
            , ( Design.LogoRound, "Rounded" )
            , ( Design.LogoCircle, "Circle" )
            ]
        , viewColorField "Logo background" design.logoBg "#FFFFFF" False LogoBgChanged
        , Html.label [ Attr.class "toggle-row" ]
            [ Html.input
                [ Attr.type_ "checkbox"
                , Attr.checked design.logoExcavate
                , Events.onCheck LogoExcavateToggled
                ]
                []
            , Html.span [] [ Html.text "Clear QR modules behind logo (excavate)" ]
            ]
        ]


viewFrameTab : Design.Design -> Html Msg
viewFrameTab design =
    Html.div [ Attr.class "control-stack" ]
        [ viewOptionGroup "Frame style"
            "segmented"
            design.frame
            FrameChanged
            [ ( Design.NoFrame, "None" )
            , ( Design.FrameSquare, "Square" )
            , ( Design.FrameRounded, "Rounded" )
            , ( Design.FrameBanner, "Banner" )
            ]
        , Html.label [ Attr.class "field" ]
            [ Html.span [ Attr.class "field-label" ] [ Html.text "Frame label" ]
            , Html.input
                [ Attr.class "input"
                , Attr.type_ "text"
                , Attr.value design.frameText
                , Attr.placeholder "SCAN ME"
                , Attr.disabled (design.frame == Design.NoFrame)
                , Events.onInput FrameTextChanged
                ]
                []
            ]
        , Html.div [ Attr.class "color-grid" ]
            [ viewColorField "Frame color" design.frameColor "#111111" (design.frame == Design.NoFrame) FrameColorChanged
            , viewColorField "Frame text color" design.frameTextColor "#FFFFFF" (design.frame == Design.NoFrame) FrameTextColorChanged
            ]
        ]



-- PREVIEW & EXPORT PANEL


viewPreviewPanel : Model -> Result String String -> Html Msg
viewPreviewPanel model payloadResult =
    let
        canonicalDesign =
            Design.canonical model.design

        hasLowContrast =
            Design.contrastWarning canonicalDesign

        renderedResult =
            payloadResult
                |> Result.andThen
                    (\payload ->
                        Qrkr.Svg.render { data = payload, design = model.design }
                            |> Result.map (\rendered -> ( payload, rendered ))
                    )

        toggleLabel =
            if model.previewExpanded then
                "Minimize"

            else
                "Expand"
    in
    Html.aside
        [ Attr.classList
            [ ( "card", True )
            , ( "preview-panel", True )
            , ( "is-expanded", model.previewExpanded )
            ]
        ]
        [ Html.div [ Attr.class "preview-header" ]
            [ Html.h2 [ Attr.class "section-title" ] [ Html.text "Preview" ]
            , Html.div [ Attr.class "preview-header-meta" ]
                [ case renderedResult of
                    Ok ( _, rendered ) ->
                        Html.span [ Attr.class "dimensions-badge" ]
                            [ Html.text (String.fromInt rendered.width ++ " × " ++ String.fromInt rendered.height ++ " px") ]

                    Err _ ->
                        Html.text ""
                , Html.button
                    [ Attr.type_ "button"
                    , Attr.class "btn btn-ghost btn-sm preview-toggle-btn"
                    , Attr.attribute "aria-expanded"
                        (if model.previewExpanded then
                            "true"

                         else
                            "false"
                        )
                    , Events.onClick TogglePreviewExpanded
                    ]
                    [ Html.text toggleLabel ]
                ]
            ]
        , case renderedResult of
            Err err ->
                Html.div [ Attr.class "preview-placeholder" ]
                    [ Html.p [ Attr.class "banner banner-error" ] [ Html.text err ] ]

            Ok ( payload, rendered ) ->
                let
                    svgDataUri =
                        "data:image/svg+xml;charset=utf-8," ++ Url.percentEncode rendered.svg

                    ( apiUrl, omittedInlineLogo ) =
                        buildApiUrl model.origin payload model.design
                in
                Html.div [ Attr.class "preview-body" ]
                    [ Html.div
                        [ Attr.classList
                            [ ( "preview-stage", True )
                            , ( "checkerboard", model.design.bgTransparent )
                            ]
                        ]
                        [ Html.button
                            [ Attr.type_ "button"
                            , Attr.class "preview-stage-btn"
                            , Attr.attribute "aria-label"
                                (if model.previewExpanded then
                                    "Minimize QR preview"

                                 else
                                    "Expand QR preview"
                                )
                            , Attr.attribute "aria-expanded"
                                (if model.previewExpanded then
                                    "true"

                                 else
                                    "false"
                                )
                            , Events.onClick TogglePreviewExpanded
                            ]
                            [ Html.img
                                [ Attr.class "qr-preview"
                                , Attr.width rendered.width
                                , Attr.height rendered.height
                                , Attr.alt "QR code preview"
                                , Attr.src svgDataUri
                                ]
                                []
                            ]
                        ]
                    , if hasLowContrast then
                        Html.p [ Attr.class "banner banner-warning", Attr.attribute "role" "status" ]
                            [ Html.text "Low contrast between foreground and background colors may make this QR code hard to scan." ]

                      else
                        Html.text ""
                    , Html.div [ Attr.class "export-actions" ]
                        [ Html.a
                            [ Attr.class "btn btn-primary"
                            , Attr.download "qrkr.svg"
                            , Attr.href svgDataUri
                            ]
                            [ Html.text "Download SVG" ]
                        , Html.button
                            [ Attr.type_ "button"
                            , Attr.class "btn btn-primary"
                            , Events.onClick (DownloadPng rendered)
                            ]
                            [ Html.text "Download PNG" ]
                        , Html.button
                            [ Attr.type_ "button"
                            , Attr.class "btn"
                            , Events.onClick (CopySvg rendered.svg)
                            ]
                            [ Html.text "Copy SVG" ]
                        , Html.button
                            [ Attr.type_ "button"
                            , Attr.class "btn"
                            , Events.onClick (CopyApiUrl apiUrl omittedInlineLogo)
                            ]
                            [ Html.text "Copy API URL" ]
                        ]
                    , viewCopiedNotice model.copied
                    ]
        ]


viewCopiedNotice : Maybe CopiedKind -> Html Msg
viewCopiedNotice copied =
    case copied of
        Nothing ->
            Html.text ""

        Just CopiedSvg ->
            Html.p [ Attr.class "copy-status", Attr.attribute "role" "status" ]
                [ Html.text "SVG markup copied to clipboard." ]

        Just (CopiedUrl omittedInlineLogo) ->
            Html.p [ Attr.class "copy-status", Attr.attribute "role" "status" ]
                [ Html.text
                    (if omittedInlineLogo then
                        "API URL copied (uploaded inline logo omitted from GET URL)."

                     else
                        "API URL copied to clipboard."
                    )
                ]


buildApiUrl : String -> String -> Design.Design -> ( String, Bool )
buildApiUrl origin payload design =
    let
        isInlineLogo =
            case design.logo of
                Just logoVal ->
                    String.startsWith "data:" (String.toLower logoVal)

                Nothing ->
                    False

        apiDesign =
            if isInlineLogo then
                { design | logo = Nothing }

            else
                design

        designQuery =
            Design.toQuery apiDesign

        base =
            origin ++ "/api/qr.svg?data=" ++ Url.percentEncode payload

        url =
            if designQuery == "" then
                base

            else
                base ++ "&" ++ designQuery
    in
    ( url, isInlineLogo )



-- SHARED UI CONTROLS


viewRangeField : String -> String -> Int -> Int -> Int -> Int -> (String -> Msg) -> Html Msg
viewRangeField label readout minVal maxVal stepVal currentVal onInputMsg =
    Html.label [ Attr.class "range-field" ]
        [ Html.div [ Attr.class "range-header" ]
            [ Html.span [ Attr.class "field-label" ] [ Html.text label ]
            , Html.span [ Attr.class "range-value" ] [ Html.text readout ]
            ]
        , Html.input
            [ Attr.type_ "range"
            , Attr.class "range-input"
            , Attr.min (String.fromInt minVal)
            , Attr.max (String.fromInt maxVal)
            , Attr.step (String.fromInt stepVal)
            , Attr.value (String.fromInt currentVal)
            , Events.onInput onInputMsg
            ]
            []
        ]


viewOptionGroup : String -> String -> a -> (a -> Msg) -> List ( a, String ) -> Html Msg
viewOptionGroup label containerClass activeVal onSelect options =
    Html.div [ Attr.class "option-group" ]
        [ Html.span [ Attr.class "field-label" ] [ Html.text label ]
        , Html.div [ Attr.class containerClass ]
            (List.map
                (\( val, text ) ->
                    let
                        isActive =
                            val == activeVal
                    in
                    Html.button
                        [ Attr.type_ "button"
                        , Attr.classList [ ( "option-btn", True ), ( "is-active", isActive ) ]
                        , Attr.attribute "aria-pressed"
                            (if isActive then
                                "true"

                             else
                                "false"
                            )
                        , Events.onClick (onSelect val)
                        ]
                        [ Html.text text ]
                )
                options
            )
        ]


viewColorField : String -> String -> String -> Bool -> (String -> Msg) -> Html Msg
viewColorField label value fallback disabled onChange =
    Html.label [ Attr.classList [ ( "field", True ), ( "is-disabled", disabled ) ] ]
        [ Html.span [ Attr.class "field-label" ] [ Html.text label ]
        , Html.div [ Attr.class "color-pair" ]
            [ Html.input
                [ Attr.type_ "color"
                , Attr.class "color-swatch"
                , Attr.value (toPickerHex fallback value)
                , Attr.disabled disabled
                , Events.onInput onChange
                ]
                []
            , Html.input
                [ Attr.type_ "text"
                , Attr.class "input color-hex"
                , Attr.value value
                , Attr.placeholder fallback
                , Attr.disabled disabled
                , Events.onInput onChange
                ]
                []
            ]
        ]


toPickerHex : String -> String -> String
toPickerHex fallback raw =
    let
        trimmed =
            String.trim raw

        isHex chars =
            List.all Design.isHexDigit chars
    in
    case String.toList trimmed of
        '#' :: r :: g :: b :: [] ->
            if isHex [ r, g, b ] then
                String.fromList [ '#', r, r, g, g, b, b ]

            else
                fallback

        '#' :: r1 :: r2 :: g1 :: g2 :: b1 :: b2 :: [] ->
            if isHex [ r1, r2, g1, g2, b1, b2 ] then
                trimmed

            else
                fallback

        '#' :: r1 :: r2 :: g1 :: g2 :: b1 :: b2 :: _ :: _ :: [] ->
            if isHex [ r1, r2, g1, g2, b1, b2 ] then
                String.fromList [ '#', r1, r2, g1, g2, b1, b2 ]

            else
                fallback

        _ ->
            fallback
