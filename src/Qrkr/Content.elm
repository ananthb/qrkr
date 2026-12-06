module Qrkr.Content exposing (..)

import Dict exposing (Dict)
import String
import Url


type ContentKind
    = Url
    | Text
    | Email
    | Phone
    | WhatsApp
    | Sms
    | Wifi
    | VCard
    | MeCard
    | Geo
    | Event
    | Bitcoin
    | Solana


type alias Content =
    { kind : ContentKind
    , fields : Dict String String
    }


kindToString : ContentKind -> String
kindToString kind =
    case kind of
        Url ->
            "url"

        Text ->
            "text"

        Email ->
            "email"

        Phone ->
            "phone"

        WhatsApp ->
            "whatsapp"

        Sms ->
            "sms"

        Wifi ->
            "wifi"

        VCard ->
            "vcard"

        MeCard ->
            "mecard"

        Geo ->
            "geo"

        Event ->
            "event"

        Bitcoin ->
            "bitcoin"

        Solana ->
            "solana"


kindFromString : String -> Maybe ContentKind
kindFromString value =
    case String.toLower value of
        "url" ->
            Just Url

        "text" ->
            Just Text

        "email" ->
            Just Email

        "phone" ->
            Just Phone

        "whatsapp" ->
            Just WhatsApp

        "sms" ->
            Just Sms

        "wifi" ->
            Just Wifi

        "vcard" ->
            Just VCard

        "mecard" ->
            Just MeCard

        "geo" ->
            Just Geo

        "event" ->
            Just Event

        "bitcoin" ->
            Just Bitcoin

        "solana" ->
            Just Solana

        _ ->
            Nothing


fieldsFor : ContentKind -> List ( String, String )
fieldsFor kind =
    case kind of
        Url ->
            [ ( "url", "URL" ) ]

        Text ->
            [ ( "text", "Text" ) ]

        Email ->
            [ ( "to", "To" )
            , ( "subject", "Subject" )
            , ( "body", "Body" )
            ]

        Phone ->
            [ ( "phone", "Phone number" ) ]

        WhatsApp ->
            [ ( "phone", "Phone number (with country code)" )
            , ( "message", "Message" )
            ]

        Sms ->
            [ ( "phone", "Phone number" )
            , ( "message", "Message" )
            ]

        Wifi ->
            [ ( "ssid", "Network name" )
            , ( "password", "Password" )
            , ( "encryption", "Encryption" )
            , ( "hidden", "Hidden network" )
            ]

        VCard ->
            [ ( "firstname", "First name" )
            , ( "lastname", "Last name" )
            , ( "organization", "Organization" )
            , ( "title", "Title" )
            , ( "phoneWork", "Work phone" )
            , ( "phonePrivate", "Home phone" )
            , ( "phoneMobile", "Mobile phone" )
            , ( "faxWork", "Work fax" )
            , ( "faxPrivate", "Home fax" )
            , ( "email", "Email" )
            , ( "website", "Website" )
            , ( "street", "Street" )
            , ( "zip", "ZIP code" )
            , ( "city", "City" )
            , ( "state", "State" )
            , ( "country", "Country" )
            ]

        MeCard ->
            [ ( "firstname", "First name" )
            , ( "lastname", "Last name" )
            , ( "nickname", "Nickname" )
            , ( "phone1", "Phone 1" )
            , ( "phone2", "Phone 2" )
            , ( "phone3", "Phone 3" )
            , ( "email", "Email" )
            , ( "website", "Website" )
            , ( "birthday", "Birthday" )
            , ( "street", "Street" )
            , ( "zip", "ZIP code" )
            , ( "city", "City" )
            , ( "state", "State" )
            , ( "country", "Country" )
            , ( "notes", "Notes" )
            ]

        Geo ->
            [ ( "lat", "Latitude" )
            , ( "lng", "Longitude" )
            ]

        Event ->
            [ ( "title", "Title" )
            , ( "location", "Location" )
            , ( "start", "Start" )
            , ( "end", "End" )
            ]

        Bitcoin ->
            [ ( "address", "Address" )
            , ( "amount", "Amount" )
            , ( "label", "Label" )
            ]

        Solana ->
            [ ( "address", "Recipient address" )
            , ( "amount", "Amount" )
            , ( "splToken", "SPL token mint" )
            , ( "label", "Label" )
            , ( "message", "Message" )
            , ( "memo", "Memo" )
            ]


payload : Content -> Result String String
payload content =
    case content.kind of
        Url ->
            urlPayload content.fields

        Text ->
            textPayload content.fields

        Email ->
            emailPayload content.fields

        Phone ->
            phonePayload content.fields

        WhatsApp ->
            whatsappPayload content.fields

        Sms ->
            smsPayload content.fields

        Wifi ->
            wifiPayload content.fields

        VCard ->
            vcardPayload content.fields

        MeCard ->
            mecardPayload content.fields

        Geo ->
            geoPayload content.fields

        Event ->
            eventPayload content.fields

        Bitcoin ->
            bitcoinPayload content.fields

        Solana ->
            solanaPayload content.fields


field : String -> Dict String String -> String
field key fields =
    Dict.get key fields
        |> Maybe.withDefault ""


trimmedField : String -> Dict String String -> String
trimmedField key fields =
    String.trim (field key fields)


urlPayload : Dict String String -> Result String String
urlPayload fields =
    let
        value =
            trimmedField "url" fields
    in
    if value == "" then
        Err "Enter a URL"

    else if not (hasScheme value) && looksLikeBareDomain value then
        Ok ("https://" ++ value)

    else
        Ok value


hasScheme : String -> Bool
hasScheme value =
    case String.indexes ":" value |> List.head of
        Nothing ->
            False

        Just colon ->
            let
                scheme =
                    String.left colon value

                slash =
                    String.indexes "/" value |> List.head |> Maybe.withDefault (String.length value)
            in
            colon
                > 0
                && colon
                < slash
                && startsWithAsciiLetter scheme
                && String.all isSchemeChar scheme


startsWithAsciiLetter : String -> Bool
startsWithAsciiLetter value =
    String.uncons value
        |> Maybe.map (Tuple.first >> isAsciiLetter)
        |> Maybe.withDefault False


isSchemeChar : Char -> Bool
isSchemeChar char =
    isAsciiLetter char
        || Char.isDigit char
        || List.member char [ '+', '-', '.' ]


isAsciiLetter : Char -> Bool
isAsciiLetter char =
    let
        code =
            Char.toCode char
    in
    (code >= Char.toCode 'A' && code <= Char.toCode 'Z')
        || (code >= Char.toCode 'a' && code <= Char.toCode 'z')


looksLikeBareDomain : String -> Bool
looksLikeBareDomain value =
    let
        host =
            String.split "/" value
                |> List.head
                |> Maybe.withDefault ""

        withoutPort =
            String.split ":" host
                |> List.head
                |> Maybe.withDefault ""

        validHost =
            String.contains "." withoutPort || String.toLower withoutPort == "localhost"
    in
    validHost
        && not (String.any Char.isAlpha value && String.contains " " value)
        && not (String.contains " " value)
        && not (String.startsWith "//" value)


textPayload : Dict String String -> Result String String
textPayload fields =
    let
        value =
            field "text" fields
    in
    if String.trim value == "" then
        Err "Enter some text"

    else
        Ok value


emailPayload : Dict String String -> Result String String
emailPayload fields =
    let
        recipient =
            trimmedField "to" fields

        query =
            [ ( "subject", field "subject" fields )
            , ( "body", field "body" fields )
            ]
                |> List.filter (Tuple.second >> (/=) "")
                |> List.map (\( key, value ) -> key ++ "=" ++ Url.percentEncode value)
                |> String.join "&"
    in
    if recipient == "" then
        Err "Enter an email address"

    else if query == "" then
        Ok ("mailto:" ++ recipient)

    else
        Ok ("mailto:" ++ recipient ++ "?" ++ query)


phonePayload : Dict String String -> Result String String
phonePayload fields =
    let
        number =
            phoneNumber (field "phone" fields)
    in
    if number == "" then
        Err "Enter a phone number"

    else
        Ok ("tel:" ++ number)


phoneNumber : String -> String
phoneNumber value =
    String.filter (\char -> Char.isDigit char || char == '+') value


smsPayload : Dict String String -> Result String String
smsPayload fields =
    let
        number =
            phoneNumber (field "phone" fields)
    in
    if number == "" then
        Err "Enter a phone number"

    else
        Ok ("SMSTO:" ++ number ++ ":" ++ field "message" fields)


whatsappPayload : Dict String String -> Result String String
whatsappPayload fields =
    let
        digits =
            trimmedField "phone" fields
                |> String.filter Char.isDigit

        message =
            field "message" fields
    in
    if digits == "" then
        Err "Enter a phone number with country code"

    else if message == "" then
        Ok ("https://wa.me/" ++ digits)

    else
        Ok ("https://wa.me/" ++ digits ++ "?text=" ++ Url.percentEncode message)


wifiPayload : Dict String String -> Result String String
wifiPayload fields =
    let
        ssid =
            field "ssid" fields

        rawEncryption =
            trimmedField "encryption" fields

        encryption =
            if rawEncryption == "" then
                "WPA"

            else if String.toLower rawEncryption == "nopass" then
                "nopass"

            else
                String.toUpper rawEncryption

        passwordPart =
            if encryption == "nopass" then
                ""

            else
                "P:" ++ escapeWifi (field "password" fields) ++ ";"

        hiddenPart =
            if String.toLower (trimmedField "hidden" fields) == "true" then
                "H:true;"

            else
                ""
    in
    if String.trim ssid == "" then
        Err "Enter a network name"

    else if not (List.member encryption [ "WPA", "WEP", "nopass" ]) then
        Err "Choose WPA, WEP or nopass encryption"

    else
        Ok
            ("WIFI:T:"
                ++ encryption
                ++ ";S:"
                ++ escapeWifi ssid
                ++ ";"
                ++ passwordPart
                ++ hiddenPart
                ++ ";"
            )


escapeWifi : String -> String
escapeWifi value =
    value
        |> String.toList
        |> List.concatMap
            (\char ->
                if List.member char [ '\\', ';', ',', ':', '"' ] then
                    [ '\\', char ]

                else
                    [ char ]
            )
        |> String.fromList


vcardPayload : Dict String String -> Result String String
vcardPayload fields =
    let
        firstname =
            field "firstname" fields

        lastname =
            field "lastname" fields

        organization =
            field "organization" fields

        fullName =
            String.trim (firstname ++ " " ++ lastname)

        displayName =
            if fullName == "" then
                organization

            else
                fullName

        optionalLine key value =
            if value == "" then
                Nothing

            else
                Just (key ++ escapeVCard value)

        address =
            [ "street", "city", "state", "zip", "country" ]
                |> List.map (\key -> escapeVCard (field key fields))
                |> String.join ";"

        lines =
            [ Just "BEGIN:VCARD"
            , Just "VERSION:3.0"
            , Just ("N:" ++ escapeVCard lastname ++ ";" ++ escapeVCard firstname ++ ";;;")
            , Just ("FN:" ++ escapeVCard displayName)
            , optionalLine "ORG:" organization
            , optionalLine "TITLE:" (field "title" fields)
            , optionalLine "TEL;TYPE=WORK:" (field "phoneWork" fields)
            , optionalLine "TEL;TYPE=HOME:" (field "phonePrivate" fields)
            , optionalLine "TEL;TYPE=CELL:" (field "phoneMobile" fields)
            , optionalLine "TEL;TYPE=FAX:" (field "faxWork" fields)
            , optionalLine "TEL;TYPE=FAX,HOME:" (field "faxPrivate" fields)
            , optionalLine "EMAIL:" (field "email" fields)
            , optionalLine "URL:" (field "website" fields)
            , if List.any (\key -> field key fields /= "") [ "street", "city", "state", "zip", "country" ] then
                Just ("ADR;TYPE=WORK:;;" ++ address)

              else
                Nothing
            , Just "END:VCARD"
            ]
    in
    if String.trim fullName == "" && String.trim organization == "" then
        Err "Enter a name or organization"

    else
        Ok (String.join "\u{000D}\n" (List.filterMap identity lines) ++ "\u{000D}\n")


escapeVCard : String -> String
escapeVCard value =
    value
        |> String.replace "\\" "\\\\"
        |> String.replace "\u{000D}\n" "\n"
        |> String.replace "\u{000D}" "\n"
        |> String.replace "\n" "\\n"
        |> String.replace ";" "\\;"
        |> String.replace "," "\\,"


mecardPayload : Dict String String -> Result String String
mecardPayload fields =
    let
        firstname =
            field "firstname" fields

        lastname =
            field "lastname" fields

        name =
            if firstname == "" && lastname == "" then
                Nothing

            else
                Just ("N:" ++ escapeMeCard lastname ++ "," ++ escapeMeCard firstname)

        optional key value =
            if value == "" then
                Nothing

            else
                Just (key ++ escapeMeCard value)

        addressFields =
            [ "street", "city", "state", "zip", "country" ]

        address =
            if List.any (\key -> field key fields /= "") addressFields then
                addressFields
                    |> List.map (\key -> escapeMeCard (field key fields))
                    |> String.join ","
                    |> (++) "ADR:"
                    |> Just

            else
                Nothing

        parts =
            [ name
            , optional "SOUND:" (field "nickname" fields)
            , optional "TEL:" (field "phone1" fields)
            , optional "TEL:" (field "phone2" fields)
            , optional "TEL:" (field "phone3" fields)
            , optional "EMAIL:" (field "email" fields)
            , optional "URL:" (field "website" fields)
            , optional "BDAY:" (field "birthday" fields)
            , address
            , optional "NOTE:" (field "notes" fields)
            ]
                |> List.filterMap identity
    in
    Ok ("MECARD:" ++ String.concat (List.map (\part -> part ++ ";") parts) ++ ";")


escapeMeCard : String -> String
escapeMeCard value =
    value
        |> String.toList
        |> List.concatMap
            (\char ->
                if List.member char [ '\\', ';', ':', ',' ] then
                    [ '\\', char ]

                else if char == '\n' || char == '\u{000D}' then
                    [ ' ' ]

                else
                    [ char ]
            )
        |> String.fromList


geoPayload : Dict String String -> Result String String
geoPayload fields =
    let
        latitude =
            trimmedField "lat" fields

        longitude =
            trimmedField "lng" fields
    in
    case ( String.toFloat latitude, String.toFloat longitude ) of
        ( Just lat, Just lng ) ->
            if isNaN lat || isInfinite lat || isNaN lng || isInfinite lng then
                Err "Enter a valid latitude and longitude"

            else
                Ok ("geo:" ++ latitude ++ "," ++ longitude)

        _ ->
            Err "Enter a valid latitude and longitude"


eventPayload : Dict String String -> Result String String
eventPayload fields =
    let
        title =
            field "title" fields

        start =
            trimmedField "start" fields

        end =
            trimmedField "end" fields

        dateLine key value =
            if value == "" then
                Ok Nothing

            else
                normalizeEventDate value
                    |> Result.map (\normalized -> Just (key ++ normalized))
    in
    if String.trim title == "" then
        Err "Enter an event title"

    else
        Result.map2
            (\startLine endLine ->
                [ Just "BEGIN:VEVENT"
                , Just ("SUMMARY:" ++ escapeVCard title)
                , if field "location" fields == "" then
                    Nothing

                  else
                    Just ("LOCATION:" ++ escapeVCard (field "location" fields))
                , startLine
                , endLine
                , Just "END:VEVENT"
                ]
                    |> List.filterMap identity
                    |> String.join "\u{000D}\n"
                    |> (\block -> block ++ "\u{000D}\n")
            )
            (dateLine "DTSTART:" start)
            (dateLine "DTEND:" end)


normalizeEventDate : String -> Result String String
normalizeEventDate value =
    let
        chars =
            String.toList value

        separatorsValid =
            case chars of
                _ :: _ :: _ :: _ :: '-' :: _ :: _ :: '-' :: _ :: _ :: 'T' :: _ :: _ :: ':' :: _ :: _ :: [] ->
                    True

                _ ->
                    False

        digits =
            String.filter Char.isDigit value

        numericPart index length =
            String.slice index (index + length) value
                |> String.toInt
                |> Maybe.withDefault -1
    in
    if String.length value /= 16 || not separatorsValid || String.length digits /= 12 then
        Err "Use YYYY-MM-DDTHH:MM for event dates"

    else
        let
            month =
                numericPart 5 2

            day =
                numericPart 8 2

            hour =
                numericPart 11 2

            minute =
                numericPart 14 2
        in
        if month < 1 || month > 12 || day < 1 || day > 31 || hour < 0 || hour > 23 || minute < 0 || minute > 59 then
            Err "Use YYYY-MM-DDTHH:MM for event dates"

        else
            Ok (String.left 8 digits ++ "T" ++ String.dropLeft 8 digits ++ "00")


bitcoinPayload : Dict String String -> Result String String
bitcoinPayload fields =
    let
        address =
            trimmedField "address" fields

        amount =
            trimmedField "amount" fields

        label =
            field "label" fields

        amountValid =
            amount == "" || String.toFloat amount /= Nothing
    in
    if address == "" then
        Err "Enter a Bitcoin address"

    else if not amountValid then
        Err "Enter a valid Bitcoin amount"

    else
        [ if amount == "" then
            Nothing

          else
            Just ("amount=" ++ amount)
        , if label == "" then
            Nothing

          else
            Just ("label=" ++ Url.percentEncode label)
        ]
            |> List.filterMap identity
            |> String.join "&"
            |> (\query ->
                    if query == "" then
                        Ok ("bitcoin:" ++ address)

                    else
                        Ok ("bitcoin:" ++ address ++ "?" ++ query)
               )


solanaPayload : Dict String String -> Result String String
solanaPayload fields =
    let
        address =
            trimmedField "address" fields

        amount =
            trimmedField "amount" fields

        splToken =
            trimmedField "splToken" fields

        label =
            field "label" fields

        message =
            field "message" fields

        memo =
            field "memo" fields

        amountValid =
            case ( amount == "", String.toFloat amount ) of
                ( True, _ ) ->
                    True

                ( False, Just n ) ->
                    n >= 0

                ( False, Nothing ) ->
                    False
    in
    if address == "" then
        Err "Enter a Solana recipient address"

    else if not amountValid then
        Err "Enter a valid Solana amount"

    else
        [ if amount == "" then
            Nothing

          else
            Just ("amount=" ++ amount)
        , if splToken == "" then
            Nothing

          else
            Just ("spl-token=" ++ Url.percentEncode splToken)
        , if label == "" then
            Nothing

          else
            Just ("label=" ++ Url.percentEncode label)
        , if message == "" then
            Nothing

          else
            Just ("message=" ++ Url.percentEncode message)
        , if memo == "" then
            Nothing

          else
            Just ("memo=" ++ Url.percentEncode memo)
        ]
            |> List.filterMap identity
            |> String.join "&"
            |> (\query ->
                    if query == "" then
                        Ok ("solana:" ++ address)

                    else
                        Ok ("solana:" ++ address ++ "?" ++ query)
               )
