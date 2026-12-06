module ContentTests exposing (tests)

import Dict
import Expect
import Qrkr.Content as Content exposing (ContentKind(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "content payload builders"
        [ test "URL adds HTTPS only to a bare domain" <|
            \_ ->
                Expect.all
                    [ \_ -> payload Url [ ( "url", "example.com/path?q=1" ) ] |> Expect.equal (Ok "https://example.com/path?q=1")
                    , \_ -> payload Url [ ( "url", "http://example.com" ) ] |> Expect.equal (Ok "http://example.com")
                    , \_ -> payload Url [ ( "url", "mailto:a@example.com" ) ] |> Expect.equal (Ok "mailto:a@example.com")
                    , \_ -> payload Url [ ( "url", " " ) ] |> Expect.equal (Err "Enter a URL")
                    ]
                    ()
        , test "text preserves newlines" <|
            \_ ->
                payload Text [ ( "text", "first\nsecond" ) ]
                    |> Expect.equal (Ok "first\nsecond")
        , test "email encodes subject and body" <|
            \_ ->
                payload Email
                    [ ( "to", "a@example.com" )
                    , ( "subject", "Hello world" )
                    , ( "body", "Line 1\nLine 2" )
                    ]
                    |> Expect.equal (Ok "mailto:a@example.com?subject=Hello%20world&body=Line%201%0ALine%202")
        , test "phone keeps only digits and plus" <|
            \_ ->
                payload Phone [ ( "phone", "+1 (555) 123-4567" ) ]
                    |> Expect.equal (Ok "tel:+15551234567")
        , test "SMS uses SMSTO form" <|
            \_ ->
                payload Sms [ ( "phone", "+1 555 123 4567" ), ( "message", "hello" ) ]
                    |> Expect.equal (Ok "SMSTO:+15551234567:hello")
        , test "WiFi escapes delimiters and includes hidden only when true" <|
            \_ ->
                payload Wifi
                    [ ( "ssid", "a;b,c:d\\e\"f" )
                    , ( "password", "p;w" )
                    , ( "encryption", "WPA" )
                    , ( "hidden", "true" )
                    ]
                    |> Expect.equal (Ok "WIFI:T:WPA;S:a\\;b\\,c\\:d\\\\e\\\"f;P:p\\;w;H:true;;")
        , test "open WiFi omits the password field" <|
            \_ ->
                payload Wifi
                    [ ( "ssid", "open" )
                    , ( "password", "ignored" )
                    , ( "encryption", "nopass" )
                    , ( "hidden", "false" )
                    ]
                    |> Expect.equal (Ok "WIFI:T:nopass;S:open;;")
        , test "vCard 3.0 escapes text and terminates CRLF lines" <|
            \_ ->
                payload VCard
                    [ ( "firstname", "Ada\nA." )
                    , ( "lastname", "Lovelace;Countess" )
                    , ( "organization", "Analytical, Engines" )
                    , ( "title", "Mathematician" )
                    , ( "phoneWork", "+111" )
                    , ( "phonePrivate", "+122" )
                    , ( "phoneMobile", "+133" )
                    , ( "faxWork", "+144" )
                    , ( "faxPrivate", "+155" )
                    , ( "email", "ada@example.com" )
                    , ( "website", "https://example.com" )
                    , ( "street", "1 Main; St." )
                    , ( "zip", "12345" )
                    , ( "city", "London" )
                    , ( "state", "LDN" )
                    , ( "country", "UK" )
                    ]
                    |> Expect.equal
                        (Ok
                            "BEGIN:VCARD\u{000D}\nVERSION:3.0\u{000D}\nN:Lovelace\\;Countess;Ada\\nA.;;;\u{000D}\nFN:Ada\\nA. Lovelace\\;Countess\u{000D}\nORG:Analytical\\, Engines\u{000D}\nTITLE:Mathematician\u{000D}\nTEL;TYPE=WORK:+111\u{000D}\nTEL;TYPE=HOME:+122\u{000D}\nTEL;TYPE=CELL:+133\u{000D}\nTEL;TYPE=FAX:+144\u{000D}\nTEL;TYPE=FAX,HOME:+155\u{000D}\nEMAIL:ada@example.com\u{000D}\nURL:https://example.com\u{000D}\nADR;TYPE=WORK:;;1 Main\\; St.;London;LDN;12345;UK\u{000D}\nEND:VCARD\u{000D}\n"
                        )
        , test "vCard requires a name or organization" <|
            \_ ->
                payload VCard [] |> Expect.equal (Err "Enter a name or organization")
        , test "MeCard skips empty fields and escapes delimiters" <|
            \_ ->
                payload MeCard
                    [ ( "firstname", "Ada" )
                    , ( "lastname", "Love;lace" )
                    , ( "nickname", "AL" )
                    , ( "phone1", "+111" )
                    , ( "phone2", "+122" )
                    , ( "phone3", "+133" )
                    , ( "email", "ada@example.com" )
                    , ( "website", "https://example.com" )
                    , ( "birthday", "18151210" )
                    , ( "street", "1 Main, St." )
                    , ( "city", "London" )
                    , ( "zip", "12345" )
                    , ( "state", "LDN" )
                    , ( "country", "UK" )
                    , ( "notes", "first: programmer" )
                    ]
                    |> Expect.equal
                        (Ok "MECARD:N:Love\\;lace,Ada;SOUND:AL;TEL:+111;TEL:+122;TEL:+133;EMAIL:ada@example.com;URL:https\\://example.com;BDAY:18151210;ADR:1 Main\\, St.,London,LDN,12345,UK;NOTE:first\\: programmer;;")
        , test "Geo validates both numbers" <|
            \_ ->
                Expect.all
                    [ \_ -> payload Geo [ ( "lat", "37.7749" ), ( "lng", "-122.4194" ) ] |> Expect.equal (Ok "geo:37.7749,-122.4194")
                    , \_ -> payload Geo [ ( "lat", "north" ), ( "lng", "0" ) ] |> Expect.err
                    ]
                    ()
        , test "event normalizes local ISO dates" <|
            \_ ->
                payload Event
                    [ ( "title", "Launch; party" )
                    , ( "location", "Room 1" )
                    , ( "start", "2026-12-06T09:30" )
                    , ( "end", "2026-12-06T10:45" )
                    ]
                    |> Expect.equal
                        (Ok "BEGIN:VEVENT\u{000D}\nSUMMARY:Launch\\; party\u{000D}\nLOCATION:Room 1\u{000D}\nDTSTART:20261206T093000\u{000D}\nDTEND:20261206T104500\u{000D}\nEND:VEVENT\u{000D}\n")
        , test "event rejects malformed dates" <|
            \_ ->
                payload Event [ ( "title", "Launch" ), ( "start", "yesterday" ) ]
                    |> Expect.err
        , test "Bitcoin encodes optional parameters" <|
            \_ ->
                payload Bitcoin
                    [ ( "address", "bc1qexample" )
                    , ( "amount", "0.001" )
                    , ( "label", "Coffee & cake" )
                    ]
                    |> Expect.equal (Ok "bitcoin:bc1qexample?amount=0.001&label=Coffee%20%26%20cake")
        , test "Solana encodes Solana Pay URI with optional parameters" <|
            \_ ->
                payload Solana
                    [ ( "address", "mvines9iiHiQTysrwkJjGf2gb9Ex9jXJX8ns3qwf2kN" )
                    , ( "amount", "1.5" )
                    , ( "splToken", "EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v" )
                    , ( "label", "Coffee shop" )
                    , ( "message", "Thanks!" )
                    , ( "memo", "Order #42" )
                    ]
                    |> Expect.equal
                        (Ok "solana:mvines9iiHiQTysrwkJjGf2gb9Ex9jXJX8ns3qwf2kN?amount=1.5&spl-token=EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v&label=Coffee%20shop&message=Thanks!&memo=Order%20%2342")
        , test "Solana rejects negative amounts" <|
            \_ ->
                payload Solana
                    [ ( "address", "mvines9iiHiQTysrwkJjGf2gb9Ex9jXJX8ns3qwf2kN" )
                    , ( "amount", "-1" )
                    ]
                    |> Expect.err
        , test "WhatsApp strips formatting and encodes optional message" <|
            \_ ->
                payload WhatsApp
                    [ ( "phone", "+1 (555) 010-0123" )
                    , ( "message", "Hi & welcome!" )
                    ]
                    |> Expect.equal (Ok "https://wa.me/15550100123?text=Hi%20%26%20welcome!")
        , test "WhatsApp rejects missing digits" <|
            \_ ->
                payload WhatsApp [ ( "phone", "+++" ) ]
                    |> Expect.err
        , test "kind strings round trip" <|
            \_ ->
                [ Url, Text, Email, Phone, WhatsApp, Sms, Wifi, VCard, MeCard, Geo, Event, Bitcoin, Solana ]
                    |> List.map (Content.kindToString >> Content.kindFromString)
                    |> Expect.equal
                        [ Just Url, Just Text, Just Email, Just Phone, Just WhatsApp, Just Sms, Just Wifi, Just VCard, Just MeCard, Just Geo, Just Event, Just Bitcoin, Just Solana ]
        ]


payload : ContentKind -> List ( String, String ) -> Result String String
payload kind fields =
    Content.payload { kind = kind, fields = Dict.fromList fields }
