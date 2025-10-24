module Main exposing (..) -- import * from Main

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Http
import Json.Decode as Decode
import Json.Encode as Encode


-- MAIN (entry point)

main : Program () Model Msg -- function header
main =
    Browser.element -- define a single DOM element for Elm to manage
        { init = init
        , update = update
        , subscriptions = subscriptions -- event listeners
        , view = view -- render function
        }


-- MODEL (state)

type alias Model =
    { searchWord : String
    , searchResult : String
    , newWord : String
    , newDefinition : String
    , addResult : String
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( { searchWord = ""
      , searchResult = ""
      , newWord = ""
      , newDefinition = ""
      , addResult = ""
      }
    , Cmd.none -- no "side effects" to run right now
    )


-- UPDATE

type Msg -- action types (function headers)
    = UpdateSearchWord String
    | SearchWord
    | GotSearchResult (Result Http.Error String)
    | UpdateNewWord String
    | UpdateNewDefinition String
    | AddWord
    | GotAddResult (Result Http.Error String)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of -- handle MSG by updating Model or calling functions
        UpdateSearchWord word ->
            ( { model | searchWord = word }, Cmd.none ) -- Cmd.none means no other function call is needed 

        SearchWord ->
            ( { model | searchResult = "Searching..." }
            , searchForWord model.searchWord -- in place of Cmd
            )

        GotSearchResult result ->
            case result of
                Ok definition ->
                    ( { model | searchResult = definition }, Cmd.none )

                Err error ->
                    ( { model | searchResult = httpErrorToString error }, Cmd.none )

        UpdateNewWord word ->
            ( { model | newWord = word }, Cmd.none )

        UpdateNewDefinition definition ->
            ( { model | newDefinition = definition }, Cmd.none )

        AddWord ->
            ( { model | addResult = "Adding..." }
            , addWordToDict model.newWord model.newDefinition
            )

        GotAddResult result ->
            case result of
                Ok message ->
                    ( { model | addResult = message, newWord = "", newDefinition = "" }, Cmd.none )

                Err error ->
                    ( { model | addResult = httpErrorToString error }, Cmd.none )


-- HTTP

searchForWord : String -> Cmd Msg
searchForWord word = -- GET request
    Http.get
        { url = "http://localhost:8080/get?word=" ++ (word |> String.trim |> String.toLower)
        , expect = Http.expectJson GotSearchResult searchDecoder
        }


searchDecoder : Decode.Decoder String
searchDecoder = -- GET response body parser
    Decode.oneOf
        [ Decode.field "message" Decode.string
        , Decode.field "error" Decode.string
        ]


addWordToDict : String -> String -> Cmd Msg
addWordToDict word definition = -- POST request
    Http.post
        { url = "http://localhost:8080/post"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "word", Encode.string (word |> String.trim |> String.toLower) )
                    , ( "definition", Encode.string (definition |> String.trim) )
                    ]
                )
        , expect = Http.expectJson GotAddResult addDecoder
        }


addDecoder : Decode.Decoder String
addDecoder = -- POST response body parser (same as GET)
    Decode.oneOf
        [ Decode.field "message" Decode.string
        , Decode.field "error" Decode.string
        ]


httpErrorToString : Http.Error -> String
httpErrorToString error =
    case error of -- response codes (200, 404, etc) as words
        Http.BadUrl url ->
            "Bad URL: " ++ url

        Http.Timeout ->
            "Request timeout"

        Http.NetworkError ->
            "Network error"

        Http.BadStatus status ->
            "Bad status: " ++ String.fromInt status

        Http.BadBody body ->
            "Bad body: " ++ body


-- SUBSCRIPTIONS

subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none


-- VIEW

view : Model -> Html Msg
view model = -- the DOM elements
    div [ class "container" ]
        [ h1 [ class "title" ] [ text "Dictionary App" ]
        , div [ class "two-col" ]
            [ -- Left side: Search
              div [ class "column" ]
                [ h2 [] [ text "Search for a Word" ]
                , div [ class "field" ]
                    [ input
                        [ class "input"
                        , type_ "text"
                        , placeholder "Enter word to search"
                        , value model.searchWord
                        , onInput UpdateSearchWord
                        ]
                        []
                    ]
                , button [ class "btn btn-search", onClick SearchWord ] [ text "Search" ]
                , div [ class "result-box" ]
                    [ h3 [ class "section-title" ] [ text "Result:" ]
                    , p [] [ text model.searchResult ]
                    ]
                ]
            , -- Right side: Add Word
              div [ class "column" ]
                [ h2 [] [ text "Add a Word" ]
                , div [ class "field" ]
                    [ label [ class "label" ] [ text "Word:" ]
                    , input
                        [ class "input"
                        , type_ "text"
                        , placeholder "Enter word"
                        , value model.newWord
                        , onInput UpdateNewWord
                        ]
                        []
                    ]
                , div [ class "field" ]
                    [ label [ class "label" ] [ text "Definition:" ]
                    , textarea
                        [ class "textarea"
                        , placeholder "Enter definition"
                        , value model.newDefinition
                        , onInput UpdateNewDefinition
                        ]
                        []
                    ]
                , button [ class "btn btn-add", onClick AddWord ] [ text "Add Word" ]
                , div [ class "result-box small" ]
                    [ h3 [ class "section-title" ] [ text "Result:" ]
                    , p [] [ text model.addResult ]
                    ]
                ]
            ]
        ]
