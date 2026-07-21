module Main exposing (..)

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Tree exposing (..)


-- ===============================
-- MODEL
-- ===============================

type alias Model =
    { tree : Tree Int
    , inputValue : String
    , message : String
    , searchResult : Maybe Int
    , selectedTraversal : TraversalType
    }


type TraversalType
    = InOrder
    | PreOrder
    | PostOrder
    | LevelOrder


init : Model
init =
    { tree = Empty
    , inputValue = ""
    , message = "Enter a number and click Insert"
    , searchResult = Nothing
    , selectedTraversal = InOrder
    }


-- ===============================
-- MESSAGES
-- ===============================

type Msg
    = Insert
    | Delete
    | Search
    | ClearSearch
    | UpdateInput String
    | SetTraversal TraversalType
    | ResetTree
    | InsertExample


-- ===============================
-- UPDATE
-- ===============================

update : Msg -> Model -> Model
update msg model =
    case msg of
        Insert ->
            case String.toInt model.inputValue of
                Just value ->
                    if contains value model.tree then
                        { model
                            | message = "Value " ++ String.fromInt value ++ " already exists in the tree!"
                            , inputValue = ""
                        }
                    else
                        { model
                            | tree = insert value model.tree
                            , message = "Inserted " ++ String.fromInt value
                            , inputValue = ""
                            , searchResult = Nothing
                        }

                Nothing ->
                    { model | message = "Please enter a valid integer!" }

        Delete ->
            case String.toInt model.inputValue of
                Just value ->
                    if contains value model.tree then
                        { model
                            | tree = delete value model.tree
                            , message = "Deleted " ++ String.fromInt value
                            , inputValue = ""
                            , searchResult = Nothing
                        }
                    else
                        { model
                            | message = "Value " ++ String.fromInt value ++ " not found in the tree!"
                            , inputValue = ""
                        }

                Nothing ->
                    { model | message = "Please enter a valid integer!" }

        Search ->
            case String.toInt model.inputValue of
                Just value ->
                    let
                        result = search value model.tree
                    in
                    { model
                        | searchResult = result
                        , message =
                            case result of
                                Just _ ->
                                    "Found " ++ String.fromInt value ++ " in the tree!"

                                Nothing ->
                                    "Value " ++ String.fromInt value ++ " not found!"
                        , inputValue = ""
                    }

                Nothing ->
                    { model | message = "Please enter a valid integer!" }

        ClearSearch ->
            { model | searchResult = Nothing, message = "Search cleared" }

        UpdateInput value ->
            { model | inputValue = value }

        SetTraversal traversal ->
            { model | selectedTraversal = traversal }

        ResetTree ->
            { model
                | tree = Empty
                , message = "Tree reset"
                , searchResult = Nothing
                , inputValue = ""
            }

        InsertExample ->
            let
                exampleValues = [ 50, 30, 70, 20, 40, 60, 80 ]
                -- Build the tree by folding
                newTree =
                    List.foldl (\v acc -> insert v acc) Empty exampleValues
            in
            { model
                | tree = newTree
                , message = "Inserted example values: " ++ String.join ", " (List.map String.fromInt exampleValues)
                , inputValue = ""
                , searchResult = Nothing
            }


-- ===============================
-- VIEW
-- ===============================

view : Model -> Html Msg
view model =
    div [ style "font-family" "Arial, sans-serif", style "max-width" "800px", style "margin" "0 auto", style "padding" "20px" ]
        [ h1 [] [ text "🌳 Binary Search Tree Demonstrator" ]
        , div [ style "background" "#f0f0f0", style "padding" "15px", style "border-radius" "5px" ]
            [ viewControls model
            , viewTree model.tree model.searchResult
            , viewTreeInfo model
            , viewTraversal model
            ]
        , div [ style "margin-top" "20px", style "font-size" "14px", style "color" "#666" ]
            [ text "Built with Elm 0.19.2 — Educational demonstration" ]
        ]


-- ===============================
-- VIEW: CONTROLS
-- ===============================

viewControls : Model -> Html Msg
viewControls model =
    div []
        [ div [ style "display" "flex", style "gap" "10px", style "flex-wrap" "wrap" ]
            [ input
                [ type_ "number"
                , placeholder "Enter number..."
                , value model.inputValue
                , onInput UpdateInput
                , style "padding" "8px"
                , style "border" "1px solid #ccc"
                , style "border-radius" "4px"
                , style "flex" "1"
                , style "min-width" "150px"
                ]
                []
            , button
                [ onClick Insert
                , style "padding" "8px 16px"
                , style "background" "#4CAF50"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "Insert" ]
            , button
                [ onClick Delete
                , style "padding" "8px 16px"
                , style "background" "#f44336"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "Delete" ]
            , button
                [ onClick Search
                , style "padding" "8px 16px"
                , style "background" "#2196F3"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "Search" ]
            , button
                [ onClick ClearSearch
                , style "padding" "8px 16px"
                , style "background" "#ff9800"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "Clear Search" ]
            ]
        , div [ style "margin-top" "10px" ]
            [ button
                [ onClick InsertExample
                , style "padding" "8px 16px"
                , style "background" "#9C27B0"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                , style "margin-right" "10px"
                ]
                [ text "Insert Example Tree" ]
            , button
                [ onClick ResetTree
                , style "padding" "8px 16px"
                , style "background" "#607D8B"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "Reset Tree" ]
            ]
        , div [ style "margin-top" "10px", style "font-weight" "bold", style "color" (if String.contains "error" model.message then "#f44336" else "#4CAF50") ]
            [ text model.message ]
        ]


-- ===============================
-- VIEW: TREE DISPLAY
-- ===============================

viewTree : Tree Int -> Maybe Int -> Html Msg
viewTree tree searchResult =
    let
        isHighlighted value =
            case searchResult of
                Just found -> value == found
                Nothing -> False
    in
    div
        [ style "margin-top" "20px"
        , style "padding" "20px"
        , style "background" "white"
        , style "border" "1px solid #ddd"
        , style "border-radius" "5px"
        , style "min-height" "100px"
        , style "display" "flex"
        , style "justify-content" "center"
        ]
        [ viewNode tree isHighlighted 0 []]


-- The viewNode function uses `List.map` to render children!
viewNode : Tree Int -> (Int -> Bool) -> Int -> List (Html Msg) -> Html Msg
viewNode tree isHighlighted depth children =
    case tree of
        Empty ->
            div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "padding" "20px"
                , style "color" "#999"
                , style "min-width" "60px"
                ]
                [ text "○" ]

        Node val left right ->
            let
                -- Color coding: green for found, orange for normal
                nodeColor =
                    if isHighlighted val then
                        "#4CAF50"
                    else
                        "#FF6B6B"

                -- `List.map` is used here to transform each child node into HTML!
                -- This is a classic use of map: apply a function to every element in a list
                childrenHtml =
                    [ viewNode left isHighlighted (depth + 1) []
                    , viewNode right isHighlighted (depth + 1) []
                    ]
                        -- Use List.map to add styling to each child
                        |> List.map (\child -> div [ style "margin" "0 10px" ] [ child ])
            in
            div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "margin" "5px"
                ]
                [ div
                    [ style "width" "50px"
                    , style "height" "50px"
                    , style "background" nodeColor
                    , style "color" "white"
                    , style "border-radius" "50%"
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    , style "font-weight" "bold"
                    , style "font-size" "18px"
                    , style "border" (if isHighlighted val then "3px solid #2E7D32" else "none")
                    , style "box-shadow" (if isHighlighted val then "0 0 15px rgba(76, 175, 80, 0.5)" else "none")
                    ]
                    [ text (String.fromInt val) ]
                , div
                    [ style "display" "flex"
                    , style "flex-direction" "row"
                    , style "margin-top" "5px"
                    ]
                    childrenHtml
                ]


-- ===============================
-- VIEW: TREE INFO
-- ===============================

viewTreeInfo : Model -> Html Msg
viewTreeInfo model =
    let
        treeSize = size model.tree
        treeHeight = height model.tree
        balanced = isBalanced model.tree
    in
    div [ style "margin-top" "20px", style "padding" "15px", style "background" "#f9f9f9", style "border-radius" "5px" ]
        [ div [ style "display" "flex", style "gap" "20px", style "flex-wrap" "wrap" ]
            [ div [] [ text <| "📊 Size: " ++ String.fromInt treeSize ]
            , div [] [ text <| "📏 Height: " ++ String.fromInt treeHeight ]
            , div [] 
                [ text <| "⚖️ Balanced: " ++ (if balanced then "✅ Yes" else "❌ No") ]
            , div [] 
                [ text <| "🔍 In-order: " ++ String.join ", " (List.map String.fromInt (inorder model.tree)) ]
            , case findMin model.tree of
                Just minVal ->
                    div [] [ text <| "⬇️ Minimum: " ++ String.fromInt minVal ]
                Nothing ->
                    div [] [ text "⬇️ Minimum: (empty)" ]
            , case findMax model.tree of
                Just maxVal ->
                    div [] [ text <| "⬆️ Maximum: " ++ String.fromInt maxVal ]
                Nothing ->
                    div [] [ text "⬆️ Maximum: (empty)" ]
            ]
        ]


-- ===============================
-- VIEW: TRAVERSALS
-- ===============================

viewTraversal : Model -> Html Msg
viewTraversal model =
    let
        traversalText =
            case model.selectedTraversal of
                InOrder ->
                    "In-order: " ++ String.join " → " (List.map String.fromInt (inorder model.tree))

                PreOrder ->
                    "Pre-order: " ++ String.join " → " (List.map String.fromInt (preorder model.tree))

                PostOrder ->
                    "Post-order: " ++ String.join " → " (List.map String.fromInt (postorder model.tree))

                LevelOrder ->
                    "Level-order: " ++ String.join " → " (List.map String.fromInt (levelorder model.tree))
    in
    div [ style "margin-top" "15px", style "padding" "15px", style "background" "#e3f2fd", style "border-radius" "5px" ]
        [ div [ style "display" "flex", style "gap" "10px", style "flex-wrap" "wrap" ]
            [ button
                [ onClick (SetTraversal InOrder)
                , style "padding" "5px 10px"
                , style "background" (if model.selectedTraversal == InOrder then "#2196F3" else "#e0e0e0")
                , style "color" (if model.selectedTraversal == InOrder then "white" else "black")
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "In-order" ]
            , button
                [ onClick (SetTraversal PreOrder)
                , style "padding" "5px 10px"
                , style "background" (if model.selectedTraversal == PreOrder then "#2196F3" else "#e0e0e0")
                , style "color" (if model.selectedTraversal == PreOrder then "white" else "black")
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "Pre-order" ]
            , button
                [ onClick (SetTraversal PostOrder)
                , style "padding" "5px 10px"
                , style "background" (if model.selectedTraversal == PostOrder then "#2196F3" else "#e0e0e0")
                , style "color" (if model.selectedTraversal == PostOrder then "white" else "black")
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "Post-order" ]
            , button
                [ onClick (SetTraversal LevelOrder)
                , style "padding" "5px 10px"
                , style "background" (if model.selectedTraversal == LevelOrder then "#2196F3" else "#e0e0e0")
                , style "color" (if model.selectedTraversal == LevelOrder then "white" else "black")
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "Level-order" ]
            ]
        , div [ style "margin-top" "10px", style "font-family" "monospace", style "font-size" "16px" ]
            [ text traversalText ]
        ]


-- ===============================
-- MAIN
-- ===============================

main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( init, Cmd.none )
        , view = view
        , update = \msg model -> ( update msg model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }