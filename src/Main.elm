module Main exposing (..)

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)



-- ============================================================
-- 1. DATA TYPES
-- ============================================================


{-| A binary search tree (BST) is either Empty or a Node with a value,
a left subtree, and a right subtree.
This is a RECURSIVE TYPE (see Slide 26).
-}
type Tree a
    = Empty
    | Node a (Tree a) (Tree a)


{-| The Model holds all the state of our application.
- tree: the current BST
- inputValue: what the user typed in the input field
- message: feedback message for the user
- searchResult: the value found (or Nothing)
- searchPath: the list of values visited during the last search
- selectedTraversal: which traversal to show
-}
type alias Model =
    { tree : Tree Int
    , inputValue : String
    , message : String
    , searchResult : Maybe Int
    , searchPath : List Int
    , selectedTraversal : TraversalType
    }


{-| Different ways to traverse a tree.
-}
type TraversalType
    = InOrder
    | PreOrder
    | PostOrder
    | LevelOrder


{-| Messages that can be sent to the update function.
-}
type Msg
    = Insert
    | Delete
    | Search
    | ClearSearch
    | UpdateInput String
    | SetTraversal TraversalType
    | ResetTree
    | InsertExample



-- ============================================================
-- 2. INITIAL STATE
-- ============================================================


init : Model
init =
    { tree = Empty
    , inputValue = ""
    , message = "🌳 Enter a number and click Insert"
    , searchResult = Nothing
    , searchPath = []
    , selectedTraversal = InOrder
    }



-- ============================================================
-- 3. BST OPERATIONS (recursive functions)
-- ============================================================


{-| Insert a value into a BST. Returns the new tree.
This uses RECURSION (Slide 32-33):
- Base case: Empty → create a new Node with two Empty children
- Recursive case: compare value and recurse left or right
-}
insert : comparable -> Tree comparable -> Tree comparable
insert value tree =
    case tree of
        Empty ->
            Node value Empty Empty

        Node val left right ->
            if value < val then
                Node val (insert value left) right

            else if value > val then
                Node val left (insert value right)

            else
                tree



-- Duplicate: do nothing


{-| Search for a value in the BST.
Returns Just value if found, Nothing otherwise.
This demonstrates pattern matching on recursive structures (Slide 27).
-}
search : comparable -> Tree comparable -> Maybe comparable
search value tree =
    case tree of
        Empty ->
            Nothing

        Node val left right ->
            if value == val then
                Just val

            else if value < val then
                search value left

            else
                search value right


{-| Check if a value exists in the tree.
Uses Maybe.map and Maybe.withDefault (Slide 12, 47-50).
- `Maybe.map (\_ -> True)` transforms Just value to Just True
- `Maybe.withDefault False` extracts True from Just, or False from Nothing
-}
contains : comparable -> Tree comparable -> Bool
contains value tree =
    search value tree
        |> Maybe.map (\_ -> True)
        |> Maybe.withDefault False


{-| Find the minimum value in a tree (leftmost node).
Returns Nothing if the tree is empty.
-}
findMin : Tree comparable -> Maybe comparable
findMin tree =
    case tree of
        Empty ->
            Nothing

        Node val Empty _ ->
            Just val

        Node _ left _ ->
            findMin left


{-| Find the maximum value in a tree (rightmost node).
-}
findMax : Tree comparable -> Maybe comparable
findMax tree =
    case tree of
        Empty ->
            Nothing

        Node val _ Empty ->
            Just val

        Node _ _ right ->
            findMax right


{-| Delete a value from a BST.
This handles three cases (Slide 66):
1. Leaf node → remove it (return Empty)
2. One child → replace with the child
3. Two children → find min in right subtree, replace value, delete min
-}
delete : comparable -> Tree comparable -> Tree comparable
delete value tree =
    case tree of
        Empty ->
            Empty

        Node val left right ->
            if value < val then
                Node val (delete value left) right

            else if value > val then
                Node val left (delete value right)

            else
                -- Found the node to delete
                case ( left, right ) of
                    ( Empty, Empty ) ->
                        Empty

                    ( leftChild, Empty ) ->
                        leftChild

                    ( Empty, rightChild ) ->
                        rightChild

                    ( _, _ ) ->
                        case findMin right of
                            Nothing ->
                                tree

                            Just minVal ->
                                Node minVal left (delete minVal right)



-- ============================================================
-- 4. TREE TRAVERSALS (recursive functions)
-- ============================================================


{-| In-order traversal: left → root → right.
This yields values in sorted order for a BST.
-}
inorder : Tree a -> List a
inorder tree =
    case tree of
        Empty ->
            []

        Node val left right ->
            inorder left ++ [ val ] ++ inorder right


{-| Pre-order traversal: root → left → right.
-}
preorder : Tree a -> List a
preorder tree =
    case tree of
        Empty ->
            []

        Node val left right ->
            [ val ] ++ preorder left ++ preorder right


{-| Post-order traversal: left → right → root.
-}
postorder : Tree a -> List a
postorder tree =
    case tree of
        Empty ->
            []

        Node val left right ->
            postorder left ++ postorder right ++ [ val ]


{-| Level-order traversal (breadth-first).
This is more complex – it processes the tree level by level.
We use a helper that takes a list of nodes at the current level.
-}
levelorder : Tree a -> List a
levelorder tree =
    levelorderHelper [ tree ] []


levelorderHelper : List (Tree a) -> List a -> List a
levelorderHelper currentLevel acc =
    case currentLevel of
        [] ->
            acc

        _ ->
            let
                -- Process all nodes at this level, collecting values and building the next level
                ( values, nextLevel ) =
                    List.foldl
                        (\node ( vals, children ) ->
                            case node of
                                Empty ->
                                    ( vals, children )

                                Node val left right ->
                                    let
                                        newChildren =
                                            case left of
                                                Empty ->
                                                    children

                                                _ ->
                                                    children ++ [ left ]

                                        newChildren2 =
                                            case right of
                                                Empty ->
                                                    newChildren

                                                _ ->
                                                    newChildren ++ [ right ]
                                    in
                                    ( vals ++ [ val ], newChildren2 )
                        )
                        ( [], [] )
                        currentLevel
            in
            levelorderHelper nextLevel (acc ++ values)



-- ============================================================
-- 5. TREE PROPERTIES
-- ============================================================


{-| Get the size (number of nodes) in the tree.
-}
size : Tree a -> Int
size tree =
    case tree of
        Empty ->
            0

        Node _ left right ->
            1 + size left + size right


{-| Get the height (maximum depth) of the tree.
Empty tree has height 0.
-}
height : Tree a -> Int
height tree =
    case tree of
        Empty ->
            0

        Node _ left right ->
            1 + Basics.max (height left) (height right)


{-| Check if the tree is balanced.
A tree is balanced if for every node, the height difference
between left and right subtrees is at most 1.
-}
isBalanced : Tree a -> Bool
isBalanced tree =
    case tree of
        Empty ->
            True

        Node _ left right ->
            abs (height left - height right)
                <= 1
                && isBalanced left
                && isBalanced right


{-| Absolute value helper (for balanced check).
-}
abs : Int -> Int
abs n =
    if n < 0 then
        -n

    else
        n



-- ============================================================
-- 6. ASCII TREE RENDERER
-- ============================================================


{-| Render a tree as an ASCII string with lines.
This uses recursion to build the tree visualization.

    Example output:
    50
    ├── 30
    │   ├── 20
    │   └── 40
    └── 70
        ├── 60
        └── 80

    Parameters:
    - tree: the tree to render
    - prefix: what to put before this node
    - childPrefix: what to put before children
    - highlight: set of values to highlight (for search results)

-}
asciiTree : Tree Int -> (Int -> Bool) -> String
asciiTree tree highlight =
    case tree of
        Empty ->
            "○ (empty)"

        Node val left right ->
            let
                -- Render left and right subtrees with appropriate prefixes
                leftStr =
                    case left of
                        Empty ->
                            ""

                        _ ->
                            asciiTreeHelper left "├── " "│   " highlight

                rightStr =
                    case right of
                        Empty ->
                            ""

                        _ ->
                            asciiTreeHelper right "└── " "    " highlight

                -- Highlight the node if it matches the search result
                valStr =
                    if highlight val then
                        "*" ++ String.fromInt val ++ "*"
                        -- Highlight with *

                    else
                        String.fromInt val
            in
            valStr ++ "\n" ++ leftStr ++ rightStr


{-| Helper for asciiTree that handles indentation and prefixes.
- prefix: the line prefix for the current node (e.g., "├── ")
- childPrefix: the prefix for children of this node (e.g., "│ ")
-}
asciiTreeHelper : Tree Int -> String -> String -> (Int -> Bool) -> String
asciiTreeHelper tree prefix childPrefix highlight =
    case tree of
        Empty ->
            ""

        Node val left right ->
            let
                valStr =
                    if highlight val then
                        "*" ++ String.fromInt val ++ "*"

                    else
                        String.fromInt val

                leftStr =
                    case left of
                        Empty ->
                            ""

                        _ ->
                            asciiTreeHelper left (childPrefix ++ "├── ") (childPrefix ++ "│   ") highlight

                rightStr =
                    case right of
                        Empty ->
                            ""

                        _ ->
                            asciiTreeHelper right (childPrefix ++ "└── ") (childPrefix ++ "    ") highlight
            in
            prefix ++ valStr ++ "\n" ++ leftStr ++ rightStr



-- ============================================================
-- 7. UPDATE FUNCTION (The Elm Architecture - Slide 10, 45)
-- ============================================================


update : Msg -> Model -> Model
update msg model =
    case msg of
        Insert ->
            case String.toInt model.inputValue of
                Just value ->
                    if contains value model.tree then
                        { model
                            | message = "⚠️ " ++ String.fromInt value ++ " already exists!"
                            , inputValue = ""
                        }

                    else
                        { model
                            | tree = insert value model.tree
                            , message = "✅ Inserted " ++ String.fromInt value
                            , inputValue = ""
                            , searchResult = Nothing
                            , searchPath = []
                        }

                Nothing ->
                    { model | message = "❌ Please enter a valid integer!" }

        Delete ->
            case String.toInt model.inputValue of
                Just value ->
                    if contains value model.tree then
                        { model
                            | tree = delete value model.tree
                            , message = "🗑️ Deleted " ++ String.fromInt value
                            , inputValue = ""
                            , searchResult = Nothing
                            , searchPath = []
                        }

                    else
                        { model
                            | message = "❌ " ++ String.fromInt value ++ " not found!"
                            , inputValue = ""
                        }

                Nothing ->
                    { model | message = "❌ Please enter a valid integer!" }

        Search ->
            case String.toInt model.inputValue of
                Just value ->
                    let
                        -- Perform the search
                        result =
                            search value model.tree

                        -- Build the search path (we need to walk the tree to record it)
                        path =
                            searchPathWalk value model.tree []
                    in
                    { model
                        | searchResult = result
                        , searchPath = path
                        , message =
                            case result of
                                Just _ ->
                                    "🔍 Found " ++ String.fromInt value ++ "! (path: " ++ String.join " → " (List.map String.fromInt path) ++ ")"

                                Nothing ->
                                    "🔍 " ++ String.fromInt value ++ " not found. (path: " ++ String.join " → " (List.map String.fromInt path) ++ ")"
                        , inputValue = ""
                    }

                Nothing ->
                    { model | message = "❌ Please enter a valid integer!" }

        ClearSearch ->
            { model
                | searchResult = Nothing
                , searchPath = []
                , message = "🧹 Search cleared"
            }

        UpdateInput value ->
            { model | inputValue = value }

        SetTraversal traversal ->
            { model | selectedTraversal = traversal }

        ResetTree ->
            { model
                | tree = Empty
                , message = "🔄 Tree reset"
                , searchResult = Nothing
                , searchPath = []
                , inputValue = ""
            }

        InsertExample ->
            let
                -- Build a nice balanced tree using List.foldl
                -- This demonstrates how List.foldl works: it starts with Empty
                -- and inserts each value one by one.
                exampleValues =
                    [ 50, 30, 70, 20, 40, 60, 80 ]

                newTree =
                    List.foldl (\v acc -> insert v acc) Empty exampleValues
            in
            { model
                | tree = newTree
                , message = "🌳 Inserted example tree: " ++ String.join ", " (List.map String.fromInt exampleValues)
                , inputValue = ""
                , searchResult = Nothing
                , searchPath = []
            }


{-| Helper: walk the search path and record each node visited.
This is used to show the user which nodes were checked during a search.
-}
searchPathWalk : comparable -> Tree comparable -> List comparable -> List comparable
searchPathWalk value tree path =
    case tree of
        Empty ->
            path

        Node val left right ->
            if value == val then
                path ++ [ val ]

            else if value < val then
                searchPathWalk value left (path ++ [ val ])

            else
                searchPathWalk value right (path ++ [ val ])



-- ============================================================
-- 8. VIEW FUNCTION (The Elm Architecture - Slide 10, 45)
-- ============================================================


view : Model -> Html Msg
view model =
    div
        [ style "font-family" "Arial, sans-serif"
        , style "max-width" "900px"
        , style "margin" "20px auto"
        , style "padding" "20px"
        , style "background" "#f5f5f5"
        , style "border-radius" "10px"
        , style "box-shadow" "0 2px 10px rgba(0,0,0,0.1)"
        ]
        [ h1 [ style "text-align" "center", style "color" "#333" ]
            [ text "🌳 Binary Search Tree Demonstrator" ]

        -- Controls
        , viewControls model

        -- Message
        , div
            [ style "margin" "15px 0"
            , style "padding" "10px"
            , style "background" "#fff"
            , style "border-radius" "5px"
            , style "border-left" "4px solid #2196F3"
            ]
            [ text model.message ]

        -- Tree display (ASCII)
        , viewTreeDisplay model

        -- Tree info
        , viewTreeInfo model

        -- Traversals
        , viewTraversals model
        ]


{-| View: Controls section with input and buttons.
-}
viewControls : Model -> Html Msg
viewControls model =
    div []
        [ div
            [ style "display" "flex"
            , style "flex-wrap" "wrap"
            , style "gap" "8px"
            , style "align-items" "center"
            ]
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
        , div
            [ style "margin-top" "10px"
            , style "display" "flex"
            , style "gap" "8px"
            ]
            [ button
                [ onClick InsertExample
                , style "padding" "8px 16px"
                , style "background" "#9C27B0"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "📋 Insert Example" ]
            , button
                [ onClick ResetTree
                , style "padding" "8px 16px"
                , style "background" "#607D8B"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "🔄 Reset" ]
            ]
        , div
            [ style "margin-top" "8px"
            , style "font-size" "14px"
            , style "color" "#666"
            ]
            [ text "💡 Tip: *value* means the node was found by the search." ]
        ]


{-| View: The ASCII tree display.
This uses the asciiTree function we defined earlier.
-}
viewTreeDisplay : Model -> Html Msg
viewTreeDisplay model =
    let
        -- A function that checks if a value should be highlighted
        isHighlighted value =
            case model.searchResult of
                Just found ->
                    value == found

                Nothing ->
                    False

        treeString =
            asciiTree model.tree isHighlighted
    in
    div
        [ style "margin-top" "15px"
        , style "padding" "20px"
        , style "background" "#1e1e1e"
        , style "border-radius" "8px"
        , style "font-family" "monospace"
        , style "font-size" "16px"
        , style "color" "#d4d4d4"
        , style "white-space" "pre"
        , style "overflow" "auto"
        , style "min-height" "80px"
        , style "line-height" "1.6"
        ]
        [ if treeString == "" then
            text "○ (empty tree)"

          else
            text treeString
        ]


{-| View: Tree information (size, height, balance, min, max).
-}
viewTreeInfo : Model -> Html Msg
viewTreeInfo model =
    let
        treeSize =
            size model.tree

        treeHeight =
            height model.tree

        balanced =
            isBalanced model.tree

        minVal =
            findMin model.tree

        maxVal =
            findMax model.tree
    in
    div
        [ style "margin-top" "15px"
        , style "padding" "15px"
        , style "background" "#fff"
        , style "border-radius" "5px"
        , style "border" "1px solid #ddd"
        ]
        [ div
            [ style "display" "flex"
            , style "flex-wrap" "wrap"
            , style "gap" "20px"
            , style "font-size" "14px"
            ]
            [ div [] [ text <| "📊 Size: " ++ String.fromInt treeSize ]
            , div [] [ text <| "📏 Height: " ++ String.fromInt treeHeight ]
            , div []
                [ text <|
                    "⚖️ Balanced: "
                        ++ (if balanced then
                                "✅ Yes"

                            else
                                "❌ No"
                           )
                ]
            , div []
                [ text <| " ⬇️ Minimum: " ++ Maybe.withDefault "None" (Maybe.map String.fromInt minVal) ]
            , div []
                [ text <| "Maximum : " ++ Maybe.withDefault "None" (Maybe.map String.fromInt maxVal) ]

            --[ text <| "⬆️ Maximum: " ++ (case maxVal of Just v -> String.fromInt v; Nothing -> "None") ]
            , div []
                -- [ text <| "In-order: " ++ (Maybe.withDefault "None" (Maybe.map String.fromInt maxVal)) ]
                [ text <| "🔢 In-order: " ++ String.join ", " (List.map String.fromInt (inorder model.tree)) ]
            ]
        ]


{-| View: Traversal buttons and output.
-}
viewTraversals : Model -> Html Msg
viewTraversals model =
    let
        traversalOutput =
            case model.selectedTraversal of
                InOrder ->
                    String.join " → " (List.map String.fromInt (inorder model.tree))

                PreOrder ->
                    String.join " → " (List.map String.fromInt (preorder model.tree))

                PostOrder ->
                    String.join " → " (List.map String.fromInt (postorder model.tree))

                LevelOrder ->
                    String.join " → " (List.map String.fromInt (levelorder model.tree))
    in
    div
        [ style "margin-top" "15px"
        , style "padding" "15px"
        , style "background" "#e3f2fd"
        , style "border-radius" "5px"
        ]
        [ div
            [ style "display" "flex"
            , style "flex-wrap" "wrap"
            , style "gap" "8px"
            ]
            [ button
                [ onClick (SetTraversal InOrder)
                , style "padding" "5px 12px"
                , style "background"
                    (if model.selectedTraversal == InOrder then
                        "#2196F3"

                     else
                        "#e0e0e0"
                    )
                , style "color"
                    (if model.selectedTraversal == InOrder then
                        "white"

                     else
                        "black"
                    )
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "In-order" ]
            , button
                [ onClick (SetTraversal PreOrder)
                , style "padding" "5px 12px"
                , style "background"
                    (if model.selectedTraversal == PreOrder then
                        "#2196F3"

                     else
                        "#e0e0e0"
                    )
                , style "color"
                    (if model.selectedTraversal == PreOrder then
                        "white"

                     else
                        "black"
                    )
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "Pre-order" ]
            , button
                [ onClick (SetTraversal PostOrder)
                , style "padding" "5px 12px"
                , style "background"
                    (if model.selectedTraversal == PostOrder then
                        "#2196F3"

                     else
                        "#e0e0e0"
                    )
                , style "color"
                    (if model.selectedTraversal == PostOrder then
                        "white"

                     else
                        "black"
                    )
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "Post-order" ]
            , button
                [ onClick (SetTraversal LevelOrder)
                , style "padding" "5px 12px"
                , style "background"
                    (if model.selectedTraversal == LevelOrder then
                        "#2196F3"

                     else
                        "#e0e0e0"
                    )
                , style "color"
                    (if model.selectedTraversal == LevelOrder then
                        "white"

                     else
                        "black"
                    )
                , style "border" "none"
                , style "border-radius" "3px"
                , style "cursor" "pointer"
                ]
                [ text "Level-order" ]
            ]
        , div
            [ style "margin-top" "10px"
            , style "font-family" "monospace"
            , style "font-size" "15px"
            , style "color" "#333"
            ]
            [ if String.isEmpty traversalOutput then
                text "Tree is empty — no traversal output."

              else
                text traversalOutput
            ]
        ]



-- ============================================================
-- 9. MAIN (Entry point - Slide 10, 45)
-- ============================================================


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( init, Cmd.none )
        , view = view
        , update = \msg model -> ( update msg model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }



-- ============================================================
-- 10. EXPLANATION OF BUILT-IN FUNCTIONS USED
-- ============================================================
{-
   This application uses several built-in Elm functions.

   Here's what they do and where they're used:

   ┌─────────────────────────────────────────────────────────────────┐
   │ STRING FUNCTIONS                                              │
   ├─────────────────────────────────────────────────────────────────┤
   │ String.toInt   → Converts a String to Maybe Int.              │
   │                  Used in Insert, Delete, Search to parse      │
   │                  user input.                                  │
   │                                                               │
   │ String.fromInt → Converts an Int to String.                   │
   │                  Used everywhere we display numbers.          │
   │                                                               │
   │ String.join    → Joins a list of strings with a separator.    │
   │                  Used to display traversals and search paths. │
   │                                                               │
   │ String.isEmpty → Checks if a string is empty.                 │
   │                  Used in traversals to show "empty" message.  │
   └─────────────────────────────────────────────────────────────────┘

   ┌─────────────────────────────────────────────────────────────────┐
   │ LIST FUNCTIONS                                                │
   ├─────────────────────────────────────────────────────────────────┤
   │ List.foldl    → Folds (reduces) a list from left to right.    │
   │                 Used in InsertExample to build a tree from    │
   │                 a list of example values.                     │
   │                 Signature: (a -> b -> b) -> b -> List a -> b  │
   │                                                               │
   │ List.map      → Transforms every element in a list.           │
   │                 Used in view to convert Ints to Strings for   │
   │                 display (e.g., for traversal output).         │
   │                 Signature: (a -> b) -> List a -> List b      │
   │                                                               │
   │ List.concat   → NOT used directly, but levelorder uses      │
   │                 `++` which is similar to concat.             │
   └─────────────────────────────────────────────────────────────────┘

   ┌─────────────────────────────────────────────────────────────────┐
   │ MAYBE FUNCTIONS (Slide 12, 47-50)                             │
   ├─────────────────────────────────────────────────────────────────┤
   │ Maybe.map      → Applies a function inside a Maybe.           │
   │                 Used in `contains` to transform Just value    │
   │                 to Just True.                                 │
   │                 Signature: (a -> b) -> Maybe a -> Maybe b    │
   │                                                               │
   │ Maybe.withDefault → Extracts value or uses default.           │
   │                   Used in `contains` to get Bool from Maybe.  │
   │                   Signature: a -> Maybe a -> a               │
   │                                                               │
   │ case ... of    → Pattern matching (Slide 27) is used         │
   │                 everywhere instead of manual access.          │
   └─────────────────────────────────────────────────────────────────┘
-}
