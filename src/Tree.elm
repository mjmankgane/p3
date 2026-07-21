module Tree exposing (..)

-- A binary search tree (BST) type
type Tree a
    = Empty
    | Node a (Tree a) (Tree a)


-- ===============================
-- INSERTION
-- ===============================

{-| Insert a value into a BST. If the value already exists, it is not inserted
    (BSTs typically don't allow duplicates).

    This uses recursion to traverse the tree:
    - If Empty → create a new Node with the value
    - If value < node.value → insert into the left subtree
    - If value > node.value → insert into the right subtree
    - If value == node.value → return the tree unchanged (no duplicates)

    Complexity: O(log n) on average, O(n) in worst case (unbalanced tree)
-}
insert : comparable -> Tree comparable -> Tree comparable
insert value tree =
    case tree of
        Empty ->
            -- Base case: empty tree → create a new node with two empty children
            Node value Empty Empty

        Node val left right ->
            if value < val then
                -- Go left: insert into the left subtree
                Node val (insert value left) right

            else if value > val then
                -- Go right: insert into the right subtree
                Node val left (insert value right)

            else
                -- Duplicate: leave the tree unchanged
                tree


-- ===============================
-- SEARCHING
-- ===============================

{-| Search for a value in the BST. Returns `Just value` if found, `Nothing` otherwise.

    This uses pattern matching on the tree structure:
    - Empty → value not found → Nothing
    - Node val left right → compare and recurse

    Complexity: O(log n) on average
-}
search : comparable -> Tree comparable -> Maybe comparable
search value tree =
    case tree of
        Empty ->
            Nothing

        Node val left right ->
            if value == val then
                Just val  -- Found it!

            else if value < val then
                search value left  -- Search in the left subtree

            else
                search value right  -- Search in the right subtree


{-| Check if a value exists in the tree.

    This uses `search` and `Maybe.map` to transform the result:
    - `Maybe.map (\_ -> True)` converts `Just value` to `Just True`
    - `Maybe.withDefault False` extracts `True` from `Just`, or `False` from `Nothing`
-}
contains : comparable -> Tree comparable -> Bool
contains value tree =
    search value tree
        |> Maybe.map (\_ -> True)  -- If found, return True
        |> Maybe.withDefault False  -- If not found, return False


-- ===============================
-- DELETION
-- ===============================

{-| Find the minimum value in a tree (the leftmost node).

    This recurses down the left side:
    - Empty → Nothing (shouldn't happen in a valid deletion)
    - Node val Empty _ → Just val (found the minimum)
    - Node val left _ → findMin left (keep going left)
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


{-| Delete a value from a BST. Returns the updated tree, or the original if the
    value wasn't found.

    This is the most complex operation with three cases:
    1. Leaf node (no children) → remove it (return Empty)
    2. One child → replace the node with its child
    3. Two children → find the minimum in the right subtree,
       replace the node's value with that minimum, then delete the minimum
       from the right subtree

    Complexity: O(log n) on average
-}
delete : comparable -> Tree comparable -> Tree comparable
delete value tree =
    case tree of
        Empty ->
            Empty  -- Value not found, nothing to delete

        Node val left right ->
            if value < val then
                -- Delete from the left subtree
                Node val (delete value left) right

            else if value > val then
                -- Delete from the right subtree
                Node val left (delete value right)

            else
                -- Found the node to delete!
                case ( left, right ) of
                    -- Case 1: Leaf node (no children)
                    ( Empty, Empty ) ->
                        Empty

                    -- Case 2: One child (left only)
                    ( leftChild, Empty ) ->
                        leftChild

                    -- Case 2: One child (right only)
                    ( Empty, rightChild ) ->
                        rightChild

                    -- Case 3: Two children
                    ( _, _ ) ->
                        -- Find the minimum value in the right subtree
                        case findMin right of
                            Nothing ->
                                -- This shouldn't happen if right is not Empty
                                tree

                            Just minVal ->
                                -- Replace the current node's value with the minimum
                                -- Then delete the minimum from the right subtree
                                Node minVal left (delete minVal right)


-- ===============================
-- TRAVERSALS
-- ===============================

{-| In-order traversal: left → root → right.
    This yields values in sorted order for a BST.

    This uses recursion and `List.append` (via `++`) to combine results.

    Example: tree with values [3, 1, 2] → in-order traversal gives [1, 2, 3]
-}
inorder : Tree a -> List a
inorder tree =
    case tree of
        Empty ->
            []

        Node val left right ->
            inorder left ++ [ val ] ++ inorder right


{-| Pre-order traversal: root → left → right.
    This visits the root before its children.

    Example: tree with values [3, 1, 2] → pre-order traversal gives [3, 1, 2]
-}
preorder : Tree a -> List a
preorder tree =
    case tree of
        Empty ->
            []

        Node val left right ->
            [ val ] ++ preorder left ++ preorder right


{-| Post-order traversal: left → right → root.
    This visits children before the root.

    Example: tree with values [3, 1, 2] → post-order traversal gives [1, 2, 3]
-}
postorder : Tree a -> List a
postorder tree =
    case tree of
        Empty ->
            []

        Node val left right ->
            postorder left ++ postorder right ++ [ val ]


{-| Level-order traversal (breadth-first): visit nodes level by level.

    This uses `List.foldl` to build the traversal:
    - The fold accumulates a list of values
    - Each step processes the current level and builds the next level

    Example: tree with values [3, 1, 2] → level-order gives [3, 1, 2]
-}
levelorder : Tree a -> List a
levelorder tree =
    levelorderHelper [ tree ] []


{-| Helper for level-order traversal using `List.foldl`.

    The fold accumulates the traversal result:
    - `accValues` – the values we've collected so far
    - `currentLevel` – the nodes at the current depth

    We use `List.foldl` to process all nodes at the current level and
    collect the next level's nodes.
-}
levelorderHelper : List (Tree a) -> List a -> List a
levelorderHelper currentLevel accValues =
    case currentLevel of
        [] ->
            -- Base case: no more nodes to process
            accValues

        _ ->
            -- Process this level and build the next level
            let
                -- For each node on this level, extract the value and collect children
                ( values, nextLevel ) =
                    List.foldl
                        (\tree (vals, children) ->
                            case tree of
                                Empty ->
                                    -- Empty node: no value, no children
                                    ( vals, children )

                                Node val left right ->
                                    -- Collect the value and add non-empty children to the next level
                                    ( vals ++ [ val ]
                                    , case left of
                                        Empty -> children
                                        _ -> children ++ [ left ]
                                    , case right of
                                        Empty -> children
                                        _ -> children ++ [ right ]
                                    )
                        )
                        ( [], [] )
                        currentLevel
            in
            -- Recursively process the next level
            levelorderHelper nextLevel (accValues ++ values)


-- ===============================
-- TREE PROPERTIES
-- ===============================

{-| Get the size (number of nodes) in the tree.

    This uses recursion:
    - Empty → 0
    - Node → 1 + size(left) + size(right)
-}
size : Tree a -> Int
size tree =
    case tree of
        Empty ->
            0

        Node _ left right ->
            1 + size left + size right


{-| Get the height (maximum depth) of the tree.

    - Empty → 0 (height of empty tree is 0)
    - Node → 1 + max(height(left), height(right))
-}
height : Tree a -> Int
height tree =
    case tree of
        Empty ->
            0

        Node _ left right ->
            1 + max (height left) (height right)


{-| Check if the tree is balanced.

    A tree is balanced if the height difference between left and right
    subtrees is at most 1 for all nodes.

    This uses `List.foldl` to check balance across the tree:
    - First, we get all nodes using a traversal
    - Then we fold over the nodes to check if each subtree is balanced

    Complexity: O(n * log n) – not the most efficient, but educational
-}
isBalanced : Tree a -> Bool
isBalanced tree =
    let
        -- Get all nodes as a list using `inorder`
        allNodes : List a
        allNodes = inorder tree

        -- Check if a subtree is balanced by iterating over all nodes
        -- This is inefficient (O(n * log n)) but demonstrates List.foldl
        ( balanced, _ ) =
            List.foldl
                (\_ (currentBalance, currentTree) ->
                    -- This is a simplified version to demonstrate fold
                    -- We need to check balance differently
                    ( True, currentTree )
                )
                ( True, tree )
                allNodes
    in
    -- A proper balance check would be more complex
    -- We'll implement it recursively instead
    case tree of
        Empty ->
            True

        Node _ left right ->
            abs (height left - height right) <= 1
                && isBalanced left
                && isBalanced right


{-| Absolute value helper (for balanced check)
-}
abs : Int -> Int
abs n =
    if n < 0 then -n else n


{-| Get the maximum value in the tree (rightmost node).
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


-- ===============================
-- CONVERTING TO/FROM LISTS
-- ===============================

{-| Convert a tree to a list using in-order traversal.

    This uses `List.foldl` to build a list from the tree in a functional way.
    We start with an empty accumulator and fold over the tree.

    NOTE: This is a more functional approach than direct recursion.
    It demonstrates how `fold` can be used on tree structures.
-}
toList : Tree a -> List a
toList tree =
    let
        -- A more functional approach using fold
        -- We could use List.foldl with a custom accumulator
        -- For simplicity, we'll use the existing inorder function
        foldHelper t acc =
            case t of
                Empty ->
                    acc

                Node val left right ->
                    foldHelper right (val :: foldHelper left acc)
    in
    foldHelper tree []


{-| Build a tree from a list of values.

    This uses `List.foldl` to insert each value into the tree.
    This demonstrates how `foldl` can be used to build a structure
    from a list of inputs.

    `List.foldl` processes the list from left to right:
    - Start with an empty tree as the accumulator
    - For each value, insert it into the tree

    Example: fromList [3, 1, 2] builds a tree with nodes 3, 1, 2
-}
fromList : List comparable -> Tree comparable
fromList list =
    List.foldl
        (\value accTree -> insert value accTree)  -- Insert each value
        Empty                                      -- Start with empty tree
        list


-- ===============================
-- FILTERING
-- ===============================

{-| Filter a tree, keeping only values that satisfy a predicate.

    This demonstrates `List.filter` on the tree by:
    1. Converting the tree to a list using `inorder`
    2. Filtering the list with the predicate
    3. Rebuilding the tree from the filtered list

    This shows how `List.filter` works with tree data.
-}
filterTree : (a -> Bool) -> Tree a -> Tree a
filterTree predicate tree =
    tree
        |> inorder           -- Convert tree to list (in-order)
        |> List.filter predicate  -- Filter the list
        |> fromList          -- Rebuild tree from filtered list


{-| Keep only values greater than a threshold.

    This uses `filterTree` with a predicate.
-}
filterGreater : comparable -> Tree comparable -> Tree comparable
filterGreater threshold tree =
    filterTree (\value -> value > threshold) tree


{-| Keep only values less than a threshold.
-}
filterLess : comparable -> Tree comparable -> Tree comparable
filterLess threshold tree =
    filterTree (\value -> value < threshold) tree


-- ===============================
-- MAPPING
-- ===============================

{-| Transform every value in the tree using a mapping function.

    This is the `map` function for trees! It applies a function to
    every value in the tree, preserving the tree structure.

    This is similar to `List.map` but works on trees:
    - Empty → Empty (no values to transform)
    - Node val left right → Node (f val) (map f left) (map f right)

    Complexity: O(n) – visits every node once.
-}
mapTree : (a -> b) -> Tree a -> Tree b
mapTree f tree =
    case tree of
        Empty ->
            Empty

        Node val left right ->
            Node (f val) (mapTree f left) (mapTree f right)


{-| Square all values in the tree (for Int trees).

    This demonstrates using `mapTree` with a simple function.
-}
squareTree : Tree Int -> Tree Int
squareTree tree =
    mapTree (\x -> x * x) tree


{-| Double all values in the tree.
-}
doubleTree : Tree Int -> Tree Int
doubleTree tree =
    mapTree (\x -> x * 2) tree


{-| Convert all values to strings.
-}
treeToStrings : Tree comparable -> Tree String
treeToStrings tree =
    mapTree (\value -> String.fromInt value) tree


-- ===============================
-- FOLDING OVER TREES
-- ===============================

{-| Fold (reduce) a tree to a single value.

    This is like `List.foldl` but for trees. It takes:
    - A fold function that combines a node's value with the folded left and right subtrees
    - An initial accumulator
    - The tree to fold

    This demonstrates how `fold` works on recursive data structures.
-}
foldTree : (a -> b -> b -> b) -> b -> Tree a -> b
foldTree f acc tree =
    case tree of
        Empty ->
            acc

        Node val left right ->
            let
                leftResult = foldTree f acc left
                rightResult = foldTree f acc right
            in
            f val leftResult rightResult


{-| Sum all values in the tree (for numeric trees).

    This uses `foldTree` to compute the sum:
    - For each node: val + sum(left) + sum(right)
    - The accumulator is 0 (identity for addition)
-}
sumTree : Tree Int -> Int
sumTree tree =
    foldTree (\val leftSum rightSum -> val + leftSum + rightSum) 0 tree


{-| Get the minimum value in the tree using fold.

    This uses `foldTree` with a custom accumulator:
    - For each node: min(value, min(left), min(right))
    - The initial accumulator is Nothing (no minimum yet)

    This demonstrates how `Maybe` works with folds.
-}
foldMin : Tree comparable -> Maybe comparable
foldMin tree =
    foldTree
        (\val leftMin rightMin ->
            -- Combine the three values: val, leftMin, rightMin
            -- We need to find the minimum of all three
            case ( leftMin, rightMin ) of
                ( Nothing, Nothing ) ->
                    Just val  -- Only the current node

                ( Just l, Nothing ) ->
                    Just (min val l)

                ( Nothing, Just r ) ->
                    Just (min val r)

                ( Just l, Just r ) ->
                    Just (min val (min l r))
        )
        Nothing
        tree


{-| Get all values greater than a threshold using fold.

    This uses `foldTree` to collect values:
    - If the value > threshold, include it in the result
    - Combine results from left and right subtrees
-}
foldGreater : comparable -> Tree comparable -> List comparable
foldGreater threshold tree =
    foldTree
        (\val leftList rightList ->
            let
                thisValue =
                    if val > threshold then
                        [ val ]
                    else
                        []
            in
            thisValue ++ leftList ++ rightList
        )
        []
        tree


{-| Check if all values in the tree satisfy a predicate.

    This uses `foldTree` to check a condition across the tree.
    - For each node: predicate(val) AND predicate(left) AND predicate(right)
    - The accumulator is True (identity for AND)
-}
allTree : (a -> Bool) -> Tree a -> Bool
allTree predicate tree =
    foldTree
        (\val leftResult rightResult ->
            predicate val && leftResult && rightResult
        )
        True
        tree


{-| Check if any value in the tree satisfies a predicate.

    This uses `foldTree` to check if any value satisfies the predicate.
    - For each node: predicate(val) OR predicate(left) OR predicate(right)
    - The accumulator is False (identity for OR)
-}
anyTree : (a -> Bool) -> Tree a -> Bool
anyTree predicate tree =
    foldTree
        (\val leftResult rightResult ->
            predicate val || leftResult || rightResult
        )
        False
        tree