--- Day 3: Foggy Forest ---

The train comes to a stop in a large, misty forest. The Elves are here for
petrichor, and they need the highest quality petrichor possible. The best
petrichor comes from natural forests, but the Elves are having trouble
remembering whether this part of the forest is natural or artificial.

The local afforestation protocols call for trees in artificial forests to be
somewhat evenly spaced, causing them to sometimes appear in predictable
arrangements. Even if the forest has been left unattended for a while, these
predictable arrangements can sometimes still be detected.

That's where you come in. The Elves hand you a map of all of the trees in the
area (your puzzle input).

The map is a grid where each position either contains a tree (#) or just
ground (.). Your job is to count the number of times that four trees occur
exactly at the four corners of a grid-aligned square.

For example, each of these small maps contains one square:

    #...#
    .....
    .....
    .....
    #...#

    .#..#
    .....
    .....
    .#..#

    .....
    .....
    .....
    .##..
    .##..
    .....

    #.###
    .##.#
    ##.##
    .#.#.
    .##.#

These maps each contain two squares:

    #..#
    .##.
    .##.
    #..#

    #...#
    .....
    ..#.#
    .....
    #.#.#

    #...#..
    .......
    ..#...#
    .......
    #...#..
    .......
    ..#...#

    .##..
    .##.#
    .....
    #.##.
    ..##.

This map contains 5 squares (four small and one large):

    #.#.#
    .....
    #.#.#
    .....
    #.#.#

This map contains 30 squares:

    #####
    #####
    #####
    #####
    #####

Analyze your map of all the trees in the area. How many squares does the map contain?

>
> import Helpers
> import qualified Data.Set as Set
>
> day03p1 = solve "03" ((\ts -> countValid ts . horizontalSQs $ ts) . parse)
>
> type Tree = (Int, Int)
> type SQ = (Tree, Tree)
>
> parse :: String -> [Tree]
> parse = map fst . filter ((==) '#' . snd) . addXYs . lines
>   where
>     addXYs :: [[Char]] -> [((Int, Int), Char)]
>     addXYs = concat . zipWith addYs [0..] . map addXs
>     addXs :: [Char] -> [(Int, Char)]
>     addXs = zipWith (,) [0..]
>     addYs :: Int -> [(Int, Char)] -> [((Int, Int), Char)]
>     addYs y xs = map (\(x, c) -> ((x, y), c)) xs
>
> countValid :: [Tree] -> [SQ] -> Int
> countValid ts = length . filter (sqInTreeSet (Set.fromList ts))
>
> sqInTreeSet :: Set.Set Tree -> SQ -> Bool
> sqInTreeSet ts = and . map (flip elem ts) . sq2Trees
>
> -- return the other two corners
> sq2Trees :: SQ -> [Tree]
> sq2Trees ((x, y), (p, q)) = [(x-b, y+a), (x+a-b, y+a+b)]
>   where
>     a = p - x
>     b = q - y
>
> horizontalSQs :: [Tree] -> [SQ]
> horizontalSQs [] = []
> horizontalSQs ((x,y):ts) = map ((,) (x,y)) corners ++ horizontalSQs ts
>   where
>     corners :: [Tree]
>     corners = filter ((==) y . snd) $ ts

--- Part Two ---

As you're finishing your analysis, one of the Elves points out that the local
afforestation protocols don't actually require that the trees be planted in a
grid-aligned way. The resulting squares might be rotated!

Your job is once again to count squares, but now, you'll need to include
squares at any rotation. For example, these maps each contain one square:

    #...#
    .....
    .....
    .....
    #...#

    .#...
    ....#
    .....
    #....
    ...#.

    ..#..
    .....
    #...#
    .....
    ..#..

    ....#..
    .......
    #......
    .......
    ......#
    .......
    ..#....

These maps each contain 6 squares (four small squares, a medium square, and a
large square):

    #..#..#
    .......
    .......
    #..#..#
    .......
    .......
    #..#..#

    ..#....
    ....#..
    .#....#
    ...#...
    #....#.
    ..#....
    ....#..

This map contains 5 squares:

    #.###
    .##.#
    ##.##
    .#.#.
    .##.#

This map contains 196 squares:

    #######
    #######
    #######
    #######
    #######
    #######
    #######

Analyze your map again. Allowing for rotated squares, how many squares does
the map contain?

>
> day03p2 = solve "03" ((\ts -> countValid ts . rotatedSQs $ ts) . parse)
>
> rotatedSQs :: [Tree] -> [SQ]
> rotatedSQs [] = []
> rotatedSQs ((x,y):ts) = map ((,) (x,y)) corners ++ rotatedSQs ts
>   where
>     corners = filter (\(_, q) -> q - y <= x)
>             . filter (\(p, _) -> p > x)
>             $ ts
