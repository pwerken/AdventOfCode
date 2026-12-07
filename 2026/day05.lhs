--- Day 5: Rhythmic Factory ---

You exit the mountain pass and turn the corner to arrive at some kind of large
manufacturing facility. Although the facility produces a vast assortment of
useful components, what you're here for today is multiple large tanks of magic
smoke.

The Elves don't need any help loading the magic smoke onto the train, so you
spend a few minutes exploring the interesting machines in the facility. In one
room, a group of Elves is struggling to operate what appears to be a normal
microwave.

As you approach, you discover that the Elves are just trying to figure out how
to input the appropriate cook time for their lunch. Once you're close enough
to read the button labels, you immediately realize the problem: this isn't
actually a normal microwave at all. It's a fancy microwave.

Fancy microwaves are similar to normal microwaves. They have a screen which
can display digits, and they have buttons that let you input the cook time.
However, one important difference is that fancy microwaves have unusual
buttons (for optimized product experience ergonomics, apparently).

The screen initially displays the value 0. The available buttons (your puzzle
input) might be any of the following, where A and B are placeholders for
numbers:

  - [A]: When pressed, appends A to the displayed value. (If the displayed
    value was 0, it is replaced with A instead.) So, if the screen currently
    shows 0, pushing [3] once would change the value to 3, and pushing it a
    second time would change the value to 33.
  - [*A]: When pressed, multiplies the displayed value by A. If the screen
    currently shows 0, pushing [*11] once would leave the value as 0; if the
    screen currently shows 123, pushing [*11] would change the value to 1353.
  - [/A]: When pressed, divides the displayed value by A, rounded down. If the
    screen currently shows 118, pushing [/7] would change the value to 16;
    pushing [/7] again would change the value to 2.
  - [A->B]: When pressed, replaces all instances of A in the displayed value
    with B. If the screen currently shows 101, pushing [1->8] would change the
    value to 808. If the screen currently shows 0, pushing [0->8] would change
    the value to 8.
  - [oct]: When pressed, replaces the displayed value with the digits of its
    octal representation. If the screen currently shows 123, pushing [oct]
    would change the value to 173; pushing [oct] a second time would change
    the value to 255.
  - [bksp]: When pressed, removes the rightmost digit of the displayed value.
    (If the displayed value only had one digit, the value becomes 0 instead.)
    If the screen currently shows 26, pushing [bksp] would change the value to
    2; pushing [bksp] a second time would change the value to 0, and pushing
    [bksp] again would leave the value as 0.

Rather than call you every time they want to cook something in the microwave,
the Elves would like to know every number that they can reach with at most
three button presses (starting from the screen displaying 0).

For example, suppose the fancy microwave had these buttons:

    [9] [*9] [/2] [1->9] [oct] [bksp]

Starting from 0, you could obtain the following numbers with at most three
button presses (where each number is followed by an example method to obtain
it):

    0: (no buttons pushed)
    1: [9][oct][bksp]
    2: [9][/2][/2]
    4: [9][/2]
    5: [9][oct][/2]
    8: [9][*9][bksp]
    9: [9]
    11: [9][oct]
    13: [9][oct][oct]
    36: [9][/2][*9]
    40: [9][*9][/2]
    49: [9][9][/2]
    81: [9][*9]
    89: [9][*9][1->9]
    99: [9][9]
    119: [9][oct][9]
    121: [9][*9][oct]
    143: [9][9][oct]
    729: [9][*9][*9]
    819: [9][*9][9]
    891: [9][9][*9]
    999: [9][9][9]

The sum of all of these numbers (counting each distinct number only once) is
4268.

Considering just the buttons on the Elves' fancy microwave, what is the sum of
every number reachable in at most three button presses?

>
> {-# OPTIONS_GHC -Wno-x-partial #-}
> import Helpers
> import Data.Char (isDigit)
> import Data.List (delete, nub)
> import Text.ParserCombinators.ReadP
> import Numeric (showOct)
>
> day05p1 = solve "05" $ sum . pressTrice . parse
>
> data Button = Append Int
>             | Multiply Int
>             | Divide Int
>             | Replace Int Int
>             | Octal
>             | Backspace
>   deriving (Eq, Show)
>
> isAppend :: Button -> Bool
> isAppend (Append _) = True
> isAppend _          = False
>
> instance Read Button where
>   readsPrec _ = readP_to_S parser
>       where
>         parser =
>           between (char '[') (char ']') $
>             (string "oct" >> pure Octal)
>             <++ (string "bksp" >> pure Backspace)
>             <++ (char '*' >> (Multiply <$> int))
>             <++ (char '/' >> (Divide <$> int))
>             <++ (do a <- int
>                     (string "->" >> (Replace a <$> int))
>                       <++ pure (Append a))
>         int = read . (:[]) <$> satisfy isDigit
>
> parse :: String -> [Button]
> parse = map read . splitOn ' '
>
> pushButton :: Int -> Button -> Int
> pushButton i (Append a)     = dl i $ i * 10 + a
> pushButton i (Multiply a)   = dl i $ i * a
> pushButton i (Divide a)     = dl i $ i `div` a
> pushButton i (Octal)        = dl i . read $ showOct i ""
> pushButton i (Backspace)    = dl i . read . ("0" ++) . init . show $ i
> pushButton i (Replace a b)  = dl i . read . map f . show $ i
>   where
>     f :: Char -> Char
>     f = head . show . g . read . (:[])
>     g :: Int -> Int
>     g x = if x == a then b else x
>
> -- p2 -- displayLimit
> dl :: Int -> Int -> Int
> dl i x = if x > 9999 then i else x
> -- -- --
>
> evalButtons :: [Button] -> Int
> evalButtons = foldl pushButton 0
>
> e = "[9] [*9] [/2] [1->9] [oct] [bksp]"
>
> pressAllOnce :: [Button] -> ([Int], [Int]) -> ([Int], [Int])
> pressAllOnce bs (is, js) = let os = is ++ js
>                                ks = rm os $ pressOnAll bs os
>                             in (os, ks)
>   where
>     rm = flip (foldl (flip delete))
>     pressOnAll :: [Button] -> [Int] -> [Int]
>     pressOnAll bs = nub . concat . map (flip pressAll bs)
>     pressAll :: Int -> [Button] -> [Int]
>     pressAll i = nub . map (pushButton i)
>
>
> pressTrice :: [Button] -> [Int]
> pressTrice bs = uncurry (++) . p . p . p $ ([], [0])
>   where
>     p = pressAllOnce bs

--- Part Two ---

Sometimes, when their code is compiling, the Elves have time for more than
three button presses. They'd like to know every number they can make using the
buttons on the fancy microwave.

Of course, even fancy microwaves have limits, regardless of what the fancy
salespeople want you to believe. In this case, the fancy microwave's screen
can only display at most four digits. As a safety feature, if a button would
cause the value displayed by the screen to exceed four digits, that button
instead does nothing.

So, if the displayed value were 4096, pushing [*2] would change the value to
8192. However, pushing [*2] while the screen shows 8192 would have no effect,
leaving the displayed value as 8192.

Consider the above example again. Starting from 0, you could obtain many
different numbers with any number of button presses. The sum of every distinct
number you could obtain is 35332647.

What is the sum of every number reachable in any number of button presses?

>
> day05p2 = solve "05" $ sum . pressMany . parse
>
> pressMany :: [Button] -> [Int]
> pressMany bs = fst $ until ((==) 0 . length . snd) (p) ([], [0])
>   where
>     p = pressAllOnce bs
