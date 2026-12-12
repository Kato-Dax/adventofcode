> [!NOTE]  
> I moved to [SourceHut](https://sourcehut.org/), my AOC solutions now live here: https://git.sr.ht/~kato-dax/adventofcode

# Advent of Code in Haskell
My solutions for **AOC 2021**, **AOC 2022** and **AOC 2024** and **AOC 2026**!

I used this to learn Haskell and purely functional programming in general.

## Progress
- 2021: **`1..22`**
- 2022: **`1..25`**
- 2024: **`1..11`**
- 2026: **`1..6`**

## How to Run

```sh
cabal run aoc -- 2022 17 two
```

## Architecture
The solution to every day is in its own module and exports two functions, one for either part of the problem.

Both functions always have the same signature.
```haskell
partOne :: String -> Either String String
partTwo :: String -> Either String String
```
See [*2022/Day1.hs*](https://git.sr.ht/~kato-dax/adventofcode/tree/main/item/src/Year2022/Day1.hs) for an example of this.

The [Main](https://git.sr.ht/~kato-dax/adventofcode/tree/main/item/src/Main.hs) module then just has to pick the right function from the list of days, depending on the CLI arguments, and apply it to the input.


## Static musl executable, because it's neat!
```sh
podman build -t aoc . && podman run --rm -v $(pwd):/app aoc
```
