# Cube
Functional model of Rubik's cube 2x2 (and will eventually be 3x3)

## How to build

If you'd like to test my prog, you should run
```bash
$ ghc -O2 Main.hs
```
or with `-rtsopts` flag to use run-time options

Then do
```bash
$ ./Main "<state of the cube>"
```
and enter the cube.

Cube is represented by 8 numbers, separated with whitespaces. Every number must be one of the lists: [10, 11, 12], [20, 21, 22],
..., [80, 81, 82]. The solver requires that the last (8th) number is 80, previous 7 can be any, but each list must be represented exactly once (1st digit) and sum of 2nd digits must be divisible by 3.

For example, `21 70 60 31 42 50 12 80`. Alternativerly, the cube can be described by 8 literal triplets like "ULB". For more info, refer to the source code.

## Run on Android phone with Termux

1. install `Termux`, e.g. from F-Droid
2. In `Termux`, install `GHC`, `jq` and `python`
3. Build: `ghc -O2 Main.hs`
4. run deploy script:
```bash
$ cd termux
$ ./deploy.sh
```

GLHF!
