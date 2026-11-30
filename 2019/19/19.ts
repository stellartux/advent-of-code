// https://adventofcode.com/2019/day/19

import { IntCode } from "../intcode.ts";

const program = Deno.readTextFileSync(Deno.args[0]);

function partOne(n = 50) {
  let result = 0;
  const grid: string[][] = []
  for (let y = 0; y < n; ++y) {
    grid[y] = []
    for (let x = 0; x < n; ++x) {
      const interpreter = IntCode.from(
        program,
        function* () {
          yield x;
          yield y;
        }(),
      );
      interpreter.run();
      result += Number(interpreter.output[0]);
      grid[y][x] = interpreter.output[0] === 1n ? "#" : "."
    }
  }
  console.log(grid.map((row) => row.join('')).join('\n'))
  return result;
}

console.log(partOne());

class ReadingGrid {
  grid;

  constructor(grid: ("." | "#")[][] = []) {
    this.grid = grid;
  }

  get(x: number, y: number) {
    if (x < 0 || y < 0) {
      return ".";
    }
    this.grid[y] ??= [];
    if (!this.grid[y][x]) {
      const interpreter = IntCode.from(program, [x, y][Symbol.iterator]());
      interpreter.run();
      this.grid[y][x] = interpreter.output[0] === 1n ? "#" : ".";
    }
    return this.grid[y][x];
  }
}

function partTwo(n = 100) {
  const grid = new ReadingGrid();
  for (let y = 0; y < 1323; ++y) {
    nextX: for (let x = 0; x < 1323; ++x) {
      for (let yy = y; yy < y + n; ++yy) {
        for (let xx = x; xx < x + n; ++xx) {
          if (grid.get(xx, yy) !== "#") {
            continue nextX;
          }
        }
      }
      return x * 10000 + y;
    }
  }
  return -1;
}

console.log(partTwo().toString());
