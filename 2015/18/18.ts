// https://adventofcode.com/2015/day/18
// deno run --allow-read 18.ts INPUTFILE

class GameOfLife {
  grid;
  width;

  constructor(width: number) {
    this.width = width;
    this.grid = new Uint8Array(width * width);
  }

  #countNeighbours(x: number, y: number) {
    return this.get(x - 1, y - 1, 1) +
      this.get(x, y - 1, 1) +
      this.get(x + 1, y - 1, 1) +
      this.get(x - 1, y, 1) +
      this.get(x + 1, y, 1) +
      this.get(x - 1, y + 1, 1) +
      this.get(x, y + 1, 1) +
      this.get(x + 1, y + 1, 1);
  }

  /** Offset is number of steps into the past, up to 7 */
  get(x: number, y: number, offset = 0) {
    if (0 <= x && x < this.width && 0 <= y && y < this.width) {
      return (this.grid[y * this.width + x] >> offset) & 1;
    } else {
      return 0;
    }
  }

  set(x: number, y: number) {
    if (0 <= x && x < this.width && 0 <= y && y < this.width) {
      this.grid[y * this.width + x] |= 1;
      return true;
    }
    return false;
  }

  step() {
    for (let i = 0; i < this.grid.length; ++i) {
      this.grid[i] <<= 1;
    }
    for (let y = 0; y < this.width; ++y) {
      for (let x = 0; x < this.width; ++x) {
        const neighbourCount = this.#countNeighbours(x, y);
        if (
          neighbourCount === 3 ||
          (neighbourCount === 2 && this.get(x, y, 1) === 1)
        ) {
          this.set(x, y);
        }
      }
    }
    return this;
  }

  toString() {
    let result = "";
    for (let y = 0; y < this.width; ++y) {
      for (let x = 0; x < this.width; ++x) {
        result += ".#"[this.get(x, y)];
      }
      result += "\n";
    }
    return result;
  }

  static fromString(string: string) {
    const lines = string.trim().split(/\r?\n/);
    const width = lines.length;
    if (!lines.every((line) => line.length === width)) {
      throw new Error("Must be a square grid");
    }
    const game = new GameOfLife(width);
    for (let y = 0; y < width; ++y) {
      for (let x = 0; x < width; ++x) {
        if (lines[y][x] === "#") {
          game.set(x, y);
        }
      }
    }
    return game;
  }

  get lightCount() {
    let result = 0;
    for (const value of this.grid) {
      result += value & 1;
    }
    return result;
  }
}

function partOne(input: string, steps: number) {
  const game = GameOfLife.fromString(input);
  for (let i = 0; i < steps; ++i) {
    game.step();
  }
  return game.lightCount;
}

function partTwo(input: string, steps: number) {
  const game = GameOfLife.fromString(input);
  function setCorners() {
    game.set(0, 0);
    game.set(0, game.width - 1);
    game.set(game.width - 1, 0);
    game.set(game.width - 1, game.width - 1);
  }
  setCorners();
  for (let i = 0; i < steps; ++i) {
    game.step();
    setCorners();
  }
  return game.lightCount;
}

const input = Deno.readTextFileSync(Deno.args[0]);
let stepsOne = 100, stepsTwo = 100;
if (Deno.args[0].startsWith("example")) {
  stepsOne = 4;
  stepsTwo = 5;
}
console.time("partOne");
console.log(partOne(input, stepsOne));
console.timeEnd("partOne");
console.time("partTwo");
console.log(partTwo(input, stepsTwo));
console.timeEnd("partTwo");
