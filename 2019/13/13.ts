import { IntCode } from "../intcode.ts";
import { asyncGroupsOf } from "../../helpers/utils.ts";

const program = Deno.readTextFileSync(Deno.args[0] ?? "input.txt");

let interpreter = IntCode.from(program);

const groups: bigint[][] = []
for await (const group of asyncGroupsOf(3, interpreter.eachOutput())) {
  groups.push(group)
}

const width = Math.max(...groups.map((g) => Number(g[0]))) + 1;
const height = Math.max(...groups.map((g) => Number(g[1]))) + 1;

const grid = Array.from(
  { length: height },
  () => Array<number>(width).fill(0),
);

for (const [x, y, id] of groups) {
  grid[Number(y)][Number(x)] = Number(id);
}

let result = 0;
for (const row of grid) {
  for (const tile of row) {
    if (tile === 2) {
      result++;
    }
  }
}
console.log(result.toString());

// part two

// Deno.stdin.setRaw(true);

// const buffer = new Uint8Array(8);
// const reader = Deno.stdin.readable.getReader();

let score = 0;

async function* manual() {
  while (true) {
    // console.log("Score:", score);
    console.clear();
    console.log("\x1b[0,0H");
    for (const row of grid) {
      let line = "";
      /*

          Black = 0,
    Red = 1,
    Green = 2,
    Yellow = 3,
    Blue = 4,
    Magenta = 5,
    Cyan = 6,
    White = 7,
    BrightBlack = 8,
    BrightRed = 9,
    BrightGreen = 10,
    BrightYellow = 11,
    BrightBlue = 12,
    BrightMagenta = 13,
    BrightCyan = 14,
    BrightWhite = 15
    */

      for (const tile of row) {
        switch (tile) {
          case 0:
            line += " ";
            break;
          case 1:
            line += "\x1b[33m#";
            break;
          case 2:
            line += "\x1b[32mX";
            break;
          case 3:
            line += "\x1b[35m=";
            break;
          case 4:
            line += "\x1b[31mO";
            break;
        }
      }
      console.log(line);
    }
    // const { value } = await reader.read()
    let value, tryAgain;
    do {
      tryAgain = false;
      value = prompt("A/S/D");

      if (value?.toUpperCase() === "A") yield -1;
      else if (value?.toUpperCase() === "S") yield 0;
      else if (value?.toUpperCase() === "D") yield 1;
      else tryAgain = true;
    } while (tryAgain);
  }
}

async function* automatic() {
  while (true) {
    const paddleX = grid.find((row) => row.includes(3))?.indexOf(3) as number;
    const ballX = grid.find((row) => row.includes(4))?.indexOf(4) as number;
    if (paddleX < ballX) {
      yield 1;
    } else if (paddleX > ballX) {
      yield -1;
    } else {
      yield 0;
    }
  }
}

interpreter = IntCode.from(
  program,
  // Deno.args[1] === "--automatic" ? automatic() : manual(),
  automatic()
);
interpreter.memory[0] = 2n;

try {
  console.log("\x1b[?1049h");
  for await (const [x, y, id] of asyncGroupsOf(3, interpreter.eachOutput())) {
    if (x === -1n && y === 0n) {
      score = Number(id);
    } else {
      grid[Number(y)][Number(x)] = Number(id);
    }
  }
} finally {
  console.log("\x1b[?1049l\x1b[0m");
}
console.log(score);
