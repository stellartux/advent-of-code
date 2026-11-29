// https://adventofcode.com/2019/day/17

import { IntCode } from "../intcode.ts";

const program = Deno.readTextFileSync(Deno.args[0]);

const partOneInterpreter = IntCode.from(program);
partOneInterpreter.run();

const grid: string[][] = [[]];

for (const tile of partOneInterpreter.output) {
  if (tile === 10n) {
    grid.push([]);
  } else {
    grid.at(-1)?.push(String.fromCharCode(Number(tile)));
  }
}
while (grid.at(-1)?.length === 0) grid.pop();

function partOne(grid: string[][]) {
  let result = 0;
  for (const [y, row] of grid.entries()) {
    for (const [x, tile] of row.entries()) {
      if (
        tile === "#" &&
        grid[y - 1]?.[x] === "#" &&
        grid[y + 1]?.[x] === "#" &&
        grid[y][x - 1] === "#" &&
        grid[y][x + 1] === "#"
      ) {
        result += x * y;
      }
    }
  }
  return result;
}

console.log(partOne(grid));

const partTwoInterpreter = IntCode.from(program);
partOneInterpreter.memory[0] = 2n;
