// https://adventofcode.com/2026/day/1
// deno run --allow-read 1.ts INPUTFILE

import { countmap } from "../../helpers/utils.ts";

function load(path: string) {
  return [
    ...countmap(
      Deno.readTextFileSync(path)
        .trim()
        .split(/\r?\n/)
        .map(Number),
    ).entries(),
  ].sort((a, b) => b[1] - a[1]);
}

type Input = ReturnType<typeof load>;

function partOne(input: Input) {
  return input.slice(0, 3)
    .reduce((a, [b]) => a * b, 1);
}

function partTwo(input: Input) {
  return input.slice(-3)
    .reduce((a, [b]) => a * b, 1);
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
