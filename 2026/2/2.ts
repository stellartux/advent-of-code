// https://adventofcode.com/2026/day/2
// deno run --allow-read 2.ts INPUTFILE

function load(path: string) {
  return [...Deno.readTextFileSync(path).trim()] as Color[];
}

type Input = ReturnType<typeof load>;

type Color = "r" | "o" | "y"| "g" |"b"| "v"

function distance(a: Color, b: Color) {
  const str = "roygbv"
  const i = str.indexOf(a)
  const j = str.indexOf(b)
  if (j > i) {
    return j - i;
  } else {
    return j + 6 - i;
  }
}

function partOne(input: Input) {
  let result = 0;
  for (const [i, v] of input.entries()) {
    result += distance(input[i - 1] ?? "r", v);
  }
  return result;
}

function partTwo(input: Input) {
  const order: Record<string, number> = {};
  for (const [v, k] of [..."rvbgyo"].entries()) {
    order[k] = v;
  }
  return partOne(input.toSorted((a, b) => order[a] - order[b]));
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
