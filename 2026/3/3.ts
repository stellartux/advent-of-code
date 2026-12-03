// https://adventofcode.com/2026/day/3
// deno run --allow-read 3.ts INPUTFILE

function load(path: string) {
  return Deno.readTextFileSync(path)
    .trim()
    .split(/\r?\n/)
    .map((line) => line.split(""));
}

type Input = ReturnType<typeof load>;

function partOne(input: Input) {
  let result = 0;
  for (const [top, row] of input.entries()) {
    for (const [left, tile] of row.entries()) {
      if (tile === "#") {
        for (
          let side = 1;
          side < Math.min(input.length - top, input[0].length - left);
          ++side
        ) {
          if (
            row[left + side] === "#" &&
            input[top + side][left] === "#" &&
            input[top + side][left + side] === "#"
          ) {
            result++;
          }
        }
      }
    }
  }
  return result;
}

function partTwo(input: Input) {
  let result = 0;
  const height = input.length;
  const width = input[0].length;
  for (let y1 = 0; y1 < height - 1; ++y1) {
    for (let x1 = 0; x1 < width - 1; ++x1) {
      if (input[y1][x1] === "#") {
        for (let y2 = y1; y2 < height; ++y2) {
          for (let x2 = x1 + 1; x2 < width; ++x2) {
            if (input[y2][x2] === "#") {
              const dx = x2 - x1;
              const dy = y2 - y1;
              const y3 = y2 + dx;
              const x3 = x2 - dy;
              const y4 = y1 + dx;
              const x4 = x1 - dy;
              if (input[y3]?.[x3] === "#" && input[y4]?.[x4] === "#") {
                ++result;
              }
            }
          }
        }
      }
    }
  }
  return result;
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
