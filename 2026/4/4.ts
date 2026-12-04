// https://adventofcode.com/2026/day/4
// deno run --allow-read 4.ts INPUTFILE

function load(path: string) {
  return Deno.readTextFileSync(path)
    .trim()
    .split(/\r?\n/);
}

type Barcodes = ReturnType<typeof load>;

function solve(barcode: string) {
  nextLength: for (let length = 1; true; ++length) {
    for (let start = 0; start < length; ++start) {
      let value = "?";
      for (let index = start; index < barcode.length; index += length) {
        const char = barcode[index];
        if (value === "?") {
          value = char;
        } else if (value !== char && char !== "?") {
          continue nextLength;
        }
      }
    }
    return length;
  }
}

function partOne(barcodes: Barcodes) {
  let totalLength = 0;
  for (const barcode of barcodes) {
    totalLength += solve(barcode);
  }
  return totalLength;
}

function partTwo(barcodes: Barcodes) {
  return solve(barcodes.join(""));
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
