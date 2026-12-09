// https://adventofcode.com/2026/day/8
// deno run --allow-read 8.ts INPUTFILE

function load(path: string) {
  const groups = Deno.readTextFileSync(path)
    .match(
      /Seed: (?<seed>[a-zA-Z]+)\nPassword start: (?<start>\d+)\nPassword length: (?<length>\d+)/,
    )?.groups;
  if (groups) {
    const { seed, start, length } = groups;
    return { seed, start: Number(start), length: Number(length) };
  } else {
    throw new Error("Parse error");
  }
}

type Input = ReturnType<typeof load>;

function partOne({ seed, start, length }: Input) {
  const chars = seed.split("");
  for (let n = 1; chars.length < start + length; ++n) {
    chars.push(...chars.slice(n - 1, n + n - 1).reverse());
  }
  return chars.slice(start - 1, start + length - 1).join("");
}

const input = load(Deno.args[0]);
for (const part of [partOne]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
