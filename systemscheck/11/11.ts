// https://systemscheck.dev/missions/

function load(filepath: string) {
  return new Uint8Array(
    Deno.readTextFileSync(filepath)
      .matchAll(/[0-9A-F]{2}/g)
      .map(([match]) => parseInt(match, 16)),
  );
}

type Input = ReturnType<typeof load>;

function partOne(input: Input) {
  let result = 0;
  for (let i = 0; i < input.length; ++i) {
    if (input[i] === 0xff) {
      i += 2;
      result += input[i];
    } else {
      ++result;
    }
  }
  return result;
}

function partTwo(
  input: Input,
  cache = new Map<number, number>(),
  start = 0,
  end = input.length,
) {
  let result = 0;
  for (let i = start; i < end; ++i) {
    const byte = input[i];
    if (byte === 0xff) {
      i += 2;
      result += input[i];
    } else if (byte === 0xfe) {
      result += cache.getOrInsertComputed(i, (i) => {
        const j = i - input[i + 1];
        return partTwo(input, cache, j, j + input[i + 2]);
      });
      i += 2;
    } else {
      ++result;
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
