// https://systemscheck.dev/missions/4

function load(filepath: string) {
  return Deno.readTextFileSync(filepath)
    .trim()
    .split(/\r?\n/g)
    .map((line) => {
      const match = line.match(
        /(?<message>\d+:\d+\|(?<commands>[^|]+)\|)(?<checksum>\d+)/,
      );
      if (!match?.groups) throw new Error();
      return {
        message: match.groups.message,
        commands: match.groups.commands,
        checksum: Number(match.groups.checksum),
      };
    })
    .filter(({ message, checksum }) => {
      const actualChecksum = [...message].reduce(
        (a, c) => a ^ c.charCodeAt(0),
        0,
      );
      return checksum !== actualChecksum;
    });
}

type Input = ReturnType<typeof load>;

function countmap(iterable: Iterable<string | number | symbol>) {
  const counts: Record<string | number | symbol, number> = {};
  for (const x of iterable) {
    counts[x] ||= 0;
    counts[x]++;
  }
  return counts;
}

function partOne(input: Input) {
  return input.reduce((result, { checksum }) => result + checksum, 0);
}

function partTwo(input: Input) {
  const commands = input.flatMap(({ commands }) => commands.match(/../g) ?? []);
  const [first, second] = Object.values(countmap(commands))
    .sort((a, b) => b - a);
  return first * second;
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
