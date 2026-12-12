// https://adventofcode.com/2026/day/11
// deno run --allow-read 11.ts INPUTFILE

type Command = {
  op: "+" | "-";
  value: number;
  condition?: {
    op: "<" | ">";
    value: number;
  };
};

function load(path: string) {
  return Deno.readTextFileSync(path)
    .trim()
    .split(/\r?\n/)
    .map((line) => {
      const match = line.match(
        /^acc = (\S+) ([+-]) (\S+)(?: if acc ([<>]) (\S+))?$/,
      );
      if (!match) {
        throw new Error("Could not match " + line);
      }
      const [_, a0, op, a1, cmp, a2] = match;
      const command: Command = {
        op: op as "+" | "-",
        value: Number(op === "+" ? a1 : a0),
      };
      if (cmp) {
        command.condition = {
          op: cmp as "<" | ">",
          value: Number(a2),
        };
      }
      return command;
    });
}

type Input = ReturnType<typeof load>;

function interpret(acc: number, cmd: Command) {
  if (
    cmd.condition?.op === "<" && acc >= cmd.condition.value ||
    cmd.condition?.op === ">" && acc <= cmd.condition.value
  ) {
    return acc;
  }
  if (cmd.op === "+") {
    return acc + cmd.value;
  } else {
    return cmd.value - acc;
  }
}

function partOne(input: Input) {
  return input.reduce(interpret, 2026);
}

const input = load(Deno.args[0]);
for (const part of [partOne]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
