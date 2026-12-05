// https://adventofcode.com/2026/day/5
// deno run --allow-read 5.ts INPUTFILE

function load(path: string) {
  return [
    ...Deno.readTextFileSync(path)
      .trim()
      .matchAll(/\[([^\]]+)\]/g)
      .map<(n: number) => number>(([_, match]) => {
        if (match === "bksp") {
          return (n) => Math.floor(n / 10);
        } else if (match === "oct") {
          return (n) => Number(n.toString(8));
        } else if (match[0] === "*") {
          const m = Number(match.slice(1));
          return (n) => n * m;
        } else if (match[0] === "/") {
          const m = Number(match.slice(1));
          return (n) => Math.floor(n / m);
        } else if (match[1] === "-") {
          return (n) => Number(n.toString().replaceAll(match[0], match[3]));
        } else {
          const m = Number(match);
          if (isNaN(m)) {
            throw new Error("Could not parse " + match);
          }
          return (n) => 10 * n + m;
        }
      }),
  ];
}

type Buttons = ReturnType<typeof load>;

function solve(buttons: Buttons, maxSteps = Number.MAX_SAFE_INTEGER) {
  let queue = new Set([0]);
  const visited = new Set(queue);
  for (let i = 0; i < maxSteps; ++i) {
    const newQueue = new Set<number>();
    for (const input of queue) {
      for (const button of buttons) {
        const output = button(input);
        if (output < 10000 && !visited.has(output)) {
          visited.add(output);
          newQueue.add(output);
        }
      }
    }
    if (newQueue.size > 0) {
      queue = newQueue;
    } else {
      break;
    }
  }
  let result = 0;
  for (const value of visited) {
    result += value;
  }
  return result;
}

function partOne(input: Buttons) {
  return solve(input, 3);
}

const partTwo = solve;

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
