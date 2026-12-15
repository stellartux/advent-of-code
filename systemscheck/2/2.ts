// https://systemscheck.dev/missions/

function load(filepath: string) {
  return Deno.readTextFileSync(filepath)
    .trim()
    .split(/\r?\n/g)
    .map((line) => line.split(""));
}

type Input = ReturnType<typeof load>;

function partOne(input: Input) {
  const visited = input.map((row) =>
    row.map((cell) => cell === "#" ? -1 : Number.MAX_SAFE_INTEGER)
  );
  const targetY = input.findIndex((row) => row.includes("*"));
  const targetX = input[targetY].indexOf("*");
  let queue = [{ x: 0, y: 0 }];
  let steps = 0;
  while (queue[0]) {
    const newQueue: typeof queue = [];
    for (const { x, y } of queue) {
      if (x === targetX && y === targetY) {
        return steps;
      }
      if (steps < visited[y]?.[x]) {
        visited[y][x] = steps;
        newQueue.push(
          { x: x + 1, y },
          { x: x - 1, y },
          { x, y: y - 1 },
          { x, y: y + 1 },
        );
      }
    }
    ++steps;
    queue = newQueue;
  }
  return -1;
}

function partTwo(input: Input) {
  const visited = input.map((row) =>
    row.map((cell) => cell === "#" ? -1 : Number.MAX_SAFE_INTEGER)
  );
  const movementCost = input.map((row, y) =>
    row.map((cell, x) => {
      if (cell === "#") {
        return Number.MAX_SAFE_INTEGER;
      } else if (
        [
          input[y - 1]?.[x - 1],
          input[y - 1]?.[x],
          input[y - 1]?.[x + 1],
          row[x - 1],
          row[x + 1],
          input[y + 1]?.[x - 1],
          input[y + 1]?.[x],
          input[y + 1]?.[x + 1],
        ].some((
          x,
        ) => x === "#")
      ) {
        return 2;
      } else {
        return 1;
      }
    })
  );
  const targetY = input.findIndex((row) => row.includes("*"));
  const targetX = input[targetY].indexOf("*");
  let queue = [{ x: 0, y: 0, battery: 0 }];
  while (queue[0]) {
    const newQueue: typeof queue = [];
    for (const { x, y, battery } of queue) {
      if (battery < visited[y]?.[x] && battery < visited[targetY][targetX]) {
        visited[y][x] = battery;
        newQueue.push(
          { x: x + 1, y, battery: battery + movementCost[y][x + 1] },
          { x: x - 1, y, battery: battery + movementCost[y][x - 1] },
          { x, y: y - 1, battery: battery + movementCost[y - 1]?.[x] },
          { x, y: y + 1, battery: battery + movementCost[y + 1]?.[x] },
        );
      }
    }
    queue = newQueue;
  }
  return visited[targetY][targetX];
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
