// https://adventofcode.com/2026/day/6
// deno run --allow-read 6.ts INPUTFILE

import { Position } from "../../helpers/map2d.ts";

function load(path: string) {
  return Deno.readTextFileSync(path)
    .trim()
    .split(/\r?\n/)
    .reduce((graph: Record<string, string[]>, line) => {
      const [left, ...rights] = line.split(/[-,]/);
      graph[left] ??= [];
      graph[left].push(...rights);
      for (const right of rights) {
        graph[right] ??= [];
        graph[right].push(left);
      }
      return graph;
    }, {});
}

type Graph = ReturnType<typeof load>;

function corners(graph: Graph) {
  return Object.entries(graph)
    .filter(([_, values]) => values.length === 2)
    .map(([key]) => key);
}

function partOne(graph: Graph) {
  let queue = corners(graph);

  const visited = new Set<string>();

  while (queue[0]) {
    const counts: Record<string, number> = {};
    for (const vertex of queue) {
      counts[vertex] ??= 0;
      if (++counts[vertex] === 4) {
        return vertex;
      }
      visited.add(vertex);
    }
    queue = Object.keys(counts)
      .flatMap((key) => graph[key])
      .filter((key) => !visited.has(key));
  }

  throw new Error("Couldn't find the centre.");
}

function partTwo(graph: Graph) {
  let knownPositions: Record<string, Position> = {
    "1": { x: 11, y: 20 },
    "2": { x: 10, y: 22 },
    "3": { x: 12, y: 20 },
  };
  let target = "7";
  if (graph["47"]) {
    knownPositions = {
      "1": { x: 47, y: 30 },
      "2": { x: 29, y: 59 },
      "3": { x: 56, y: 35 },
    };
    target = "2026";
  }

  // calculate the relative layout

  // get the corners
  const corners = Object.entries(graph)
    .filter(([_, values]) => values.length === 2)
    .map(([key]) => key);

  // take a corner and find an edge from it
  const corner = corners[0];
  const edge = [corner];
  for (
    let neighbour: string | undefined = graph[corner][0];
    neighbour;
    neighbour = graph[neighbour].find((n) =>
      graph[n].length < 4 && !edge.includes(n)
    )
  ) {
    edge.push(neighbour);
    if (corners.includes(neighbour)) break;
  }

  // moving the edge from one side of the graph to the other calculates the grid
  const visited = new Set(edge);
  let grid = edge.map((node) => [node]);
  for (let x = 0; x < grid.length; ++x) {
    for (const row of grid) {
      const neighbours = graph[row[x]];
      const newGridNeighbour = neighbours.find((n) => !visited.has(n));
      if (!newGridNeighbour) {
        break;
      }
      row[x + 1] = newGridNeighbour;
      visited.add(newGridNeighbour);
    }
  }

  // flip and rotate the grid until the known position match up
  for (const orientation of eachOrientation(grid)) {
    if (isGoodOrientation(orientation, knownPositions)) {
      grid = orientation;
      break;
    }
  }

  // find a reference position and target position in the new grid
  let position1, targetPosition;
  for (const [y, row] of grid.entries()) {
    for (const [x, id] of row.entries()) {
      if (id === "1") {
        position1 = { x, y };
      } else if (id === target) {
        targetPosition = { x, y };
      }
    }
  }

  if (!position1 || !targetPosition) {
    throw new Error("Something went wrong")
  }

  // use these positions to calculate the result
  const x= knownPositions["1"].x + (targetPosition.x - position1.x)
  const y= knownPositions["1"].y + (targetPosition.y - position1.y)

  return x + ',' + y
}

/** Yields every reflection and rotation of the given grid */
function* eachOrientation<T>(grid: T[][]): Generator<T[][], void, void> {
  yield grid;
  yield grid.toReversed();
  yield grid.map((row) => row.toReversed());
  yield grid.toReversed().map((row) => row.toReversed());

  const mirroredAcrossDiagonal = grid.map((): T[] => []);
  for (const [y, row] of grid.entries()) {
    for (const [x, value] of row.entries()) {
      mirroredAcrossDiagonal[x][y] = value;
    }
  }

  yield mirroredAcrossDiagonal;
  yield mirroredAcrossDiagonal.toReversed();
  yield mirroredAcrossDiagonal.map((row) => row.toReversed());
  yield mirroredAcrossDiagonal.toReversed().map((row) => row.toReversed());
}

function isGoodOrientation(
  grid: string[][],
  knownPositions: Record<string, Position>,
): boolean {
  const relativePositions: Record<string, Position> = {};
  for (const [y, row] of grid.entries()) {
    for (const [x, id] of row.entries()) {
      if (knownPositions[id]) {
        relativePositions[id] = { x, y };
      }
    }
  }
  return (
    relativePositions["2"].y - relativePositions["1"].y ===
      knownPositions["2"].y - knownPositions["1"].y &&
    relativePositions["3"].y - relativePositions["1"].y ===
      knownPositions["3"].y - knownPositions["1"].y &&
    relativePositions["3"].y - relativePositions["2"].y ===
      knownPositions["3"].y - knownPositions["2"].y &&
    relativePositions["2"].x - relativePositions["1"].x ===
      knownPositions["2"].x - knownPositions["1"].x &&
    relativePositions["3"].x - relativePositions["1"].x ===
      knownPositions["3"].x - knownPositions["1"].x &&
    relativePositions["3"].x - relativePositions["2"].x ===
      knownPositions["3"].x - knownPositions["2"].x
  );
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
