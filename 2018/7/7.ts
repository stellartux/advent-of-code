// https://adventofcode.com/2018/day/7
// deno run --allow-read 7.ts INPUTFILE

function load(filename: string) {
  const graph: Map<string, Set<string>> = new Map();
  for (
    const [_, before, after] of Deno.readTextFileSync(filename).matchAll(
      /Step (.) must be finished before step (.) can begin\./g,
    )
  ) {
    if (!graph.has(before)) {
      graph.set(before, new Set());
    }
    graph.getOrInsert(after, new Set()).add(before);
  }
  const collator = Intl.Collator();
  return [...graph.entries()]
    .sort(([a], [b]) => collator.compare(a, b));
}

type Graph = ReturnType<typeof load>;

function partOne(graph: Graph) {
  const visited = new Set<string>();
  const result: string[] = [];
  next: for (let i = 0; i < graph.length; ++i) {
    for (const [after, befores] of graph) {
      if (!visited.has(after) && befores.isSubsetOf(visited)) {
        visited.add(after);
        result.push(after);
        continue next;
      }
    }
  }
  return result.join("");
}

function partTwo(graph: Graph, workerCount = 5, baseDuration = 60) {
  const workers = Array.from(
    { length: workerCount },
    (): { time: number; job: string | undefined } => ({
      time: 0,
      job: undefined,
    }),
  );
  const startedJobs = new Set<string>();
  const finishedJobs = new Set<string>();
  next: while (finishedJobs.size < graph.length) {
    workers.sort((a, b) => a.time - b.time);
    for (const [i, worker] of workers.entries()) {
      if (worker.job) {
        finishedJobs.add(worker.job);
        worker.job = undefined;
      }
      for (let j = 0; j < i; ++j) {
        workers[j].time = worker.time;
      }
      for (const [after, befores] of graph) {
        if (!startedJobs.has(after) && befores.isSubsetOf(finishedJobs)) {
          worker.time += after.charCodeAt(0) + baseDuration - 64;
          worker.job = after
          startedJobs.add(after);
          continue next;
        }
      }
    }
  }
  return Math.max(...workers.map(({ time }) => time));
}

const input = load(Deno.args[0]);
let workerCount = 5, baseDuration = 60;
if (Deno.args[0].startsWith("example")) {
  workerCount = 2;
  baseDuration = 0;
}
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input, workerCount, baseDuration).toString());
  console.timeEnd(part.name);
}
