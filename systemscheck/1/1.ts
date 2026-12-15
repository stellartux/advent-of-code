// https://systemscheck.dev/missions/1

enum Status {
  disabled,
  enabled,
}

function load(filepath: string) {
  return Deno.readTextFileSync(filepath)
    .trim()
    .split(/\r?\n/g)
    .map((line) => {
      const match = line.match(
        /t=(?<t>\d+) #(?<id>\d+) (?<status>(?:en|dis)abled)/,
      );
      //@ts-ignore _
      const { t, id, status } = match.groups;
      return {
        t: Number(t),
        id: Number(id),
        status: status === "enabled" ? Status.enabled : Status.disabled,
      };
    });
}

type Input = ReturnType<typeof load>;

function partOne(input: Input) {
  let maxTimespan = 0;
  const disabledCells = new Map<number, number>();
  for (const { t, id, status } of input) {
    if (status === Status.disabled) {
      disabledCells.set(id, t);
    } else {
      const timespan = t - (disabledCells.get(id) ?? NaN);
      disabledCells.delete(id);
      if (timespan > maxTimespan) {
        maxTimespan = timespan;
      }
    }
  }
  return maxTimespan;
}

function partTwo(input: Input) {
  let maxTimespan = 0;
  let maxDisabledCellsSize = 0;
  let lastTimespanStart= 0
  const disabledCells = new Map<number, number>();
  for (const { t, id, status } of input) {
    if (status === Status.disabled) {
      disabledCells.set(id, t);
      if (maxDisabledCellsSize < disabledCells.size) {
        maxDisabledCellsSize = disabledCells.size;
        maxTimespan = 0;
      }
      if (maxDisabledCellsSize === disabledCells.size) {
        lastTimespanStart = t
      }
    } else {
      const timespan = t - lastTimespanStart
      if (
        disabledCells.size === maxDisabledCellsSize && timespan > maxTimespan
      ) {
        maxTimespan = timespan;
      }
      disabledCells.delete(id);
    }
  }
  return maxTimespan;
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
