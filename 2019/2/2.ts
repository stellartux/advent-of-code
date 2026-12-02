import { IntCode } from "../intcode.ts";

function load(filepath: string) {
  return IntCode.from(Deno.readTextFileSync(filepath))
}

const intcode = load(Deno.args[0] ?? "input.txt")
intcode.memory[1] = 12n
intcode.memory[2] = 2n
intcode.run()
console.log(intcode.get(0).toString())

for (let noun = 0n; noun <= 99n; ++noun) {
  for (let verb = 0n; verb <= 99n; ++verb) {
    intcode.reset()
    intcode.memory[1] = noun
    intcode.memory[2] = verb
    await intcode.run()
    if (intcode.get(0) === 19690720n) {
      console.log((100n * noun + verb).toString())
      Deno.exit(0)
    }
  }
}
