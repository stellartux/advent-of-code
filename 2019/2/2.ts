import { IntCode } from "../intcode.ts";

function load(filepath: string) {
  return IntCode.from(Deno.readTextFileSync(filepath))
}

const intcode = load(Deno.args[0] ?? "input.txt")
intcode.set(1, 12)
intcode.set(2, 2)
intcode.run()
console.log(intcode.get(0))

for (let noun = 0; noun <= 99; ++noun) {
  for (let verb = 0; verb <= 99; ++verb) {
    intcode.reset()
    intcode.set(1, noun)
    intcode.set(2, verb)
    intcode.run()
    if (intcode.get(0) === 19690720) {
      console.log(100 * noun + verb)
      Deno.exit(0)
    }
  }
}
