import { IntCode } from "../intcode.ts";

function* input(x: number) {
  yield x;
}

const program = Deno.readTextFileSync(Deno.args[0]).trim()
const intcode1 = IntCode.from(program, input(1));
intcode1.run();
console.log(intcode1.output.at(-1));

const intcode2 = IntCode.from(program, input(5))
intcode2.run()
console.log(intcode2.output.at(-1))
