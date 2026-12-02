import { IntCode } from "../intcode.ts";

const program = Deno.readTextFileSync(Deno.args[0] ?? "input.txt");

async function* once(n: number) {
  yield n;
}

for (const part of [1, 2]) {
  console.time(`part ${part}`)
  const interpreter = IntCode.from(program, once(part));
  await interpreter.run();
  console.log(interpreter.output[0].toString());
  console.timeEnd(`part ${part}`)
}
