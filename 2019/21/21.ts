import { ascii, IntCode } from "../intcode.ts";

type Command = "AND" | "OR" | "NOT";
type WriteableRegister = "T" | "J";
type WalkRegister = "A" | "B" | "C" | "D" | WriteableRegister;

type WalkInstr = `${Command} ${WalkRegister} ${WriteableRegister}` | "WALK";

function springscript(...instructions: WalkInstr[]) {
  if (instructions.length > 15) {
    throw new Error("Too many instructions");
  }
  if (!/WALK/.test(instructions[instructions.length - 1])) {
    throw new Error("Need to start the droid");
  }
  return ascii(...instructions);
}

for (
  const input of [
    springscript(
      "NOT A J",
      "NOT C T",
      "OR T J",
      "AND D J",
      "WALK",
    ),
  ]
) {
  const program = Deno.readTextFileSync(Deno.args[0]);
  const interpreter = IntCode.from(program, input);
  interpreter.run();
  const result = interpreter.output.find((n) => n > 128n);
  if (result) {
    console.log(result.toString());
  } else {
    console.log(String.fromCharCode(...interpreter.output.map(Number)));
  }
}
