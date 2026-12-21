import { total, Square, describe } from "./shapes.js";
import { greet } from "greet";

export function run(): string {
  const count = total([new Square(2)]);
  return greet("world") + count;
}

function compute(n: number) {
  let unused = n;
  return n * 2;
}
