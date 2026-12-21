import * as fs from "node:fs";
import { shout as loud } from "@scope/util";
import { old } from "legacy";
import { greet } from "greet";

export const text = fs.readFileSync("x", "utf8");
export const words = [loud("a"), greet("b")].map((w) => w + old());
export const node = document.querySelector("div");
