import { readFileSync } from "node:fs";

export const readText = () => {
  const text = readFileSync(0, "utf8");
  if (text.includes("\0")) throw new Error("Expected a UTF-8 text stream without NUL bytes");
  return text;
};
