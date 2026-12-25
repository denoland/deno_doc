/**
 * Says hello.
 *
 * @param {string} [name=<form id="jsdoc-default"></form>] who to greet
 */
export function greet(name: string): string {
  return name;
}

/** Wraps a tag. */
export function wrap(
  tag: string = "<form id='source-default'></form>",
): string {
  return tag;
}
