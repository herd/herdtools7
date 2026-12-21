import stylelint from "stylelint";
import { expect, it } from "vitest";

const lint = (code: string, file = "src/components/contract.scss") =>
  stylelint.lint({ code, codeFilename: file, configFile: "config/stylelint.json" });

it("accepts adapter tokens, BEM names and escaped utilities", async () => {
  const result = await lint(`
.editor__button--active,
.lg\\:u-flex-row,
.u-gap-1\\/2,
.u-height-100\\% {
  --ui-button-border-radius: 8px;
  --herd-gap: 1rem;

  color: var(--ui-color-white, var(--herd-black));
}
`);
  expect(result.errored).toBe(false);
});

it("requires the token prefix in declarations and references", async () => {
  const result = await lint(".editor {\n  --local-width: 1rem;\n\n  width: var(--local-width);\n}\n");
  expect(result.results[0].warnings.filter(({ rule }) => rule === "custom-property-pattern")).toHaveLength(2);
  expect(result.errored).toBe(true);
});

it("reserves resolved open-* selectors for approved hooks outside the adapter", async () => {
  const code = ".open-tabs {\n  &-list {\n    color: red;\n  }\n}\n";
  const shared = await lint(code);
  expect(shared.results[0].warnings).toContainEqual(expect.objectContaining({ rule: "scss/selector-class-pattern" }));
  expect(shared.errored).toBe(true);
  expect((await lint(code, "src/ui/open/styles.scss")).errored).toBe(false);
  expect((await lint(".open-button { color: red; }\n")).errored).toBe(false);
});
