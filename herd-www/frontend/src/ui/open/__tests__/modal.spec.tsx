import { fireEvent, render } from "@testing-library/react";
import { afterAll, beforeAll, expect, it } from "vitest";
import { Button, Modal } from "..";

const prototype = HTMLDialogElement.prototype;
const showModal = Object.getOwnPropertyDescriptor(prototype, "showModal");
const close = Object.getOwnPropertyDescriptor(prototype, "close");

// jsdom has no top layer. This checks trigger wiring and state retention;
// native focus trapping and Escape handling still require browser validation.
beforeAll(() => {
  Object.defineProperty(prototype, "showModal", {
    configurable: true,
    value(this: HTMLDialogElement) {
      this.open = true;
    },
  });
  Object.defineProperty(prototype, "close", {
    configurable: true,
    value(this: HTMLDialogElement) {
      this.open = false;
    },
  });
});
afterAll(() => {
  if (showModal) Object.defineProperty(prototype, "showModal", showModal);
  else Reflect.deleteProperty(prototype, "showModal");
  if (close) Object.defineProperty(prototype, "close", close);
  else Reflect.deleteProperty(prototype, "close");
});

it("opens through the existing trigger slot and preserves configuration edits after closing", () => {
  const view = render(
    <Modal modalTitle="Configuration">
      <div slot="trigger">
        <Button>Configure</Button>
      </div>
      <div slot="body">
        <input aria-label="Configuration text" defaultValue="original" />
      </div>
    </Modal>,
  );
  expect(view.queryByRole("dialog")).toBeNull();
  fireEvent.click(view.getByRole("button", { name: "Configure" }));
  expect(view.getByRole("dialog", { name: "Configuration" })).toBeTruthy();
  const editor = view.getByRole("textbox", { name: "Configuration text" });
  fireEvent.change(editor, { target: { value: "edited configuration" } });
  fireEvent.click(view.getByRole("button", { name: "Close dialog" }));
  expect(view.queryByRole("dialog")).toBeNull();
  fireEvent.click(view.getByRole("button", { name: "Configure" }));
  expect(view.getByRole("textbox", { name: "Configuration text" })).toBe(
    editor,
  );
  expect((editor as HTMLInputElement).value).toBe("edited configuration");
});
