import { fireEvent, render, waitFor } from "@testing-library/react";
import { useState } from "react";
import { describe, expect, it, vi } from "vitest";
import {
  Button,
  Checkbox,
  Dropdown,
  FileSelect,
  HorizontalTabs,
  Select,
  Tooltip,
} from "..";

describe("open component contracts", () => {
  it.each([
    ["open-button", <Button className="caller-class">Run</Button>],
    ["open-select", <Select className="caller-class" items={[]} />],
    ["open-file-select", <FileSelect className="caller-class" />],
    ["open-tabs", <HorizontalTabs className="caller-class" data={[]} activeTab="" />],
    ["open-dropdown", <Dropdown className="caller-class" data={[]} />],
  ])("preserves the downstream %s hook and caller classes on the same host", (hook, component) => {
    const { container } = render(component);
    const host = container.firstElementChild;
    expect(host?.classList.contains(hook)).toBe(true);
    expect(host?.classList.contains("caller-class")).toBe(true);
  });

  it("passes a selection to the shared record handler", () => {
    const changed = vi.fn();
    const view = render(
      <Select
        items={[
          { text: "AArch64", value: "aarch64" },
          { text: "X86", value: "x86" },
        ]}
        selected="aarch64"
        srLabel="Architecture"
        selectChangeHandler={changed}
      />,
    );
    fireEvent.change(view.getByRole("combobox", { name: "Architecture" }), {
      target: { value: "x86" },
    });
    expect(changed).toHaveBeenCalledWith({ value: "x86" });
  });

  it("prevents disabled actions and supports text labels", () => {
    const clicked = vi.fn();
    const view = render(
      <Button text="Run simulation" disabled onClick={clicked} />,
    );
    fireEvent.click(view.getByRole("button", { name: "Run simulation" }));
    expect(clicked).not.toHaveBeenCalled();
  });

  it("sends the checked state used by forbidden tests and graph filters", () => {
    const changed = vi.fn();
    const view = render(
      <Checkbox
        checked={false}
        srLabel="Forbidden"
        checkToggleHandler={changed}
      />,
    );
    fireEvent.click(view.getByRole("checkbox", { name: "Forbidden" }));
    expect(changed).toHaveBeenCalledWith({
      checked: true,
      evt: expect.any(Event),
    });
  });

  it("passes uploaded files through the existing detail.files contract", () => {
    const uploaded = vi.fn();
    const view = render(
      <FileSelect accept=".litmus" onFileSelect={uploaded} />,
    );
    const file = new File(["AArch64 MP"], "MP.litmus");
    fireEvent.change(view.getByLabelText("Upload file"), {
      target: { files: [file] },
    });
    expect(uploaded.mock.calls[0][0].detail.files[0]).toBe(file);
    expect(view.getByText("MP.litmus")).toBeTruthy();
  });

  it("keeps editor panels mounted and preserves edits across keyboard tab switches", () => {
    function Tabs() {
      const [active, setActive] = useState("one");
      return (
        <HorizontalTabs
          activeTab={active}
          data={[
            { id: "one", label: "One" },
            { id: "two", label: "Two" },
          ]}
          tabSelectHandler={({ id }) => setActive(id)}
        >
          <div slot="content" data-id="one">
            <input aria-label="First editor" defaultValue="original" />
          </div>
          <div slot="content" data-id="two">
            <input aria-label="Second editor" />
          </div>
        </HorizontalTabs>
      );
    }
    const view = render(<Tabs />);
    const editor = view.getByRole("textbox", { name: "First editor" });
    fireEvent.change(editor, { target: { value: "edited" } });
    fireEvent.keyDown(view.getByRole("tab", { name: "One" }), {
      key: "ArrowRight",
    });
    expect(
      view.getByRole("tab", { name: "Two" }).getAttribute("aria-selected"),
    ).toBe("true");
    expect(view.queryByRole("textbox", { name: "First editor" })).toBeNull();
    fireEvent.keyDown(view.getByRole("tab", { name: "Two" }), { key: "Home" });
    expect(view.getByRole("textbox", { name: "First editor" })).toBe(editor);
    expect((editor as HTMLInputElement).value).toBe("edited");
  });

  it("only exposes close controls for dismissible tabs", () => {
    const close = vi.fn();
    const view = render(
      <HorizontalTabs
        activeTab="main"
        data={[
          { id: "main", label: "Main" },
          { id: "include.cat", label: "Include", dismissible: true },
        ]}
        tabCloseHandler={close}
      />,
    );
    expect(view.queryByRole("button", { name: "Close main" })).toBeNull();
    fireEvent.click(view.getByRole("button", { name: "Close include.cat" }));
    expect(close).toHaveBeenCalledWith({ id: "include.cat" });
  });

  it("supports a custom graph trigger, keyboard selection and returning focus", async () => {
    const changed = vi.fn();
    const view = render(
      <Dropdown
        data={[
          { text: "PNG", value: "png" },
          { text: "SVG", value: "svg" },
        ]}
        dropdownChangeHandler={changed}
        trigger={<Button srLabel="Download graph">↓</Button>}
      />,
    );
    const trigger = view.getByRole("button", { name: "Download graph" });
    fireEvent.keyDown(trigger, { key: "ArrowDown" });
    await waitFor(() =>
      expect(document.activeElement).toBe(
        view.getByRole("menuitem", { name: "PNG" }),
      ),
    );
    expect(trigger.getAttribute("aria-expanded")).toBe("true");
    fireEvent.keyDown(document.activeElement!, { key: "ArrowDown" });
    expect(document.activeElement).toBe(
      view.getByRole("menuitem", { name: "SVG" }),
    );
    fireEvent.click(document.activeElement!);
    expect(changed).toHaveBeenCalledWith({ value: "svg" });
    expect(view.queryByRole("menu")).toBeNull();
    expect(document.activeElement).toBe(trigger);
  });

  it("lets Escape dismiss a tooltip without closing its containing dialog", () => {
    const parentKey = vi.fn();
    const view = render(
      <div onKeyDown={parentKey}>
        <Tooltip text="Explanation" srLabel="Help" />
      </div>,
    );
    fireEvent.focus(view.getByRole("button", { name: "Help" }));
    expect(view.getByRole("tooltip").textContent).toBe("Explanation");
    fireEvent.keyDown(view.getByRole("button", { name: "Help" }), {
      key: "Escape",
    });
    expect(view.queryByRole("tooltip")).toBeNull();
    expect(parentKey).not.toHaveBeenCalled();
  });
});
