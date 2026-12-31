import { act, fireEvent, render, waitFor } from "@testing-library/react";
import { afterEach, expect, it, vi } from "vitest";
import { ThemeProvider } from "../../../providers/theme";
import { Disclaimer, Footer, Header, initializeTheme, Navigation } from "..";

vi.mock("@monaco-editor/react", () => ({ useMonaco: () => null }));

afterEach(() => {
  document.cookie = "themeToken=; Max-Age=0; path=/";
  document.documentElement.removeAttribute("theme");
});

it.each([
  ["light", "light"],
  ["dark", "dark"],
  ["unknown", "dark"],
  ["", "dark"],
])(
  "initializes the public theme from saved preference %j",
  (saved, expected) => {
    if (saved) document.cookie = `themeToken=${saved}; path=/`;
    initializeTheme();
    expect(document.documentElement.getAttribute("theme")).toBe(expected);
  },
);

it("renders the generic shell and switches the shared document theme", async () => {
  document.documentElement.setAttribute("theme", "dark");
  const view = render(
    <ThemeProvider>
      <Navigation />
      <Header />
      <Disclaimer />
      <Footer />
    </ThemeProvider>,
  );
  expect(view.getByRole("heading", { level: 1 }).textContent).toBe(
    "herd7 consistency model simulator",
  );
  expect(view.container.textContent).not.toContain("Arm");
  expect(
    view.container.querySelector(
      "arm-top-navigation, arm-footer-navigation, script",
    ),
  ).toBeNull();
  for (const link of view.container.querySelectorAll("a"))
    expect(link.href).not.toContain("arm.com");
  await act(async () => {
    fireEvent.click(view.getByRole("button", { name: "Switch to light theme" }));
    await Promise.resolve();
  });
  await waitFor(() =>
    expect(
      view.getByRole("button", { name: "Switch to dark theme" }),
    ).toBeTruthy(),
  );
  expect(document.documentElement.getAttribute("theme")).toBe("light");
  expect(document.cookie).toContain("themeToken=light");
});
