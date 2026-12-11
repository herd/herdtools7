import {
  cloneElement,
  isValidElement,
  useEffect,
  useId,
  useRef,
  useState,
  type HTMLAttributes,
} from "react";
import type { DropdownProps } from "../types";
import { Button } from "./controls";

export function Dropdown({
  data,
  dropdownChangeHandler,
  trigger,
  children,
  srLabel,
  className = "",
  theme,
  size,
  level,
  ...props
}: DropdownProps) {
  const [open, setOpen] = useState(false);
  const root = useRef<HTMLDivElement>(null);
  const menu = useRef<HTMLDivElement>(null);
  const id = useId();
  const triggerProps = {
    "aria-haspopup": "menu" as const,
    "aria-expanded": open,
    "aria-controls": id,
  };
  const close = (restoreFocus = false) => {
    setOpen(false);
    if (restoreFocus)
      root.current?.querySelector<HTMLButtonElement>("button")?.focus();
  };
  useEffect(() => {
    if (!open) return;
    menu.current
      ?.querySelector<HTMLButtonElement>("button:not(:disabled)")
      ?.focus();
    const outside = (event: MouseEvent) => {
      if (event.target instanceof Node && !root.current?.contains(event.target))
        setOpen(false);
    };
    document.addEventListener("mousedown", outside);
    return () => document.removeEventListener("mousedown", outside);
  }, [open]);
  return (
    <div
      {...props}
      ref={root}
      className={`open-dropdown ${className}`}
      onBlur={(event) => {
        if (!event.currentTarget.contains(event.relatedTarget)) close();
      }}
      onKeyDown={(event) => {
        if (event.key === "Escape") {
          event.preventDefault();
          event.stopPropagation();
          close(true);
        }
      }}
    >
      <span
        onClick={() => setOpen((current) => !current)}
        onKeyDown={(event) => {
          if (event.key === "ArrowDown") {
            event.preventDefault();
            setOpen(true);
          }
        }}
      >
        {isValidElement<HTMLAttributes<HTMLElement>>(trigger) ? (
          cloneElement(trigger, triggerProps)
        ) : (
          <Button
            theme={theme}
            size={size}
            level={level}
            srLabel={srLabel}
            aria-haspopup="menu"
            aria-expanded={open}
            aria-controls={id}
          >
            {children} <span aria-hidden="true">▾</span>
          </Button>
        )}
      </span>
      <div
        ref={menu}
        id={id}
        role="menu"
        aria-label={srLabel ?? "File actions"}
        hidden={!open}
        className="open-dropdown-menu"
        onKeyDown={(event) => {
          const items = Array.from(
            menu.current?.querySelectorAll<HTMLButtonElement>(
              "button:not(:disabled)",
            ) ?? [],
          );
          const current = items.indexOf(
            document.activeElement as HTMLButtonElement,
          );
          const next =
            event.key === "ArrowDown"
              ? (current + 1) % items.length
              : event.key === "ArrowUp"
                ? (current + items.length - 1) % items.length
                : event.key === "Home"
                  ? 0
                  : event.key === "End"
                    ? items.length - 1
                    : undefined;
          if (next !== undefined) {
            event.preventDefault();
            items[next]?.focus();
          }
        }}
      >
        {data.map((item) => (
          <button
            type="button"
            role="menuitem"
            tabIndex={-1}
            key={item.value}
            disabled={item.disabled}
            onClick={() => {
              dropdownChangeHandler?.({ value: item.value });
              close(true);
            }}
          >
            {item.text}
          </button>
        ))}
      </div>
    </div>
  );
}
