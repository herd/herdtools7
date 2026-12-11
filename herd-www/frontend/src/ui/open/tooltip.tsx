import { useId, useState } from "react";
import type { CommonProps } from "./controls";

export function Tooltip({
  text,
  srLabel,
  contentWidth = "280px",
  className = "",
  openOnHover = true,
  alignment,
  position,
  iconVariant,
}: CommonProps & {
  text: string;
  contentWidth?: string;
  openOnHover?: boolean;
  alignment?: string;
  position?: string;
  iconVariant?: string;
}) {
  const [open, setOpen] = useState(false);
  const id = useId();
  return (
    <span
      className={`open-tooltip ${className}`}
      data-alignment={alignment}
      data-position={position}
      data-icon-variant={iconVariant}
      onMouseEnter={() => {
        if (openOnHover) setOpen(true);
      }}
      onMouseLeave={(event) => {
        if (!event.currentTarget.contains(document.activeElement))
          setOpen(false);
      }}
      onFocus={() => setOpen(true)}
      onBlur={() => setOpen(false)}
      onKeyDown={(event) => {
        if (event.key === "Escape") {
          setOpen(false);
          event.stopPropagation();
        }
      }}
    >
      <button
        className="open-tooltip-trigger"
        type="button"
        aria-label={srLabel}
        aria-describedby={open ? id : undefined}
        onClick={() => setOpen(true)}
      >
        ?
      </button>
      <span
        id={id}
        role="tooltip"
        hidden={!open}
        style={{ width: contentWidth }}
      >
        {text}
      </span>
    </span>
  );
}
