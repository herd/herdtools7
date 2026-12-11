import {
  Children,
  cloneElement,
  isValidElement,
  useId,
  useRef,
  type HTMLAttributes,
} from "react";
import type { HorizontalTab, TabCloseEvent, TabSelectEvent } from "../types";
import type { CommonProps } from "./controls";

type Props = CommonProps & {
  data: HorizontalTab[];
  activeTab: string;
  tabSelectHandler?: (event: TabSelectEvent) => void;
  tabCloseHandler?: (event: TabCloseEvent) => void;
};

export function HorizontalTabs({
  data,
  activeTab,
  tabSelectHandler,
  tabCloseHandler,
  children,
  className = "",
  srLabel = "Open files",
}: Props) {
  const id = useId();
  const list = useRef<HTMLDivElement>(null);
  function select(index: number) {
    tabSelectHandler?.({ id: data[index].id });
    list.current
      ?.querySelectorAll<HTMLButtonElement>('[role="tab"]')
      [index]?.focus();
  }
  return (
    <div className={`open-tabs ${className}`}>
      <div
        ref={list}
        className="open-tabs-list"
        role="tablist"
        aria-label={srLabel}
      >
        {data.map((tab, index) => (
          <div
            key={tab.id}
            className="open-tab"
            data-active={tab.id === activeTab}
          >
            <button
              type="button"
              role="tab"
              id={`${id}-tab-${index}`}
              aria-controls={`${id}-panel-${index}`}
              aria-selected={tab.id === activeTab}
              tabIndex={tab.id === activeTab ? 0 : -1}
              style={tab.attributes?.style}
              onClick={() => select(index)}
              onKeyDown={(event) => {
                const next =
                  event.key === "ArrowRight"
                    ? (index + 1) % data.length
                    : event.key === "ArrowLeft"
                      ? (index + data.length - 1) % data.length
                      : event.key === "Home"
                        ? 0
                        : event.key === "End"
                          ? data.length - 1
                          : undefined;
                if (next !== undefined) {
                  event.preventDefault();
                  select(next);
                }
              }}
            >
              {tab.icon && <span className={tab.icon} aria-hidden="true" />}{" "}
              {tab.label}
            </button>
            {tab.dismissible && (
              <button
                type="button"
                className="open-tab-close"
                aria-label={`Close ${tab.id}`}
                onClick={() => {
                  tabCloseHandler?.({ id: tab.id });
                  requestAnimationFrame(() =>
                    list.current
                      ?.querySelector<HTMLButtonElement>(
                        '[aria-selected="true"]',
                      )
                      ?.focus(),
                  );
                }}
              >
                ×
              </button>
            )}
          </div>
        ))}
      </div>
      {Children.map(children, (child) => {
        if (
          !isValidElement<
            HTMLAttributes<HTMLDivElement> & { "data-id"?: string }
          >(child)
        )
          return child;
        const index = data.findIndex(
          (tab) => tab.id === child.props["data-id"],
        );
        return cloneElement(child, {
          hidden: child.props["data-id"] !== activeTab,
          role: "tabpanel",
          id: `${id}-panel-${index}`,
          "aria-labelledby": `${id}-tab-${index}`,
        });
      })}
    </div>
  );
}
