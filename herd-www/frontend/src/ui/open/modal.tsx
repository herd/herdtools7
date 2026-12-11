import { Children, isValidElement, useId, useRef } from "react";
import type { CommonProps } from "./controls";
import "../../components/modal.scss";

export function Modal({
  children,
  modalTitle,
  showCloseButton = true,
  className = "",
  theme,
  ...props
}: CommonProps & { modalTitle: string; showCloseButton?: boolean }) {
  const dialog = useRef<HTMLDialogElement>(null);
  const titleId = useId();
  const slots = Children.toArray(children);
  const isTrigger = (child: (typeof slots)[number]) =>
    isValidElement<{ slot?: string }>(child) && child.props.slot === "trigger";
  return (
    <div {...props} className={`open-modal ${className}`} data-theme={theme}>
      <div onClick={() => dialog.current?.showModal()}>
        {slots.filter(isTrigger)}
      </div>
      <dialog
        ref={dialog}
        aria-labelledby={titleId}
        onClick={(event) => {
          if (event.target !== dialog.current) return;
          const bounds = dialog.current.getBoundingClientRect();
          if (
            event.clientX < bounds.left ||
            event.clientX > bounds.right ||
            event.clientY < bounds.top ||
            event.clientY > bounds.bottom
          )
            dialog.current.close();
        }}
      >
        <div className="open-dialog-heading">
          <h2 id={titleId}>{modalTitle}</h2>
          {showCloseButton && (
            <button
              type="button"
              aria-label="Close dialog"
              onClick={() => dialog.current?.close()}
            >
              ×
            </button>
          )}
        </div>
        <div className="open-dialog-body">
          {slots.filter((child) => !isTrigger(child))}
        </div>
      </dialog>
    </div>
  );
}
