import {
  useState,
  type ButtonHTMLAttributes,
  type HTMLAttributes,
  type ReactNode,
} from "react";
import type {
  FileSelectCustomEvent,
  CheckToggleEvent,
  FileSelectEvent,
  SelectItem,
} from "../types";

export type CommonProps = HTMLAttributes<HTMLElement> & {
  theme?: "dark" | "default";
  srLabel?: string;
};
type ButtonProps = ButtonHTMLAttributes<HTMLButtonElement> & {
  theme?: string;
  srLabel?: string;
  text?: string;
  level?: string;
  size?: string;
  isCircular?: boolean;
  leadingIcon?: string;
};

export function Button({
  children,
  text,
  srLabel,
  level = "secondary",
  size,
  isCircular,
  theme,
  leadingIcon,
  className = "",
  ...props
}: ButtonProps) {
  return (
    <button
      {...props}
      type={props.type ?? "button"}
      aria-label={srLabel ?? props["aria-label"]}
      className={`open-button ${className}`}
      data-level={level}
      data-size={size}
      data-circular={isCircular || undefined}
      data-theme={theme}
      data-leading-icon={leadingIcon}
    >
      {children ?? text}
    </button>
  );
}

type SelectProps = Omit<CommonProps, "onChange"> & {
  items: SelectItem[];
  selected?: string;
  size?: string;
  level?: string;
  selectChangeHandler?: (event: { value: string }) => void;
};
export function Select({
  items,
  selected,
  selectChangeHandler,
  srLabel,
  className = "",
  size,
  level,
  theme,
  ...props
}: SelectProps) {
  return (
    <select
      {...props}
      className={`open-select ${className}`}
      aria-label={srLabel}
      value={selected}
      data-size={size}
      data-level={level}
      data-theme={theme}
      onChange={(event) =>
        selectChangeHandler?.({ value: event.currentTarget.value })
      }
    >
      {items.map((item) => (
        <option key={item.value} value={item.value} disabled={item.disabled}>
          {item.text}
        </option>
      ))}
    </select>
  );
}

type CheckboxProps = CommonProps & {
  checked?: boolean;
  label?: string;
  name?: string;
  disabled?: boolean;
  checkToggleHandler?: (event: CheckToggleEvent) => void;
};
export function Checkbox({
  checked,
  label,
  name,
  disabled,
  checkToggleHandler,
  srLabel,
  className = "",
  theme,
  ...props
}: CheckboxProps) {
  return (
    <label
      {...props}
      className={`open-checkbox ${className}`}
      data-theme={theme}
    >
      <input
        type="checkbox"
        checked={checked ?? false}
        name={name}
        disabled={disabled}
        aria-label={srLabel}
        onChange={(event) =>
          checkToggleHandler?.({
            evt: event.nativeEvent,
            checked: event.currentTarget.checked,
          })
        }
      />
      {label && <span>{label}</span>}
    </label>
  );
}

type FileProps = CommonProps & {
  accept?: string;
  multiple?: boolean;
  onFileSelect?: (event: FileSelectCustomEvent<FileSelectEvent>) => void;
};
export function FileSelect({
  accept,
  multiple,
  onFileSelect,
  srLabel = "Upload file",
  className = "",
  theme,
  ...props
}: FileProps) {
  const [name, setName] = useState("");
  return (
    <div
      {...props}
      className={`open-file-select ${className}`}
      data-theme={theme}
    >
      <label>
        <span className="open-visually-hidden">{srLabel}</span>
        <input
          type="file"
          accept={accept}
          multiple={multiple}
          onClick={(event) => {
            event.currentTarget.value = "";
          }}
          onChange={(event) => {
            const files = event.currentTarget.files;
            if (!files?.length) return;
            setName(
              Array.from(files)
                .map((file) => file.name)
                .join(", "),
            );
            onFileSelect?.({ detail: { files } });
          }}
        />
      </label>
      {name && (
        <span className="open-file-name" title={name}>
          {name}
        </span>
      )}
    </div>
  );
}

type AlertProps = CommonProps & {
  visible?: boolean;
  level?: string;
  hasCloseButton?: boolean;
  isImportant?: boolean;
  visibleChangeHandler?: (event: { visible: boolean }) => void;
};
export function Alert({
  visible = true,
  level,
  hasCloseButton,
  isImportant,
  visibleChangeHandler,
  children,
  className = "",
  theme,
  srLabel,
  ...props
}: AlertProps) {
  return (
    <div
      {...props}
      hidden={!visible}
      role={isImportant ? "alert" : "status"}
      aria-label={srLabel}
      className={`open-alert ${className}`}
      data-level={level}
      data-theme={theme}
    >
      <div>{children}</div>
      {hasCloseButton && (
        <button
          type="button"
          aria-label="Dismiss notification"
          onClick={() => visibleChangeHandler?.({ visible: false })}
        >
          ×
        </button>
      )}
    </div>
  );
}

export function Loader() {
  return (
    <span className="open-loader" role="status">
      <span aria-hidden="true">◌</span>
      <span className="open-visually-hidden">Loading</span>
    </span>
  );
}

export function Progress({
  value,
  max,
  srLabel,
}: {
  value: number;
  max: number;
  srLabel?: string;
}) {
  return (
    <progress
      className="open-progress"
      value={value}
      max={max || 1}
      aria-label={srLabel ?? "Progress"}
    />
  );
}

export function Masthead({ children, className = "" }: CommonProps) {
  return <div className={`open-masthead ${className}`}>{children}</div>;
}
export function Breadcrumbs({
  children,
  srLabel = "Breadcrumbs",
  className = "",
}: CommonProps) {
  return (
    <nav aria-label={srLabel} className={`open-breadcrumbs ${className}`}>
      {children}
    </nav>
  );
}
export function Breadcrumb({
  children,
  link,
  current,
}: {
  children?: ReactNode;
  link?: string;
  current?: boolean;
  slot?: string;
}) {
  return current ? (
    <span aria-current="page">{children}</span>
  ) : (
    <a href={link}>{children}</a>
  );
}
