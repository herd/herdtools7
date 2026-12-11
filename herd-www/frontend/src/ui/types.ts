import type { CSSProperties, ReactNode } from "react";

// Shared component data contracts, independent of the UI implementation.
export type DropdownItem = {
  type?: "action";
  text: string;
  value: string | number;
  disabled?: boolean;
};
export type DropdownChangeEvent = { value: string | number };
export type SelectItem = {
  type?: "option";
  text: string;
  value: string;
  disabled?: boolean;
};
export type FileSelectEvent = { files?: FileList };
export type FileSelectCustomEvent<T> = { detail: T };
export type CheckToggleEvent = { evt: Event; checked: boolean };
export type TabSelectEvent = { id: string };
export type TabCloseEvent = { id: string };
export type HorizontalTab = {
  id: string;
  label: string;
  dismissible?: boolean;
  icon?: string;
  attributes?: { style?: CSSProperties };
};
export type DropdownProps = {
  data: DropdownItem[];
  dropdownChangeHandler?: (event: DropdownChangeEvent) => void;
  children?: ReactNode;
  trigger?: ReactNode;
  className?: string;
  theme?: "dark" | "default";
  size?: "small" | "medium" | "default";
  level?: "primary" | "secondary" | "tertiary";
  srLabel?: string;
  "data-testid"?: string;
};
