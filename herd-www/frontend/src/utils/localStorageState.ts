import { SetStateAction, useState } from "react";
import { LocalStorage } from "./localstorage";

export function useLocalStorageState<T>(defaultValue: T, key: string): [T, React.Dispatch<SetStateAction<T>>]{
  const [state, updateState] = useState<T>(LocalStorage.getItem(key) ? JSON.parse(LocalStorage.getItem(key)!) : defaultValue);

  const updateLocalStorageState= (value: SetStateAction<T>) => {
    updateState((prevState: T) => {
      let newValue = value as T;
      if (typeof(value) === "function") {
        newValue = (value as ((prevState: T) => T))(prevState);
      }

      LocalStorage.setItem(key, JSON.stringify(newValue));

      return newValue;
    })
  }

  return [state, updateLocalStorageState as React.Dispatch<SetStateAction<T>>];
}
