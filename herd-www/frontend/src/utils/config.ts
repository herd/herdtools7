export default function getConfig(variable: string) {
  // eslint-disable-next-line @typescript-eslint/no-explicit-any
  const { __INITIAL_STATE__ = {} } = window as any;
  return __INITIAL_STATE__[variable] || import.meta.env[variable];
}
