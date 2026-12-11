export type onTabClose = (id: string) => void;

export type openFiles = {[fileName: string]: {
  content: string,
  modified: boolean,
  loading: boolean,
  error?: string,
  modifiedFromOriginal: boolean,
  readOnly: boolean
}};
