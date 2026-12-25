import {languages, editor} from "monaco-editor"

export const catLanguage: languages.IMonarchLanguage = {
  keywords: [
    "fun", "let", "rec", "match", "with", "end", "instructions", "as",
    "enum", "procedure", "call", "show", "unshow", "forall", "include",
    "if variant", "else", "irreflexive", "flag", "acyclic", "empty", "and"
  ],
  operators: [
    "&", "|", ";", "++", "\\", "*", "^-1"
  ],
  symbols: /([=><!~?:&|+*\/\^%]|\^\-1)+/,
  brackets: [
    { open: '{', close: '}', token: 'bracket.curly' },
    { open: '[', close: ']', token: 'bracket.bracket' },
    { open: '(', close: ')', token: 'bracket.parenthesis' }
  ],
  tokenizer: {
    root: [
      [/[a-z_$][\w\-_$]*/, {
        cases: {
          "@keywords": "keyword",
          "@default": "identifier"
        }
      }],
      [/[A-Z][\w\-_$]*/, "type.identifier"],
      {include: '@whitespace'},
      [/[()\[\]]/, '@brackets'],
      [/"/, 'string', "@string"],
      [/@symbols/, {
        cases: {
          '@operators': 'delimiter',
          '@default': ''
        }
      }],
    ],
    whitespace: [
      [/[ \t\r\n]+/, ''],
      [/\(\*/, 'comment', '@comment']
    ],
    comment: [
      [/[^*]+/, 'comment'],
      [/\*\)/, 'comment', '@pop'],
      [/[*]/, 'comment']
    ],
    string: [
      [/"/, 'string', '@pop'],
      [/./, 'string']
    ]
  },
}

export class CatLinkProvider implements languages.LinkProvider {
  constructor() {
    if (CatLinkProvider.instance) {
      console.error("[CatLinkProvider] more than one instance");
    }
    CatLinkProvider.instance = this;
  }

  static instance: CatLinkProvider|undefined = undefined;

  linkOpener: (url: string) => void = () => undefined;

  static setLinkOpener(opener: (url: string) => void) {
    CatLinkProvider.instance!.linkOpener = opener;
  }

  public provideLinks(model: editor.ITextModel): languages.ProviderResult<languages.ILinksList> {
    const matches = model.findMatches("include \"(.+\\.cat)\"", false, true, true, " ", true);

    return {
      links: matches.filter((m) => m.matches?.length == 2).map((m) => ({
        range: {...m.range, startColumn: m.range.startColumn + "include ".length},
        tooltip: m.matches![1]
      }))
    }
  }

  public resolveLink(link: languages.ILink) {
    const fileName = link.tooltip;
    if (!fileName) {
      return link;
    }
    this.linkOpener(fileName);
    return link;
  }
}
