import globals from 'globals';
import { fileURLToPath } from "node:url";
import eslint from "@eslint/js";
import { fixupPluginRules } from "@eslint/compat";
import eslintConfigPrettier from "eslint-config-prettier";
import eslintInclusiveLanguage from "eslint-plugin-inclusive-language";
import tseslint from "typescript-eslint";

export default tseslint.config(
    eslint.configs.recommended,
    ...tseslint.configs.recommendedTypeChecked,
    {
        ignores: ["coverage/**", "dist/**", "public/**", "node_modules/**"],
    },
    {
        files: ["**/*.ts", "**/*.tsx"],
        languageOptions: {
            globals: {
                ...globals.browser,
                ...globals.node,
            },
            parserOptions: {
                project: ["./tsconfig.json", "./tsconfig.node.json", "./tsconfig.test.json"],
                tsconfigRootDir: fileURLToPath(new URL("../", import.meta.url)),
            },
        },
    },
    {
        files: ["config/**/*.mjs"],
        extends: [tseslint.configs.disableTypeChecked],
        languageOptions: { globals: globals.node },
    },
    {
        plugins: {
            'inclusive-language': fixupPluginRules(eslintInclusiveLanguage),
        }
    },
    {
        files: ["src/**/*.{ts,tsx}"],
        ignores: ["src/ui/**", "src/editions/**", "src/**/__tests__/**", "src/__mocks__/**"],
        rules: {
            "no-restricted-imports": ["error", { patterns: [{
                group: ["**/ui/open", "**/ui/open/**", "**/editions/open", "**/editions/open/**"],
                message: "Shared code must use @herd/ui, @herd/ui/styles or @herd/site so downstream builds can select their adapter.",
            }] }],
            "no-restricted-syntax": ["error",
                ...["Literal[value", "TemplateElement[value.raw"].map((node) => ({
                    selector: `JSXAttribute[name.name="className"] ${node}=/(^|\\s)open-(?!(button|select|dropdown|file-select|tabs|default-dropdown)(\\s|$))/]`,
                    message: "Shared JSX may use only documented open-* host hooks; native control internals belong in the UI adapter.",
                })),
            ],
        },
    },
    {
        files: ["**/*.ts", "**/*.tsx"],
        rules: {
            '@typescript-eslint/await-thenable': 'warn',
            '@typescript-eslint/no-explicit-any': 'warn',
            '@typescript-eslint/no-floating-promises': 'warn',
            '@typescript-eslint/no-misused-promises': 'warn',
            '@typescript-eslint/no-unnecessary-type-assertion': 'warn',
            '@typescript-eslint/no-unsafe-argument': 'warn',
            '@typescript-eslint/no-unsafe-assignment': 'warn',
            '@typescript-eslint/no-unsafe-call': 'warn',
            '@typescript-eslint/no-unsafe-member-access': 'warn',
            '@typescript-eslint/no-unsafe-return': 'warn',
            '@typescript-eslint/no-redundant-type-constituents': 'warn',
            '@typescript-eslint/prefer-promise-reject-errors': 'warn',
            '@typescript-eslint/require-await': 'warn',
            '@typescript-eslint/restrict-template-expressions': 'warn',
            'inclusive-language/use-inclusive-words': ['warn', './config/inclusive-words.json'],
            'indent': 'error',
            'no-useless-escape': 'warn',
        }
    },
    eslintConfigPrettier,
)
