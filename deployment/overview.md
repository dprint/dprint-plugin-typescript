Formats TypeScript and JavaScript code, including JSX, with all the JavaScript syntax that the TypeScript compiler supports.

Formats .ts, .tsx, .mts, .cts, .js, .jsx, .cjs, and .mjs files.

## Install and setup

In your project's directory with a dprint.json file, run:

```shellsession
dprint add typescript
```

This will update your config file to have an entry for the plugin. Then optionally specify a `"typescript"` property to add configuration:

```jsonc
{
  "typescript": {
    // typescript config goes here
  },
  "plugins": [
    "npm:@dprint/typescript@x.x.x"
  ]
}
```

## Ignoring files

Add an ignore file comment as the **first** comment in the file:

```ts
// dprint-ignore-file
```

## Ignore comments

Add an ignore comment before the code:

```ts
// dprint-ignore
const identity = [
    1, 0, 0,
    0, 1, 0,
    0, 0, 1,
];

// or even...

const identity = /* dprint-ignore */ [
    1, 0, 0,
    0, 1, 0,
    0, 0, 1,
];
```
