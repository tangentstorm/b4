# B4 Syntax Highlighting

This extension colors B4 assembly (`.b4a`) files in VS Code.

[B4](https://github.com/tangentstorm/b4) is a small forth-like virtual machine.
`b4a` is its assembly language.

## Install

1. Open the Extensions view (`Ctrl+Shift+X`, or `Cmd+Shift+X` on macOS).
2. Search for "B4 Syntax Highlighting".
3. Click **Install**.

Or run this command:

```
code --install-extension tangentstorm.b4-syntax
```

## Use

Open a file with the `.b4a` extension. The colors apply automatically.

The extension also includes a dark color theme for B4 code. To use it, run **Preferences: Color Theme** from the Command Palette
and select **B4 Dark**.

## What it highlights

| Syntax | Example |
|--------|---------|
| Comments | `# add two numbers` |
| Opcodes | `ad` `sw` `du` `rt` |
| Labels | `:main` |
| Register operations | `@A` `!A` `+A` `^A` |
| Hex numbers | `01` `FF` `1234` |
| Character literals | `'a` |
| Names without a call | `` `name `` |
| Macros | `.f` `.n` |
| Strings | `"text"` `."counted text"` |

The Toggle Line Comment command uses `#`. Lines with `#region` and `#endregion`
mark a section that you can fold.

## Learn B4

- [Opcodes](https://github.com/tangentstorm/b4/blob/main/doc/opcodes.org)
- [Registers](https://github.com/tangentstorm/b4/blob/main/doc/registers.org)
- [A large example: bios.b4a](https://github.com/tangentstorm/b4/blob/main/b4a/bios.b4a)

## Report a problem

Open an issue at <https://github.com/tangentstorm/b4/issues>.

## License

MIT
