<h2 align="center">
<img src="https://raw.githubusercontent.com/janekx21/owl-ms-language-server/refs/heads/main/img/icon.png" height="128"><br>Owl Mancherster Syntax Language Server</h2>
<p align="center"><strong>Owl 2 Mancherster Syntax language server support for Visual Studio Code</strong></p>

[<img alt="github" src="https://img.shields.io/github/commit-activity/w/janekx21/owl-ms-language-server?style=for-the-badge&labelColor=555555&logo=github" height="20">](https://github.com/janekx21/owl-ms-language-server)
[<img alt="crates.io" src="https://img.shields.io/crates/v/owl-ms-language-server.svg?style=for-the-badge&color=fc8d62&logo=rust" height="20">](https://crates.io/crates/owl-ms-language-server)
[<img alt="crates.io" src="https://img.shields.io/open-vsx/dt/JanekWinkler/vscode-owl-ms?style=for-the-badge&color=179ff1" height="20">](https://open-vsx.org/extension/JanekWinkler/vscode-owl-ms)
[<img alt="crates.io" src="https://img.shields.io/visual-studio-marketplace/d/JanekWinkler.vscode-owl-ms?style=for-the-badge&color=da70d6" height="20">](https://marketplace.visualstudio.com/items?itemName=JanekWinkler.vscode-owl-ms)

<img src="https://raw.githubusercontent.com/janekx21/owl-ms-language-server/refs/heads/main/img/vscode_demo.gif">


An incremental analysis assistant for writing ontologies with the [OWL 2 Web Ontology Language | Manchester Syntax](https://www.w3.org/TR/owl2-manchester-syntax/).

The language server is stable and production ready.

## Features

| Feature                      | OWL Manchester Syntax (omn) | OWL Functional Syntax (ofn) | Turtle Syntax (ttl) | OWL XML (owx) | OWL RDF (rdf) |
|------------------------------|-----------------------------|-----------------------------|---------------------|---------------|---------------|
| Can be imported              | ✅                          | ✅                          | ✅                  | ✅            | ✅            |
| Syntax/Semantic Highlighting | ✅                          | ✅                          | ✅                  | ❌            | ❌            |
| Hover IRIs                   | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Hover Keywords               | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Formatting                   | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Inlay hints                  | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Goto Definition              | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Code Action: Missing IRI     | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Code Action: Create Prefix   | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Code Action: Create Label    | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Code Action: Keyword         | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Keyword Completions          | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| IRI Completions              | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Deprication Support          | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Document Symbols             | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Workspace Symbols            | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| References                   | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Start Rename                 | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Receive Rename               | ✅                          | ✅                          | ✅                  | ❌            | ❌            |
| Command: Shorten IRIs        | ✅                          | ❌                          | ❌                  | ❌            | ❌            |
| Tree-Sitter Support          | ✅                          | ✅                          | ✅                  | ❌            | ❌            |
| TextMate Grammar             | ✅                          | ❌                          | ❌                  | ❌            | ❌            |


## Structure of this repository

- [crates/owl-ms-language-server/](crates/owl-ms-language-server/) The Language Server
- [crates/tree-sitter-owl-ms/](crates/tree-sitter-owl-ms/) The Grammar written in tree-sitter
- [editors/code/](editors/code/) Visual Studio Code Extension

## Getting Started / Editor integration

The first thing you need to know is that in order to run a a language server you obviously need a text editor. Most source code editors support the language server protocol in some form or another. You can find a list of supported tools on [this website](https://microsoft.github.io/language-server-protocol/implementors/tools/) but I recommend [Visual Studio Code](https://code.visualstudio.com/) for beginners. The further instructions for each editor are listed below.

### [Visual Studio Code](https://code.visualstudio.com/)

![vscode install instructions](img/vscode_install.png)

Install the visual studio code plugin by (1) opening visual studio and navigating to view > extensions. (2) Search for "owl-ms" and your should find the "Owl Manchester Syntax" Plugin. (3) Click the "Install" button and wait. You can now use the plugin by opening a `*.omn` file or by running the command "Change Language Mode" and selecting "Owl Manchester Syntax".

- [Distributed via Open VSX Marketplace](https://open-vsx.org/extension/JanekWinkler/vscode-owl-ms)
- [Distributed via VisualStudio Marketplace](https://marketplace.visualstudio.com/items?itemName=JanekWinkler.vscode-owl-ms)

### [Helix Editor](https://helix-editor.com/)

Make sure the language server binary is installed (See Section [Installing the binary](#installing-the-binary)). Then add the language server, language and grammar to your `languages.toml`.

```toml
[language-server.owl-ms-language-server]
command = "owl-ms-language-server"

[[language]]
name = "manchester"
injection-regex = "owl-ms"
scope = "text.omn"
file-types = ["omn"]
roots = []
language-servers = ["owl-ms-language-server"] # you can use the absolut path to the binary if needed
comment-token = "//"
indent = { tab-width = 4, unit = "    " }
grammar = "owl-ms"
```

<!-- [[grammar]] -->
<!-- name = "owl-ms" -->
<!-- source = { git = "https://github.com/janekx21/tree-sitter-owl2-manchester-syntax", rev = "a55d6bdd3104cd64bfe7178395aa6a139b5632a9" } # replace rev with head of the repository -->

<!-- Then fetch and build the grammar. -->

<!-- ```bash -->
<!-- helix --grammar fetch -->
<!-- helix --grammar build -->
<!-- ``` -->

See the helix documentation page on [adding languages](https://docs.helix-editor.com/guides/adding_languages.html).

### Vim/Neovim with [coc.nvim](https://github.com/neoclide/coc.nvim)

Make sure the language server binary is installed (See Section [Installing the binary](#installing-the-binary)).

Merge this setting into your `coc-settings.json` (open with `:CocConfig`).

```json
{
  "languageserver": {
    "owl-ms": {
      "command": "owl-ms-language-server",
      "filetypes": ["omn"],
      "rootPatterns":  []
    }
  }
}
```
See [the example config for testing](https://github.com/oxalica/nil/blob/main/dev/vim-coc.nix).

### Installing the binary

> This is not needed for visual studio code.

To use the language server you have to first install it and then integrate it into you editor. This differs for each editor.
Make sure [cargo](https://doc.rust-lang.org/cargo/) (the rust package manager) is installed on your system.
Switch to nightly toolchain.
Then to install the owl-ms-language-server binary use cargo install.

```bash
rustup default nightly
sudo apt install build-essential # on windows you will need some cc linker
cargo install owl-ms-language-server
```

This installs the language server into Cargo's local set of installed binary crates(rust packages), likely located in `$HOME/.cargo`. Make sure your `PATH` variable contains `$HOME/.cargo/bin`.
Alternatively you can clone this repository and use `cargo build` instead. Using this approach you have to handle the created binary yourself.

To integrate the language server into an editor not listed above use the documentation of your editor. A list of supported tools can be found on
[this website](https://microsoft.github.io/language-server-protocol/implementors/tools/).

- Distributed via [crates.io](https://crates.io/crates/owl-ms-language-server)

## Configuration

This server contributes the following LSP settings (initialization options):

| Setting                | Type       | Description                                | Default   | Example        |
| ---------------------- | ---------- | ------------------------------------------ | --------- | -------------- |
| `omn.orderFrames`      | `bool`     | Enables ordering frames when formating     | `false`   | `true`         |
| `preferredLanguages`   | `string[]` | List of language tags to use for labels    | `[]`      | `["en", "de"]` |

Settings need a restart to be applied.

## FAQ

### Where can i find logs?
Logs can be found under `<tempdir>/owl-ms-lanugage-server.log`. On Windows `<tempdir>` is most likely `C:\Users\<username>\AppData\Local\Temp`, on Linux `/tmp` and on MacOS `/private/var/tmp`.

### Do renames work across all OWL file types like .owl or .xml?

No. Only .omn files are supported.

## Roadmap

- [x] Basic Grammar
- [x] Basic Language Server
- [x] VS Code plugin
- [x] making the LS more practical

## Contributing

Pull requests are welcome. For major changes, please open an issue first to discuss what you would like to change.

## Development

You cant checkout this repository and create a debug build using the following command.
```
cargo build
```

Configure your editor to use the created binary at `target/debug/owl-ms-language-server` or use the VS-Code run script.

To use the local language server with VS-Code either install the binary using `cargo install --path crates/owl-ms-language-server` or set the environment variable `_OWL_MS_LSP_SERVER_DEBUG` to the location of your owl-ms-language-server binary. Then with VS-Code open the `editor/code` folder and run the project (press F5). A second VS-Code editor should open that has the plugin installed and that uses the local language server installation.

You can generate a test coverage report with the following command. This requires that you install `tarpaulin`.

```
cargo tarpaulin --engine llvm --out html
```

And open it with `xdg-open tarpaulin-report.html`.

Or use the flake script that does both things for you.

```
tarpaulin-report
```

## License

All projects use the [Apache-2.0](https://choosealicense.com/licenses/apache-2.0/) License
