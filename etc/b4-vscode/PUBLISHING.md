# Publish the extension

Only the owner of the Marketplace publisher can do this.

## Set up (one time)

1. Create a publisher at <https://marketplace.visualstudio.com/manage>.
   Its ID must be the same as `publisher` in `package.json` (`tangentstorm`).
   If your ID is different, change `package.json` and the install command in
   `README.md`.
2. Create an Azure DevOps personal access token. Select "All accessible
   organizations" and the scope "Marketplace: Manage".
3. Save the token as the repository secret `VSCE_PAT`.

## Publish a version

1. Increase `version` in `package.json` and merge the change into `main`.
   The Marketplace refuses a version that it already has.
2. On GitHub, open Actions, select "Publish VS Code extension", and run it on
   `main`.

## Build and publish by hand

Use Node 22 or later. Run these commands in this directory:

```
npm test
npx @vscode/vsce@3.9.2 package --out b4-syntax.vsix
code --install-extension b4-syntax.vsix
VSCE_PAT=... npx @vscode/vsce@3.9.2 publish --packagePath b4-syntax.vsix
```

The last command publishes the extension. Do the other commands first.
