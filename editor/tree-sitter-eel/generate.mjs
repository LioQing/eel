import { execSync } from "node:child_process";
import { copyFileSync } from "node:fs";

const root = new URL(".", import.meta.url);
execSync("npx -y tree-sitter-cli@0.25.10 generate --abi 14", { cwd: root, stdio: "inherit" });

// Zed loads queries only from its extension's language directory.
copyFileSync(
    new URL("queries/eel/highlights.scm", root),
    new URL("../zed/languages/eel/highlights.scm", root),
);
