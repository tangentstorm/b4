import { defineConfig } from 'vite';
import path from 'path';
import { fileURLToPath } from 'url';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const b4js = (name: string) => path.resolve(__dirname, '../imp/js', name);

// The VM package lives in imp/js and has no prebuilt dist/.
// Resolve it to its TypeScript sources in every mode.
// Keep this list in step with "paths" in tsconfig.json.
export default defineConfig({
  resolve: {
    alias: [
      { find: /^@tangentstorm\/b4\/repl$/,        replacement: b4js('b4-repl.mts') },
      { find: /^@tangentstorm\/b4\/mem-browser$/, replacement: b4js('b4-mem-browser.mts') },
      { find: /^@tangentstorm\/b4$/,              replacement: b4js('b4.mts') },
    ],
  },
});
