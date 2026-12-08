const fs = require("node:fs/promises");
const path = require("node:path");
const { chromium } = require("playwright");

const root = path.resolve(__dirname, "..");
const sizes = [16, 24, 32, 48, 64, 128, 256];

async function render() {
  const mark = await fs.readFile(path.join(root, "www", "studio-app.svg"), "utf8");
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ deviceScaleFactor: 1 });
    await page.setContent(
      "<style>html,body{margin:0;overflow:hidden}svg{display:block;width:100%;height:100vh}</style>" + mark
    );
    const layers = [];
    for (const size of sizes) {
      await page.setViewportSize({ width: size, height: size });
      layers.push(await page.screenshot({ omitBackground: true }));
    }

    const header = Buffer.alloc(6 + sizes.length * 16);
    header.writeUInt16LE(1, 2);
    header.writeUInt16LE(sizes.length, 4);
    let offset = header.length;
    sizes.forEach((size, index) => {
      const entry = 6 + 16 * index;
      header[entry] = header[entry + 1] = size === 256 ? 0 : size;
      header.writeUInt16LE(1, entry + 4);
      header.writeUInt16LE(32, entry + 6);
      header.writeUInt32LE(layers[index].length, entry + 8);
      header.writeUInt32LE(offset, entry + 12);
      offset += layers[index].length;
    });
    await fs.writeFile(path.join(root, "assets", "JSDMStudio.ico"), Buffer.concat([header, ...layers]));
    await fs.writeFile(path.join(root, "assets", "JSDMStudio_logo.png"), layers.at(-1));
  } finally {
    await browser.close();
  }
}

render().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
