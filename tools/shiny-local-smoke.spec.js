const { test, expect } = require("@playwright/test");
const { spawn, spawnSync } = require("child_process");
const { createHash } = require("crypto");
const fs = require("fs");
const http = require("http");
const net = require("net");
const path = require("path");

// Run with the action-cached Playwright installation:
// $env:NODE_PATH = (Resolve-Path '_wasm/action-sim/node/node_modules').Path
// & '_wasm/action-sim/node/node_modules/.bin/playwright.cmd' test \
//   tools/shiny-local-smoke.spec.js --workers=1

const repo = path.resolve(__dirname, "..");
const rPidFile = path.join(repo, "test-results", ".shiny-local-smoke-r.pid");
const filespecFixtureDir = path.join(
  repo, "test-results", ".shiny-local-smoke-filespec"
);
const particleRdsFixture = path.join(
  filespecFixtureDir, "particles_processed.rds"
);
const particleH5Fixture = path.join(filespecFixtureDir, "particle-regions.hdf5");
let port = Number(process.env.OPENSPECY_LOCAL_SMOKE_PORT || 0);
let app;
let stderr = "";

function findFreePort() {
  return new Promise((resolve, reject) => {
    const server = net.createServer();
    server.once("error", reject);
    server.listen(0, "127.0.0.1", () => {
      const address = server.address();
      server.close(() => resolve(address.port));
    });
  });
}

function waitForApp(timeout = 60000) {
  const started = Date.now();
  return new Promise((resolve, reject) => {
    const poll = () => {
      const request = http.get(`http://127.0.0.1:${port}`, (response) => {
        response.resume();
        if (response.statusCode === 200) return resolve();
        setTimeout(poll, 250);
      });
      request.setTimeout(5000, () => request.destroy());
      request.on("error", () => {
        if (Date.now() - started > timeout) {
          reject(new Error(`Local Shiny app did not become ready:\n${stderr}`));
        } else {
          setTimeout(poll, 250);
        }
      });
    };
    poll();
  });
}

function nonemptyTraces(page) {
  return page.locator("#MyPlotC").evaluate((plot) =>
    (plot.data || []).filter((trace) =>
      Array.isArray(trace.x) && Array.isArray(trace.y) &&
      trace.x.length > 100 && trace.y.length > 100
    ).map((trace) => ({
      name: trace.name,
      points: trace.x.length,
      dash: trace.line && trace.line.dash,
      color: trace.line && trace.line.color,
      opacity: trace.opacity,
    }))
  );
}

function canonicalJson(value) {
  if (Array.isArray(value)) {
    return `[${value.map(canonicalJson).join(",")}]`;
  }
  if (value !== null && typeof value === "object") {
    return `{${Object.keys(value).sort((a, b) => a.localeCompare(b)).map((key) =>
      `${JSON.stringify(key)}:${canonicalJson(value[key])}`
    ).join(",")}}`;
  }
  return JSON.stringify(value);
}

function specyproChecksum(payload) {
  const check = structuredClone(payload);
  delete check.source.payloadChecksum;
  return `sha256:${createHash("sha256").update(canonicalJson(check)).digest("hex")}`;
}

async function expectEnabledSwitchColors(page, inputId) {
  const input = page.locator(`#${inputId}`);
  await expect(input).toBeChecked();
  const readColors = () => input.evaluate((element) => {
    const state = element.parentElement.querySelector(".state");
    const label = state && state.querySelector("label");
    return {
      track: state ? getComputedStyle(state, "::before").backgroundColor : "",
      knob: label ? getComputedStyle(label, "::after").backgroundColor : "",
    };
  });
  await expect.poll(async () => {
    const track = rgbChannels((await readColors()).track);
    return track ? track[1] - Math.max(track[0], track[2]) : -1000;
  }).toBeGreaterThan(40);
  await expect.poll(async () => {
    const knob = rgbChannels((await readColors()).knob);
    return knob ? Math.min(...knob) : -1000;
  }).toBeGreaterThanOrEqual(245);
}

async function expectInformationalDetails(page) {
  const disclosures = page.locator("details.openspecy-info-details");
  expect(await disclosures.count()).toBeGreaterThanOrEqual(15);
  const results = await disclosures.evaluateAll((items) => items.map((item) => {
    item.open = true;
    const summary = item.querySelector("summary");
    const body = item.querySelector(".openspecy-info-details-body");
    const result = {
      summary: (summary?.textContent || "").trim(),
      body: (body?.textContent || "").trim(),
      open: item.open,
    };
    item.open = false;
    return result;
  }));
  expect(results.every((item) => item.open && item.summary && item.body.length >= 20))
    .toBe(true);
}

async function consumeDownload(
  page,
  { readyTimeout = 30000, eventTimeout = 30000 } = {}
) {
  const link = page.locator("#download_data");
  await expect(link).toBeVisible();
  await expect.poll(async () => link.getAttribute("href"), {
    timeout: readyTimeout,
  }).toMatch(/(?:^|\/)session\/[^/]+\/download\/download_data/);
  await expect(link).not.toHaveClass(/\bdisabled\b/, {
    timeout: readyTimeout,
  });
  const started = Date.now();
  const [download] = await Promise.all([
    page.waitForEvent("download", { timeout: eventTimeout }),
    link.click({ timeout: eventTimeout }),
  ]);
  const elapsed = Date.now() - started;
  expect(await download.failure()).toBeNull();
  const downloadPath = await download.path();
  expect(downloadPath).not.toBeNull();
  const content = fs.readFileSync(downloadPath);
  expect(content.length).toBeGreaterThan(20);
  return {
    content, elapsed, filename: download.suggestedFilename(), path: downloadPath,
  };
}

async function fetchDownload(link, { readyTimeout = 30000 } = {}) {
  await expect(link).toBeVisible();
  await expect.poll(async () => link.getAttribute("href"), {
    timeout: readyTimeout,
  }).toMatch(/(?:^|\/)session\/[^/]+\/download\/download_data/);
  await expect(link).not.toHaveClass(/\bdisabled\b/, {
    timeout: readyTimeout,
  });
  const started = Date.now();
  const response = await link.evaluate(async (element) => {
    const result = await fetch(element.href, { cache: "no-store" });
    return {
      status: result.status,
      contentType: result.headers.get("content-type") || "",
      disposition: result.headers.get("content-disposition") || "",
      content: await result.text(),
    };
  });
  return { ...response, elapsed: Date.now() - started };
}

async function expectBuilderItem(page, outputSelector, label) {
  await page.waitForFunction(({ selector, expected }) => {
    const output = document.querySelector(selector);
    const alert = document.querySelector(
      ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
    );
    return Boolean(alert || output?.textContent?.includes(expected));
  }, { selector: outputSelector, expected: label }, { timeout: 15000 });
  const alert = page.locator(
    ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
  );
  if (await alert.isVisible()) {
    throw new Error(`Failed to add ${label}: ${(await alert.innerText()).trim()}`);
  }
  await expect(page.locator(outputSelector)).toContainText(label);
}

async function dismissVisibleAlert(page) {
  const alert = page.locator(
    ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
  );
  if (!await alert.isVisible()) return false;
  const alertText = (await alert.innerText()).trim();
  const expectedNonfatalAlert = /Best practice not followed!|No regions passing threshold|No or all regions passing threshold/i;
  if (!expectedNonfatalAlert.test(alertText)) {
    throw new Error(`Unexpected alert while exercising the app: ${alertText}`);
  }
  const confirm = alert.locator(
    "button.swal2-confirm, button.confirm, button:has-text('OK')"
  ).first();
  if (await confirm.count()) {
    await confirm.click({ force: true });
  } else {
    await page.keyboard.press("Escape");
  }
  await page.waitForTimeout(100);
  return true;
}

async function dismissQueuedAlerts(page) {
  let quietChecks = 0;
  for (let attempt = 0; attempt < 16 && quietChecks < 4; attempt += 1) {
    await page.waitForTimeout(200);
    if (await dismissVisibleAlert(page)) {
      quietChecks = 0;
    } else {
      quietChecks += 1;
    }
  }
}

async function clickPastQueuedAlerts(page, locator) {
  let lastError;
  for (let attempt = 0; attempt < 6; attempt += 1) {
    await dismissQueuedAlerts(page);
    try {
      await locator.click({ timeout: 2500 });
      return;
    } catch (error) {
      lastError = error;
      const alert = page.locator(
        ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
      );
      if (!await alert.isVisible()) throw error;
    }
  }
  throw lastError;
}

async function selectizeOption(page, id, value) {
  const select = page.locator(`#${id}`);
  if (await select.inputValue() === value) return;
  const control = page.locator(`#${id} + .selectize-control`);
  await control.locator(".selectize-input").click({ timeout: 10000 });
  if (await select.inputValue() === value) return;
  await control.locator(
    `.selectize-dropdown-content [data-value="${value}"]`
  ).click({ timeout: 10000 });
  await expect(select).toHaveValue(value);
}

async function pickerOption(page, id, value) {
  const select = page.locator(`#${id}`);
  await select.evaluate((element, next) => {
    const picker = window.jQuery ? window.jQuery(element) : null;
    if (picker && typeof picker.selectpicker === "function") {
      picker.selectpicker("val", next);
      picker.trigger("change");
      return;
    }
    element.value = next;
    element.dispatchEvent(new Event("change", { bubbles: true }));
  }, value);
  await expect(select).toHaveValue(value);
}

async function waitForStableSelectizeGeneration(
  select,
  requiredOption,
  { timeout = 120000, stableFor = 2000 } = {}
) {
  await expect.poll(async () => select.evaluate((element, expected) => {
    const options = Object.keys(
      element.selectize ? element.selectize.options : {}
    );
    if (!options.includes(expected)) return -1;
    const signature = options.join("\u001f");
    const now = performance.now();
    const previous = window.__openspecyLocalDownloadGeneration;
    if (!previous || previous.node !== element ||
        previous.signature !== signature) {
      window.__openspecyLocalDownloadGeneration = {
        node: element,
        signature,
        since: now,
      };
      return 0;
    }
    return now - previous.since;
  }, requiredOption), { timeout }).toBeGreaterThanOrEqual(stableFor);
}

async function expectCardCollapsed(card, collapsed = true) {
  await expect(card).toBeVisible();
  await expect(card).not.toHaveClass(/collapsing-card/, { timeout: 10000 });
  if (collapsed) {
    await expect(card).toHaveClass(/collapsed-card/);
    await expect(card.locator(":scope > .card-body")).toBeHidden();
  } else {
    await expect(card).not.toHaveClass(/collapsed-card/);
    await expect(card.locator(":scope > .card-body")).toBeVisible();
  }
}

async function toggleCard(card) {
  const toggle = card.locator(
    ':scope > .card-header [data-card-widget="collapse"]'
  );
  await expect(toggle).toBeVisible();
  await toggle.click({ timeout: 10000 });
}

async function expectClientBusyOverlay(page, selector, action, requireOverlay = true) {
  await page.evaluate((buttonSelector) => {
    const blocker = (event) => {
      const target = event.target?.closest?.(buttonSelector);
      if (!target) return;
      event.preventDefault();
      event.stopImmediatePropagation();
    };
    window.__openspecyBusyBlocker = blocker;
    document.addEventListener("click", blocker, true);
  }, selector);
  await page.locator(selector).click();
  await expect(page.locator("html")).toHaveAttribute(
    "data-openspecy-busy-action", action, { timeout: 500 }
  );
  await expect(page.locator(selector)).toHaveAttribute("aria-busy", "true");
  if (requireOverlay) {
    await page.waitForTimeout(900);
    await expect(page.locator("#openspecy_busy_overlay")).toBeVisible({
      timeout: 3000,
    });
    await expect(page.locator("#openspecy_busy_overlay")).toHaveAttribute(
      "aria-hidden", "false"
    );
  }
  await page.evaluate(() => {
    document.removeEventListener("click", window.__openspecyBusyBlocker, true);
    delete window.__openspecyBusyBlocker;
  });
  await page.reload({ waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
}

async function expectLocalPicker(page) {
  const picker = page.locator("#local_native_files, #local_files");
  await expect(picker).toHaveCount(1, { timeout: 60000 });
  await expect(picker.first()).toHaveText(/Choose spectra/);
}

async function stageLocalFiles(page, files) {
  const selected = (Array.isArray(files) ? files : [files]).map((file) =>
    path.resolve(file)
  );
  const roots = [...new Set(selected.map((file) => path.parse(file).root))];
  if (roots.length !== 1) {
    throw new Error("Local smoke files must be selected from one filesystem root.");
  }
  const rootName = roots[0].replace(/[\\/:]+$/g, "").toUpperCase();
  const payload = {
    root: rootName,
    files: selected.map((file) =>
      path.relative(roots[0], file).split(path.sep).filter(Boolean)
    ),
  };
  await expectLocalPicker(page);
  await page.evaluate((selection) => {
    window.Shiny.setInputValue("local_files", selection, { priority: "event" });
  }, payload);
  await expect(page.locator("#run_analysis")).toBeVisible({ timeout: 60000 });
  await expect(page.locator("#run_analysis")).toBeEnabled({ timeout: 60000 });
}

function findFixtureFile(directory, extension) {
  const pending = [directory];
  while (pending.length) {
    const current = pending.pop();
    for (const entry of fs.readdirSync(current, { withFileTypes: true })) {
      const candidate = path.join(current, entry.name);
      if (entry.isDirectory()) pending.push(candidate);
      if (entry.isFile() && entry.name.toLowerCase().endsWith(extension)) {
        return candidate;
      }
    }
  }
  throw new Error(`Missing ${extension} fixture under ${directory}`);
}

async function expectNativeDownloadBusyOverlay(page) {
  let releaseDownload;
  const downloadGate = new Promise((resolve) => { releaseDownload = resolve; });
  await page.route(/\/download\/download_data(?:\?|$)/, async (route) => {
    await downloadGate;
    await route.continue();
  }, { times: 1 });
  const downloadPromise = page.waitForEvent("download");
  const clickPromise = page.locator("#download_data").click();
  await expect(page.locator("html")).toHaveAttribute(
    "data-openspecy-busy-action", "download", { timeout: 500 }
  );
  await expect(page.locator("#openspecy_busy_overlay")).toBeVisible({
    timeout: 3000,
  });
  await page.waitForTimeout(4250);
  await expect(page.locator("#openspecy_busy_overlay")).toBeVisible();
  releaseDownload();
  await clickPromise;
  await downloadPromise;
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({
    timeout: 6000,
  });
}

async function expectEqualWidthAndTop(first, second, tolerance = 2) {
  const [firstBox, secondBox] = await Promise.all([
    first.boundingBox(),
    second.boundingBox(),
  ]);
  expect(firstBox).not.toBeNull();
  expect(secondBox).not.toBeNull();
  expect(Math.abs(firstBox.width - secondBox.width)).toBeLessThanOrEqual(tolerance);
  expect(Math.abs(firstBox.y - secondBox.y)).toBeLessThanOrEqual(tolerance);
}

async function expectSummaryRowsFilled(page, mobile = false) {
  const layout = await page.locator("#analysis_summary_box").evaluate((summary) => {
    const grids = Array.from(summary.querySelectorAll(".openspecy-summary-grid"));
    return grids.map((grid) => {
      const gridBox = grid.getBoundingClientRect();
      const panels = Array.from(grid.querySelectorAll(".openspecy-summary-panel"))
        .filter((panel) => {
          const style = getComputedStyle(panel);
          const box = panel.getBoundingClientRect();
          return style.display !== "none" && style.visibility !== "hidden" &&
            box.width > 0 && box.height > 0;
        })
        .map((panel) => {
          const box = panel.getBoundingClientRect();
          return { left: box.left, right: box.right, top: box.top, width: box.width };
        });
      const rows = [];
      for (const panel of panels.sort((a, b) => a.top - b.top || a.left - b.left)) {
        let row = rows.find((candidate) => Math.abs(candidate.top - panel.top) <= 4);
        if (!row) {
          row = { top: panel.top, panels: [] };
          rows.push(row);
        }
        row.panels.push(panel);
      }
      return {
        width: gridBox.width,
        rows: rows.map((row) => ({
          coverage: (
            Math.max(...row.panels.map((panel) => panel.right)) -
            Math.min(...row.panels.map((panel) => panel.left))
          ) / gridBox.width,
          panelRatios: row.panels.map((panel) => panel.width / gridBox.width),
        })),
      };
    });
  });
  expect(layout.length).toBeGreaterThan(0);
  expect(layout.every((grid) => grid.width > 100 && grid.rows.length > 0)).toBe(true);
  expect(layout.flatMap((grid) => grid.rows)
    .every((row) => row.coverage >= 0.9)).toBe(true);
  if (mobile) {
    expect(layout.flatMap((grid) => grid.rows)
      .flatMap((row) => row.panelRatios)
      .every((ratio) => ratio >= 0.9)).toBe(true);
  }
}

async function resetProgressProbe(page) {
  await page.evaluate(() => {
    if (!window.__openspecySmoke) return;
    const phase = document.getElementById("openspecy_busy_message")?.textContent || "";
    window.__openspecySmoke.phases = phase ? [phase] : [];
    window.__openspecySmoke.elapsed = [];
    window.__openspecySmoke.progress = [];
    window.__openspecySmoke.visible = [
      document.documentElement.classList.contains("openspecy-busy-visible")
    ];
  });
}

function rgbChannels(value) {
  const match = String(value).match(/rgba?\(\s*(\d+)[, ]+\s*(\d+)[, ]+\s*(\d+)/i);
  return match ? match.slice(1, 4).map(Number) : null;
}

async function expectDarkBlueSurface(locator) {
  const colors = await locator.evaluate((element) => {
    let node = element;
    let background = null;
    while (node && !background) {
      const value = getComputedStyle(node).backgroundColor;
      if (value && value !== "transparent" && !/rgba\([^)]*,\s*0\s*\)$/.test(value)) {
        background = value;
      }
      node = node.parentElement;
    }
    const style = getComputedStyle(element);
    return {
      background,
      border: style.borderTopColor,
      color: style.color,
    };
  });
  const background = rgbChannels(colors.background);
  expect(background, `No opaque background found for ${await locator.evaluate((el) => el.outerHTML.slice(0, 120))}`)
    .not.toBeNull();
  expect(Math.max(...background)).toBeLessThan(130);
  expect(background[2] - background[0]).toBeGreaterThanOrEqual(15);
}

async function expectBlueBorder(locator) {
  const value = await locator.evaluate((element) =>
    getComputedStyle(element).borderTopColor
  );
  const border = rgbChannels(value);
  expect(border).not.toBeNull();
  expect(border[2] - border[0]).toBeGreaterThanOrEqual(25);
  expect(border[2] - border[1]).toBeGreaterThanOrEqual(20);
}

test.beforeAll(async () => {
  test.setTimeout(90000);
  fs.rmSync(filespecFixtureDir, { recursive: true, force: true });
  fs.mkdirSync(filespecFixtureDir, { recursive: true });
  const fixtureArchive = path.join(repo, "inst", "extdata", "CA_tiny_map.zip");
  const unzip = spawnSync(
    "C:/Program Files/R/R-4.3.3/bin/Rscript.exe",
    ["-e", `utils::unzip(${JSON.stringify(fixtureArchive.replace(/\\/g, "/"))}, exdir=${JSON.stringify(filespecFixtureDir.replace(/\\/g, "/"))})`],
    { cwd: repo, windowsHide: true, encoding: "utf8" }
  );
  if (unzip.status !== 0) {
    throw new Error(`Unable to prepare FileSpecs smoke fixture: ${unzip.stderr}`);
  }
  const particleFixture = spawnSync(
    "C:/Program Files/R/R-4.3.3/bin/Rscript.exe",
    ["-e", [
      `devtools::load_all(${JSON.stringify(repo.replace(/\\/g, "/"))}, quiet=TRUE)`,
      "axis <- seq(400, 2000, length.out=201)",
      "spectra <- vapply(1:4, function(i) sin(axis / (35 + i)) + i / 10, numeric(length(axis)))",
      "colnames(spectra) <- paste0('unit_', 1:4)",
      "x <- as_OpenSpecy(axis, spectra=spectra, metadata=data.frame(col_id=colnames(spectra), x_um=c(0, 2, 0, 2), y_um=c(0, 0, 2, 2)))",
      "x$metadata$x <- NULL; x$metadata$y <- NULL",
      "attr(x, 'openspecy_spatial_unit') <- 'um'",
      "attr(x, 'openspecy_object_type') <- 'particle_centroids'",
      `saveRDS(x, ${JSON.stringify(particleRdsFixture.replace(/\\/g, "/"))})`,
      `h5 <- hdf5r::H5File$new(${JSON.stringify(particleH5Fixture.replace(/\\/g, "/"))}, 'w')`,
      "info <- h5$create_group('FileInfo')",
      "info$create_attr('SpectralRangeStart', robj=min(axis))",
      "info$create_attr('SpectralRangeEnd', robj=max(axis))",
      "xml <- '<VAR NAME=\"AutoRegionCollectType\">ParticleAnalysisCollection</VAR>'",
      "info[['MetaData']] <- as.integer(charToRaw(xml))",
      "regions <- h5$create_group('Regions')",
      "for(i in 1:2) { region <- regions$create_group(paste0('Region', i)); region[['Dataset']] <- array(rep(spectra[, i], 9), c(length(axis), 3, 3)); region[['-StagePosXYZ']] <- c(1000*i-20, -500*i-10, 0, 1000*i+20, -500*i+10, 0) }",
      "mosaic <- h5$create_group('Mosaic')",
      "mosaic[['Centers']] <- matrix(c(0,-1500,-750,1500,0,3000), nrow=1)",
      "bmp <- c(66,77,70,0,0,0,rep(0,4),54,0,0,0,40,0,0,0,2,0,0,0,2,0,0,0,1,0,24,0,rep(0,24), 100,65,32,150,120,68,0,0,180,140,112,210,168,132,0,0)",
      "mosaic[['Image0']] <- as.integer(bmp)",
      "h5$close_all()",
    ].join("; ")],
    { cwd: repo, windowsHide: true, encoding: "utf8" }
  );
  if (particleFixture.status !== 0) {
    throw new Error(
      `Unable to prepare particle RDS smoke fixture: ${particleFixture.stderr}`
    );
  }
  if (!Number.isInteger(port) || port < 1) port = await findFreePort();
  fs.mkdirSync(path.dirname(rPidFile), { recursive: true });
  fs.rmSync(rPidFile, { force: true });
  const expression = [
    `writeLines(as.character(Sys.getpid()), ${JSON.stringify(rPidFile.replace(/\\/g, "/"))})`,
    `devtools::load_all(${JSON.stringify(repo.replace(/\\/g, "/"))}, quiet=TRUE)`,
    `options(openspecy.shiny.native_file_chooser=function(...) ${JSON.stringify(fixtureArchive.replace(/\\/g, "/"))})`,
    `shiny::runApp(${JSON.stringify(path.join(repo, "inst", "shiny").replace(/\\/g, "/"))}, host='127.0.0.1', port=${port}, launch.browser=FALSE)`,
  ].join("; ");
  app = spawn("C:/Program Files/R/R-4.3.3/bin/Rscript.exe", ["-e", expression], {
    cwd: repo,
    env: {
      ...process.env,
      OPENSPECY_SHINY_LIBRARY_PATH:
        process.env.OPENSPECY_SHINY_LIBRARY_PATH ||
        "C:/Users/winco/AppData/Local/R/cache/R/OpenSpecy/reference_libraries",
    },
    stdio: ["ignore", "pipe", "pipe"],
    windowsHide: true,
  });
  app.stderr.on("data", (chunk) => { stderr += chunk.toString(); });
  await waitForApp();
});

test.afterAll(async () => {
  let rPid = app?.pid;
  try {
    const recordedPid = Number(fs.readFileSync(rPidFile, "utf8").trim());
    if (Number.isInteger(recordedPid) && recordedPid > 0) rPid = recordedPid;
  } catch (_) {
    // Fall back to the child-process PID when R did not reach PID-file setup.
  }
  if (process.platform === "win32") {
    if (Number.isInteger(rPid) && rPid > 0) {
      await new Promise((resolve) => {
        const killer = spawn(
          "C:/Windows/System32/WindowsPowerShell/v1.0/powershell.exe",
          [
            "-NoProfile", "-NonInteractive", "-Command",
            `Stop-Process -Id ${rPid} -Force -ErrorAction SilentlyContinue`,
          ],
          { windowsHide: true, stdio: "ignore" }
        );
        killer.once("exit", resolve);
        killer.once("error", resolve);
      });
    }
  } else if (app && app.exitCode === null) {
    app.kill("SIGTERM");
  }
  app?.stdout?.destroy();
  app?.stderr?.destroy();
  app?.unref();
  fs.rmSync(rPidFile, { force: true });
  fs.rmSync(filespecFixtureDir, { recursive: true, force: true });
});

test.afterEach(async ({}, testInfo) => {
  if (testInfo.status !== testInfo.expectedStatus && stderr.trim()) {
    await testInfo.attach("local-shiny-stderr", {
      body: stderr,
      contentType: "text/plain",
    });
    console.error(`Local Shiny stderr:\n${stderr}`);
  }
});

test("MIPPR selected before Shiny connects applies before file selection", async ({ page }) => {
  test.setTimeout(120000);
  await page.addInitScript(() => {
    document.addEventListener("DOMContentLoaded", () => {
      document.getElementById("settings_preset").value = "mippr_in10_mx";
    }, { once: true });
  });
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await page.getByRole("link", { name: "Advanced", exact: true }).click();
  const preset = page.locator("#settings_preset");
  const status = page.locator("#settings_import_status");
  await expect(status).toContainText("MIPPR - Thermo Fisher iN10 MX settings loaded", {
    timeout: 60000,
  });
  await expect(status).toContainText("Choose spectra");
  await expect(preset).toHaveValue("");
  await expect(page.locator("#MinSNR")).toHaveValue("0.01");
  await expect(page.locator("#pixel_size")).toHaveValue("25");
  await expect(page.locator("#pixel_unit")).toHaveValue("um");
  await expect(page.locator("#particle_area_threshold")).toHaveValue("2");
  await expect(page.locator("#threshold_decision")).toBeChecked();
  await expect(page.locator("#id_spec_type")).toHaveValue("ftir");
  await expect(page.locator("#run_analysis")).toBeHidden();

  await page.locator("#settings_preset + .selectize-control .selectize-input").click();
  await page.locator('.selectize-dropdown:visible [data-value="default"]').click();
  await expect(status).toContainText("Default settings loaded");
  await expect(page.locator("#MinSNR")).toHaveValue("4");
  await expect(page.locator("#pixel_size")).toHaveValue("1");
  await expect(page.locator("#pixel_unit")).toHaveValue("pixel");
  await expect(page.locator("#particle_area_threshold")).toHaveValue("1");
  await expect(page.locator("#threshold_decision")).not.toBeChecked();
});

test("settings tabs show active state and quantification clears before upload", async ({ page }, testInfo) => {
  test.setTimeout(180000);
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("#active_spectrum_status")).toHaveCount(0);
  await expect(page.locator("#MyPlotC .annotation-text")).toHaveText(
    "Upload some data to get started.", { timeout: 60000 }
  );
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });

  const settingsCard = page.locator("#analysis_settings_box");
  const preprocessingTab = page.getByRole(
    "link", { name: "Preprocessing", exact: true }
  );
  await expect(preprocessingTab).toHaveClass(/openspecy-tab-has-active/);
  const activeBackground = await preprocessingTab.evaluate(
    (link) => getComputedStyle(link).backgroundColor
  );
  const qualityHoverBackground = await page.evaluate(() => {
    const probe = document.createElement("span");
    probe.style.backgroundColor = "var(--openspecy-panel)";
    document.body.appendChild(probe);
    const color = getComputedStyle(probe).backgroundColor;
    probe.remove();
    return color;
  });
  const qualityHoverText = await page.evaluate(() => {
    const probe = document.createElement("span");
    probe.style.color = "var(--openspecy-text)";
    document.body.appendChild(probe);
    const color = getComputedStyle(probe).color;
    probe.remove();
    return color;
  });
  await preprocessingTab.hover();
  await expect.poll(() => preprocessingTab.evaluate(
    (link) => getComputedStyle(link).backgroundColor
  )).toBe(qualityHoverBackground);
  await expect.poll(() => preprocessingTab.evaluate(
    (link) => getComputedStyle(link).color
  )).toBe(qualityHoverText);
  await page.mouse.move(0, 0);
  await expect.poll(() => preprocessingTab.evaluate(
    (link) => getComputedStyle(link).backgroundColor
  )).toBe(activeBackground);

  const identificationTab = page.getByRole(
    "link", { name: "Identification", exact: true }
  );
  await identificationTab.click();
  await expectCardCollapsed(settingsCard, false);
  await page.locator("#identification_active").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(identificationTab).toHaveClass(/openspecy-tab-has-active/);
  await page.locator("#identification_all_toggle").click();
  await expect(identificationTab).not.toHaveClass(
    /openspecy-tab-has-active/
  );

  const quantificationTab = page.getByRole(
    "link", { name: "Quantification", exact: true }
  );
  await quantificationTab.click();
  await expect(quantificationTab).not.toHaveClass(
    /openspecy-tab-has-active/
  );
  await page.locator("#quant_ratio_name").fill("Before upload");
  await page.locator("#quant_ratio_add").click();
  await expect(page.locator("#quant_saved_ratios")).toContainText(
    "Before upload"
  );
  await expect(quantificationTab).toHaveClass(
    /openspecy-tab-has-active/
  );
  const removeAll = page.locator("#quantification_remove_all");
  await expect(removeAll).toHaveText(/Remove All/);
  await removeAll.click();
  await expect(page.locator("#quant_saved_ratios")).toContainText(
    "No ratios saved yet"
  );
  await expect(quantificationTab).not.toHaveClass(
    /openspecy-tab-has-active/
  );

  const advancedTab = page.getByRole(
    "link", { name: "Advanced", exact: true }
  );
  await advancedTab.click();
  await page.locator("#settings_preset").evaluate((select) => {
    select.selectize.setValue("mippr_in10_mx");
  });
  await expect(page.locator("#settings_import_status")).toContainText(
    "MIPPR - Thermo Fisher iN10 MX settings loaded"
  );
  await expect(page.locator("#spatial_decision")).toBeChecked();
  await expect(page.locator("#collapse_decision")).toBeChecked();
  await expect(page.locator("#threshold_decision")).toBeChecked();
  await expect(page.locator("#signal_selection")).toHaveValue("sig_times_noise");
  await expect(page.locator("#MinSNR")).toHaveValue("0.01");
  await expect(page.locator("#cor_threshold_decision")).not.toBeChecked();
  await expect(page.locator("#load_entire_map")).toBeChecked();
  await expect(page.locator("#id_spec_type")).toHaveValue("ftir");
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await expect(page.locator("#co2_decision")).toBeChecked();
  await expect(page.locator("#co2_automate")).not.toBeChecked();
  await expect(page.locator("#range_decision")).toBeChecked();
  await expect(page.locator("#range_automate")).not.toBeChecked();
  await expect(page.locator("#MinRange")).toHaveValue("800");
  await expect(page.locator("#MaxRange")).toHaveValue("2200");
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "800--2200 cm^-1"
  );
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "2420--3200 cm^-1"
  );

  await page.locator("#settings_preset").evaluate((select) => {
    select.selectize.setValue("default");
  });
  await expect(page.locator("#settings_import_status")).toContainText(
    "Default settings loaded"
  );
  await expect(page.locator("#spatial_decision")).not.toBeChecked();
  await expect(page.locator("#collapse_decision")).not.toBeChecked();
  await expect(page.locator("#threshold_decision")).not.toBeChecked();
  await expect(page.locator("#cor_threshold_decision")).toBeChecked();
  await expect(page.locator("#load_entire_map")).not.toBeChecked();
  await expect(page.locator("#id_spec_type")).toHaveValue("all");
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await expect(page.locator("#co2_decision")).not.toBeChecked();
  await expect(page.locator("#co2_automate")).toBeChecked();
  await expect(page.locator("#range_decision")).not.toBeChecked();
  await expect(page.locator("#range_automate")).toBeChecked();
  await expect(page.locator("#MinRange")).toHaveValue("300");
  await expect(page.locator("#MaxRange")).toHaveValue("2000");
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "No retained ranges saved"
  );

  await preprocessingTab.click();
  const rangeDecision = page.locator("#range_decision");
  await rangeDecision.evaluate((input) => {
    if (!input.checked) input.click();
  });
  const rangeSwitch = page.locator("#range_automate");
  const rangeCard = rangeSwitch.locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  if (await rangeCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
    await toggleCard(rangeCard);
  }
  await rangeSwitch.uncheck({ force: true });
  await page.locator("#MinRange").fill("800");
  await page.locator("#MaxRange").fill("2200");
  await page.locator("#range_add").click();
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "800--2200 cm^-1"
  );
  await page.locator("#MinRange").fill("2420");
  await page.locator("#MaxRange").fill("3200");
  await page.locator("#range_add").click();
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "2420--3200 cm^-1"
  );
  await page.locator("#range_remove").click();
  await expect(page.locator("#range_saved_definitions")).not.toContainText(
    "2420--3200 cm^-1"
  );
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "800--2200 cm^-1"
  );
  await page.locator("#range_clear").click();
  await expect(page.locator("#range_saved_definitions")).toContainText(
    "No retained ranges saved"
  );
  await expect(page.locator("#run_analysis")).toBeHidden();
  await settingsCard.screenshot({
    path: testInfo.outputPath("local-app-settings-tab-active-state.png"),
  });
});

test("library labels use Library Name and global Top N by default", async ({ page }, testInfo) => {
  test.setTimeout(180000);
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });

  await page.getByRole("link", {
    name: "Identification", exact: true,
  }).click();
  await expect(page.getByText("Top N per Library Name", {
    exact: true,
  })).toBeVisible();
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await expect(page.locator('label[for="lib_org"]')).toHaveText("Library Name");

  const spectraCard = page.locator("#spectra_box");
  await page.locator("#mycardsidebar").click();
  await expect(spectraCard).toHaveClass(/direct-chat-contacts-open/);
  const help = page.locator(".openspecy-library-matches-help");
  await expect(help).toBeVisible();
  await expect(help).toHaveText(
    "If you want to change the number of top matches then choose in " +
      "Identification > Top N matches retained"
  );
  await page.waitForTimeout(600);
  await testInfo.attach("library-name-guidance", {
    body: await help.innerText(),
    contentType: "text/plain",
  });
  await page.screenshot({
    path: testInfo.outputPath("local-app-library-name-guidance.png"),
    fullPage: true,
  });
});

test("settings tabs expand the card and sustained actions start the overlay client-side", async ({ page }) => {
  test.setTimeout(300000);
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("#openspecy_workerfs_files")).toHaveCount(0);
  await expect(page.locator("#settings_csv")).toHaveCount(1);
  await expect(page.locator("input[type='file']")).toHaveCount(1);
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });

  const settingsCard = page.locator("#analysis_settings_box");
  await expectCardCollapsed(settingsCard);
  await page.getByRole("link", { name: "Identification", exact: true }).click();
  await expectCardCollapsed(settingsCard, false);
  await expect(page.getByRole("link", { name: "Identification", exact: true }))
    .toHaveClass(/active/);
  for (const id of ["identification_active", "filter_lib"]) {
    await page.locator(`#${id}`).evaluate((input) => {
      if (!input.checked) input.click();
    });
    await expect(page.locator(`#${id}`)).toBeChecked();
  }
  await page.locator("#top_n_per_organization").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(page.locator("#top_n_per_organization")).toBeChecked();
  const allOff = page.locator("button#identification_all_toggle");
  await expect(allOff).toHaveText(/Turn All Off/, { timeout: 60000 });
  await allOff.click();
  await expect(page.locator("#identification_active")).not.toBeChecked();
  await expect(page.locator("#filter_lib")).not.toBeChecked();
  await expect(page.locator("#top_n_per_organization")).toBeChecked();
  await expect(allOff).toHaveText(/Turn All Off/);
  await expect(page.getByRole("button", { name: /Turn All On/ })).toHaveCount(0);
  await toggleCard(settingsCard);
  await expectCardCollapsed(settingsCard);

  await expectNativeDownloadBusyOverlay(page);
  await stageLocalFiles(
    page, path.join(repo, "inst", "extdata", "CA_tiny_map.zip")
  );
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
  await expectClientBusyOverlay(page, "#run_analysis", "run");

  await stageLocalFiles(
    page, path.join(repo, "inst", "extdata", "CA_tiny_map.zip")
  );
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
  await page.getByRole("link", { name: "Advanced", exact: true }).click();
  await expectCardCollapsed(settingsCard, false);
  await expect(page.locator("#load_entire_map")).not.toBeChecked();
  await page.locator("#load_entire_map").evaluate((input) => input.click());
  await expect(page.locator("#load_entire_map")).toBeChecked();
  await page.locator("button#advanced_all_toggle").click();
  await expect(page.locator("#load_entire_map")).not.toBeChecked();
  const thresholdCard = page.locator("#threshold_decision").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  await toggleCard(thresholdCard);
  await expect(page.locator("#recalculate_snr")).toBeVisible();
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
  await expectClientBusyOverlay(
    page, "#recalculate_snr", "recalculate", false
  );
});

test("Run appears only for pending analysis work", async ({ page }, testInfo) => {
  test.setTimeout(180000);
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator('script[src^="parent-frame.js?v="]')).toHaveCount(1);
  const count = page.locator("#openspecy_local_file_count");
  const runButton = page.locator("#run_analysis");
  await expect(count).toHaveText("No files uploaded");
  await expect(runButton).toBeHidden();
  await page.locator(".openspecy-upload-column").screenshot({
    path: testInfo.outputPath("local-run-hidden-empty.png"),
  });

  const nativePicker = page.locator("#local_native_files");
  await expect(nativePicker).toHaveCount(1);
  await nativePicker.click();
  await expect(runButton).toBeVisible({ timeout: 60000 });
  await expect(runButton).toBeEnabled({ timeout: 60000 });
  await expect(count).toHaveText("1 file uploaded");
  await expect(runButton).toHaveAccessibleName("Run");
  await expect(runButton.locator("i:visible, svg:visible")).toHaveCount(1);
  await expect(runButton).toHaveClass(/openspecy-run-dirty/);
  expect(await runButton.evaluate((button) =>
    getComputedStyle(button).animationName
  )).toContain("openspecy-run-invite");
  await page.locator(".openspecy-upload-column").screenshot({
    path: testInfo.outputPath("local-run-pending.png"),
  });

  const picker = page.locator("#local_native_files, #local_files").first();
  await picker.hover();
  await page.waitForTimeout(250);
  const pickerHover = await picker.evaluate((button) => ({
    backgroundColor: getComputedStyle(button).backgroundColor,
    borderColor: getComputedStyle(button).borderColor,
  }));
  await runButton.hover();
  await expect.poll(async () => runButton.evaluate((button) => ({
    backgroundColor: getComputedStyle(button).backgroundColor,
    borderColor: getComputedStyle(button).borderColor,
  }))).toEqual(pickerHover);

  const header = findFixtureFile(filespecFixtureDir, ".hdr");
  const binary = findFixtureFile(filespecFixtureDir, ".dat");
  await stageLocalFiles(page, [header, binary]);
  await expect(count).toHaveText("2 files uploaded");
});

test("Recalculate Preview materializes staged spectra before Run", async ({ page }, testInfo) => {
  test.setTimeout(300000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("#id_spec_type")).toHaveValue("all");

  await stageLocalFiles(
    page, path.join(repo, "inst", "extdata", "CA_tiny_map.zip")
  );
  const runButton = page.locator("#run_analysis");
  const localFileCount = page.locator("#openspecy_local_file_count");
  await expect(localFileCount).toHaveText("1 file uploaded");
  await expect(runButton).toHaveAccessibleName("Run");
  await expect(runButton.locator("i:visible, svg:visible")).toHaveCount(1);
  await expect(runButton).toHaveClass(/openspecy-run-dirty/);
  expect(await runButton.evaluate((button) =>
    getComputedStyle(button).animationName
  )).toContain("openspecy-run-invite");
  await expect(page.locator("#placeholder1")).toHaveCount(0);
  await expect(page.locator("#MyPlotC")).toContainText(
    "A new dataset was uploaded. Click Run to analyze it."
  );

  const settingsCard = page.locator("#analysis_settings_box");
  await page.getByRole("link", { name: "Advanced", exact: true }).click();
  await expectCardCollapsed(settingsCard, false);
  const thresholdCard = page.locator("#threshold_decision").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  await toggleCard(thresholdCard);
  const preview = page.locator("#recalculate_snr");
  await expect(preview).toBeVisible();
  await preview.click();
  await expect(page.locator("#openspecy_busy_overlay")).toBeVisible({
    timeout: 10000,
  });
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({
    timeout: 240000,
  });
  await expect(page.locator("#snr_plot .main-svg").first()).toBeVisible({
    timeout: 30000,
  });
  await expect(page.locator("#run_analysis")).toHaveClass(/openspecy-run-dirty/);

  // Threshold masking is off by default, but the selected metric must still
  // own both preview values and the post-Run Signal map.
  await page.locator("#identification_active").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#collapse_decision").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#identification_active")).not.toBeChecked();
  await expect(page.locator("#collapse_decision")).not.toBeChecked();
  await page.waitForTimeout(500);
  await runButton.click();
  await expect(page.locator("#openspecy_busy_overlay")).toBeVisible({
    timeout: 10000,
  });
  await expect(runButton).toBeHidden({ timeout: 10000 });
  await expect(runButton).toHaveClass(/openspecy-run-running/);
  await page.locator(".openspecy-upload-column").screenshot({
    path: testInfo.outputPath("local-run-hidden-during-processing.png"),
  });
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({
    timeout: 120000,
  });
  await page.waitForFunction(() => {
    const select = document.getElementById("map_color");
    const alert = document.querySelector(
      ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
    );
    if (alert) throw new Error(alert.textContent || "Unexpected analysis alert");
    return Object.keys(select?.selectize?.options || {}).includes("Signal/Noise");
  }, null, { timeout: 30000 });
  await expect(runButton).toBeHidden({ timeout: 60000 });
  await page.locator(".openspecy-upload-column").screenshot({
    path: testInfo.outputPath("local-run-hidden-after-completion.png"),
  });
  await selectizeOption(page, "map_color", "Signal/Noise");
  const initialSignal = await page.locator("#heatmapA").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.z)
  );
  const initialHistogram = await page.locator("#snr_plot").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.x)
  );
  await selectizeOption(page, "signal_selection", "sig_times_noise");
  await expect(runButton).toBeVisible({ timeout: 60000 });
  await expect(runButton).toBeEnabled();
  await expect(runButton).toHaveAccessibleName("Run");
  await expect(runButton.locator("i:visible, svg:visible")).toHaveCount(1);
  await expect(runButton).toHaveClass(/openspecy-run-dirty/);
  await page.locator(".openspecy-upload-column").screenshot({
    path: testInfo.outputPath("local-run-parameter-changed.png"),
  });
  await preview.click();
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({
    timeout: 240000,
  });
  await expect(
    page.locator("#map_color + .selectize-control .selectize-input .item")
  ).toHaveText("Signal Times Noise", { timeout: 30000 });
  await expect.poll(async () => page.locator("#heatmapA").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.z)
  ), { timeout: 30000 }).not.toBe(initialSignal);
  await expect.poll(async () => page.locator("#snr_plot").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.x)
  ), { timeout: 30000 }).not.toBe(initialHistogram);
  const activeHover = await page.locator("#heatmapA").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.text)
  );
  const previousHistogram = await page.locator("#snr_plot").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.x)
  );
  await selectizeOption(page, "signal_selection", "SNiff");
  await preview.click();
  await expect(
    page.locator("#map_color + .selectize-control .selectize-input .item")
  ).toHaveText("SNiff", { timeout: 30000 });
  await expect.poll(async () => page.locator("#snr_plot").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.x)
  ), { timeout: 30000 }).not.toBe(previousHistogram);
  await expect.poll(async () => page.locator("#heatmapA").evaluate((plot) =>
    JSON.stringify(plot.data?.[0]?.text)
  ), { timeout: 30000 }).toContain("SNiff:");
  const sniffValues = await page.locator("#snr_plot").evaluate((plot) =>
    Array.from(plot.data?.[0]?.x ?? []).filter(Number.isFinite)
  );
  expect(sniffValues.length).toBeGreaterThan(0);
  expect(sniffValues.every((value) => value > 0)).toBe(true);
  await page.locator("#snr_preview_container").screenshot({
    path: testInfo.outputPath("local-sniff-preview.png"),
  });
  expect(activeHover).toContain("Signal Times Noise:");
  await expect(page.locator("#threshold_decision")).not.toBeChecked();
  await page.locator("#threshold_decision").evaluate((input) => input.click());
  await page.locator("#MinSNR").fill("100000000000");
  await page.locator("#MinSNR").press("Tab");
  await expect(page.locator("#signal_progress")).toHaveText("0%");
  await page.locator("#MinSNR").fill("0");
  await page.locator("#MinSNR").press("Tab");
  await expect(page.locator("#signal_progress")).toHaveText("100%");
  expect(severeErrors).toEqual([]);
});

test("map-scale Top Matches download stays fast and leaves the session healthy", async ({ page }) => {
  test.setTimeout(900000);
  const stderrStart = stderr.length;
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
  await page.locator("#collapse_decision").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#threshold_decision").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#load_entire_map").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#collapse_decision")).not.toBeChecked();
  await expect(page.locator("#threshold_decision")).not.toBeChecked();
  await expect(page.locator("#load_entire_map")).not.toBeChecked();
  await page.locator("#top_n_per_organization").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });

  const mapUploadPath = path.join(repo, "inst", "extdata", "CA_tiny_map.zip");
  await stageLocalFiles(page, mapUploadPath);

  // Toggling Spatial Smooth (before Run) must not force spatial_smooth() to
  // actually run: it's a live (not Run-gated) reactive by design, but a
  // regression let an always-on click-position-sync observer eagerly force
  // it anyway, running the real convolution on every toggle/sigma change.
  await page.evaluate(() => {
    window.__openspecyPhaseMessages = [];
    window.Shiny.addCustomMessageHandler("openspecy-analysis-phase", (state) => {
      window.__openspecyPhaseMessages.push(state.message);
    });
  });
  const spatialSwitch = page.locator("#spatial_decision");
  await expect(spatialSwitch).toBeAttached({ timeout: 30000 });
  await spatialSwitch.evaluate((input) => { if (!input.checked) input.click(); });
  await page.waitForTimeout(1500);
  const phaseMessages = await page.evaluate(() => window.__openspecyPhaseMessages);
  expect(phaseMessages.some((message) => /smoothing the spectral map/i.test(message)))
    .toBe(false);
  await spatialSwitch.evaluate((input) => { if (input.checked) input.click(); });

  const runClickedAt = Date.now();
  await page.locator("#run_analysis").click();
  await expect(page.locator("#run_analysis")).toHaveClass(/\bdisabled\b/, {
    timeout: 500,
  });
  console.log(
    `[timing] #run_analysis got .disabled ${Date.now() - runClickedAt}ms after click`
  );
  await expect(page.locator("#openspecy_busy_overlay")).toBeVisible({
    timeout: 3000,
  });
  console.log(
    `[timing] #openspecy_busy_overlay visible ${Date.now() - runClickedAt}ms after click`
  );
  await expect(page.locator("#heatmap_frame")).toBeVisible({ timeout: 180000 });
  const mapPlot = page.locator("#heatmapA.js-plotly-plot");
  await expect(mapPlot.locator(".main-svg").first()).toBeVisible({
    timeout: 180000,
  });
  await expect.poll(async () => mapPlot.evaluate((plot) =>
    Array.isArray(plot.data) ? plot.data.filter((trace) =>
      Array.isArray(trace.z) && trace.z.length > 0
    ).length : 0
  ), { timeout: 180000 }).toBeGreaterThan(0);
  await expect(page.locator("#event table tbody tr").first()).toBeVisible({
    timeout: 180000,
  });
  await expect(page.locator("#eventmetadata")).toContainText("CA small UF.dat", {
    timeout: 600000,
  });
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 180000,
  });
  await waitForStableSelectizeGeneration(
    page.locator("#download_selection"),
    "Top Matches",
    { timeout: 180000 }
  );
  await page.locator("#download_selection").evaluate((select) => {
    select.selectize.setValue("Top Matches");
  });
  await expect(page.locator("#download_selection")).toHaveValue("Top Matches");
  await expect(page.locator("#download_data")).toHaveText("Download Top Matches");
  await expect(page.locator("#top_n_input")).toHaveValue("1");

  // fetchDownload() below calls fetch() directly on the link's href and
  // never dispatches a real click, so it can't catch a click-feedback
  // regression on its own. This does a real click via Playwright's download
  // event API first, to prove #download_data's busy decoration (and the
  // actual download) start within a perceived instant of the click.
  const realDownloadPromise = page.waitForEvent("download");
  const downloadClickedAt = Date.now();
  await page.locator("#download_data").click();
  await expect(page.locator("#download_data")).toHaveClass(/\bdisabled\b/, {
    timeout: 500,
  });
  console.log(
    `[timing] #download_data got .disabled ${Date.now() - downloadClickedAt}ms after click`
  );
  await realDownloadPromise;
  console.log(
    `[timing] download event received ${Date.now() - downloadClickedAt}ms after click`
  );

  const topMatches = await fetchDownload(page.locator("#download_data"), {
    readyTimeout: 600000,
  });
  expect(topMatches.elapsed).toBeLessThan(15000);
  expect(topMatches.status).toBe(200);
  expect(topMatches.contentType).toMatch(/^text\/(?:csv|plain)/i);
  expect(topMatches.disposition).toMatch(/filename="?Top-Matches-.*\.csv/i);
  const rows = topMatches.content.split(/\r?\n/).filter(Boolean);
  expect(rows).toHaveLength(209);
  expect(rows[0]).toBe(
    "Material Class,Correlation,Spectrum Identity,Library Name,Signal Over Noise,File Name,Column ID"
  );

  await page.locator("#download_selection").evaluate((select) => {
    select.selectize.setValue("Processed Spectra");
  });
  await expect(page.locator("#download_selection")).toHaveValue("Processed Spectra");
  await expect(page.locator("#download_data")).toHaveText("Download Processed Spectra");
  const postExport = await fetchDownload(page.locator("#download_data"));
  expect(postExport.status).toBe(200);
  expect(postExport.disposition).toMatch(/filename="?Processed-Spectra-.*\.csv/i);
  expect(postExport.content).toMatch(/wavenumber/i);

  await page.locator("#download_selection").evaluate((select) => {
    select.selectize.setValue("Compact Map (RDS)");
  });
  await expect(page.locator("#download_selection"))
    .toHaveValue("Compact Map (RDS)");
  await expect(page.locator("#download_data"))
    .toHaveText("Download Compact Map (RDS)");
  const compactMap = await consumeDownload(page, {
    readyTimeout: 180000, eventTimeout: 180000,
  });
  expect(compactMap.filename).toMatch(/^Compact-Map-RDS-.*\.rds$/i);
  const compactValidation = spawnSync(
    "C:/Program Files/R/R-4.3.3/bin/Rscript.exe",
    ["-e", [
      `devtools::load_all(${JSON.stringify(repo.replace(/\\/g, "/"))}, quiet=TRUE)`,
      `x <- read_specs(${JSON.stringify(compactMap.path.replace(/\\/g, "/"))})`,
      "stopifnot(is_Specs(x), specs_source_count(x) > 0L)",
      "stopifnot(length(specs_background_mask(x)) == specs_source_count(x))",
    ].join("; ")],
    { cwd: repo, encoding: "utf8", windowsHide: true }
  );
  expect(
    compactValidation.status,
    `${compactValidation.stdout || ""}\n${compactValidation.stderr || ""}`
  ).toBe(0);

  await expect.poll(() => stderr.slice(stderrStart), { timeout: 10000 })
    .toMatch(/completed 'Top Matches' download/i);
  const diagnostics = stderr.slice(stderrStart);
  expect(diagnostics).not.toMatch(/cannot allocate vector/i);
  expect(severeErrors).toEqual([]);
});

test("file-backed fully processed map streams without a first-paint blink", async ({ page }, testInfo) => {
  test.setTimeout(300000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });

  await page.locator("#collapse_decision").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#load_entire_map").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#threshold_decision").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await page.locator("#spatial_decision").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await page.evaluate(() => {
    window.Shiny.setInputValue("signal_basis", "fully_processed", {
      priority: "event",
    });
    window.Shiny.setInputValue("MinSNR", -1e12, { priority: "event" });
    window.Shiny.setInputValue("MaxSNR", 1e300, { priority: "event" });
  });

  const header = findFixtureFile(filespecFixtureDir, ".hdr");
  const binary = findFixtureFile(filespecFixtureDir, ".dat");
  await stageLocalFiles(page, [header, binary]);
  await expect(page.locator("#heatmap_frame")).toBeHidden();
  await page.evaluate(() => {
    window.__openspecyInvalidHeatmapPaints = [];
    window.__openspecyHeatmapPaintProbe = window.setInterval(() => {
      const frame = document.getElementById("heatmap_frame");
      const plot = document.getElementById("heatmapA");
      if (!frame || !plot) return;
      const style = getComputedStyle(frame);
      if (style.display === "none" || style.visibility === "hidden") return;
      const hasSvg = Boolean(plot.querySelector(".main-svg"));
      const hasHeatmap = Array.isArray(plot.data) && plot.data.some((trace) =>
        Array.isArray(trace.z) && trace.z.length > 0
      );
      if (!hasSvg || !hasHeatmap) {
        window.__openspecyInvalidHeatmapPaints.push({ hasSvg, hasHeatmap });
      }
    }, 5);
  });

  await page.locator("#run_analysis").click();
  await expect(page.locator("#heatmap_frame")).toBeVisible({ timeout: 240000 });
  await expect(page.locator("#heatmap_frame")).toHaveAttribute("aria-busy", "false");
  await expect(page.locator("#heatmapA.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 60000 });
  await expect(page.locator("#event table tbody tr").first())
    .toBeVisible({ timeout: 240000 });
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden();
  const invalidPaints = await page.evaluate(() => {
    window.clearInterval(window.__openspecyHeatmapPaintProbe);
    return window.__openspecyInvalidHeatmapPaints;
  });
  expect(invalidPaints).toEqual([]);
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  expect(severeErrors).toEqual([]);
  await page.screenshot({
    path: testInfo.outputPath("file-backed-fully-processed.png"),
    fullPage: true,
  });
});

test("uploaded crop range populates before Run", async ({ page }, testInfo) => {
  test.setTimeout(180000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|unused argument|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await page.getByRole("link", { name: "Advanced", exact: true }).click();
  const cropSwitch = page.locator("#xy_crop_decision");
  await cropSwitch.evaluate((input) => {
    if (input.checked) input.click();
  });
  const cropCard = cropSwitch.locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  if (await cropCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
    await toggleCard(cropCard);
  }
  await expect(cropSwitch).not.toBeChecked();
  const uploadedRangeButton = page.locator("#xy_crop_from_upload");
  await expect(uploadedRangeButton).toBeDisabled();
  await page.locator("#collapse_decision").evaluate((input) => {
    if (input.checked) input.click();
  });

  await stageLocalFiles(page, particleRdsFixture);
  await expect(uploadedRangeButton).toBeEnabled();
  await uploadedRangeButton.click();
  await expect(cropSwitch).not.toBeChecked();
  for (const [inputId, value] of Object.entries({
    xy_crop_x_min: "0", xy_crop_x_max: "2",
    xy_crop_y_min: "0", xy_crop_y_max: "2",
  })) {
    await expect(page.locator(`#${inputId}`)).toHaveValue(value, {
      timeout: 120000,
    });
  }
  await expect(uploadedRangeButton).not.toHaveAttribute("aria-busy", "true", {
    timeout: 120000,
  });
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden();
  await expect(page.locator("#heatmap_frame")).toBeHidden();
  await expect(page.locator("#MyPlotC")).toContainText(
    "A new dataset was uploaded. Click Run to analyze it."
  );
  await expect(page.locator("#run_analysis")).toBeVisible();
  await expect(page.locator("#run_analysis")).toHaveClass(/openspecy-run-dirty/);
  expect(severeErrors).toEqual([]);
  await cropCard.scrollIntoViewIfNeeded();
  await cropCard.screenshot({
    path: testInfo.outputPath("uploaded-crop-range-before-run.png"),
  });
});

test("processed particle RDS crops into selectable centroid points", async ({ page }, testInfo) => {
  test.setTimeout(180000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|unused argument|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await page.getByRole("link", { name: "Advanced", exact: true }).click();
  const cropSwitch = page.locator("#xy_crop_decision");
  await cropSwitch.evaluate((input) => {
    if (!input.checked) input.click();
  });
  const cropCard = cropSwitch.locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  if (await cropCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
    await toggleCard(cropCard);
  }
  await expect(cropSwitch).toBeChecked();
  await expect(page.locator("#xy_crop_x_min")).toBeEnabled();
  await page.locator("#collapse_decision").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#identification_active").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#threshold_decision").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await page.evaluate(() => {
    window.Shiny.setInputValue("signal_basis", "raw", { priority: "event" });
    window.Shiny.setInputValue("MinSNR", -1e12, { priority: "event" });
    window.Shiny.setInputValue("MaxSNR", 1e300, { priority: "event" });
  });

  await stageLocalFiles(page, particleRdsFixture);
  await page.locator("#run_analysis").click();
  await expect(page.locator("#heatmap_frame")).toBeVisible({ timeout: 120000 });
  await expect(page.locator("#heatmapA.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 60000 });
  await expect(page.locator("#pixel_size")).toHaveValue("1");
  await expect(page.locator("#pixel_unit")).toHaveValue("pixel");
  for (const [inputId, value] of Object.entries({
    xy_crop_x_min: "0", xy_crop_x_max: "2",
    xy_crop_y_min: "0", xy_crop_y_max: "2",
  })) {
    await expect(page.locator(`#${inputId}`)).toHaveValue(value);
  }
  await expect(page.locator("#run_analysis")).toBeHidden();
  await cropSwitch.evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(cropSwitch).not.toBeChecked();
  await expect(page.locator("#xy_crop_x_min")).toBeDisabled();
  await expect(page.locator("#run_analysis")).toBeVisible();
  await page.locator("#run_analysis").click();
  await expect(page.locator("#run_analysis")).toBeHidden({ timeout: 120000 });
  await expect.poll(async () => page.locator("#heatmapA").evaluate((plot) => ({
    x: plot.layout?.xaxis?.title?.text,
    y: plot.layout?.yaxis?.title?.text,
  })), { timeout: 30000 }).toEqual({ x: "X (um)", y: "Y (um)" });
  // The previous plot has the same axis titles while Run replaces it.
  // Wait for the new map to be interactive before emitting a brush.
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({ timeout: 60000 });
  await expect(page.locator("#heatmap_frame")).toHaveAttribute(
    "aria-busy", "false", { timeout: 60000 }
  );
  const selectionContract = await page.locator("#heatmapA").evaluate((plot) => ({
    dragmode: plot.layout?.dragmode,
    add: plot._context?.modeBarButtonsToAdd || [],
    remove: plot._context?.modeBarButtonsToRemove || [],
  }));
  expect(selectionContract.dragmode).toBe("select");
  expect(selectionContract.add.flat()).toContain("select2d");
  expect(selectionContract.remove.flat()).toContain("drawrect");

  await page.locator("#heatmapA").evaluate((plot) => {
    plot.emit("plotly_selected", {
      range: { x: [-0.5, 0.5], y: [-0.5, 2.5] },
      points: [],
    });
  });
  for (const [inputId, value] of Object.entries({
    xy_crop_x_min: "-0.5", xy_crop_x_max: "0.5",
    xy_crop_y_min: "-0.5", xy_crop_y_max: "2.5",
  })) {
    await expect(page.locator(`#${inputId}`)).toHaveValue(value);
  }
  await expect(cropSwitch).not.toBeChecked();
  await expect(page.locator("#run_analysis")).toBeHidden();

  await cropSwitch.evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(cropSwitch).toBeChecked();
  await expect(page.locator("#xy_crop_x_min")).toBeEnabled();
  await expect(page.locator("#run_analysis")).toBeVisible();
  await page.locator("#run_analysis").click();
  await expect(page.locator("#heatmap_frame")).toBeVisible({ timeout: 120000 });
  await expect(page.locator("#xy_crop_x_min")).toHaveValue("-0.5");
  await expect(page.locator("#xy_crop_x_max")).toHaveValue("0.5");
  await expect.poll(async () => page.locator("#heatmapA").evaluate((plot) =>
    (plot.data || []).find((trace) => trace.type === "scattergl")?.x?.length || 0
  ), { timeout: 60000 }).toBe(2);
  const pointContract = await page.locator("#heatmapA").evaluate((plot) => ({
    traces: (plot.data || []).map((trace) => ({
      type: trace.type, mode: trace.mode, points: trace.x?.length || 0,
    })),
    shapes: (plot.layout?.shapes || []).map((shape) => ({
      type: shape.type, color: shape.line?.color,
    })),
  }));
  expect(pointContract.traces.some((trace) =>
    trace.type === "scattergl" && trace.mode === "markers" && trace.points === 2
  )).toBe(true);
  expect(pointContract.traces.some((trace) => trace.type === "heatmap"))
    .toBe(false);
  expect(pointContract.shapes.filter((shape) => shape.color === "#FF2D2D"))
    .toEqual(expect.arrayContaining([
      expect.objectContaining({ type: "circle" }),
      expect.objectContaining({ type: "line" }),
    ]));
  expect(pointContract.shapes.some((shape) => shape.type === "rect"))
    .toBe(false);
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  expect(severeErrors).toEqual([]);
  await page.screenshot({
    path: testInfo.outputPath("processed-particle-centroid-crop.png"),
    fullPage: true,
  });
});

test("H5 particle import plots stage centroids automatically", async ({ page }, testInfo) => {
  test.setTimeout(180000);
  const severeErrors = [];
  const stderrStart = stderr.length;
  page.on("pageerror", (error) => severeErrors.push(error.message));
  page.on("console", (message) => {
    if (message.type() === "error" && /Error in|unused argument|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  const run = page.locator("#run_analysis");
  await expect(run).toBeHidden();
  await page.evaluate(() => {
    const disabled = [
      "load_entire_map", "threshold_decision", "identification_active",
      "xy_crop_decision", "smooth_decision", "spike_decision",
      "saturation_decision", "range_decision", "make_rel_decision",
      "conform_decision", "intensity_decision", "baseline_decision",
      "co2_decision", "collapse_decision",
    ];
    for (const id of disabled) {
      const input = document.getElementById(id);
      if (input.checked) input.click();
    }
    for (const id of ["spatial_decision", "xy_grid"]) {
      const input = document.getElementById(id);
      if (!input.checked) input.click();
    }
  });
  await stageLocalFiles(page, particleH5Fixture);
  await run.click();
  await expect(page.locator("#heatmap_frame")).toBeVisible({ timeout: 90000 });
  await expect.poll(async () => page.locator("#heatmapA").evaluate((plot) => {
    const marker = (plot.data || []).find((trace) => trace.type === "scattergl");
    const image = plot.layout?.images?.[0];
    return marker && image && {
      x: Array.from(marker.x),
      y: Array.from(marker.y),
      unit: plot.layout?.xaxis?.title?.text,
      imageBounds: [image.x, image.y, image.sizex, image.sizey],
      layer: image.layer,
      hasImage: /^data:image\/png;base64,/.test(image.source),
    };
  }), { timeout: 60000 }).toEqual({
    x: [1000, 2000], y: [-500, -1000], unit: "X (nm)",
    imageBounds: [0, 0, 3000, 1500], layer: "below", hasImage: true,
  });
  await expect(run).toBeHidden();
  await page.screenshot({
    path: testInfo.outputPath("h5-particle-centroids.png"), fullPage: true,
  });
  await page.locator("#heatmapA").evaluate((plot) => {
    window.originalMapTrace = plot.data[0];
    window.Shiny.setInputValue("overlay_transparency", 65, { priority: "event" });
  });
  await expect.poll(() => page.locator("#heatmapA").evaluate((plot) =>
    plot.layout.images[0].opacity
  )).toBeCloseTo(0.35);
  expect(await page.locator("#heatmapA").evaluate((plot) =>
    plot.data[0] === window.originalMapTrace
  )).toBe(true);
  await page.locator("#visual_overlay").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect.poll(() => page.locator("#heatmapA").evaluate((plot) =>
    plot.layout?.images?.length || 0
  )).toBe(0);
  await expect(run).toBeHidden();
  const downloadCard = page.locator("#download_selection").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  if (await downloadCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
    await toggleCard(downloadCard);
  }
  await selectizeOption(page, "download_selection", "Processed Spectra");
  const download = await consumeDownload(page);
  expect(download.filename).toMatch(/^Processed-Spectra-.*\.csv$/i);
  const [header, ...rows] = download.content.toString("utf8").trim().split(/\r?\n/);
  const fields = header.split(",");
  expect(fields).toContain("source_spectrum_count");
  expect(rows.map((row) => {
    const values = row.split(",");
    return ["particle_id", "centroid_x", "centroid_y", "source_spectrum_count"]
      .map((field) => values[fields.indexOf(field)]);
  })).toEqual([["Region1", "1000", "-500", "9"], ["Region2", "2000", "-1000", "9"]]);
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  expect(severeErrors).toEqual([]);
  expect(stderr.slice(stderrStart)).not.toMatch(/Warning: Error in|cannot allocate vector/);
});

test("Test Map metadata sidebar selects a non-first spectrum", async ({ page }, testInfo) => {
  test.setTimeout(300000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  for (const inputId of ["collapse_decision", "threshold_decision"]) {
    await page.locator(`#${inputId}`).evaluate((input) => {
      if (input.checked) input.click();
    });
  }
  const mapUploadPath = path.join(repo, "inst", "extdata", "CA_tiny_map.zip");
  await stageLocalFiles(page, mapUploadPath);
  await page.locator("#run_analysis").click();
  await expect(page.locator("#heatmap_frame")).toBeVisible({ timeout: 180000 });
  await expect(page.locator("#eventmetadata")).toContainText("CA small UF.dat", {
    timeout: 180000,
  });
  const spectraCard = page.locator("#spectra_box");
  const sidebarToggle = page.locator("#mycardsidebar");
  await sidebarToggle.click();
  await expect(spectraCard).toHaveClass(/direct-chat-contacts-open/);
  const sidebar = spectraCard.locator(".direct-chat-contacts");
  await sidebar.getByRole("link", {
    name: "Uploaded Metadata", exact: true,
  }).click();
  const metadataTable = sidebar.locator(
    "#sidebar_metadata .dataTables_scrollBody table"
  );
  await expect(metadataTable).toBeVisible({ timeout: 60000 });
  await expect(metadataTable.locator("thead")).toContainText("Material Class");
  await expect(metadataTable.locator("thead")).toContainText("Correlation");
  await expect(metadataTable.locator("thead")).toContainText("Signal Over Noise");
  await expect(metadataTable.locator("thead")).toContainText("File Name");
  await expect(metadataTable.locator("thead")).not.toContainText("col_id");
  const numericFilter = sidebar.locator(
    "#sidebar_metadata td[data-type='number'] input, " +
    "#sidebar_metadata td[data-type='integer'] input"
  ).first();
  await numericFilter.click();
  const numericFilterPanel = numericFilter.locator(
    "xpath=ancestor::td[1]/div[last()]"
  );
  await expect(numericFilterPanel).toBeVisible();
  const numericFilterTheme = await numericFilterPanel.evaluate((panel) => {
    const panelStyle = window.getComputedStyle(panel);
    const label = panel.querySelector("span");
    const labelStyle = label ? window.getComputedStyle(label) : null;
    const track = panel.querySelector(".noUi-background");
    const trackStyle = track ? window.getComputedStyle(track) : null;
    return {
      panelBackground: panelStyle.backgroundColor,
      panelColor: panelStyle.color,
      labelColor: labelStyle && labelStyle.color,
      trackBackground: trackStyle && trackStyle.backgroundColor,
    };
  });
  expect(numericFilterTheme).toEqual({
    panelBackground: "rgb(16, 36, 58)",
    panelColor: "rgb(255, 255, 255)",
    labelColor: "rgb(255, 255, 255)",
    trackBackground: "rgb(16, 36, 58)",
  });
  await numericFilter.press("Escape");
  // This journey verifies exact source-row selection, so opt into the live
  // detailed metadata view that includes col_id before clicking another row.
  await page.locator("#simple_metadata").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#simple_metadata")).not.toBeChecked();
  await expect(metadataTable.locator("thead")).toContainText("col_id");
  await dismissQueuedAlerts(page);
  const nonFirstMetadataRow = metadataTable.locator("tbody tr").nth(1);
  await expect(nonFirstMetadataRow).toContainText("0_1", { timeout: 60000 });
  await nonFirstMetadataRow.click();
  await expect(page.locator("#eventmetadata table")).toContainText("0_1", {
    timeout: 60000,
  });
  await page.screenshot({
    path: testInfo.outputPath("test-map-uploaded-metadata.png"),
    fullPage: true,
  });
  await sidebarToggle.click();
  await expect(spectraCard).not.toHaveClass(/direct-chat-contacts-open/);
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  expect(severeErrors).toEqual([]);
});

test("in-memory particle analysis exposes six strategies and a canonical ZIP", async ({ page }, testInfo) => {
  test.setTimeout(900000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  const settingsCard = page.locator("#analysis_settings_box");
  await toggleCard(settingsCard);
  await expectCardCollapsed(settingsCard, false);
  await page.getByRole("link", { name: "Advanced", exact: true }).click();
  await expect.poll(async () => page.locator("#collapse_decision").evaluate(
    (input) => !input.disabled
  ), { timeout: 30000 }).toBe(true);
  await page.locator("#collapse_decision").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await page.locator("#threshold_decision").evaluate((input) => {
    if (input.checked) input.click();
  });
  await page.locator("#cor_threshold_decision").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await page.evaluate(() => {
    window.Shiny.setInputValue("collapse_decision", true, { priority: "event" });
    window.Shiny.setInputValue("threshold_decision", false, { priority: "event" });
    window.Shiny.setInputValue("cor_threshold_decision", true, { priority: "event" });
    window.Shiny.setInputValue("MinCor", 0, { priority: "event" });
    window.Shiny.setInputValue("particle_area_threshold", 1, {
      priority: "event",
    });
  });
  const pixelCalibrationCard = page.locator("#pixel_size").locator(
    "xpath=ancestor::*[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  await toggleCard(pixelCalibrationCard);
  await expectCardCollapsed(pixelCalibrationCard, false);
  const strategies = await page.locator("#particle_id_strategy").evaluate(
    (select) => Array.from(select.options, (option) => option.text)
  );
  expect(strategies.slice(0, 3)).toEqual([
    "Signal/Noise", "Correlation", "Signal/Noise and Correlation",
  ]);
  expect(strategies).toHaveLength(6);
  await pickerOption(page, "particle_id_strategy", "correlation");
  await page.locator("#pixel_size").fill("2");
  await page.locator("#pixel_size").press("Tab");
  await page.locator("#pixel_unit").fill("um");
  await page.locator("#pixel_unit").press("Tab");

  await stageLocalFiles(
    page, path.join(repo, "inst", "extdata", "CA_tiny_map.zip")
  );
  await page.locator("#run_analysis").click();
  await page.waitForFunction(() => {
    const select = document.getElementById("map_color");
    const options = Object.keys(select?.selectize?.options || {});
    const alert = document.querySelector(
      ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
    );
    if (alert) throw new Error(alert.textContent || "Unexpected analysis alert");
    return options.includes("Particle Unit");
  }, null, { timeout: 360000 });
  const particleAlert = page.locator(
    ".swal2-popup.swal2-show, .sweet-alert.showSweetAlert.visible"
  );
  await expect(particleAlert).toHaveCount(0);
  const mapChoices = await page.locator("#map_color").evaluate((select) =>
    Object.keys(select.selectize ? select.selectize.options : {})
  );
  expect(mapChoices).toEqual(expect.arrayContaining([
    "Particle Unit", "Material Class", "Match ID", "Match Value",
  ]));
  await expect(page.locator("#heatmapA.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 120000 });

  // Regression: clicking a collapsed Uploaded Metadata row must resolve one
  // representative source pixel. The former vector-valued selection blanked
  // Selection Metadata and left it unable to recover.
  const spectraCard = page.locator("#spectra_box");
  const sidebarToggle = page.locator("#mycardsidebar");
  await sidebarToggle.click();
  await expect(spectraCard).toHaveClass(/direct-chat-contacts-open/);
  const sidebar = spectraCard.locator(".direct-chat-contacts");
  await sidebar.getByRole("link", {
    name: "Uploaded Metadata", exact: true,
  }).click();
  const particleRows = sidebar.locator(
    "#sidebar_metadata .dataTables_scrollBody table tbody tr"
  );
  await expect(particleRows.first()).toBeVisible({ timeout: 60000 });
  const rowCount = await particleRows.count();
  await particleRows.nth(Math.max(0, rowCount - 1)).click();
  await expect(page.locator("#eventmetadata table tbody tr").first())
    .toBeVisible({ timeout: 60000 });
  await expect(page.locator("#eventmetadata")).not.toContainText("No data");
  await sidebarToggle.click();
  await expect(spectraCard).not.toHaveClass(/direct-chat-contacts-open/);
  const signalCard = page.locator("#threshold_decision").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  const correlationCard = page.locator("#cor_threshold_decision").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  await toggleCard(signalCard);
  await toggleCard(correlationCard);
  await expect(page.locator("#snr_plot.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 120000 });
  await expect(page.locator("#cor_plot.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 120000 });
  const histogramShapes = await page.evaluate(() => ({
    snr: document.getElementById("snr_plot")?.layout?.shapes || [],
    correlation: document.getElementById("cor_plot")?.layout?.shapes || [],
  }));
  expect(histogramShapes.snr).toHaveLength(0);
  expect(histogramShapes.correlation).toHaveLength(1);

  const heatmapContract = await page.locator("#heatmapA").evaluate((plot) => ({
    traceCount: plot.data?.length || 0,
    showscale: plot.data?.[0]?.showscale,
    xTitle: plot.layout?.xaxis?.title?.text,
    yTitle: plot.layout?.yaxis?.title?.text,
  }));
  // With thresholding disabled the canonical heatmap and selection overlay are
  // sufficient; a third rejection/image trace is conditional on source state.
  expect(heatmapContract.traceCount).toBeGreaterThanOrEqual(2);
  expect(heatmapContract.showscale).toBe(false);
  expect(heatmapContract.xTitle).toBe("X (um)");
  expect(heatmapContract.yTitle).toBe("Y (um)");
  await page.locator("#heatmap_legend_details").click();
  await expect(page.getByRole("dialog")).toContainText("Legend");
  await page.getByRole("dialog").getByRole("button", { name: "Close" }).click();

  for (const value of [
    "Particle Unit", "Material Class", "Match ID", "Match Value",
  ]) {
    await page.locator("#map_color").evaluate((select, next) => {
      select.selectize.setValue(next);
    }, value);
    await expect(page.locator("#heatmapA.js-plotly-plot .main-svg").first())
      .toBeVisible({ timeout: 120000 });
  }

  const strategyStatuses = {};
  for (const strategy of ["partial_collapse", "nonspatial_collapse"]) {
    await pickerOption(page, "particle_id_strategy", strategy);
    await expect(page.locator("#run_analysis")).toBeEnabled({ timeout: 60000 });
    await page.locator("#run_analysis").click();
    const modeLabel = strategy === "partial_collapse"
      ? "Spatial material-connected mode"
      : "Non-spatial spectral-cluster mode";
    await expect(page.locator("#particle_partition_status"))
      .toContainText(modeLabel, { timeout: 240000 });
    await expect(page.locator("#particle_partition_status"))
      .toContainText("Effective PCA components", { timeout: 240000 });
    await expect(page.locator("#particle_partition_status"))
      .toContainText("source-scoped K", { timeout: 240000 });
    strategyStatuses[strategy] = await page.locator(
      "#particle_partition_status"
    ).innerText();
    await expect(particleAlert).toHaveCount(0);
  }
  expect(strategyStatuses.partial_collapse)
    .not.toBe(strategyStatuses.nonspatial_collapse);
  await page.evaluate(() => {
    window.Shiny.setInputValue("threshold_decision", true, { priority: "event" });
    window.Shiny.setInputValue("MinSNR", -1e12, { priority: "event" });
    window.Shiny.setInputValue("MaxSNR", 1e300, { priority: "event" });
  });
  await pickerOption(page, "particle_id_strategy", "cluster_buster_1000");
  await page.locator("#run_analysis").click();
  await expect(page.locator("#particle_partition_status"))
    .toContainText("Cluster Buster 1000", { timeout: 360000 });
  await expect(particleAlert).toHaveCount(0);

  await page.evaluate(() => {
    window.Shiny.setInputValue("threshold_decision", false, { priority: "event" });
  });
  await pickerOption(page, "particle_id_strategy", "correlation");
  await expect(page.locator("#run_analysis")).toBeEnabled({ timeout: 60000 });
  await page.locator("#run_analysis").click();
  await page.waitForFunction(() => {
    const select = document.getElementById("map_color");
    return Object.keys(select?.selectize?.options || {}).includes("Particle Unit");
  }, null, { timeout: 240000 });
  await expect(page.locator("#run_analysis")).not.toHaveClass(
    /openspecy-run-running/, { timeout: 120000 }
  );
  await expect(page.locator("#particle_plot.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 120000 });
  await expect(page.locator("#material_plot.js-plotly-plot .main-svg").first())
    .toBeVisible({ timeout: 120000 });
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({
    timeout: 120000,
  });
  for (const id of ["material_area_plot", "plastic_threshold_plot"]) {
    await expect(page.locator("#" + id + " .main-svg").first())
      .toBeVisible({ timeout: 30000 });
  }
  const summary = await page.evaluate(() => {
    const area = document.getElementById("material_area_plot");
    const plastic = document.getElementById("plastic_threshold_plot");
    return {
      classes: Array.from(area.data[0].y), areas: Array.from(area.data[0].x),
      cutoffs: Array.from(plastic.data[0].x), shares: Array.from(plastic.data[0].y),
      series: plastic.data.map(trace => trace.name),
      areaShares: Array.from(plastic.data[2].y),
      cutoff: plastic.layout.shapes?.[0]?.x0,
    };
  });
  expect(summary.classes.at(-1)).toBe("All Materials");
  expect(summary.areas.at(-1)).toBeCloseTo(
    summary.areas.slice(0, -1).reduce((a, b) => a + b, 0)
  );
  expect(summary.cutoffs).toEqual(Array.from({ length: 11 }, (_, i) => i / 10));
  expect(summary.shares.at(-1)).toBe(0);
  expect(summary.series).toEqual([
    "All particles", "Particles above cutoff", "Total area", "Area above cutoff",
  ]);
  expect(summary.areaShares).toHaveLength(11);
  expect(summary.areaShares.at(-1)).toBe(0);
  expect(summary.cutoff).toBe(0);
  const plotSizes = await page.evaluate(() =>
    ["particle_plot", "material_plot", "plastic_threshold_plot", "material_area_plot"]
      .map(id => {
        const plot = document.getElementById(id);
        const rect = plot.getBoundingClientRect();
        return [Math.round(rect.width), Math.round(rect.height)];
      })
  );
  for (const [width, height] of plotSizes) {
    expect(Math.abs(width - plotSizes[0][0])).toBeLessThanOrEqual(1);
    expect(height).toBe(plotSizes[0][1]);
  }
  for (const id of ["material_plot", "material_area_plot"]) {
    const chart = page.locator("#" + id);
    await expect(chart.locator(".ytitle")).toHaveText("Material Class");
    await expect(chart.locator(".ytick")).toHaveCount(summary.classes.length);
  }
  const particlePlotGeometry = await page.locator(
    "#particle_summary_panel"
  ).evaluate((panel) => {
    const plot = panel.querySelector("#particle_plot");
    const plotContainer = plot?.querySelector(".plot-container");
    const svgContainer = plot?.querySelector(".svg-container");
    const panelStyle = getComputedStyle(panel);
    const panelContentWidth = panel.clientWidth -
      parseFloat(panelStyle.paddingLeft || "0") -
      parseFloat(panelStyle.paddingRight || "0");
    return {
      panelContentWidth,
      plotWidth: plot?.getBoundingClientRect().width || 0,
      plotContainerWidth: plotContainer?.getBoundingClientRect().width || 0,
      svgContainerWidth: svgContainer?.getBoundingClientRect().width || 0,
    };
  });
  expect(particlePlotGeometry.panelContentWidth).toBeGreaterThan(100);
  expect(particlePlotGeometry.plotWidth /
    particlePlotGeometry.panelContentWidth).toBeGreaterThanOrEqual(0.9);
  expect(particlePlotGeometry.plotContainerWidth /
    particlePlotGeometry.panelContentWidth).toBeGreaterThanOrEqual(0.9);
  expect(particlePlotGeometry.svgContainerWidth /
    particlePlotGeometry.panelContentWidth).toBeGreaterThanOrEqual(0.9);
  await page.locator("#analysis_summary_box").screenshot({
    path: testInfo.outputPath("particle-histogram-fills-summary-panel.png"),
  });
  const summaryPlotContract = await page.evaluate(() => ({
    particleHover: document.getElementById("particle_plot")?.data?.[0]
      ?.hovertemplate || "",
    materialHover: document.getElementById("material_plot")?.data?.[0]
      ?.text || [],
    materialErrors: document.getElementById("material_plot")?.data?.[0]
      ?.error_x?.array || [],
  }));
  const particleHover = [summaryPlotContract.particleHover].flat();
  expect(particleHover.length).toBeGreaterThan(0);
  expect(particleHover.every((text) =>
    text === "Count: %{y}<extra></extra>"
  )).toBe(true);
  const allMaterialsHover = summaryPlotContract.materialHover.find((text) =>
    text.includes("Material: All Materials")
  );
  const classHover = summaryPlotContract.materialHover.filter((text) =>
    !text.includes("Material: All Materials")
  );
  expect(allMaterialsHover).toContain("Total concentration RSD:");
  expect(classHover.length).toBeGreaterThan(0);
  expect(classHover.every((text) => text.includes("Concentration RSD:")))
    .toBe(true);
  expect(classHover.every((text) => !text.includes("Total concentration RSD:")))
    .toBe(true);
  expect(summaryPlotContract.materialHover.join("\n")).not.toContain(
    "Half-width:"
  );
  expect(summaryPlotContract.materialHover.join("\n")).not.toContain(
    "Uncertainty shown:"
  );
  expect(summaryPlotContract.materialErrors.length).toBeGreaterThan(0);

  expect(await page.locator("#particle_plot .barlayer .point path").count())
    .toBeGreaterThan(0);
  await page.evaluate(() => {
    const plot = document.getElementById("particle_plot");
    window.Plotly.Fx.hover(plot, [{ curveNumber: 0, pointNumber: 0 }]);
  });
  const particleTooltip = page.locator("#particle_plot .hoverlayer");
  await expect(particleTooltip).toContainText("Count:");
  const particleTooltipText = await particleTooltip.textContent();
  expect(particleTooltipText).not.toContain("%{");
  expect(particleTooltipText).not.toContain("Bin:");
  await page.locator("#analysis_summary_box").screenshot({
    path: testInfo.outputPath("particle-count-hover.png"),
  });

  const allMaterialsIndex = summaryPlotContract.materialHover.findIndex((text) =>
    text.includes("Material: All Materials")
  );
  const classIndex = summaryPlotContract.materialHover.findIndex((text) =>
    !text.includes("Material: All Materials")
  );
  expect(allMaterialsIndex).toBeGreaterThanOrEqual(0);
  expect(classIndex).toBeGreaterThanOrEqual(0);
  expect(await page.locator("#material_plot .barlayer .point path").count())
    .toBe(summaryPlotContract.materialHover.length);
  await page.evaluate((pointNumber) => {
    const plot = document.getElementById("material_plot");
    window.Plotly.Fx.hover(plot, [{ curveNumber: 0, pointNumber }]);
  }, allMaterialsIndex);
  const materialTooltip = page.locator("#material_plot .hoverlayer");
  await expect(materialTooltip).toContainText("Total concentration RSD:");
  let materialTooltipText = await materialTooltip.textContent();
  expect(materialTooltipText).not.toContain("Half-width:");
  expect(materialTooltipText).not.toContain("Uncertainty shown:");
  await page.evaluate((pointNumber) => {
    const plot = document.getElementById("material_plot");
    window.Plotly.Fx.hover(plot, [{ curveNumber: 0, pointNumber }]);
  }, classIndex);
  await expect(materialTooltip).toContainText("Concentration RSD:");
  materialTooltipText = await materialTooltip.textContent();
  expect(materialTooltipText).not.toContain("Total concentration RSD:");
  expect(materialTooltipText).not.toContain("Half-width:");
  expect(materialTooltipText).not.toContain("Uncertainty shown:");
  await page.locator("#analysis_summary_box").screenshot({
    path: testInfo.outputPath("material-class-hover.png"),
  });

  await waitForStableSelectizeGeneration(
    page.locator("#download_selection"), "Thresholded Particles",
    { timeout: 120000 }
  );
  await page.locator("#download_selection").evaluate((select) => {
    select.selectize.setValue("Thresholded Particles");
  });
  await expect(page.locator("#particle_outputs_selected input:checked"))
    .toHaveCount(4);
  const download = await consumeDownload(page);
  expect(download.filename).toMatch(/^Thresholded-Particles-.*\.zip$/i);
  expect(download.content.subarray(0, 2).toString("ascii")).toBe("PK");
  const archiveList = spawnSync("tar", ["-tf", download.path], {
    encoding: "utf8",
  });
  expect(archiveList.status).toBe(0);
  expect(archiveList.stdout).toEqual(expect.stringContaining(
    "particle_summary.csv"
  ));
  const particleSummary = spawnSync(
    "tar", ["-xOf", download.path, "particle_summary.csv"],
    { encoding: "utf8" }
  );
  expect(particleSummary.status).toBe(0);
  const particleSummaryHeader = particleSummary.stdout.split(/\r?\n/, 1)[0]
    .split(",");
  for (const field of [
    "particle_count", "total_particle_count", "percentage",
    "confidence_level", "percentage_uncertainty", "percentage_ci_lower",
    "percentage_ci_upper", "total_concentration_rsd",
  ]) {
    expect(particleSummaryHeader).toContain(field);
  }
  for (const figure of [
    "signal_noise_histogram.png", "correlation_histogram.png",
    "material_class_heatmap.png", "match_id_heatmap.png",
    "match_value_heatmap.png", "particle_unit_heatmap.png",
    "material_class_legend.png", "match_value_legend.png",
    "material_summary.png", "material_area.png", "plastic_by_correlation.png",
    "particle_size_distribution.png",
  ]) {
    expect(archiveList.stdout).toEqual(expect.stringContaining(figure));
  }
  const heatmapFiles = [
    "material_class_heatmap.png", "match_id_heatmap.png",
    "match_value_heatmap.png", "particle_unit_heatmap.png",
  ];
  const heatmapDimensions = heatmapFiles.map((figure) => {
    const extracted = spawnSync("tar", ["-xOf", download.path, figure], {
      encoding: null,
    });
    expect(extracted.status).toBe(0);
    expect(extracted.stdout.subarray(1, 4).toString("ascii")).toBe("PNG");
    return [
      extracted.stdout.readUInt32BE(16), extracted.stdout.readUInt32BE(20),
    ].join("x");
  });
  expect(new Set(heatmapDimensions)).toEqual(new Set(["1200x1050"]));
  const particleDetails = spawnSync(
    "tar", ["-xOf", download.path, "particle_details.csv"],
    { encoding: "utf8" }
  );
  expect(particleDetails.status).toBe(0);
  const particleHeader = particleDetails.stdout.split(/\r?\n/, 1)[0]
    .split(",");
  for (const field of [
    "Material Class", "Correlation", "Signal Over Noise", "Area (um^2)",
    "Perimeter (um)", "Rectangular Minimum (um)", "Feret Minimum (um)",
    "Feret Maximum (um)",
    "Convex Hull Area (um^2)", "Estimated Volume (um^3)",
    "First X (um)", "First Y (um)", "File Name",
  ]) {
    expect(particleHeader).toContain(field);
  }

  // A rejected map pixel is deliberately not snapped to the nearest retained
  // particle. Choose a threshold just above the smallest distinct S/N value
  // so the map contains both retained and rejected pixels, then click the
  // black rejection layer directly.
  const snrCutoff = await page.locator("#snr_plot").evaluate((plot) => {
    const values = (plot.data || []).flatMap((trace) => trace.x || [])
      .map(Number).filter(Number.isFinite).sort((a, b) => a - b);
    const distinct = values.filter((value, index) =>
      index === 0 || value !== values[index - 1]
    );
    if (distinct.length < 2) throw new Error("Test map needs distinct S/N values");
    return (distinct[0] + distinct[1]) / 2;
  });
  await page.evaluate((cutoff) => {
    window.Shiny.setInputValue("threshold_decision", true, { priority: "event" });
    window.Shiny.setInputValue("MinSNR", cutoff, { priority: "event" });
    window.Shiny.setInputValue("MaxSNR", 1e12, { priority: "event" });
  }, snrCutoff);
  await pickerOption(page, "particle_id_strategy", "signal_correlation");
  await expect(page.locator("#run_analysis")).toBeVisible({ timeout: 60000 });
  await expect(page.locator("#run_analysis")).toBeEnabled({ timeout: 60000 });
  await page.locator("#run_analysis").click();
  await page.waitForFunction(() => {
    const plot = document.getElementById("heatmapA");
    const rejected = plot?.data?.[1]?.z || [];
    const primary = plot?.data?.[0]?.z || [];
    const hasRejected = rejected.some((row) => row.some(Number.isFinite));
    const hasRetained = primary.some((row) => row.some(Number.isFinite));
    return hasRejected && hasRetained;
  }, null, { timeout: 240000 });
  await page.screenshot({
    path: testInfo.outputPath("in-memory-particle-analysis.png"), fullPage: true,
  });
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  expect(severeErrors).toEqual([]);
});

test("local app renders spectra, matches, and one informative progress overlay", async ({ page }, testInfo) => {
  test.setTimeout(900000);
  const severeErrors = [];
  const popups = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|package .* not found|there is no package|pinned build requires/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));
  page.on("popup", (popup) => popups.push(popup.url()));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await expect(page.locator("#active_spectrum_status")).toHaveCount(0);
  const minMaxControl = page.getByText("Min-Max Normalize", { exact: true });
  await expect(minMaxControl).toBeHidden();
  await expect(page.locator("#placeholder1")).toHaveCount(0);
  await expect(page.locator("#heatmap_frame")).toBeHidden();
  await expect(page.locator("#MyPlotC.js-plotly-plot .main-svg").first()).toBeVisible({ timeout: 60000 });
  await expect(page.locator("#MyPlotC .annotation-text")).toHaveText(
    "Upload some data to get started."
  );
  await expect(page.locator("#MyPlotC .xaxislayer-above")).toBeAttached();
  await expect(page.locator("#MyPlotC .yaxislayer-above")).toBeAttached();
  expect(await nonemptyTraces(page)).toEqual([]);
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden();
  await expect(page.locator("#help_switch, #theme_switch")).toHaveCount(0);

  const settingsCard = page.locator("#analysis_settings_box");
  const downloadCard = page.locator("#download_panel_box");
  await expectCardCollapsed(settingsCard);
  await expectCardCollapsed(downloadCard);
  await expectEqualWidthAndTop(settingsCard, downloadCard);
  await expect(page.locator(
    '[data-toggle="popover"], [data-bs-toggle="popover"], .popover'
  )).toHaveCount(0);

  for (const tabName of ["Preprocessing", "Identification", "Advanced", "Quantification"]) {
    const tab = page.getByRole("link", { name: tabName, exact: true });
    await expect(tab).toBeVisible();
    await tab.click();
    await expectCardCollapsed(settingsCard, false);
    await expect(tab).toHaveClass(/active/);
    if (tabName === "Advanced") {
      const advancedPane = page.locator("#simple_metadata").locator(
        "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' tab-pane ')][1]"
      );
      const advancedCards = advancedPane.locator(".card");
      const advancedCount = await advancedCards.count();
      expect(advancedCount).toBeGreaterThan(0);
      for (let index = 0; index < advancedCount; index += 1) {
        const card = advancedCards.nth(index);
        const collapsible = await card.locator(
          ':scope > .card-header [data-card-widget="collapse"]'
        ).count();
        const settingsLoader = await card.locator("#settings_preset").count();
        if (collapsible && !settingsLoader) {
          await expect(card).toHaveClass(/collapsed-card/);
        }
      }
    }
    if (tabName === "Preprocessing") {
      await expect(minMaxControl).toBeVisible();
      await expect(page.locator("#spike_decision")).not.toBeChecked();
      const saturationSwitch = page.locator("#saturation_decision");
      await expect(saturationSwitch).not.toBeChecked();
      await expect(page.locator("#spike_method")).toHaveValue(
        "mad_prominence_width"
      );
      await expect(page.locator("#spike_direction")).toHaveValue("both");
      await expect(page.locator("#spike_width_threshold")).toHaveValue("2");
      await expect(page.locator("#spike_noise_multiplier")).toHaveValue("10");
      await expect(page.locator("#spike_interpolation_window")).toHaveValue("5");
      await expect(page.locator("#spike_residual_threshold")).toHaveValue("8");
      await expect(page.locator("#saturation_mode")).toHaveValue("auto");
      const preprocessingPane = page.locator("#spike_decision").locator(
        "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' tab-pane ')][1]"
      );
      const preprocessingTitles = await preprocessingPane.locator(
        ".card > .card-header .card-title"
      ).allTextContents();
      expect(preprocessingTitles.slice(-2).map((text) => text.trim())).toEqual([
        "Remove Isolated Spikes", "Remove Saturated Ranges",
      ]);
      const spikeCard = page.locator("#spike_decision").locator(
        "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
      );
      if (await spikeCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
        await toggleCard(spikeCard);
      }
      await expect(spikeCard).toContainText(
        "Legacy robust local residual compares each point"
      );
      await toggleCard(spikeCard);
      const saturationCard = saturationSwitch.locator(
        "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
      );
      if (await saturationCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
        await toggleCard(saturationCard);
      }
      await expect(saturationCard).toContainText(
        "Detector Ceiling is expressed in the uploaded intensity units"
      );
      await toggleCard(saturationCard);
      await saturationSwitch.check({ force: true });
      await expectEnabledSwitchColors(page, "saturation_decision");
      const rangeSwitch = page.locator("#range_automate");
      const rangeCard = rangeSwitch.locator(
        "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
      );
      if (await rangeCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
        await toggleCard(rangeCard);
      }
      const manualBounds = page.locator("#manual_range_bounds");
      const minRange = page.locator("#MinRange");
      const maxRange = page.locator("#MaxRange");
      await expect(minRange).toBeDisabled();
      await expect(maxRange).toBeDisabled();
      await expect(manualBounds).toHaveClass(/openspecy-inputs-disabled/);
      expect(await manualBounds.evaluate((element) =>
        Number(getComputedStyle(element).opacity)
      )).toBeLessThan(0.7);
      await rangeCard.screenshot({
        path: testInfo.outputPath("local-app-automatic-range-disabled.png"),
      });
      await rangeSwitch.uncheck({ force: true });
      await expect(minRange).toBeEnabled();
      await expect(maxRange).toBeEnabled();
      await expect(manualBounds).not.toHaveClass(/openspecy-inputs-disabled/);
      await rangeSwitch.check({ force: true });
      await expect(minRange).toBeDisabled();
      await expect(maxRange).toBeDisabled();
      await expect(page.locator("#openspecy_busy_overlay")).toBeHidden();
      await toggleCard(rangeCard);
    }
    await toggleCard(settingsCard);
    await expectCardCollapsed(settingsCard);
  }

  await page.getByRole("link", { name: "Quantification", exact: true }).click();
  await expectCardCollapsed(settingsCard, false);
  await expect(page.locator("#quant_ratio_name")).toBeVisible();
  await expect(page.locator("#quant_ratio_add")).toBeVisible();
  const ratioNumericIds = [
    "quant_numerator_area_min", "quant_numerator_area_max",
    "quant_denominator_area_min", "quant_denominator_area_max",
    "quant_numerator_peak", "quant_denominator_peak",
  ];
  for (const id of ratioNumericIds) {
    await expect(page.locator(`#${id}`)).toBeAttached();
    await expect(page.locator(`#${id}`)).toHaveAttribute("type", "number");
  }
  await expect(page.locator("#quant_measurement_enabled")).toHaveCount(0);
  const measurementCard = page.locator("#quant_measurement_name").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  await expect(measurementCard.locator(":scope > .card-header"))
    .toContainText("Single Measurements");
  await expect(page.locator("#quant_measurement_name")).toBeVisible();
  await expect(page.locator("#quant_measurement_area_min")).toHaveAttribute(
    "type", "number"
  );
  await expect(page.locator("#quant_measurement_area_max")).toHaveAttribute(
    "type", "number"
  );
  await expect(page.locator("#quant_measurement_wavenumber")).toHaveAttribute(
    "type", "number"
  );
  await expectInformationalDetails(page);
  // spike_decision now defaults off; explicitly enable it to exercise the
  // same "what does an enabled switch look like" check this always did.
  await page.locator("#spike_decision").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(page.locator("#spike_decision")).toBeChecked();
  await expectEnabledSwitchColors(page, "spike_decision");
  await toggleCard(settingsCard);
  await expectCardCollapsed(settingsCard);

  const downloadButtonStyle = await page.locator("#download_data").evaluate((button) => {
    const box = button.getBoundingClientRect();
    const titleBox = button.closest(".card-title")?.getBoundingClientRect();
    return {
      width: box.width,
      titleWidth: titleBox?.width || 0,
      whiteSpace: getComputedStyle(button).whiteSpace,
      gap: parseFloat(getComputedStyle(button).columnGap || getComputedStyle(button).gap),
    };
  });
  expect(downloadButtonStyle.width).toBeGreaterThanOrEqual(270);
  expect(Math.abs(
    downloadButtonStyle.width - downloadButtonStyle.titleWidth
  )).toBeLessThanOrEqual(2);
  expect(downloadButtonStyle.whiteSpace).toBe("nowrap");
  expect(downloadButtonStyle.gap).toBeGreaterThanOrEqual(8);

  const supportButton = page.locator("#support_openspecy");
  await expect(supportButton).toBeVisible();
  await expect(page.locator(".main-header .navbar-right #support_openspecy"))
    .toHaveCount(1);
  await expect(supportButton).toContainText("Support Open Source Software");
  await supportButton.click();
  const donationModal = page.locator(".modal-content");
  await expect(donationModal).toBeVisible();
  await expect(donationModal).toContainText("Help Support Us!");
  await expect(donationModal.locator("a.openspecy-donation-link")).toHaveCount(6);
  await expect(donationModal.locator("a.openspecy-donation-link").first())
    .toHaveAttribute("href", /^https:\/\/www\.paypal\.com\/donate\//);
  await donationModal.getByRole("button", { name: "Close", exact: true }).click();
  await expect(donationModal).toBeHidden();

  await expect(page.locator("#download_selection")).toHaveValue("Test Data");
  await expect(page.locator("#download_data")).toHaveText("Download Test Data");
  const testDataDownload = await consumeDownload(page);
  expect(testDataDownload.filename).toMatch(/^Test-Data-.*\.csv$/i);
  const testDataText = testDataDownload.content.toString("utf8");
  expect(testDataText.split(/\r?\n/)[0]).toMatch(/wavenumber,intensity/i);
  expect(testDataText.split(/\r?\n/).filter(Boolean).length).toBeGreaterThan(100);

  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard, false);
  await selectizeOption(page, "download_selection", "Test Map");
  await expect(page.locator("#download_data")).toHaveText("Download Test Map");
  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard);
  const testMapDownload = await consumeDownload(page);
  expect(testMapDownload.filename).toMatch(/^Test-Map-.*\.zip$/i);
  expect(testMapDownload.content.subarray(0, 2).toString("ascii")).toBe("PK");
  await page.screenshot({ path: testInfo.outputPath("local-app-empty-spectrum.png"), fullPage: true });

  await page.evaluate(() => {
    window.__openspecySmoke = {
      phases: [], elapsed: [], progress: [], visible: [], progressNodes: 0,
    };
    const record = () => {
      const state = window.__openspecySmoke;
      const html = document.documentElement;
      const phase = document.getElementById("openspecy_busy_message")?.textContent || "";
      const elapsed = document.getElementById("openspecy_busy_elapsed")?.textContent || "";
      if (phase && state.phases[state.phases.length - 1] !== phase) state.phases.push(phase);
      if (elapsed && state.elapsed[state.elapsed.length - 1] !== elapsed) state.elapsed.push(elapsed);
      const showing = html.classList.contains("openspecy-busy-visible");
      const progress = Number(document.getElementById("openspecy_busy_progress")
        ?.getAttribute("aria-valuenow"));
      if (showing && Number.isFinite(progress) &&
          state.progress[state.progress.length - 1] !== progress) {
        state.progress.push(progress);
      }
      if (state.visible[state.visible.length - 1] !== showing) state.visible.push(showing);
    };
    window.__openspecySmokeObserver = new MutationObserver((mutations) => {
      for (const mutation of mutations) {
        for (const node of mutation.addedNodes || []) {
          if (node.nodeType === 1 &&
              (node.matches?.(".shiny-progress-container, .shiny-progress-notification") ||
               node.querySelector?.(".shiny-progress-container, .shiny-progress-notification"))) {
            window.__openspecySmoke.progressNodes += 1;
          }
        }
      }
      record();
    });
    window.__openspecySmokeObserver.observe(document.documentElement, {
      attributes: true, childList: true, subtree: true, characterData: true,
    });
    record();
  });

  const ramanText = fs.readFileSync(
    path.join(repo, "inst", "extdata", "raman_hdpe.csv"),
    "utf8"
  );
  const ramanBatch = ramanText.split(/\r?\n/).map((line, index) => {
    if (!line) return line;
    if (index === 0) return `${line},duplicate_intensity`;
    return `${line},${line.split(",")[1]}`;
  }).join("\n");
  const batchPath = testInfo.outputPath("raman_hdpe_batch.csv");
  fs.writeFileSync(batchPath, ramanBatch, "utf8");
  await stageLocalFiles(page, batchPath);
  await page.locator("#run_analysis").click();
  const overlay = page.locator("#openspecy_busy_overlay");
  await expect(overlay).toBeVisible({ timeout: 30000 });
  const elapsedBefore = await page.locator("#openspecy_busy_elapsed").textContent();
  await page.waitForTimeout(1200);
  const elapsedAfter = await page.locator("#openspecy_busy_elapsed").textContent();
  expect(elapsedAfter).not.toEqual(elapsedBefore);
  const progressBar = page.locator("#openspecy_busy_progress");
  await expect(progressBar).toHaveAttribute("role", "progressbar");
  await expect.poll(async () => Number(await progressBar.getAttribute("aria-valuenow")))
    .toBeGreaterThan(0);
  await page.screenshot({ path: testInfo.outputPath("local-app-analysis-progress.png"), fullPage: true });

  const firstMatch = page.locator("#event table tbody tr").first();
  await expect(firstMatch).toContainText(/poly(?:\(ethylene\)|ethylene)/i, {
    timeout: 240000,
  });
  await expect(page.locator("#MyPlotC.js-plotly-plot .main-svg").first()).toBeVisible();
  await expect.poll(() => nonemptyTraces(page), { timeout: 240000 }).toHaveLength(3);
  const traces = await nonemptyTraces(page);
  expect(traces.every((trace) => trace.points > 100)).toBe(true);
  expect(traces.map((trace) => trace.name)).toEqual([
    "Raw spectrum", "Active spectrum", "Identification match",
  ]);
  const rawTrace = traces.find((trace) => trace.name === "Raw spectrum");
  const processedTrace = traces.find((trace) => trace.name === "Active spectrum");
  const referenceTrace = traces.find((trace) => trace.name === "Identification match");
  expect(rawTrace).toBeDefined();
  expect(processedTrace).toBeDefined();
  expect(referenceTrace).toBeDefined();
  expect(String(rawTrace.color)).toMatch(/rgba\(203[, ]+213[, ]+225[, ]+0\.24\)/i);
  expect(String(processedTrace.color).toUpperCase()).toMatch(/#FFF(?:FFF)?|RGB\(255[, ]+255[, ]+255\)/);
  expect(referenceTrace.dash).toBe("dot");
  expect(String(referenceTrace.color).toUpperCase()).toMatch(/#FB7185|RGB\(251[, ]+113[, ]+133\)/);
  await expect(page.locator("#MyPlotC .legendtext")).toHaveText([
    "Raw spectrum", "Active spectrum", "Identification match", "Peak positions",
  ]);
  const desktopLegend = await page.locator("#MyPlotC").evaluate((plot) => ({
    orientation: plot.layout.legend.orientation,
    x: plot.layout.legend.x,
    y: plot.layout.legend.y,
    topMargin: plot.layout.margin.t,
    rightMargin: plot.layout.margin.r,
  }));
  expect(desktopLegend).toMatchObject({ orientation: "h", x: 0 });
  expect(desktopLegend.y).toBeGreaterThan(1);
  expect(desktopLegend.topMargin).toBeGreaterThanOrEqual(70);
  expect(desktopLegend.rightMargin).toBeLessThan(40);

  const qualityControls = [
    { status: "automatic", label: /Automatic Corrections Made/i },
    { status: "warning", label: /Warnings/i },
    { status: "success", label: /Successes/i },
  ];
  for (const { status, label } of qualityControls) {
    const button = page.locator(`#quality_${status}_details`);
    await expect(button).toBeVisible();
    await expect(button).toContainText(label);
    await expect(page.locator(`#quality_${status}_count`)).toHaveText(/^\d+$/);
  }
  const qualityControlGroup = page.locator(".openspecy-quality-controls");
  await expect(qualityControlGroup.locator("button.openspecy-quality-button"))
    .toHaveCount(3);
  await expect(qualityControlGroup).not.toContainText(/\bErrors?\b/i);
  await expect(page.locator("#correlation_head")).toHaveCount(0);
  const successColors = await page.locator("#quality_success_details")
    .evaluate((button) => {
      const icon = button.querySelector(".openspecy-quality-icon-success");
      return {
        border: getComputedStyle(button).borderColor,
        background: getComputedStyle(button).backgroundColor,
        icon: icon ? getComputedStyle(icon).color : "",
      };
    });
  // The button is filled with its semantic color (not just bordered) so it
  // reads as clickable; the icon/text switch to the dark canvas color for
  // contrast against that fill, matching the Run button's own dirty-state
  // convention (dark text on a bright fill).
  expect(successColors).toEqual({
    border: "rgb(34, 197, 94)",
    background: "rgb(34, 197, 94)",
    icon: "rgb(5, 11, 20)",
  });

  const automaticCount = Number(
    await page.locator("#quality_automatic_count").textContent()
  );
  expect(await page.locator("#quality_automatic_details").evaluate((button) =>
    button.classList.contains("openspecy-automatic-applied")
  )).toBe(automaticCount > 0);
  await page.locator("#quality_automatic_details").click();
  let qualityModal = page.locator(".modal-content:visible");
  await expect(qualityModal).toContainText("Automatic corrections made");
  await expect(qualityModal.locator(".openspecy-quality-finding-automatic"))
    .toHaveCount(4);
  for (const label of [
    "Spike correction", "Saturation restriction", "CO2 flattening",
    "High-tail range restriction",
  ]) {
    await expect(qualityModal).toContainText(label);
  }
  const saturationFinding = qualityModal.locator(
    ".openspecy-quality-finding-automatic",
    { hasText: "Saturation restriction" }
  );
  await expect(saturationFinding).not.toContainText(/disabled/i);
  const spikeFinding = qualityModal.locator(
    ".openspecy-quality-finding-automatic",
    { hasText: "Spike correction" }
  );
  await expect(spikeFinding).not.toContainText(/correctable spikes remain/i);
  if (/Status:\s*applied/i.test(await spikeFinding.textContent())) {
    await expect(spikeFinding).toContainText(/Corrected \d+ spike region/i);
    await expect(spikeFinding).toContainText(/cm\^-1/i);
  }
  const co2Finding = qualityModal.locator(
    ".openspecy-quality-finding-automatic",
    { hasText: "CO2 flattening" }
  );
  if (/Status:\s*applied/i.test(await co2Finding.textContent())) {
    await expect(co2Finding).toContainText(/Flattened 2200-2400 cm\^-1/i);
  }
  const tailFinding = qualityModal.locator(
    ".openspecy-quality-finding-automatic",
    { hasText: "High-tail range restriction" }
  );
  if (/Status:\s*applied/i.test(await tailFinding.textContent())) {
    await expect(tailFinding).toContainText(
      /Restricted the shared wavenumber axis from .* to .* cm\^-1/i
    );
  }
  await qualityModal.getByRole("button", { name: "Close", exact: true }).click();
  await expect(qualityModal).toBeHidden();

  const modalTestIds = {};
  for (const status of ["warning", "success"]) {
    const expectedCount = Number(
      await page.locator(`#quality_${status}_count`).textContent()
    );
    await page.locator(`#quality_${status}_details`).click();
    qualityModal = page.locator(".modal-content:visible");
    await expect(qualityModal).toContainText(
      status === "warning" ? "Spectral quality warnings" :
        "Successful spectral checks"
    );
    const findings = qualityModal.locator(".openspecy-quality-finding");
    await expect(findings).toHaveCount(expectedCount);
    modalTestIds[status] = await findings.evaluateAll(
      (items, expectedStatus) => items.map((finding) => ({
        status: finding.dataset.qualityStatus,
        testId: finding.dataset.qualityTestId,
        hasExpectedClass: finding.classList.contains(
          `openspecy-quality-finding-${expectedStatus}`
        ),
        border: getComputedStyle(finding).borderColor,
      })),
      status
    );
    expect(modalTestIds[status].every((finding) =>
      finding.status === status && finding.hasExpectedClass
    )).toBe(true);
    const expectedBorder = status === "warning" ?
      "rgb(250, 204, 21)" : "rgb(34, 197, 94)";
    expect(modalTestIds[status].every((finding) =>
      finding.border === expectedBorder
    )).toBe(true);
    if (expectedCount > 0 && status === "warning") {
      await expect(qualityModal).toContainText("Interpretation:");
      await expect(qualityModal).toContainText("Action:");
    }
    if (expectedCount > 0 && status === "success") {
      await expect(qualityModal).not.toContainText("Interpretation:");
      await expect(qualityModal).not.toContainText("Action:");
      await expect(qualityModal).not.toContainText(/check passed/i);
    }
    await qualityModal.getByRole("button", { name: "Close", exact: true }).click();
    await expect(qualityModal).toBeHidden();
  }
  expect(new Set([
    ...modalTestIds.warning.map((finding) => finding.testId),
    ...modalTestIds.success.map((finding) => finding.testId),
  ]).size).toBe(
    modalTestIds.warning.length + modalTestIds.success.length
  );
  const correlationFindings = [
    ...modalTestIds.warning,
    ...modalTestIds.success,
  ].filter((finding) =>
    finding.testId.endsWith(":correlation_threshold")
  );
  expect(correlationFindings).toHaveLength(1);
  expect(correlationFindings[0].status).toBe("success");

  await expect(page.locator("#map_color")).toBeAttached();
  await expect(page.locator("#map_color")).toHaveValue("Material Class");
  const heatmapSvg = page.locator("#heatmapA.js-plotly-plot .main-svg").first();
  await expect(heatmapSvg).toBeVisible({ timeout: 30000 });
  const categoricalMapSignature = await page.locator("#heatmapA").evaluate(
    (plot) => JSON.stringify({
      z: plot.data?.[0]?.z, colorscale: plot.data?.[0]?.colorscale,
    })
  );
  await selectizeOption(page, "map_color", "Match Value");
  await expect.poll(async () => page.locator("#heatmapA").evaluate(
    (plot) => JSON.stringify({
      z: plot.data?.[0]?.z, colorscale: plot.data?.[0]?.colorscale,
    })
  ), {
    timeout: 30000,
  }).not.toBe(categoricalMapSignature);
  await page.screenshot({
    path: testInfo.outputPath("local-app-scalable-heatmap.png"),
    fullPage: true,
  });
  await selectizeOption(page, "map_color", "Material Class");
  await expect(heatmapSvg).toBeVisible({ timeout: 30000 });
  await expect(page.locator("#eventmetadata table")).toBeVisible();
  await expect(page.locator("#heatmap_frame")).toBeVisible();
  await expect(page.locator("#collapse_decision")).not.toBeChecked();
  await expect(overlay).toBeHidden({ timeout: 30000 });

  await expect(overlay).toBeHidden();
  const spectraCard = page.locator("#spectra_box");
  const summaryCard = page.locator("#analysis_summary_box");
  await expect(summaryCard).toBeVisible();
  const [spectraBox, summaryBox, viewport] = await Promise.all([
    spectraCard.boundingBox(),
    summaryCard.boundingBox(),
    page.evaluate(() => ({ width: window.innerWidth })),
  ]);
  expect(spectraBox).not.toBeNull();
  expect(summaryBox).not.toBeNull();
  expect(Math.abs(spectraBox.width - summaryBox.width)).toBeLessThanOrEqual(2);
  expect(Math.abs(spectraBox.x - summaryBox.x)).toBeLessThanOrEqual(2);
  expect(spectraBox.width).toBeGreaterThanOrEqual(viewport.width * 0.85);
  await expectSummaryRowsFilled(page);

  const themeVariables = await page.evaluate(() => {
    const style = getComputedStyle(document.documentElement);
    return {
      panel: style.getPropertyValue("--openspecy-panel").trim(),
      panel2: style.getPropertyValue("--openspecy-panel-2").trim(),
      border: style.getPropertyValue("--openspecy-border").trim(),
      accent: style.getPropertyValue("--openspecy-accent").trim(),
    };
  });
  expect(Object.values(themeVariables).every(Boolean)).toBe(true);
  await expectDarkBlueSurface(page.locator(".main-header"));
  await expectDarkBlueSurface(page.locator(".main-footer"));
  await expectDarkBlueSurface(settingsCard);
  await expectDarkBlueSurface(downloadCard);
  await expectDarkBlueSurface(spectraCard);
  await expectDarkBlueSurface(summaryCard);
  await expectBlueBorder(settingsCard);
  await expectBlueBorder(downloadCard);
  await expectBlueBorder(spectraCard);
  await expectBlueBorder(summaryCard);
  await expectBlueBorder(page.locator("#MyPlotC").locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  ));
  await expectDarkBlueSurface(page.locator("#download_selection + .selectize-control .selectize-input"));
  await expectDarkBlueSurface(page.locator("#event table tbody td").first());
  const sidebarToggle = page.locator("#mycardsidebar");
  await expect(sidebarToggle).toBeVisible();
  await sidebarToggle.click();
  await expect(spectraCard).toHaveClass(/direct-chat-contacts-open/);
  const matchSidebar = spectraCard.locator(".direct-chat-contacts");
  await expect(matchSidebar).toBeVisible();
  await expectDarkBlueSurface(matchSidebar);
  await expect(matchSidebar.locator("#sidebar_tables")).toBeVisible();
  await expect(matchSidebar).toContainText("Library Matches");
  await expect(matchSidebar).toContainText("Uploaded Metadata");
  await sidebarToggle.click();
  await expect(spectraCard).not.toHaveClass(/direct-chat-contacts-open/);
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  await expect(overlay).toBeHidden({ timeout: 30000 });
  await page.waitForTimeout(2200);
  await expect(overlay).toBeHidden();

  const progressState = await page.evaluate(() => window.__openspecySmoke);
  expect(progressState.progressNodes).toBe(0);
  expect(progressState.phases.length).toBeGreaterThanOrEqual(3);
  expect(progressState.phases.join(" ")).toMatch(/Preprocessing|reference library|Identifying|Rendering/i);
  expect(progressState.phases.join(" ")).toMatch(/reference library/i);
  expect(progressState.elapsed.length).toBeGreaterThanOrEqual(2);
  // Browser rendering can coalesce several progressbar attribute mutations
  // during a fast two-spectrum run; at least one observed value plus the
  // phase history and minimum reached percentage proves useful progress.
  expect(progressState.progress.length).toBeGreaterThanOrEqual(1);
  // Identification of this two-spectrum fixture can finish inside the
  // overlay debounce. Reference loading is the last guaranteed visible
  // long-running phase; larger matching jobs expose the later 76% phase.
  expect(Math.max(...progressState.progress)).toBeGreaterThanOrEqual(52);
  expect(progressState.progress.every((value) => value >= 0 && value <= 100)).toBe(true);
  await testInfo.attach("progress-state", {
    body: JSON.stringify(progressState, null, 2),
    contentType: "application/json",
  });

  // Nothing recomputes until Run is clicked again, even after a settings
  // change that would otherwise matter (here, turning on baseline
  // correction and picking its method).
  await page.getByRole("link", { name: "Preprocessing", exact: true }).click();
  await expectCardCollapsed(settingsCard, false);
  const baselineSwitch = page.locator("#baseline_decision");
  await expect(baselineSwitch).not.toBeChecked();
  const baselineCard = baselineSwitch.locator(
    "xpath=ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' card ')][1]"
  );
  if (await baselineCard.evaluate((card) => card.classList.contains("collapsed-card"))) {
    await toggleCard(baselineCard);
  }
  const tracesBeforeMutedChange = await nonemptyTraces(page);
  const matchBeforeMutedChange = await firstMatch.textContent();
  await resetProgressProbe(page);
  await selectizeOption(page, "baseline_method", "fill_peaks");
  await page.waitForTimeout(1300);
  await expect(overlay).toBeHidden();
  expect(await nonemptyTraces(page)).toEqual(tracesBeforeMutedChange);
  expect(await firstMatch.textContent()).toEqual(matchBeforeMutedChange);
  const mutedBaselineState = await page.evaluate(() => window.__openspecySmoke);
  expect(mutedBaselineState.phases).toEqual(["Preparing analysis..."]);
  expect(mutedBaselineState.visible).toEqual([false]);

  await resetProgressProbe(page);
  await baselineSwitch.check({ force: true });
  await page.waitForTimeout(1300);
  await expect(overlay).toBeHidden();
  expect(await nonemptyTraces(page)).toEqual(tracesBeforeMutedChange);
  expect(await firstMatch.textContent()).toEqual(matchBeforeMutedChange);
  await expect(page.locator("#run_analysis")).toBeEnabled({ timeout: 60000 });
  await page.locator("#run_analysis").click();
  await expect.poll(async () => (
    await page.evaluate(() => window.__openspecySmoke.phases.join(" "))
  ), { timeout: 120000 }).toMatch(/Preprocessing spectra/i);
  await expect.poll(async () => (
    await page.evaluate(() => window.__openspecySmoke.phases.join(" "))
  ), { timeout: 240000 }).toMatch(/Identifying spectra|Rendering results/i);
  await expect(firstMatch).toContainText(/poly(?:\(ethylene\)|ethylene)/i, {
    timeout: 240000,
  });
  await expect(overlay).toBeHidden({ timeout: 120000 });

  // Draft ratios and single measurements never trigger the analysis
  // pipeline on their own -- only clicking Run does. Every wavenumber
  // control is a fine-grained numeric input, not a range slider.
  await page.getByRole("link", { name: "Quantification", exact: true }).click();
  await resetProgressProbe(page);
  const quantificationInputState = await page.evaluate((ids) => ids.map((id) => {
    const input = document.getElementById(id);
    return {
      id,
      type: input?.type || "",
      step: Number(input?.step),
      hasRangeSlider: Boolean(
        window.jQuery && window.jQuery(input).data("ionRangeSlider")
      ),
    };
  }), [
    ...ratioNumericIds,
    "quant_measurement_area_min", "quant_measurement_area_max",
    "quant_measurement_wavenumber",
  ]);
  expect(quantificationInputState.every((input) =>
    input.type === "number" && Number.isFinite(input.step) && input.step > 0 &&
    !input.hasRangeSlider
  )).toBe(true);
  await page.locator("#quant_numerator_area_min").fill("1650.5");
  await page.locator("#quant_numerator_area_max").fill("1849.5");
  await page.locator("#quant_denominator_area_min").fill("1420.5");
  await page.locator("#quant_denominator_area_max").fill("1499.5");
  await expect(page.locator("#quant_numerator_area_min")).toHaveValue("1650.5");
  await page.locator("#quant_ratio_name").fill("Custom Carbonyl");
  await page.waitForTimeout(350);
  await page.locator("#quant_ratio_add").click();
  await expectBuilderItem(page, "#quant_saved_ratios", "Custom Carbonyl");
  await expect(page.locator("#quant_ratio_name")).toHaveValue("");
  await page.locator('input[name="quant_ratio_type"][value="peak"]')
    .check({ force: true });
  await expect(page.locator("#quant_numerator_peak")).toBeVisible();
  await page.waitForTimeout(350);
  await page.locator("#quant_numerator_peak").fill("1715.25");
  await page.locator("#quant_denominator_peak").fill("1460.25");
  await page.locator("#quant_ratio_name").fill("Custom Peak");
  await page.waitForTimeout(350);
  await page.locator("#quant_ratio_add").click();
  await expectBuilderItem(page, "#quant_saved_ratios", "Custom Peak");
  await expect(page.locator("#quant_ratio_name")).toHaveValue("");

  await expect(page.locator("#quant_measurement_area_min")).toBeVisible();
  await page.locator("#quant_measurement_area_min").fill("1650.5");
  await page.locator("#quant_measurement_area_max").fill("1849.5");
  await page.locator("#quant_measurement_name").fill("Custom Area");
  await page.locator("#quant_measurement_add").click();
  await expectBuilderItem(
    page, "#quant_measurement_definitions", "Custom Area"
  );
  await expect(page.locator("#quant_measurement_name")).toHaveValue("");
  await page.locator('input[name="quant_measurement_type"][value="intensity"]')
    .check({ force: true });
  await expect(page.locator("#quant_measurement_wavenumber")).toBeVisible();
  await page.waitForTimeout(350);
  await page.locator("#quant_measurement_wavenumber").fill("1715.25");
  await page.locator("#quant_measurement_name").fill("Custom Intensity");
  await page.locator("#quant_measurement_add").click();
  await expectBuilderItem(
    page, "#quant_measurement_definitions", "Custom Intensity"
  );
  await expect(page.locator("#quant_measurement_name")).toHaveValue("");
  await page.waitForTimeout(500);
  const ratioBuilderState = await page.evaluate(() => {
    const savedSelect = document.getElementById("quant_remove_id");
    const visibleDialog = Array.from(document.querySelectorAll(
      '[role="dialog"], .swal2-popup, .sweet-alert'
    )).find((element) => {
      const style = getComputedStyle(element);
      return style.display !== "none" && style.visibility !== "hidden";
    });
    return {
      type: document.querySelector(
        'input[name="quant_ratio_type"]:checked'
      )?.value || "",
      name: document.getElementById("quant_ratio_name")?.value || "",
      numerator: document.getElementById("quant_numerator_peak")?.value || "",
      denominator: document.getElementById("quant_denominator_peak")?.value || "",
      savedCount: savedSelect?.selectize ?
        Object.keys(savedSelect.selectize.options).length :
        (savedSelect?.options?.length || 0),
      savedText: document.getElementById("quant_saved_ratios")?.textContent || "",
      warning: visibleDialog?.textContent?.trim() || "",
    };
  });
  expect(ratioBuilderState).toMatchObject({
    type: "peak",
    name: "",
    savedCount: 2,
    warning: "",
  });
  const measurementBuilderState = await page.evaluate(() => {
    const savedSelect = document.getElementById("quant_measurement_remove_id");
    const visibleDialog = Array.from(document.querySelectorAll(
      '[role="dialog"], .swal2-popup, .sweet-alert'
    )).find((element) => {
      const style = getComputedStyle(element);
      return style.display !== "none" && style.visibility !== "hidden";
    });
    return {
      type: document.querySelector(
        'input[name="quant_measurement_type"]:checked'
      )?.value || "",
      name: document.getElementById("quant_measurement_name")?.value || "",
      savedCount: savedSelect?.selectize ?
        Object.keys(savedSelect.selectize.options).length :
        (savedSelect?.options?.length || 0),
      savedText: document.getElementById("quant_measurement_definitions")
        ?.textContent || "",
      warning: visibleDialog?.textContent?.trim() || "",
    };
  });
  expect(measurementBuilderState).toMatchObject({
    type: "intensity",
    name: "",
    savedCount: 2,
    warning: "",
  });
  expect(measurementBuilderState.savedText).toMatch(/Custom Area/);
  expect(measurementBuilderState.savedText).toMatch(/Custom Intensity/);
  await page.waitForTimeout(1300);
  await expect(overlay).toBeHidden();
  const mutedQuantState = await page.evaluate(() => window.__openspecySmoke);
  expect(mutedQuantState.phases).toEqual(["Preparing analysis..."]);
  expect(mutedQuantState.visible).toEqual([false]);

  // Quantification fields belong to detailed Selection Metadata; the default
  // simple view intentionally contains only the user-facing interpretation.
  await page.locator("#simple_metadata").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#simple_metadata")).not.toBeChecked();
  await page.getByRole("link", { name: "Identification", exact: true }).click();
  await page.locator("#top_n_input").fill("3");
  await page.locator("#top_n_input").press("Tab");
  await page.locator("#top_n_per_organization").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await resetProgressProbe(page);
  await expect(page.locator("#run_analysis")).toBeEnabled({ timeout: 60000 });
  await page.locator("#run_analysis").click();
  await expect(overlay).toBeVisible({ timeout: 3000 });
  await expect(page.locator("#eventmetadata table")).toContainText(
    /area_ratio_custom_carbonyl/i,
    { timeout: 120000 }
  );
  await expect(page.locator("#eventmetadata table")).toContainText(
    /peak_ratio_custom_peak/i
  );
  await expect(page.locator("#eventmetadata table")).toContainText(
    /area_under_band_custom_area/i
  );
  await expect(page.locator("#eventmetadata table")).toContainText(
    /point_intensity_custom_intensity/i
  );
  await expect(firstMatch).toContainText(/poly(?:\(ethylene\)|ethylene)/i);
  await expect(overlay).toBeHidden({ timeout: 120000 });

  await expect(page.locator("#download_selection")).toHaveValue("Top Matches");
  await expect(page.locator("#download_data")).toHaveText("Download Top Matches");
  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard, false);
  await selectizeOption(page, "download_selection", "User Metadata");
  await expect(page.locator("#download_data")).toHaveText("Download User Metadata");
  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard);
  const metadataDownload = await consumeDownload(page);
  expect(metadataDownload.filename).toMatch(
    /^os_metadata_\d{8}-\d{6}(?:\.\d+)?\.csv$/i
  );
  const metadataText = metadataDownload.content.toString("utf8");
  const metadataLines = metadataText.split(/\r?\n/).filter(Boolean);
  expect(metadataLines).toHaveLength(2);
  expect(metadataLines[0]).toMatch(
    /recorded_at.*app_version.*data_digest_md5.*spike_decision/i
  );
  expect(metadataLines[0]).toMatch(
    /range_automate.*MinRange.*MaxRange.*id_strategy.*lib_type/i
  );
  expect(metadataLines[0]).toMatch(
    /quant_ratio_name.*quant_saved_ratio_definitions.*quant_saved_measurement_definitions/i
  );
  expect(metadataText).toMatch(/Custom Carbonyl/i);
  expect(metadataText).toMatch(/Custom Peak/i);
  expect(metadataText).toMatch(/Custom Area/i);
  expect(metadataText).toMatch(/Custom Intensity/i);
  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard, false);
  await selectizeOption(page, "download_selection", "Top Matches");
  await expect(page.locator("#columns_selected")).toHaveCount(0);
  await page.locator("#simple_metadata").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(page.locator("#simple_metadata")).toBeChecked();
  await expect(overlay).toBeHidden({ timeout: 120000 });
  const topMatchesDownload = await consumeDownload(page);
  expect(topMatchesDownload.filename).toMatch(/^Top-Matches-.*\.csv$/i);
  const topMatchesText = topMatchesDownload.content.toString("utf8");
  const topMatchLines = topMatchesText.split(/\r?\n/).filter(Boolean);
  expect(topMatchLines[0]).toBe(
    "Material Class,Correlation,Spectrum Identity,Library Name,Signal Over Noise,File Name,Column ID"
  );
  expect(topMatchLines[0]).not.toMatch(/col_id|quantification|area|perimeter|feret|first_x|first_y/i);
  expect(topMatchLines.length).toBe(7);
  expect(topMatchesText).toMatch(/poly(?:\(ethylene\)|ethylene)/i);
  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard);
  await page.screenshot({ path: testInfo.outputPath("local-app-analysis-result.png"), fullPage: true });

  // Confirm the Processed Spectra download still carries the full
  // quantification/identification-derived columns.
  await page.getByRole("link", { name: "Identification", exact: true }).click();
  await toggleCard(downloadCard);
  await expectCardCollapsed(downloadCard, false);
  await selectizeOption(page, "download_selection", "Processed Spectra");
  await expect(page.locator("#download_data")).toHaveText("Download Processed Spectra");
  const processedDownload = await consumeDownload(page);
  expect(processedDownload.filename).toMatch(/^Processed-Spectra-.*\.csv$/i);
  const processedText = processedDownload.content.toString("utf8");
  expect(processedText).toMatch(/signal_to_noise/i);
  expect(processedText).toMatch(/quantification_source/i);
  expect(processedText).toMatch(/displayed_processed_spectra/i);
  expect(processedText).toMatch(/quantification_definitions/i);
  expect(processedText).toMatch(/area_ratio_custom_carbonyl/i);
  expect(processedText).toMatch(/peak_ratio_custom_peak/i);
  expect(processedText).toMatch(/area_under_band_custom_area/i);
  expect(processedText).toMatch(/point_intensity_custom_intensity/i);
  expect(processedText).toMatch(/raman_hdpe/i);
  await expect(firstMatch).toContainText(/poly(?:\(ethylene\)|ethylene)/i, {
    timeout: 240000,
  });
  await expect.poll(() => nonemptyTraces(page), { timeout: 240000 }).toHaveLength(3);
  await expect(overlay).toBeHidden({ timeout: 30000 });

  await page.setViewportSize({ width: 390, height: 844 });
  await page.evaluate(() => window.dispatchEvent(new Event("resize")));
  await expect.poll(async () => page.locator("#MyPlotC").evaluate((plot) =>
    plot.layout.legend.orientation
  )).toBe("h");
  const mobileLegend = await page.locator("#MyPlotC").evaluate((plot) => ({
    orientation: plot.layout.legend.orientation,
    y: plot.layout.legend.y,
    topMargin: plot.layout.margin.t,
  }));
  expect(mobileLegend.y).toBeGreaterThan(1);
  expect(mobileLegend.topMargin).toBeGreaterThanOrEqual(90);
  const mobileCategoricalSignature = await page.locator("#heatmapA").evaluate(
    (plot) => JSON.stringify({
      z: plot.data?.[0]?.z, colorscale: plot.data?.[0]?.colorscale,
    })
  );
  await selectizeOption(page, "map_color", "Match Value");
  await expect.poll(async () => page.locator("#heatmapA").evaluate(
    (plot) => JSON.stringify({
      z: plot.data?.[0]?.z, colorscale: plot.data?.[0]?.colorscale,
    })
  ), {
    timeout: 30000,
  }).not.toBe(mobileCategoricalSignature);
  const mobileDownloadWidth = await page.locator("#download_data").evaluate((button) => {
    const buttonBox = button.getBoundingClientRect();
    const titleBox = button.closest(".card-title")?.getBoundingClientRect();
    return { button: buttonBox.width, available: titleBox?.width || 0 };
  });
  expect(mobileDownloadWidth.button).toBeGreaterThanOrEqual(250);
  expect(Math.abs(mobileDownloadWidth.button - mobileDownloadWidth.available))
    .toBeLessThanOrEqual(2);
  await page.screenshot({
    path: testInfo.outputPath("local-app-mobile-numeric-heatmap.png"),
    fullPage: true,
  });
  await selectizeOption(page, "map_color", "Material Class");
  await expect(heatmapSvg).toBeVisible();
  await expectSummaryRowsFilled(page, true);
  const [mobileSpectra, mobileSummary] = await Promise.all([
    spectraCard.boundingBox(), summaryCard.boundingBox(),
  ]);
  expect(Math.abs(mobileSpectra.width - mobileSummary.width)).toBeLessThanOrEqual(2);
  expect(Math.abs(mobileSpectra.x - mobileSummary.x)).toBeLessThanOrEqual(2);
  expect(mobileSpectra.width).toBeGreaterThanOrEqual(390 * 0.85);
  await expect(page.locator(
    '[data-toggle="popover"], [data-bs-toggle="popover"], .popover'
  )).toHaveCount(0);
  await page.screenshot({ path: testInfo.outputPath("local-app-mobile.png"), fullPage: true });

  // Particle-analysis maps, histograms, click metadata, and ZIP exports are
  // covered by the dedicated ordinary-map journey above.
  expect(popups).toEqual([]);
  expect(severeErrors).toEqual([]);
  expect(stderr).not.toMatch(/Warning: Error in|Execution halted/);
});

test("logistic legend stays above spectra and weight scale stays on the right", async ({ page }, testInfo) => {
  test.setTimeout(360000);
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|package .* not found|there is no package|pinned build requires/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  await pickerOption(page, "lib_type", "model");
  await pickerOption(page, "id_spec_type", "all");
  await stageLocalFiles(page, path.join(repo, "inst", "extdata", "raman_hdpe.csv"));
  await page.locator("#run_analysis").click();

  const firstMatch = page.locator("#event table tbody tr").first();
  await expect(firstMatch).toBeVisible({ timeout: 240000 });
  await firstMatch.click();
  await expect(page.locator("#MyPlotC .hm image")).toBeVisible({ timeout: 60000 });
  await expect(page.locator("#MyPlotC .colorbar")).toBeVisible();
  const weightLegendItem = page.locator("#MyPlotC g.traces").filter({
    hasText: "Logistic weight",
  });
  const weightLegendToggle = weightLegendItem.locator(".legendtoggle");
  await expect(weightLegendToggle).toBeVisible();
  await weightLegendToggle.click();
  await expect(page.locator("#MyPlotC .hm image")).toBeHidden();
  await weightLegendToggle.click();
  await expect(page.locator("#MyPlotC .hm image")).toBeVisible();

  const geometry = await page.locator("#MyPlotC").evaluate((plot) => {
    const legend = plot.querySelector(".legend")?.getBoundingClientRect();
    const colorbar = plot.querySelector(".colorbar")?.getBoundingClientRect();
    const full = plot._fullLayout;
    const plotArea = full ? {
      left: plot.getBoundingClientRect().left + full._size.l,
      right: plot.getBoundingClientRect().left + full._size.l + full._size.w,
      top: plot.getBoundingClientRect().top + full._size.t,
      bottom: plot.getBoundingClientRect().top + full._size.t + full._size.h,
    } : null;
    const heat = (plot.data || []).find((trace) => trace.type === "heatmap");
    const rect = (box) => box ? ({
      left: box.left, right: box.right, top: box.top, bottom: box.bottom,
    }) : null;
    return {
      legendLayout: plot.layout.legend,
      margin: plot.layout.margin,
      colorbarConfig: heat?.colorbar,
      legend: rect(legend),
      colorbar: rect(colorbar),
      plotArea,
    };
  });

  expect(geometry.legendLayout.orientation).toBe("h");
  expect(geometry.legendLayout.x).toBe(0);
  expect(geometry.legendLayout.y).toBeGreaterThan(1);
  expect(geometry.margin.t).toBeGreaterThanOrEqual(70);
  expect(geometry.margin.r).toBeGreaterThanOrEqual(100);
  expect(geometry.colorbarConfig.x).toBeGreaterThan(1);
  expect(geometry.colorbarConfig.xanchor).toBe("left");
  expect(geometry.legend).not.toBeNull();
  expect(geometry.colorbar).not.toBeNull();
  expect(geometry.plotArea).not.toBeNull();
  expect(geometry.legend.bottom).toBeLessThanOrEqual(geometry.plotArea.top + 4);
  expect(geometry.colorbar.left).toBeGreaterThanOrEqual(geometry.plotArea.right - 4);
  const boxesOverlap = !(
    geometry.legend.right <= geometry.colorbar.left ||
    geometry.colorbar.right <= geometry.legend.left ||
    geometry.legend.bottom <= geometry.colorbar.top ||
    geometry.colorbar.bottom <= geometry.legend.top
  );
  expect(boxesOverlap).toBe(false);

  await page.screenshot({
    path: testInfo.outputPath("local-app-logistic-legend-layout.png"),
    fullPage: true,
  });
  expect(severeErrors).toEqual([]);
  expect(stderr).not.toMatch(/Warning: Error in|Execution halted/);
});

test("library identification reports completed block percentages", async ({ page }, testInfo) => {
  test.setTimeout(360000);
  const stderrStart = stderr.length;
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  for (const id of [
    "collapse_decision", "threshold_decision", "cor_threshold_decision",
    "filter_lib",
  ]) {
    await page.locator(`#${id}`).evaluate((input) => {
      if (input.checked) input.click();
    });
    await expect(page.locator(`#${id}`)).not.toBeChecked();
  }
  await page.locator("#identification_active").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(page.locator("#identification_active")).toBeChecked();
  await page.locator("#top_n_per_organization").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await page.locator("#top_n_input").evaluate((input) => {
    input.value = "2";
    input.dispatchEvent(new Event("change", { bubbles: true }));
  });
  await expect(page.locator("#top_n_input")).toHaveValue("2");
  await pickerOption(page, "id_spec_type", "raman");
  await pickerOption(page, "id_strategy", "deriv");
  await pickerOption(page, "lib_type", "medoid");
  await page.locator("#derivative_abs").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#derivative_abs")).not.toBeChecked();

  const spectrumPath = path.join(repo, "inst", "extdata", "raman_hdpe.csv");
  await stageLocalFiles(page, spectrumPath);

  await page.evaluate(() => {
    window.__openspecyIdentificationBlocks = [];
    document.addEventListener("openspecy:analysis-phase", (event) => {
      const state = event.detail || {};
      if (/Identifying spectra/.test(state.message || "")) {
        window.__openspecyIdentificationBlocks.push({
          message: state.message, detail: state.detail, progress: state.progress,
        });
      }
    });
  });
  await page.locator("#run_analysis").click();
  await expect(page.getByText(/Derivative library compatibility:/).last())
    .toBeVisible({ timeout: 10000 });
  await expect(page.getByText(/set Derivative Order to 1.*Absolute Value/s).last())
    .toBeVisible({ timeout: 10000 });
  await expect(page.locator("#openspecy_busy_overlay")).toBeVisible({
    timeout: 30000,
  });
  await expect.poll(async () => page.evaluate(() =>
    window.__openspecyIdentificationBlocks.some((state) =>
      /0% of blocks complete/.test(state.message)
    )
  ), { timeout: 240000 }).toBe(true);
  await page.screenshot({
    path: testInfo.outputPath("local-app-identification-block-progress.png"),
    fullPage: true,
  });

  await expect.poll(async () => page.evaluate(() =>
    window.__openspecyIdentificationBlocks.some((state) =>
      /100% of blocks complete/.test(state.message)
    )
  ), { timeout: 240000 }).toBe(true);

  await expect(page.locator("#event table tbody tr").first()).toBeVisible({
    timeout: 240000,
  });
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });

  // Regression: a fresh session's very first identification used to render
  // the matches before its selected-spectrum metadata/rank state was ready.
  // The table then appeared empty and a row click had no effect until some
  // unrelated setting was changed and Run was clicked again.
  const selectionMetadata = page.locator("#eventmetadata table");
  await expect(selectionMetadata).toBeVisible({ timeout: 120000 });
  await expect(selectionMetadata).not.toContainText(/Analysis is not available/i);
  const initialMetadata = (await selectionMetadata.innerText()).trim();
  expect(initialMetadata.length).toBeGreaterThan(20);

  const matchRows = page.locator("#event table tbody tr");
  expect(await matchRows.count()).toBeGreaterThan(1);
  await expect(matchRows.first()).toHaveClass(/\b(?:active|selected)\b/);
  await matchRows.nth(1).click();
  await expect(matchRows.nth(1)).toHaveClass(/\b(?:active|selected)\b/);
  await expect.poll(async () => (await selectionMetadata.innerText()).trim(), {
    timeout: 60000,
  }).not.toBe(initialMetadata);
  await expect(page.locator("#run_analysis")).toBeHidden();
  await page.locator(".openspecy-upload-column").screenshot({
    path: testInfo.outputPath(
      "local-identification-run-hidden-after-completion.png"
    ),
  });

  const states = await page.evaluate(() => window.__openspecyIdentificationBlocks);
  expect(states.map((state) => state.message)).toEqual(expect.arrayContaining([
    "Identifying spectra (0% of blocks complete)",
    "Identifying spectra (100% of blocks complete)",
  ]));
  expect(states.some((state) => /Completed 1 of 1 block\b/.test(state.detail)))
    .toBe(true);
  expect(states.every((state, index) =>
    index === 0 || state.progress >= states[index - 1].progress
  )).toBe(true);
  expect(severeErrors).toEqual([]);
  expect(stderr.slice(stderrStart)).not.toMatch(
    /Warning: Error in|Execution halted|plotly_click.*not registered/i
  );
});

test("SpecyPro export downloads the current committed Raman result", async ({ page }, testInfo) => {
  test.setTimeout(360000);
  const stderrStart = stderr.length;
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  const downloadSelect = page.locator("#download_selection");
  await expect(downloadSelect).toHaveCount(1, { timeout: 60000 });
  const downloadButton = page.locator("#download_data");
  await expect(downloadSelect).toHaveValue("Test Data");
  await expect(downloadButton).toHaveAttribute("aria-label", "Download Test Data", {
    timeout: 60000,
  });
  await downloadSelect.evaluate((select) => {
    select.selectize.setValue("User Metadata");
  });
  await expect(downloadButton).toHaveText("Download User Metadata");
  await expect.poll(async () => downloadSelect.evaluate((select) =>
    Object.keys(select.selectize ? select.selectize.options : {}).includes(
      "SpecyPro Export"
    )
  ), { timeout: 60000 }).toBe(false);

  for (const id of [
    "collapse_decision", "threshold_decision", "cor_threshold_decision",
    "filter_lib",
  ]) {
    await page.locator(`#${id}`).evaluate((input) => {
      if (input.checked) input.click();
    });
    await expect(page.locator(`#${id}`)).not.toBeChecked();
  }
  await page.locator("#identification_active").evaluate((input) => {
    if (!input.checked) input.click();
  });
  await expect(page.locator("#identification_active")).toBeChecked();
  await page.locator("#top_n_per_organization").evaluate((input) => {
    if (input.checked) input.click();
  });
  await expect(page.locator("#top_n_per_organization")).not.toBeChecked();
  await page.locator("#top_n_input").evaluate((input) => {
    input.value = "2";
    input.dispatchEvent(new Event("change", { bubbles: true }));
  });
  await pickerOption(page, "id_spec_type", "raman");
  await pickerOption(page, "id_strategy", "deriv");
  await pickerOption(page, "lib_type", "medoid");

  await stageLocalFiles(
    page, path.join(repo, "inst", "extdata", "raman_hdpe.csv")
  );
  await page.locator("#run_analysis").click();
  await expect(page.locator("#event table tbody tr").first()).toBeVisible({
    timeout: 240000,
  });
  await expect(page.locator("html")).not.toHaveClass(/\bshiny-busy\b/, {
    timeout: 120000,
  });
  await waitForStableSelectizeGeneration(
    downloadSelect, "SpecyPro Export", { timeout: 180000 }
  );
  await expect(downloadSelect).toHaveValue("Top Matches");
  await expect(downloadButton).toHaveText("Download Top Matches");
  await downloadSelect.evaluate((select) => {
    select.selectize.setValue("SpecyPro Export");
  });
  await expect(downloadSelect).toHaveValue("SpecyPro Export");
  await expect(downloadButton).toHaveText("Download SpecyPro Export");
  await expect(page.locator(".openspecy-specypro-guidance"))
    .toContainText("sends no data");

  const downloadCard = page.locator("#download_panel_box");
  if (await downloadCard.evaluate((card) =>
    card.classList.contains("collapsed-card")
  )) {
    await toggleCard(downloadCard);
  }
  await downloadCard.screenshot({
    path: testInfo.outputPath("specypro-export-current.png"),
  });

  const exported = await consumeDownload(page, {
    readyTimeout: 180000, eventTimeout: 180000,
  });
  expect(exported.filename).toMatch(
    /^openspecy-run-[a-f0-9]{64}\.specypro\.json$/
  );
  expect(exported.content.length).toBeLessThanOrEqual(10 * 1024 * 1024);
  await testInfo.attach("specypro-export", {
    body: exported.content,
    contentType: "application/json",
  });
  const payload = JSON.parse(exported.content.toString("utf8"));
  expect(Object.keys(payload)).toEqual([
    "schemaVersion", "source", "selection", "modality",
    "processedSpectrum", "metadata", "processing", "identification",
  ]);
  expect(payload.schemaVersion).toBe("1.0.0");
  expect(payload.modality).toBe("Raman");
  expect(payload.selection.type).toBe("spectrum");
  expect(payload.source.runHash).toMatch(/^run-[a-f0-9]{64}$/);
  expect(payload.processedSpectrum.axis.length).toBeGreaterThanOrEqual(16);
  expect(payload.processedSpectrum.intensity).toHaveLength(
    payload.processedSpectrum.axis.length
  );
  expect(payload.identification.candidates.length).toBeLessThanOrEqual(10);
  expect(payload.source.payloadChecksum).toBe(specyproChecksum(payload));
  expect(Array.isArray(payload.metadata)).toBe(false);
  expect(Array.isArray(payload.processing.committedSettings)).toBe(false);
  expect(Array.isArray(payload.processing.savedRanges)).toBe(true);
  expect(Array.isArray(payload.processing.corrections)).toBe(true);
  expect(Array.isArray(payload.processing.thresholds)).toBe(false);
  expect(Array.isArray(payload.processing.signalMetrics)).toBe(false);
  expect(Array.isArray(payload.identification.libraryProvenance)).toBe(true);
  expect(Array.isArray(payload.identification.candidates)).toBe(true);
  expect(Object.values(payload.metadata).every((value) =>
    value === null || ["string", "number", "boolean"].includes(typeof value)
  )).toBe(true);
  for (const candidate of payload.identification.candidates) {
    if (!candidate.reference) continue;
    expect(candidate.reference.intensity).toHaveLength(
      candidate.reference.axis.length
    );
  }

  await selectizeOption(page, "download_selection", "Processed Spectra");
  await expect(downloadButton).toHaveText("Download Processed Spectra");
  await page.locator("#top_n_input").evaluate((input) => {
    input.value = "3";
    input.dispatchEvent(new Event("change", { bubbles: true }));
  });
  await expect(page.locator("#run_analysis")).toBeVisible({ timeout: 60000 });
  await expect(page.locator("#run_analysis")).toHaveClass(/openspecy-run-dirty/);
  await expect.poll(async () => downloadSelect.evaluate((select) =>
    Object.keys(select.selectize ? select.selectize.options : {}).includes(
      "SpecyPro Export"
    )
  ), { timeout: 60000 }).toBe(false);
  await expect(downloadSelect).toHaveValue("Processed Spectra");
  await expect(downloadButton).toHaveText("Download Processed Spectra");
  await expect(page.locator(".openspecy-specypro-guidance")).toHaveCount(0);

  expect(severeErrors).toEqual([]);
  expect(stderr.slice(stderrStart)).not.toMatch(
    /Warning: Error in|Execution halted|plotly_click.*not registered/i
  );
});

test("extended spectrum axes use shared reference ranges", async ({ page }, testInfo) => {
  test.setTimeout(360000);
  const stderrStart = stderr.length;
  const severeErrors = [];
  page.on("console", (message) => {
    if (message.type() === "error" &&
        /Error in|cannot allocate vector|package .* not found|there is no package/i.test(message.text())) {
      severeErrors.push(message.text());
    }
  });
  page.on("pageerror", (error) => severeErrors.push(error.message));

  await page.goto(`http://127.0.0.1:${port}`, { waitUntil: "domcontentloaded" });
  await expectLocalPicker(page);
  const switchValues = {
    identification_active: true,
    smooth_decision: true,
    derivative_abs: true,
    make_rel_decision: true,
    conform_decision: true,
    spike_decision: false,
    saturation_decision: false,
    intensity_decision: false,
    baseline_decision: false,
    range_decision: false,
    co2_decision: false,
    collapse_decision: false,
    threshold_decision: false,
    cor_threshold_decision: false,
    filter_lib: false,
    top_n_per_organization: true,
    simple_metadata: true,
    show_peak_positions: true,
  };
  for (const [id, checked] of Object.entries(switchValues)) {
    const input = page.locator(`#${id}`);
    await input.evaluate((element, target) => {
      if (element.checked !== target) element.click();
    }, checked);
    if (checked) await expect(input).toBeChecked();
    else await expect(input).not.toBeChecked();
  }
  await pickerOption(page, "id_spec_type", "all");
  await pickerOption(page, "id_strategy", "deriv");
  await pickerOption(page, "lib_type", "medoid");
  await selectizeOption(page, "conform_selection", "mean_up");
  for (const [id, value] of Object.entries({
    smoother: 3, derivative_order: 1, smoother_window: 90, conform_res: 6,
    peak_count: 7,
  })) {
    await page.locator(`#${id}`).evaluate((element, next) => {
      const slider = window.jQuery
        ? window.jQuery(element).data("ionRangeSlider")
        : null;
      if (slider) slider.update({ from: next });
      element.value = String(next);
      element.dispatchEvent(new Event("change", { bubbles: true }));
    }, value);
  }
  await page.locator("#top_n_input").evaluate((input) => {
    input.value = "1";
    input.dispatchEvent(new Event("change", { bubbles: true }));
  });

  let spectrumPath = process.env.OPENSPECY_SHARED_RANGE_FIXTURE;
  if (!spectrumPath) {
    const bundledPath = path.join(repo, "inst", "extdata", "raman_hdpe.csv");
    const lines = fs.readFileSync(bundledPath, "utf8").trim().split(/\r?\n/);
    const rows = lines.slice(1).map((line) => line.split(",").map(Number));
    const step = rows[1][0] - rows[0][0];
    const lower = [];
    for (let x = rows[0][0] - step; x >= -200; x -= step) {
      lower.push([x, rows[0][1]]);
    }
    lower.reverse();
    const upper = [];
    for (let x = rows.at(-1)[0] + step; x <= 4700; x += step) {
      upper.push([x, rows.at(-1)[1]]);
    }
    spectrumPath = testInfo.outputPath("extended_raman_hdpe.csv");
    fs.writeFileSync(
      spectrumPath,
      [lines[0], ...lower, ...rows, ...upper]
        .map((row) => Array.isArray(row) ? row.join(",") : row)
        .join("\n") + "\n",
      "utf8"
    );
  }
  if (!fs.existsSync(spectrumPath)) {
    throw new Error(`Missing shared-range spectrum fixture: ${spectrumPath}`);
  }
  await stageLocalFiles(page, spectrumPath);
  await page.locator("#run_analysis").click();

  const firstMatch = page.locator(
    "#event .dataTables_scrollBody:visible tbody tr:not(:has(td.dataTables_empty))"
  ).first();
  await expect(firstMatch).toBeVisible({ timeout: 240000 });
  await expect(firstMatch).toContainText(
    /poly(?:esters|ethylene|\(ethylene\))/i
  );
  // The selectable-library table intentionally presents Correlation first.
  // Read its populated scrolling body because DataTables leaves the original
  // captioned table empty when scroll mode is enabled.
  const scoreCell = firstMatch.locator("td").first();
  await expect(scoreCell).toHaveText(
    /^\s*-?(?:\d+(?:\.\d*)?|\.\d+)\s*$/
  );
  const score = Number((await scoreCell.innerText()).trim());
  expect(score).toBeGreaterThan(0.88);
  await testInfo.attach("shared-range-score", {
    body: `${path.basename(spectrumPath)}: ${score}`,
    contentType: "text/plain",
  });
  await expect.poll(() => nonemptyTraces(page), { timeout: 120000 }).toHaveLength(3);
  const traceRanges = await page.locator("#MyPlotC").evaluate((plot) =>
    Object.fromEntries((plot.data || []).filter((trace) =>
      Array.isArray(trace.x) && Array.isArray(trace.y) && trace.x.length > 100
    ).map((trace) => {
      const x = trace.x.map(Number).filter(Number.isFinite);
      return [trace.name, {
        points: x.length, min: Math.min(...x), max: Math.max(...x),
      }];
    }))
  );
  const rawRange = traceRanges["Raw spectrum"];
  const activeRange = traceRanges["Active spectrum"];
  const referenceRange = traceRanges["Identification match"];
  expect(rawRange).toBeDefined();
  expect(activeRange).toBeDefined();
  expect(referenceRange).toBeDefined();
  expect(activeRange.min).toBeCloseTo(referenceRange.min, 8);
  expect(activeRange.max).toBeCloseTo(referenceRange.max, 8);
  expect(rawRange.min).toBeGreaterThanOrEqual(referenceRange.min - 1e-8);
  expect(rawRange.max).toBeLessThanOrEqual(referenceRange.max + 1e-8);
  await testInfo.attach("shared-range-plot-traces", {
    body: JSON.stringify(traceRanges, null, 2),
    contentType: "application/json",
  });
  await expect(page.locator("#openspecy_busy_overlay")).toBeHidden({
    timeout: 120000,
  });
  await page.screenshot({
    path: testInfo.outputPath("local-app-shared-reference-range.png"),
    fullPage: true,
  });
  await expect(page.locator(".shiny-output-error:visible")).toHaveCount(0);
  expect(severeErrors).toEqual([]);
  expect(stderr.slice(stderrStart)).not.toMatch(
    /Warning: Error in|Execution halted|plotly_click.*not registered/i
  );
});
