// Real Gitit, dynamically loaded wiki plugin, Java compiler and Chromium.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const os = require('node:os');
const net = require('node:net');
const { spawn, spawnSync } = require('node:child_process');
const { setTimeout: delay } = require('node:timers/promises');
const { chromium } = require('playwright');
const root = path.resolve(__dirname, '..');
const output = path.join(root, 'test-results', 'gitit');
const fragments = ['a : A\n// résumé\n', 'abstract A\n  label -> string = "café"\ntarget -> A\n', ''];
function markup(parts) {
  return '# Java wiki smoke\n\n' + parts.map(part => '```{.clafer}\n' + part + '\n```\n').join('\n')
    + ['graph', 'summary', 'cvlgraph', 'links', 'stats', 'ide', 'config', 'mooviz']
      .map(mode => '\n```{.clafer .' + mode + '}\n```\n').join('');
}
async function executable(name) {
  for (const directory of (process.env.PATH || '').split(path.delimiter)) {
    if (!directory) continue;
    const file = path.join(directory, name);
    try {
      await fs.access(file, fs.constants.X_OK);
      if ((await fs.stat(file)).isFile()) return path.resolve(file);
    } catch {}
  }
  throw new Error('Required executable missing: ' + name);
}
async function until(action, description, timeout = 90000) {
  const deadline = Date.now() + timeout;
  while (Date.now() < deadline) { if (await action()) return; await delay(200); }
  throw new Error('Timed out: ' + description);
}
async function fixture() {
  assert.equal(process.platform, 'linux', 'The Gitit smoke currently runs on Linux');
  assert.ok(process.env.CLAFER_TOOLS, 'Set CLAFER_TOOLS to the Java tools bundle');
  const bundle = path.resolve(process.env.CLAFER_TOOLS);
  const dependencies = spawnSync('ghc-pkg', ['field', 'claferwiki', 'depends', '--simple-output'], { encoding: 'utf8' });
  assert.equal(dependencies.status, 0, dependencies.stderr);
  assert.ok(!dependencies.stdout.split(/\s+/).some(name => /^clafer-\d/.test(name)), 'The plugin must not link the Haskell Clafer compiler');
  const gitit = await executable('gitit');
  const java = await executable('java');
  const dot = await executable('dot');
  const work = await fs.mkdtemp(path.join(os.tmpdir(), 'clafer wiki smoke '));
  const commands = path.join(work, 'commands');
  const repository = path.join(work, 'wikidata');
  const attempts = path.join(work, 'legacy-attempts');
  const compilations = path.join(work, 'compilations');
  const graphFailure = path.join(work, 'fail-dot');
  await fs.mkdir(output, { recursive: true });
  await fs.mkdir(commands); await fs.mkdir(repository);
  await fs.cp(path.join(root, 'static'), path.join(work, 'static'), { recursive: true,
    filter: file => path.relative(path.join(root, 'static'), file).split(path.sep)[0] !== 'clafer' });
  await fs.cp(path.join(root, 'templates'), path.join(work, 'templates'), { recursive: true });
  await fs.copyFile(path.join(bundle, 'claferc.jar'), path.join(commands, 'claferc.jar'));
  const compiler = path.join(commands, 'claferc');
  await fs.writeFile(compiler, '#!/bin/sh\nprintf invoked\\n >> "$WIKI_SMOKE_COMPILATIONS"\nexec "$WIKI_SMOKE_JAVA" -jar "$WIKI_SMOKE_JAR" "$@"\n', { mode: 0o755 });
  await fs.writeFile(path.join(commands, 'dot'), '#!/bin/sh\nif [ -e "$WIKI_SMOKE_GRAPH_FAILURE" ]; then echo "Graphviz smoke failure" >&2; exit 1; fi\nexec "$WIKI_SMOKE_DOT" "$@"\n', { mode: 0o755 });
  const trap = path.join(commands, 'clafer');
  await fs.writeFile(trap, '#!/bin/sh\nprintf attempted >> "$WIKI_SMOKE_ATTEMPTS"\nexit 86\n', { mode: 0o755 });
  const env = { ...process.env, PATH: commands + path.delimiter + process.env.PATH,
    LANG: 'C', LC_ALL: 'C', CLAFERC: compiler,
    JAVA_TOOL_OPTIONS: `-Dclafer.executable="${trap}"`,
    WIKI_SMOKE_ATTEMPTS: attempts, WIKI_SMOKE_COMPILATIONS: compilations,
    WIKI_SMOKE_GRAPH_FAILURE: graphFailure, WIKI_SMOKE_DOT: dot,
    WIKI_SMOKE_JAVA: java, WIKI_SMOKE_JAR: path.join(commands, 'claferc.jar'),
    CLAFERIDE_URL: '/ide/', CLAFERCONFIGURATOR_URL: '/config/', CLAFERMOOVISUALIZER_URL: '/moo/' };
  delete env.JDK_JAVA_OPTIONS; delete env._JAVA_OPTIONS;
  assert.equal(spawnSync(trap, [], { env }).status, 86);
  assert.match(await fs.readFile(attempts, 'utf8'), /attempted/); await fs.unlink(attempts);
  const git = (...args) => {
    const run = spawnSync('git', args, { cwd: repository, env, encoding: 'utf8' });
    assert.equal(run.status, 0, run.stderr);
  };
  git('init', '--quiet'); git('config', 'user.name', 'Wiki smoke'); git('config', 'user.email', 'wiki-smoke@example.invalid');
  const update = async parts => {
    await fs.writeFile(path.join(repository, 'Smoke.page'), markup(parts));
    git('add', 'Smoke.page'); git('commit', '--quiet', '--allow-empty', '-m', 'Update smoke page');
  };
  await fs.writeFile(path.join(repository, 'Plain.page'), '# Plain page\nNo model on this page.\n');
  git('add', 'Plain.page'); git('commit', '--quiet', '-m', 'Plain page');
  await update(fragments);
  const listener = net.createServer();
  await new Promise(resolve => listener.listen(0, '127.0.0.1', resolve));
  const port = listener.address().port; await new Promise(resolve => listener.close(resolve));
  let config = await fs.readFile(path.join(root, 'gitit.cnf'), 'utf8');
  config = config.replace(/^port:.*$/m, 'port: ' + port).replace(/^front-page:.*$/m, 'front-page: Plain')
    .replace(/^math:.*$/m, 'math: raw');
  config = /^#?\s*address:/m.test(config)
    ? config.replace(/^#?\s*address:.*$/m, 'address: 127.0.0.1')
    : 'address: 127.0.0.1\n' + config;
  await fs.writeFile(path.join(work, 'gitit.cnf'), config);
  const child = spawn(gitit, ['-f', 'gitit.cnf'], { cwd: work, env, detached: true, stdio: ['ignore', 'pipe', 'pipe'] });
  let log = ''; let spawnError;
  child.on('error', error => { spawnError = error; });
  child.stdout.on('data', data => { log += data; }); child.stderr.on('data', data => { log += data; });
  const base = 'http://127.0.0.1:' + port;
  const close = async () => {
    if (child.exitCode === null && child.signalCode === null) {
      try { process.kill(-child.pid, 'SIGTERM'); } catch (error) { if (error.code !== 'ESRCH') throw error; }
      await Promise.race([new Promise(resolve => child.once('close', resolve)), delay(2000)]);
      try { process.kill(-child.pid, 'SIGKILL'); } catch (error) { if (error.code !== 'ESRCH') throw error; }
    }
    await fs.writeFile(path.join(output, 'server.log'), log);
    const serverLog = await fs.readFile(path.join(work, 'gitit.log'), 'utf8').catch(() => '');
    await fs.writeFile(path.join(output, 'gitit.log'), serverLog);
    await fs.rm(work, { recursive: true, force: true });
  };
  try {
    await until(async () => {
      if (spawnError) throw spawnError;
      if (child.exitCode !== null) throw new Error('Gitit exited before startup:\n' + log);
      try { return (await fetch(base + '/Plain', { signal: AbortSignal.timeout(1500) })).ok; } catch { return false; }
    }, 'Gitit startup');
    return { base, compiler, graphFailure, attempts, compilations, update, close };
  } catch (error) { await close(); throw error; }
}

test('Gitit renders and edits models using only the Java Clafer compiler', { timeout: 180000 }, async () => {
  const server = await fixture();
  let browser; let context; let page;
  try {
    await assert.rejects(fs.access(server.compilations), { code: 'ENOENT' }, 'Plain pages must not compile a model');
    browser = await chromium.launch({ headless: true });
    context = await browser.newContext({ viewport: { width: 1400, height: 1000 } });
    await context.tracing.start({ screenshots: true, snapshots: true });
    page = await context.newPage();
    const errors = []; page.on('pageerror', error => errors.push(error.message));
    await page.goto(server.base + '/Smoke');
    assert.equal(await page.locator('.code').count(), 3);
    assert.equal(await page.locator('.code .error').count(), 0);
    await page.locator('.code a[href="#A"]').first().click();
    assert.equal(new URL(page.url()).hash, '#A');
    assert.ok(await page.locator('.code [id="A"]').count());
    assert.match(await page.locator('.code').allTextContents().then(texts => texts.join('\n')), /résumé/);
    assert.equal(await page.locator('#graphWithoutRefs0 svg').count(), 1);
    assert.equal(await page.locator('#graphWithRefs0 svg').count(), 1);
    await page.locator('#graphWithoutRefs0').dblclick();
    assert.equal(await page.locator('#graphWithRefs0').isVisible(), true);
    await page.locator('#graphWithRefs0').dblclick();
    assert.equal(await page.locator('#graphWithoutRefs0').isVisible(), true);
    assert.ok(await page.locator('svg').count() >= 5, 'Summary and CVL diagrams must render');
    assert.match(await page.locator('body').innerText(), /Module Statistics:/);
    for (const prefix of ['ide', 'config', 'moo']) {
      const link = page.locator(`a[href^="${server.base}/${prefix}/?claferFileURL="]`);
      assert.equal(await link.count(), 1);
      assert.equal(new URL(await link.getAttribute('href')).searchParams.get('claferFileURL'), server.base + '/clafer/Smoke.cfr');
    }
    const source = await context.request.get(server.base + '/clafer/Smoke.cfr');
    assert.equal(source.status(), 200); assert.match(await source.text(), /résumé/);
    assert.match(await source.text(), /café/); assert.match(await source.text(), /abstract A/);
    const document = await context.request.get(server.base + '/clafer/Smoke.html');
    assert.equal(document.status(), 200); assert.match(await document.text(), /<!DOCTYPE html>/i);
    assert.match(await document.text(), /café/);

    async function editPage(parts) {
      await page.goto(server.base + '/_edit/Smoke');
      await page.locator('#editedText').fill(markup(parts));
      await page.locator('input[name="logMsg"]').fill('Smoke page edit');
      await Promise.all([page.waitForNavigation(), page.locator('input[name="update"]').click()]);
    }
    await editPage(['a : A\n', 'abstract A\n[ missing ]\n', '']);
    assert.ok(await page.locator('.code').nth(1).locator('.error').count());
    assert.match(await page.locator('.code').nth(1).innerText(), /missing/);
    assert.equal(await page.locator('svg').count(), 0, 'Invalid pages must not retain the previous diagrams');
    const invalidDownload = await context.request.get(server.base + '/clafer/Smoke.html');
    assert.match(await invalidDownload.text(), /missing/);
    await editPage(fragments);
    assert.equal(await page.locator('.code .error').count(), 0);
    assert.equal(await page.locator('#graphWithoutRefs0 svg').count(), 1);

    await fs.rename(server.compiler, server.compiler + '.disabled');
    await page.reload();
    assert.match(await page.locator('.code').first().innerText(), /Cannot run/);
    assert.equal(await page.locator('svg').count(), 0);
    await fs.rename(server.compiler + '.disabled', server.compiler);
    await fs.writeFile(server.graphFailure, 'fail'); await page.reload();
    assert.match(await page.locator('#graphWithoutRefs0').innerText(), /Graphviz smoke failure/);
    await fs.unlink(server.graphFailure); await page.reload();
    assert.equal(await page.locator('#graphWithoutRefs0 svg').count(), 1);
    assert.deepEqual(errors, []);
    await page.screenshot({ path: path.join(output, 'browser.png'), fullPage: true });
  } catch (error) {
    if (page) await page.screenshot({ path: path.join(output, 'failure.png'), fullPage: true }).catch(() => {});
    throw error;
  } finally {
    try { if (context) await context.tracing.stop({ path: path.join(output, 'browser-trace.zip') }); }
    finally {
      if (browser) await browser.close();
      try { await assert.rejects(fs.access(server.attempts), { code: 'ENOENT' }, 'Attempted Haskell compilation'); }
      finally { await server.close(); }
    }
  }
});
