#!/data/data/com.termux/files/usr/bin/python
"""Веб-интерфейс к сборщику кубика 2x2x2.

Запуск:  python cube_web.py [путь к сборщику]   (по умолчанию ./Main рядом со скриптом)
Сервер слушает только 127.0.0.1 и сам завершается через IDLE секунд
после того, как страницу закрыли или свернули.
"""
import json
import re
import shutil
import subprocess
import sys
import threading
import time
import urllib.request
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

HOST, PORT = "127.0.0.1", 8222
IDLE = 300            # секунд без запросов до остановки
SOLVE_TIMEOUT = 180   # секунд на одно решение
HERE = Path(__file__).resolve().parent
EXE = Path(sys.argv[1]).resolve() if len(sys.argv) > 1 else HERE / "Main"
URL = f"http://{HOST}:{PORT}/"

last_seen = time.monotonic()
running = threading.Lock()   # одновременно считаем только одну позицию


def valid(state):
    if not isinstance(state, str) or not re.fullmatch(r"[1-8][0-2](?: [1-8][0-2]){7}", state):
        return False
    n = state.split(" ")
    return n[7] == "80" and len({x[0] for x in n}) == 8 and sum(int(x[1]) for x in n) % 3 == 0


def solve(state):
    if not valid(state):
        return {"error": "Недопустимое состояние"}
    if not running.acquire(blocking=False):
        return {"error": "Предыдущее решение ещё считается"}
    try:
        t = time.monotonic()
        p = subprocess.run([str(EXE), state], cwd=EXE.parent, stdin=subprocess.DEVNULL,
                           stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=SOLVE_TIMEOUT)
        return {"code": p.returncode, "output": p.stdout.decode("utf-8", "replace"),
                "seconds": round(time.monotonic() - t, 2)}
    except subprocess.TimeoutExpired:
        return {"error": f"Сборщик не уложился в {SOLVE_TIMEOUT} с"}
    except OSError as e:
        return {"error": f"Не удалось запустить {EXE}: {e.strerror}"}
    finally:
        running.release()


class Handler(BaseHTTPRequestHandler):
    def send(self, code, body, ctype):
        self.send_response(code)
        self.send_header("Content-Type", ctype + "; charset=utf-8")
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(body)

    def reply(self, data, code=200):
        self.send(code, json.dumps(data, ensure_ascii=False).encode(), "application/json")

    def ours(self):
        # Чужие сайты, открытые в браузере, не должны дёргать сборщик
        return self.headers.get("Host") == f"{HOST}:{PORT}"

    def do_GET(self):
        global last_seen
        if not self.ours():
            return self.reply({"error": "forbidden"}, 403)
        last_seen = time.monotonic()
        if self.path == "/":
            self.send(200, PAGE.encode(), "text/html")
        elif self.path == "/ping":
            self.reply({"app": "cube-web"})
        else:
            self.reply({"error": "not found"}, 404)

    def do_POST(self):
        global last_seen
        if not self.ours() or self.headers.get("Content-Type") != "application/json":
            return self.reply({"error": "forbidden"}, 403)
        try:
            size = int(self.headers.get("Content-Length", 0))
            if self.path != "/solve" or not 0 < size < 1000:
                raise ValueError
            state = json.loads(self.rfile.read(size))["state"]
        except (ValueError, KeyError, TypeError):
            return self.reply({"error": "Плохой запрос"}, 400)
        result = solve(state)
        last_seen = time.monotonic()
        self.reply(result)

    def log_message(self, *args):
        pass


def open_browser():
    if shutil.which("termux-open-url"):
        subprocess.run(["termux-open-url", URL], check=False)
    else:
        print("Открой в браузере:", URL)


def already_running():
    try:
        with urllib.request.urlopen(URL + "ping", timeout=2) as r:
            return json.load(r).get("app") == "cube-web"
    except (OSError, ValueError):
        return False


def main():
    if already_running():
        return open_browser()
    try:
        server = ThreadingHTTPServer((HOST, PORT), Handler)
    except OSError as e:
        sys.exit(f"Порт {PORT} занят: {e}")

    def watchdog():
        while time.monotonic() - last_seen < IDLE or running.locked():
            time.sleep(5)
        server.shutdown()

    threading.Thread(target=watchdog, daemon=True).start()
    threading.Thread(target=open_browser, daemon=True).start()
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass


PAGE = r"""<!DOCTYPE html>
<html lang="ru">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Кубик 2×2×2</title>
<link rel="icon" href="data:,">
<style>
:root{--bg:#17191c;--panel:#23262b;--line:#3a3f47;--text:#eceef0;--dim:#a3aab4;--accent:#7fd1c7;
  --Y:#ffd500;--W:#f5f5f5;--O:#ff7a00;--R:#c8102e;--B:#1660d0;--G:#0a9b4a}
*{box-sizing:border-box}
body{margin:0;background:var(--bg);color:var(--text);font:16px/1.45 system-ui,sans-serif;
  -webkit-tap-highlight-color:transparent}
main{max-width:440px;margin:0 auto;padding:16px 16px 40px}
h1{font-size:20px;margin:0 0 4px}
p{margin:0 0 14px}
.dim{color:var(--dim);font-size:14px}
button{font:inherit;color:var(--text);background:var(--panel);border:1px solid var(--line);
  border-radius:10px;min-height:44px;padding:8px 14px;touch-action:manipulation;cursor:pointer}
button:disabled{opacity:.4;cursor:default}
button:focus-visible,input:focus-visible{outline:3px solid var(--accent);outline-offset:2px}
.primary{background:var(--accent);border-color:var(--accent);color:#10201e;font-weight:600}
.row{display:flex;gap:8px;margin:14px 0}
.row>*{flex:1}
#palette{display:grid;grid-template-columns:repeat(6,1fr);gap:8px;margin:14px 0}
#palette button{aspect-ratio:1;padding:0;border:2px solid #0006;min-height:0}
#palette button[aria-pressed=true]{outline:3px solid var(--text);outline-offset:2px}
#net{display:grid;grid-template-columns:repeat(4,1fr);gap:6px}
.face{position:relative;display:grid;grid-template-columns:1fr 1fr;gap:3px;background:#0b0c0d;
  padding:3px;border-radius:8px}
.face button{aspect-ratio:1;min-height:0;padding:0;border:0;border-radius:5px;background:#3b4048}
.face button.auto{box-shadow:inset 0 0 0 3px #0005}
.face span{position:absolute;inset:0;margin:auto;width:20px;height:20px;border-radius:50%;
  background:#0b0c0d;color:var(--dim);font-size:12px;line-height:20px;text-align:center;pointer-events:none}
#msg{min-height:24px;margin:12px 0 0}
.bad{color:#ff9d8f}
label{display:block;font-size:14px;color:var(--dim);margin-top:4px}
input{width:100%;font:16px ui-monospace,monospace;color:var(--text);background:var(--panel);
  border:1px solid var(--line);border-radius:10px;padding:10px 12px;min-height:44px}
#result{border-top:1px solid var(--line);margin-top:22px;padding-top:18px}
#moves{display:flex;flex-wrap:wrap;gap:6px;margin:12px 0}
#moves button{min-width:46px;padding:6px;font-weight:600}
#moves button.done{color:var(--dim);background:none}
#moves button.next{border-color:var(--accent);color:var(--accent)}
#scene{height:250px;perspective:900px;display:grid;place-items:center;overflow:hidden}
#cube{position:relative;width:0;height:0;transform-style:preserve-3d;transform:rotateX(-28deg) rotateY(-36deg)}
.cubie{position:absolute;width:70px;height:70px;left:-35px;top:-35px;transform-style:preserve-3d}
.cubie i{position:absolute;inset:0;background:#0b0c0d;border-radius:6px;backface-visibility:hidden}
.cubie i b{position:absolute;inset:4px;border-radius:8px}
pre{white-space:pre-wrap;overflow-wrap:anywhere;background:var(--panel);border-radius:10px;padding:12px;font-size:13px}
summary{cursor:pointer;color:var(--dim);font-size:14px;padding:8px 0}
[hidden]{display:none!important}
</style>
</head>
<body>
<main>
<h1>Кубик 2×2×2</h1>
<p class="dim">Выбери цвет и касайся наклеек. Держать кубик можно как угодно. Третью наклейку уголка и последний уголок страница закрасит сама.</p>
<div id="net"></div>
<div id="palette" role="group" aria-label="Цвет"></div>
<div class="row"><button id="clear">Очистить</button><button id="random">Случайный</button></div>
<label for="code">Код состояния</label>
<input id="code" autocomplete="off" placeholder="11 20 30 40 50 60 72 80">
<p id="msg" role="status"></p>
<div class="row"><button id="solve" class="primary" disabled>Решить</button></div>
<section id="result" hidden>
  <p id="summary"></p>
  <p id="hold">Возьми кубик так, чтобы бело-красно-зелёный уголок был <strong>сзади слева внизу</strong>, белым вниз. Сверка с картинкой: видны грани U, F и R.</p>
  <div id="scene"><div id="cube"></div></div>
  <div id="moves"></div>
  <div class="row" id="controls"><button id="prev">Назад</button><button id="play" class="primary">Играть</button><button id="next">Вперёд</button></div>
  <details><summary>Вывод программы</summary><pre id="raw"></pre></details>
</section>
</main>
<script>
"use strict";
const $ = id => document.getElementById(id);

/* ---------- Модель ----------
   Позиции в порядке ULB UBR URF UFL DLF DFR DRB DBL. Буквы каждой позиции идут
   по часовой стрелке, первая всегда U или D. Наклейка имеет номер slot*3+k. */
const SLOTS = ["ULB","UBR","URF","UFL","DLF","DFR","DRB","DBL"];
const COLOR = {U:"Y", D:"W", F:"O", B:"R", R:"B", L:"G"};
const NAMES = {Y:"жёлтый", W:"белый", O:"оранжевый", R:"красный", B:"синий", G:"зелёный"};
const OPP = {Y:"W", W:"Y", O:"R", R:"O", B:"G", G:"B"};
const VEC = {U:[0,1,0], D:[0,-1,0], R:[1,0,0], L:[-1,0,0], F:[0,0,1], B:[0,0,-1]};
const PIECES = SLOTS.map(s => [...s].map(f => COLOR[f]));

const slotPos = SLOTS.map(s => [0,1,2].map(i => [...s].reduce((a, f) => a + VEC[f][i], 0)));
const stickerKey = (p, n) => p.join() + "|" + n.join();
const stickerIndex = new Map();
SLOTS.forEach((s, i) => [...s].forEach((f, k) => stickerIndex.set(stickerKey(slotPos[i], VEC[f]), i*3 + k)));
const clean = v => v.map(x => x || 0);           // убираем -0
/* Повороты по часовой стрелке, если смотреть на грань снаружи */
const ROT = {R: ([x,y,z]) => clean([x, z, -y]), U: ([x,y,z]) => clean([-z, y, x]), F: ([x,y,z]) => clean([y, -x, z])};
const AXIS = {R:0, U:1, F:2};

/* Перестановка: перм[откуда] = куда. Без layer крутится весь кубик */
function makePerm(face, layer) {
  const perm = [];
  SLOTS.forEach((s, i) => [...s].forEach((f, k) => {
    const p = slotPos[i], move = !layer || p[AXIS[face]] === 1;
    perm[i*3 + k] = move ? stickerIndex.get(stickerKey(ROT[face](p), ROT[face](VEC[f]))) : i*3 + k;
  }));
  return perm;
}
const TURN = {}, WHOLE = {};
for (const f of "RUF") { TURN[f] = makePerm(f, true); WHOLE[f] = makePerm(f, false); }
const apply = (st, perm) => { const r = []; st.forEach((c, i) => r[perm[i]] = c); return r; };
const quarters = m => m.endsWith("2") ? 2 : m.endsWith("'") ? 3 : 1;
function doMove(st, m) { for (let i = 0; i < quarters(m); i++) st = apply(st, TURN[m[0]]); return st; }

/* Уголок по трём цветам -> [номер 0..7, ориентация] или null */
function identify(c) {
  for (let p = 0; p < 8; p++) for (let o = 0; o < 3; o++)
    if ([0,1,2].every(k => c[(k + o) % 3] === PIECES[p][k])) return [p, o];
  return null;
}
function decode(code) {
  const st = Array(24);
  code.split(" ").forEach((x, i) => PIECES[x[0] - 1].forEach((c, k) => st[i*3 + (k + +x[1]) % 3] = c));
  return st;
}
const corners = st => SLOTS.map((_, i) => identify(st.slice(i*3, i*3 + 3)));
const encode = st => corners(st).map(([p, o]) => `${p + 1}${o}`).join(" ");
const SOLVED = decode("10 20 30 40 50 60 70 80");

/* Перехват всего кубика так, чтобы в DBL стоял уголок 80 */
function regrip(st) {
  const seen = new Set(), queue = [st];
  while (queue.length) {
    const s = queue.shift(), key = s.join("");
    if (seen.has(key)) continue;
    seen.add(key);
    const id = identify(s.slice(21));
    if (id && id[0] === 7 && id[1] === 0) return s;
    for (const f of "RUF") queue.push(apply(s, WHOLE[f]));
  }
  return null;
}
function codeError(code) {
  if (!/^[1-8][0-2]( [1-8][0-2]){7}$/.test(code)) return "Нужно 8 чисел вида [1-8][0-2] через пробел.";
  const n = code.split(" ");
  if (new Set(n.map(x => x[0])).size < 8) return "Номера уголков повторяются.";
  if (n.reduce((a, x) => a + +x[1], 0) % 3) return "Сумма ориентаций не делится на 3.";
  return "";
}

/* ---------- Раскраска ----------
   user[slot] = наклейки, закрашенные вручную, в порядке касаний (не больше двух).
   Третья всегда следует из двух, поэтому уголок не может получиться невозможным. */
let user = SLOTS.map(() => []), full = [], color = "Y", busy = false;

function derive() {
  const st = Array(24).fill(null);
  user.forEach((list, i) => {
    list.forEach(([k, c]) => st[i*3 + k] = c);
    if (list.length === 2)
      for (const p of PIECES) for (let o = 0; o < 3; o++) {
        const t = [0,1,2].map(k => p[(k + 3 - o) % 3]);
        if (list.every(([k, c]) => t[k] === c)) t.forEach((c, k) => st[i*3 + k] = c);
      }
  });
  const ids = corners(st), known = ids.filter(Boolean);
  if (known.length === 7 && new Set(known.map(x => x[0])).size === 7) {
    const slot = ids.indexOf(null), p = [0,1,2,3,4,5,6,7].find(q => !known.some(x => x[0] === q));
    // Скрутка считается относительно жёлтого и белого, она верна в любом хвате
    const o = (3 - known.reduce((a, x) => a + x[1], 0) % 3) % 3;
    const t = [0,1,2].map(k => PIECES[p][(k + 3 - o) % 3]);
    if (user[slot].every(([k, c]) => t[k] === c)) t.forEach((c, k) => st[slot*3 + k] = c);
  }
  return st;
}
function problem() {
  const ids = corners(full), left = ids.filter(x => !x).length, seen = new Map();
  for (let i = 0; i < 8; i++) if (ids[i]) {
    const p = ids[i][0];
    if (seen.has(p)) return {bad: true, text: `Уголок ${PIECES[p].map(c => NAMES[c]).join("-")} встречается дважды: ${SLOTS[seen.get(p)]} и ${SLOTS[i]}.`};
    seen.set(p, i);
  }
  if (left === 1) return {bad: true, text: `Уголок ${SLOTS[ids.indexOf(null)]} не сходится с остальными. Проверь цвета.`};
  if (left) return {text: `Осталось уголков: ${left}`};
  if (ids.reduce((a, x) => a + x[1], 0) % 3) return {bad: true, text: "Такой кубик не собрать: один из уголков повёрнут. Проверь цвета."};
  return null;
}
function paint(idx) {
  const i = Math.floor(idx / 3), k = idx % 3;
  const own = user[i].find(x => x[0] === k);
  if (own && own[1] === color) user[i] = user[i].filter(x => x !== own);   // повторное касание стирает
  else if (full[idx] === color) return;
  else user[i] = [...user[i].filter(([q, c]) => q !== k && c !== color && c !== OPP[color]).slice(-1), [k, color]];
  refresh();
}
function setState(st) {
  user = SLOTS.map((_, i) => [[0, st[i*3]], [1, st[i*3 + 1]]]);
}

/* ---------- Развёртка ---------- */
const stickers = [];
const at = (x, y, z, f) => stickerIndex.get(stickerKey([x, y, z], VEC[f]));
const NET = {
  U: [at(-1,1,-1,"U"), at(1,1,-1,"U"), at(-1,1,1,"U"), at(1,1,1,"U")],
  L: [at(-1,1,-1,"L"), at(-1,1,1,"L"), at(-1,-1,-1,"L"), at(-1,-1,1,"L")],
  F: [at(-1,1,1,"F"), at(1,1,1,"F"), at(-1,-1,1,"F"), at(1,-1,1,"F")],
  R: [at(1,1,1,"R"), at(1,1,-1,"R"), at(1,-1,1,"R"), at(1,-1,-1,"R")],
  B: [at(1,1,-1,"B"), at(-1,1,-1,"B"), at(1,-1,-1,"B"), at(-1,-1,-1,"B")],
  D: [at(-1,-1,1,"D"), at(1,-1,1,"D"), at(-1,-1,-1,"D"), at(1,-1,-1,"D")]};
for (const [f, area] of Object.entries({U:"1/2", L:"2/1", F:"2/2", R:"2/3", B:"2/4", D:"3/2"})) {
  const face = document.createElement("div");
  face.className = "face"; face.style.gridArea = area;
  for (const idx of NET[f]) {
    const b = document.createElement("button");
    b.onclick = () => paint(idx);
    stickers[idx] = b; face.append(b);
  }
  const tag = document.createElement("span"); tag.textContent = f; face.append(tag);
  $("net").append(face);
}
for (const c of "YWORBG") {
  const b = document.createElement("button");
  b.style.background = `var(--${c})`; b.setAttribute("aria-label", NAMES[c]); b.dataset.c = c;
  b.onclick = () => { color = c; drawPalette(); };
  $("palette").append(b);
}
function drawPalette() { for (const b of $("palette").children) b.setAttribute("aria-pressed", b.dataset.c === color); }
function say(text, bad) { $("msg").textContent = text; $("msg").className = bad ? "bad" : "dim"; }

let ready = null;   // раскраска после перехвата, готовая к решению
function refresh(keepInput) {
  full = derive();
  stickers.forEach((b, i) => {
    const c = full[i], own = user[Math.floor(i / 3)].some(x => x[0] === i % 3);
    b.style.background = c ? `var(--${c})` : "";
    b.className = c && !own ? "auto" : "";
    b.setAttribute("aria-label", `${SLOTS[Math.floor(i / 3)]}, грань ${SLOTS[Math.floor(i / 3)][i % 3]}: ${c ? NAMES[c] : "пусто"}`);
  });
  const p = problem();
  ready = p ? null : regrip(full);
  if (!keepInput) $("code").value = ready ? encode(ready) : "";
  say(p ? p.text : "Раскраска верная, можно решать.", p && p.bad);
  $("solve").disabled = !ready || busy;
  stop(); $("result").hidden = true;
  try { localStorage.setItem("cube", JSON.stringify(user)); } catch (e) {}
}
$("clear").onclick = () => { user = SLOTS.map(() => []); refresh(); };
$("random").onclick = () => {
  const p = [1,2,3,4,5,6,7], o = [];
  for (let i = 6; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [p[i], p[j]] = [p[j], p[i]]; }
  for (let i = 0; i < 6; i++) o.push(Math.floor(Math.random() * 3));
  o.push((3 - o.reduce((a, b) => a + b) % 3) % 3);
  setState(decode(p.map((x, i) => `${x}${o[i]}`).join(" ") + " 80")); refresh();
};
$("code").oninput = () => {
  const code = $("code").value.trim().replace(/\s+/g, " ");
  if (!code) return;
  const err = codeError(code);
  if (err) { ready = null; $("solve").disabled = true; stop(); $("result").hidden = true; say(err, true); return; }
  setState(decode(code)); refresh(true);
};

/* ---------- Решение ---------- */
let states = [], moves = [], step = 0, playing = false, animating = false, timer = 0, run = 0;

$("solve").onclick = async () => {
  if (!ready || busy) return;
  const start = ready, code = encode(start);
  busy = true; $("solve").disabled = true; $("solve").textContent = "Считаю…";
  let r;
  try {
    r = await (await fetch("/solve", {method:"POST", headers:{"Content-Type":"application/json"}, body:JSON.stringify({state: code})})).json();
  } catch (e) { r = {error: "Сервер остановился. Запусти ярлык ещё раз, раскраска сохранится."}; }
  busy = false; $("solve").textContent = "Решить"; $("solve").disabled = !ready;
  if (!ready || encode(ready) !== code) return;       // пока считали, раскраску поменяли
  if (r.error) { say(r.error, true); return; }
  showResult(start, r);
};
function showResult(start, r) {
  stop();
  const line = r.output.match(/solution:[ \t]*(.*)/i);
  const list = line ? line[1].trim().split(/\s+/).filter(Boolean) : [];
  const ok = r.code === 0 && line && list.every(m => /^[RUF][2']?$/.test(m));
  $("raw").textContent = r.output || "(пустой вывод)";
  $("result").hidden = false;
  for (const id of ["hold", "scene", "moves", "controls"]) $(id).hidden = !ok;
  $("result").querySelector("details").open = !ok;
  const sum = $("summary"); sum.className = "";
  if (!ok) {
    sum.className = "bad";
    sum.textContent = r.code ? `Программа завершилась с кодом ${r.code}.` : "Не удалось разобрать решение в выводе программы.";
  } else {
    moves = list; states = [start]; step = 0;
    for (const m of moves) states.push(doMove(states[states.length - 1], m));
    const good = states[states.length - 1].join() === SOLVED.join();
    sum.textContent = good ? (moves.length ? `Ходов: ${moves.length}, время: ${r.seconds} с` : "Кубик уже собран.")
      : "Внимание: на модели страницы эти ходы не собирают кубик. Похоже, кодировки не совпадают.";
    if (!good) sum.className = "bad";
    $("moves").replaceChildren(...moves.map((m, i) => {
      const b = document.createElement("button");
      b.textContent = m; b.onclick = () => { stop(); step = i + 1; draw(); };
      return b;
    }));
    draw();
  }
  $("result").scrollIntoView({behavior: "smooth"});
}

/* ---------- Объёмный кубик ---------- */
const FACE_CSS = {U:"rotateX(90deg)", D:"rotateX(-90deg)", F:"", B:"rotateY(180deg)", R:"rotateY(90deg)", L:"rotateY(-90deg)"};
const place = i => `translate3d(${slotPos[i][0]*35.5}px,${-slotPos[i][1]*35.5}px,${slotPos[i][2]*35.5}px)`;
const cubies = SLOTS.map((s, i) => {
  const el = document.createElement("div"); el.className = "cubie";
  const marks = [];
  for (const f of "UDFBRL") {
    const side = document.createElement("i");
    side.style.transform = `${FACE_CSS[f]} translateZ(35px)`;
    const k = s.indexOf(f);
    if (k >= 0) { const b = document.createElement("b"); side.append(b); marks[k] = b; }
    el.append(side);
  }
  $("cube").append(el);
  return {el, marks};
});
const SPIN = {R:["rotateX", 1], U:["rotateY", -1], F:["rotateZ", 1]};   // знак для поворота по часовой

function draw() {
  cubies.forEach(({el, marks}, i) => {
    el.style.transition = "none"; el.style.transform = place(i);
    marks.forEach((b, k) => b.style.background = `var(--${states[step][i*3 + k]})`);
  });
  [...$("moves").children].forEach((b, i) => b.className = i < step ? "done" : i === step ? "next" : "");
  $("prev").disabled = step === 0;
  $("next").disabled = $("play").disabled = step >= moves.length;
  $("play").textContent = playing ? "Пауза" : "Играть";
}
function turn(dir) {               // dir: 1 вперёд, -1 назад
  const i = dir > 0 ? step : step - 1;
  if (animating || i < 0 || i >= moves.length) return;
  animating = true;
  const m = moves[i], [fn, sign] = SPIN[m[0]], q = quarters(m) === 3 ? -1 : quarters(m);
  const ms = matchMedia("(prefers-reduced-motion: reduce)").matches ? 0 : 280 * Math.abs(q) + 120, id = ++run;
  const layer = cubies.filter((_, s) => slotPos[s][AXIS[m[0]]] === 1);
  layer.forEach(({el}) => { el.style.transition = "none"; el.style.transform = `${fn}(0deg) ${place(cubies.findIndex(c => c.el === el))}`; });
  $("cube").offsetWidth;           // фиксируем начальное положение
  layer.forEach(({el}) => {
    el.style.transition = `transform ${ms}ms ease-in-out`;
    el.style.transform = `${fn}(${sign * q * 90 * dir}deg) ${place(cubies.findIndex(c => c.el === el))}`;
  });
  timer = setTimeout(() => {
    if (id !== run) return;
    animating = false; step += dir;
    if (step >= moves.length) playing = false;
    draw();
    if (playing) timer = setTimeout(() => turn(1), 350);
  }, ms + 30);
}
function stop() { clearTimeout(timer); run++; playing = animating = false; }
function pause() { if (playing) { playing = false; if (!animating) clearTimeout(timer); $("play").textContent = "Играть"; } }
$("prev").onclick = () => { pause(); turn(-1); };
$("next").onclick = () => { pause(); turn(1); };
$("play").onclick = () => {
  if (playing) return pause();
  playing = true; $("play").textContent = "Пауза"; turn(1);
};

/* ---------- Старт ---------- */
try {
  const saved = JSON.parse(localStorage.getItem("cube"));
  if (Array.isArray(saved) && saved.length === 8 && saved.every(l => Array.isArray(l) && l.length <= 2 &&
      l.every(x => Array.isArray(x) && [0,1,2].includes(x[0]) && x[1] in NAMES))) user = saved;
} catch (e) {}
drawPalette(); refresh();
setInterval(() => { if (!document.hidden) fetch("/ping").catch(() => {}); }, 60000);
</script>
</body>
</html>
"""

if __name__ == "__main__":
    main()
