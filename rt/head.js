/*! lyn-haskell | MIT | Haskell in the browser. The first part is rt/head.js: values that wait until somebody needs them,
 * numbers, texts and the page. The second part is Haskell (rt/LynRt and lib/Lyn), made by "make runtime". A thunk is a T, a
 * constructor a C with its number and its fields, an Int a number, or a BigInt where a number isn't exact any more. */
(function (g) {
  "use strict";
  function T(f) { this.f = f; this.v = undefined; }
  function C(t, a) { this.t = t; this.a = a; }
  function IO(run) { this.io = run; }
  function HsError(m) { this.message = m; this.name = "HaskellError"; this.stack = new Error(m).stack; }
  HsError.prototype = Object.create(Error.prototype);
  function loop() { throw new HsError("<<loop>>: a value that needs itself"); }
  function e(x) { return x instanceof T ? force(x) : x; }
  function force(x) {
    if (x.f === null) return x.v;
    var f = x.f, chain = null, v;
    x.f = loop;
    try {
      v = f();
      while (v instanceof T) {
        if (v.f === null) { v = v.v; break; }
        var h = v.f;
        v.f = loop;
        (chain || (chain = [])).push(v, h);
        v = h();
      }
    } catch (err) {
      x.f = f;
      if (chain) for (var j = 0; j < chain.length; j += 2) chain[j].f = chain[j + 1];
      throw err;
    }
    x.f = null; x.v = v;
    if (chain) for (var i = 0; i < chain.length; i += 2) { chain[i].f = null; chain[i].v = v; }
    return v;
  }
  function a(f, args) {
    for (;;) {
      f = e(f);
      if (args.length === 0) return f;
      if (typeof f !== "function") throw new HsError("something that is no function is called");
      var n = f.length;
      if (args.length === n) return f.apply(null, args);
      if (args.length < n) return part(f, args, n - args.length);
      f = f.apply(null, args.slice(0, n));
      args = args.slice(n);
    }
  }
  function part(f, have, more) {
    switch (more) {
      case 1: return function (x) { return f.apply(null, have.concat([x])); };
      case 2: return function (x, y) { return f.apply(null, have.concat([x, y])); };
      case 3: return function (x, y, z) { return f.apply(null, have.concat([x, y, z])); };
      case 4: return function (x, y, z, w) { return f.apply(null, have.concat([x, y, z, w])); };
      default: return function (x) { return part(f, have.concat([x]), more - 1); };
    }
  }
  function a1(f, x) { f = e(f); return f.length === 1 ? f(x) : a(f, [x]); }
  function a2(f, x, y) { f = e(f); return f.length === 2 ? f(x, y) : a(f, [x, y]); }
  var bare = [];
  for (var i = 0; i < 64; i++) bare.push(new C(i, []));
  function n(t) { return bare[t] || new C(t, []); }
  function c(t, f) { return new C(t, f); }
  function t(f) { return new T(f); }

  /* lists and texts */
  var NIL = bare[0], UNIT = bare[0], NOTHING = bare[0];
  function cons(x, r) { return new C(1, [x, r]); }
  function list(xs) { var l = NIL; for (var i = xs.length - 1; i >= 0; i--) l = cons(xs[i], l); return l; }
  function items(l) { var out = []; for (l = e(l); l.t === 1; l = e(l.a[1])) out.push(l.a[0]); return out; }
  function s(text) { /* a String, one character at a time */
    function from(i) {
      if (i >= text.length) return NIL;
      var p = text.codePointAt(i);
      return cons(p, new T(function () { return from(i + (p > 0xFFFF ? 2 : 1)); }));
    }
    return from(0);
  }
  function str(l) {
    var out = "", part_ = [];
    for (l = e(l); l.t === 1; l = e(l.a[1])) {
      var p = e(l.a[0]);
      part_.push(p >= 0xD800 && p < 0xE000 ? 0xFFFD : p);
      if (part_.length > 4000) { out += String.fromCodePoint.apply(null, part_); part_ = []; }
    }
    return out + String.fromCodePoint.apply(null, part_);
  }
  function chars(x) { return Array.from(x); }

  /* numbers: exact, whatever their size */
  function norm(b) { return b >= -9007199254740991n && b <= 9007199254740991n ? Number(b) : b; }
  function wrap(b) { return norm(BigInt.asIntN(64, b)); }
  function exact(r) { return Number.isSafeInteger(r); }
  function zero(b) { if (b === 0) throw new HsError("divide by zero"); }
  function op(fast, big, fix) {
    return function (x, y) {
      x = e(x); y = e(y);
      if (typeof x === "number" && typeof y === "number") { var r = fast(x, y); if (exact(r)) return r + 0; }
      return fix(big(BigInt(x), BigInt(y)));
    };
  }
  function divs(fast, big, fix) { var f = op(fast, big, fix); return function (x, y) { y = e(y); zero(y); return f(x, y); }; }
  function bdiv(x, y) { var q = x / y, r = x % y; return r !== 0n && (r < 0n) !== (y < 0n) ? q - 1n : q; }
  function bmod(x, y) { var r = x % y; return r !== 0n && (r < 0n) !== (y < 0n) ? r + y : r; }
  function sDiv(x, y) { var r = x % y; return (x - r) / y - (r !== 0 && (r < 0) !== (y < 0) ? 1 : 0); }
  function sMod(x, y) { var r = x % y; return r !== 0 && (r < 0) !== (y < 0) ? r + y : r; }
  function num(b) { return typeof b === "bigint" ? Number(b) : b; }
  function ratio(p, q) { /* the nearest Double */
    p = BigInt(e(p)); q = BigInt(e(q));
    if (q === 0n) return p > 0n ? Infinity : p < 0n ? -Infinity : NaN;
    var neg = p < 0n;
    if (neg) p = -p;
    if (p === 0n) return 0;
    if (p <= 9007199254740991n && q <= 9007199254740991n) return (neg ? -1 : 1) * (Number(p) / Number(q));
    var len = function (b) { return b.toString(2).length; }, sh = 66 - (len(p) - len(q));
    var m = sh >= 0 ? (p << BigInt(sh)) / q : p / (q << BigInt(-sh)), sticky = (sh >= 0 ? (p << BigInt(sh)) % q : p % (q << BigInt(-sh))) !== 0n;
    if (sticky) m |= 1n;
    var out = Number(m);
    for (var k = -sh; k !== 0;) { var step = Math.max(-1000, Math.min(1000, k)); out *= Math.pow(2, step); k -= step; }
    return neg ? -out : out;
  }
  function parts(d) { /* d as numerator and denominator */
    if (!isFinite(d)) throw new HsError("NaN and Infinity have no fraction");
    var q = 1n;
    while (!Number.isInteger(d)) { d *= 2; q *= 2n; }
    return [norm(BigInt(d)), norm(q)];
  }
  function showD(d) { /* as show does it: 2.0, 0.1, 1.0e-2, 1.2345678e7 */
    if (d !== d) return "NaN";
    if (d === Infinity) return "Infinity";
    if (d === -Infinity) return "-Infinity";
    var neg = d < 0 || Object.is(d, -0) ? "-" : "", x = Math.abs(d);
    if (x === 0) return neg + "0.0";
    var p = x.toExponential().split("e"), ds = p[0].replace(".", ""), ex = Number(p[1]);
    if (x >= 0.1 && x < 10000000) {
      if (ex < 0) return neg + "0." + "0".repeat(-ex - 1) + ds;
      if (ds.length <= ex + 1) return neg + ds + "0".repeat(ex + 1 - ds.length) + ".0";
      return neg + ds.slice(0, ex + 1) + "." + ds.slice(ex + 1);
    }
    return neg + ds[0] + "." + (ds.slice(1) || "0") + "e" + ex;
  }
  function even(x) { var f = Math.floor(x), d = x - f; return d < 0.5 ? f : d > 0.5 ? f + 1 : f % 2 === 0 ? f : f + 1; }
  var MATH = { neg: function (x) { return -x; }, sign: function (x) { return x > 0 ? 1 : x < 0 ? -1 : x; }, even: even, pi: function () { return Math.PI; } };
  var CLASSES = { space: /^[\t-\r\p{Zs}]$/u, digit: /^[0-9]$/, alpha: /^\p{L}$/u, alnum: /^[\p{L}\p{N}\p{M}]$/u, upper: /^[\p{Lu}\p{Lt}]$/u, lower: /^\p{Ll}$/u, punct: /^\p{P}$/u, symbol: /^\p{S}$/u, number: /^\p{N}$/u, control: /^\p{Cc}$/u, print: /^[\p{L}\p{M}\p{N}\p{P}\p{S}\p{Zs}]$/u, separator: /^\p{Z}$/u, hex: /^[0-9a-fA-F]$/, oct: /^[0-7]$/, AZ: /^[A-Z]$/, az: /^[a-z]$/ };
  function one(f) { return function (p) { p = e(p); var ch = String.fromCodePoint(p), r = f(ch); return chars(r).length === 1 ? r.codePointAt(0) : p; }; }
  function byPoints(x, y) { /* texts in the order of their characters */
    var k = 0;
    while (k < x.length && k < y.length && x.charCodeAt(k) === y.charCodeAt(k)) k++;
    if (k > 0 && (x.charCodeAt(k) & 0xFC00) === 0xDC00) k--;
    return (k < x.length ? x.codePointAt(k) : -1) < (k < y.length ? y.codePointAt(k) : -1);
  }
  function bool(f) { return function (x, y) { return f(e(x), e(y)); }; }
  function split(sep, x) { if (sep === "") throw new HsError("Data.Text.splitOn: empty input"); return x.split(sep); }

  var H = {
    T: T, C: C, IO: IO, t: t, e: e, a: a, a1: a1, a2: a2, n: n, c: c, s: s, str: str, list: list, items: items,
    tag: function (v) { return v === true ? 1 : v === false ? 0 : v.t; },
    J$addInt: op(function (x, y) { return x + y; }, function (x, y) { return x + y; }, wrap),
    J$subInt: op(function (x, y) { return x - y; }, function (x, y) { return x - y; }, wrap),
    J$mulInt: op(function (x, y) { return x * y; }, function (x, y) { return x * y; }, wrap),
    J$quotInt: divs(function (x, y) { return Math.trunc((x - x % y) / y); }, function (x, y) { return x / y; }, wrap),
    J$remInt: divs(function (x, y) { return x % y; }, function (x, y) { return x % y; }, wrap),
    J$divInt: divs(sDiv, bdiv, wrap),
    J$modInt: divs(sMod, bmod, wrap),
    J$addInteger: op(function (x, y) { return x + y; }, function (x, y) { return x + y; }, norm),
    J$subInteger: op(function (x, y) { return x - y; }, function (x, y) { return x - y; }, norm),
    J$mulInteger: op(function (x, y) { return x * y; }, function (x, y) { return x * y; }, norm),
    J$quotInteger: divs(function (x, y) { return Math.trunc((x - x % y) / y); }, function (x, y) { return x / y; }, norm),
    J$remInteger: divs(function (x, y) { return x % y; }, function (x, y) { return x % y; }, norm),
    J$divInteger: divs(sDiv, bdiv, norm),
    J$modInteger: divs(sMod, bmod, norm),
    J$addD: function (x, y) { return e(x) + e(y); }, J$subD: function (x, y) { return e(x) - e(y); },
    J$mulD: function (x, y) { return e(x) * e(y); }, J$divD: function (x, y) { return e(x) / e(y); },
    J$powD: function (x, y) { x = e(x); y = e(y); return x === 1 ? 1 : Math.pow(x, y); }, J$atan2D: function (x, y) { return Math.atan2(e(x), e(y)); },
    J$same: function (x, y) { x = e(x); y = e(y); return x === y || (typeof x === "bigint" && typeof y === "bigint" && x === y); },
    J$less: function (x, y) { return e(x) < e(y); }, J$lessEq: function (x, y) { return e(x) <= e(y); },
    J$sameText: function (x, y) { return e(x) === e(y); }, J$lessText: bool(byPoints),
    J$toInt: function (x) { x = e(x); return typeof x === "bigint" ? wrap(x) : x; },
    J$fromInt: function (x) { return x; },
    J$intD: function (x) { return num(e(x)); },
    J$truncD: function (x) { x = e(x); if (!isFinite(x)) return wrap(0n); x = Math.trunc(x); return exact(x) ? x + 0 : norm(BigInt(x)); },
    J$numerD: function (x) { return parts(e(x))[0]; }, J$denomD: function (x) { return parts(e(x))[1]; },
    J$ratioD: ratio,
    J$mathD: function (f, x) { f = e(f); return (MATH[f] || Math[f])(e(x)); },
    J$isNaND: function (x) { return e(x) !== e(x); }, J$isInfD: function (x) { x = e(x); return x === Infinity || x === -Infinity; },
    J$isNegZeroD: function (x) { return Object.is(e(x), -0); },
    J$showInt: function (x) { return s(String(e(x))); }, J$showD: function (x) { return s(showD(e(x))); },
    J$packJ: function (l) { return str(l); }, J$unpackJ: function (x) { return s(e(x)); },
    J$appendT: function (x, y) { return e(x) + e(y); }, J$lengthT: function (x) { x = e(x); var k = 0; for (var i = 0; i < x.length; i++) if ((x.charCodeAt(i) & 0xFC00) !== 0xDC00) k++; return k; },
    J$concatT: function (l) { return items(l).map(e).join(""); }, J$joinT: function (sep, l) { return items(l).map(e).join(e(sep)); },
    J$replaceT: function (x, y, z) { x = e(x); if (x === "") throw new HsError("Data.Text.replace: empty input"); return e(z).split(x).join(e(y)); },
    J$splitT: function (sep, x) { return list(split(e(sep), e(x))); },
    J$hasT: function (x, y) { return e(y).includes(e(x)); }, J$startsT: function (x, y) { return e(y).startsWith(e(x)); }, J$endsT: function (x, y) { return e(y).endsWith(e(x)); },
    J$upperT: function (x) { return e(x).toUpperCase(); }, J$lowerT: function (x) { return e(x).toLowerCase(); },
    J$upperC: one(function (x) { return x.toUpperCase(); }), J$lowerC: one(function (x) { return x.toLowerCase(); }),
    J$classC: function (k, x) { return CLASSES[e(k)].test(String.fromCodePoint(e(x))); },
    J$ordC: function (x) { return x; }, J$chrC: function (x) { x = e(x); if (!(x >= 0 && x <= 1114111)) throw new HsError("Prelude.chr: bad argument: " + x); return x; },
    J$failJ: function (m) { throw new HsError(str(m)); },
    J$pureIO: function (x) { return new IO(function () { return x; }); },
    J$bindIO: function (m, k) { return new IO(function () { return then(run(m), function (x) { return run(a1(k, x)); }); }); }
  };

  /* actions: what gives a promise makes everything after it wait */
  function run(m) { return e(m).io(); }
  function then(r, k) { return r instanceof Promise ? r.then(k) : k(r); }
  function act(f) { return new IO(f); }

  /* JSON of the page <-> Lyn.Json: JNull JBool JInt JNum JText JList JObject */
  function fromJs(v) {
    if (v === null || v === undefined) return n(0);
    switch (typeof v) {
      case "boolean": return c(1, [v]);
      case "number": return Number.isSafeInteger(v) && !Object.is(v, -0) ? c(2, [v]) : c(3, [v]);
      case "string": return c(4, [v]);
      case "bigint": return c(2, [norm(v)]);
    }
    if (Array.isArray(v)) return c(5, [list(v.map(function (x) { return t(function () { return fromJs(x); }); }))]);
    var own = g.__pe && g.__pe.php && g.__pe.php.ownKeys ? g.__pe.php.ownKeys(v) : Object.keys(v);
    return c(6, [list(own.map(function (k) { return c(0, [k, t(function () { return fromJs(v[k]); })]); }))]);
  }
  function toJs(j) {
    j = e(j);
    switch (j.t) {
      case 0: return null;
      case 1: case 4: return e(j.a[0]);
      case 2: case 3: j = e(j.a[0]); return typeof j === "bigint" ? String(j) : j;
      case 5: return items(j.a[0]).map(toJs);
      default:
        var l = items(j.a[0]).map(function (p) { p = e(p); return [e(p.a[0]), toJs(p.a[1])]; }), php = g.__pe && g.__pe.php;
        return php && php.object ? php.object(l) : Object.fromEntries(l);
    }
  }
  function decode(d, v) { /* with the type's Wire */
    var r = e(a1(e(d).fromWire, fromJs(v)));
    if (r.t === 0) throw new HsError(e(r.a[0]));
    return e(r.a[0]);
  }
  function encode(d, v) { return toJs(a1(e(d).toWire, v)); }
  function State(at, name, wire) { this.at = at; this.name = name; this.wire = wire; }
  function read(st) { st = e(st); return decode(st.wire, st.at[st.name]); }
  /* a part is drawn from the plain state; a handler in it writes to the one that the page follows */
  var followed = new WeakMap(), drawn = null;
  function write(st, v) { (followed.get(st.at) || st.at)[st.name] = encode(st.wire, v); return UNIT; }
  H.state = function (at, name, wire) { return new State(at, name, wire); };
  H.prop = function (p, k, wire) { return t(function () { return decode(wire, p[k]); }); };
  H.L$readState = function (st) { return read(st); };
  H.L$$3d_$3a_ = function (st, v) { return act(function () { return write(e(st), v); }); };
  H.L$$2b_$3d_ = function (d, st, v) { return act(function () { st = e(st); return write(st, a2(e(d).$2b_, read(st), v)); }); };
  H.L$$2d_$3d_ = function (d, st, v) { return act(function () { st = e(st); return write(st, a2(e(d).$2d_, read(st), v)); }); };
  H.L$$25_$3d_ = function (st, f) { return act(function () { st = e(st); return write(st, a1(f, read(st))); }); };
  H.L$$3c_$7e_ = function (st, m) { return act(function () { return then(run(m), function (v) { return write(e(st), v); }); }); };
  H.L$encodeText = function (j) { return JSON.stringify(toJs(j)); };
  H.L$fail$q = function (code, m) { return function () { return act(function () { throw new HsError(e(m)); }); }; };
  H.L$inBrowser = act(function () { throw new HsError("This can't be done here"); });
  H.B$userError = function (m) { return m; };
  H.B$ioError = function (m) { return act(function () { throw new HsError(str(m)); }); };
  H.L$now = function (x) { return act(function () { return e(x); }); };
  H.L$callAs = function (_, d, __, name, args) {
    return act(function () { return g.__lyn.callServer(str(name), items(args).map(toJs)).then(function (r) { return decode(d, r); }); });
  };
  H.L$stateAt = function (d, name, v) {
    return function (fr) { return act(function () { fr = e(fr); var k = str(name); if (!(k in fr.s)) fr.s[k] = encode(d, v); return new State(fr.s, k, d); }); };
  };

  /* one value for the page, also in a component that the browser draws */
  H.L$contextAt = function (d, name, key, v) {
    return function (fr) { return act(function () { fr = e(fr); var k = str(name); if (!(k in fr.s)) fr.s[k] = encode(d, v); if (fr.tpl) (fr.tpl.context = fr.tpl.context || {})[k] = e(key); return new State(fr.s, k, d); }); };
  };

  /* Html: HNone HText HRaw HMany HEl HBlock HRun HOuter HAct */
  var frame = { s: {} }, tpls = Object.create(null);
  function html(h) {
    h = e(h);
    switch (h.t) {
      case 0: return "";
      case 1: return e(h.a[0]);
      case 2: return g.__pe.h("lyn-html", { style: "display:contents", html: e(h.a[0]) });
      case 3: return items(h.a[0]).map(html);
      case 4: return element(e(h.a[1]), items(h.a[2]), items(h.a[3]));
      case 5: return html(e(h.a[1]).a[1]);
      case 6: return component(e(h.a[0]), e(h.a[2]), h.a[3]);
      case 7: return html(h.a[0]);
      case 9: /* a component in a list, with its key */
        var one = html(h.a[1]), key = attr(h.a[0]);
        if (one && typeof one === "object" && !Array.isArray(one) && "key" in one) one.key = key;
        return one;
      default: return html(server(h.a[0], frame));
    }
  }
  function server(m, fr) { return run(a1(m, fr)); }
  function attr(v) { v = e(v); return v.t === 2 ? null : e(v.a[0]); } /* AText ABool ANone */
  function element(tag, attrs, kids) {
    var p = {};
    attrs.forEach(function (x) { /* Attr Key Bound On */
      x = e(x);
      if (x.t === 0) p[e(x.a[0])] = attr(x.a[1]);
      else if (x.t === 1) p.key = attr(x.a[0]);
      else if (x.t === 2) p[e(x.a[1])] = attr(e(x.a[2]).a[1]);
      else { var f = e(x.a[2]).a[1], ev = e(x.a[1]), of = drawn; p["on" + ev.charAt(0).toUpperCase() + ev.slice(1)] = function (st, props, event) { if (of && st) followed.set(of, st); return run(a1(f, event)); }; }
    });
    return g.__pe.h.apply(null, [tag, p].concat(kids.map(html)));
  }
  function component(name, stateful, body) {
    if (!stateful) return html(server(body, frame));
    var tpl = tpls[name] || (tpls[name] = {
      name: name,
      init: function (at) { var fr = { s: {}, tpl: tpls[name] }; server(at.body, fr); return fr.s; },
      render: function (st, at) { var was = drawn; drawn = null; try { return html(server(at.body, { s: st })); } finally { drawn = was; } }
    });
    return g.__pe.c(tpl, { body: body });
  }
  H.html = function (h, state) { drawn = state; try { return html(h); } finally { drawn = null; } };
  H.attr = attr;
  H.event = function (m) { return run(m); };

  /* what a handler can do (lib/Lyn/Browser.hs) */
  function maybe(v) { return v === null || v === undefined ? NOTHING : c(1, [v]); }
  function did(f) { return act(function () { f(); return UNIT; }); }
  function gives(f) { return act(f); }
  H.L$targetValue = function (ev) { ev = e(ev); var x = ev.target; return x && x.value !== undefined ? String(x.value) : ""; };
  H.L$targetScroll = function (ev) { return Math.floor(Number(e(ev).target.scrollTop) || 0); };
  H.L$targetChecked = function (ev) { return !!e(ev).target.checked; };
  H.L$targetFiles = function (ev) { return list(Array.from(e(ev).target.files || []).map(function (f) { return f.name; })); };
  H.L$eventKey = function (ev) { return e(ev).key || ""; };
  H.L$formValue = function (k, ev) { var f = e(ev).target; f = f.form || f; var v = new FormData(f).get(e(k)); return typeof v === "string" ? v : v ? v.name : ""; };
  H.L$preventDefault = function (ev) { return did(function () { e(ev).preventDefault(); }); };
  H.L$stopPropagation = function (ev) { return did(function () { e(ev).stopPropagation(); }); };
  H.L$resetForm = function (ev) { return did(function () { var f = e(ev).target; (f.form || f).reset(); }); };
  H.L$setDragData = function (x, ev) { return did(function () { e(ev).dataTransfer.setData("text/plain", e(x)); }); };
  H.L$dragData = function (ev) { return e(ev).dataTransfer.getData("text/plain"); };
  H.L$navigate = function (u) { return did(function () { g.__lyn.navigate(e(u)); }); };
  H.L$reload = did(function () { g.location.reload(); });
  H.L$alert = function (m) { return did(function () { g.alert(e(m)); }); };
  H.L$confirm = function (m) { return gives(function () { return !!g.confirm(e(m)); }); };
  H.L$prompt = function (m, d) { return gives(function () { return maybe(g.prompt(e(m), e(d))); }); };
  H.L$logText = function (m) { return did(function () { console.log(e(m)); }); };
  H.L$delay = function (ms) { return gives(function () { return new Promise(function (ok) { g.setTimeout(function () { ok(UNIT); }, num(e(ms))); }); }); };
  H.L$focusOn = function (q) { return did(function () { var x = g.document.querySelector(e(q)); if (x) x.focus(); }); };
  H.L$copyText = function (x) { return gives(function () { return g.navigator.clipboard.writeText(e(x)).then(function () { return UNIT; }); }); };
  H.L$storageGet = function (k) { return gives(function () { return maybe(g.localStorage.getItem(e(k))); }); };
  H.L$storageSet = function (k, v) { return did(function () { g.localStorage.setItem(e(k), e(v)); }); };
  H.L$currentPath = gives(function () { return g.location.pathname; });
  H.L$nowMillis = gives(function () { return Date.now(); });
  H.L$attempt = function (m) {
    function bad(err) { return c(0, [String((err && err.message) || err)]); }
    return gives(function () { try { var r = run(m); return r instanceof Promise ? r.then(function (v) { return c(1, [v]); }, bad) : c(1, [r]); } catch (err) { return bad(err); } });
  };
  H.L$upload = function (u, ev) {
    return gives(function () {
      var f = e(ev).target; f = f.form || f;
      return g.fetch(e(u), { method: "POST", body: new FormData(f), headers: { "X-Lyn-RPC": "1" } }).then(function (r) { return r.text().then(function (x) { if (!r.ok) throw new HsError(x); return x; }); });
    });
  };

  H.B$$fSemigroupFUN = t(function () { return H.B$$fSemigroupFun; });
  H.B$$fMonoidFUN = t(function () { return H.B$$fMonoidFun; });
  H.B$$fFunctorFUN = t(function () { return H.B$$fFunctorFun; });
  H.B$$fApplicativeFUN = t(function () { return H.B$$fApplicativeFun; });
  H.B$$fMonadFUN = t(function () { return H.B$$fMonadFun; });
  H.B$getSum = H.B$getProduct = H.B$getAll = H.B$getAny = H.B$getFirst = H.B$getLast = H.B$getMax = H.B$getMin = H.B$getDown = H.B$getDual = H.B$appEndo = H.B$getConst = H.B$runIdentity = function (x) { return e(x); };
  H.L$withKey = function (d, k, h) { return c(9, [t(function () { return a1(d, k); }), h]); };
  H.L$many = function (l) { return c(3, [l]); };

  /* read: what stands in a field, as readMaybe understands it */
  function reader(re, f) { return { read: function (x) { x = x.trim(); while (/^\(.*\)$/.test(x)) x = x.slice(1, -1).trim(); return re.test(x) ? f(x) : undefined; } }; }
  function whole(fix) { return reader(/^-?\s*\d+$/, function (x) { return fix(BigInt(x.replace(/\s/g, ""))); }); }
  H.B$$fReadInt = whole(wrap);
  H.B$$fReadInteger = whole(norm);
  H.B$$fReadDouble = reader(/^(-?\s*\d+(\.\d+)?([eE][-+]?\d+)?|NaN|-?\s*Infinity)$/, function (x) { return Number(x.replace(/\s/g, "")); });
  H.B$$fReadBool = reader(/^(True|False)$/, function (x) { return x === "True"; });
  H.B$readMaybe = function (d, x) { var r = e(d).read(str(x)); return r === undefined ? NOTHING : c(1, [r]); };
  H.B$read = function (d, x) { var r = e(d).read(str(x)); if (r === undefined) throw new HsError("Prelude.read: no parse"); return r; };

  /* the names of types, constructors and fields (GHC.Generics) */
  function named(sym) { return s(typeof e(sym) === "string" ? e(sym) : str(sym)); }
  H.B$$fConstructorMetaCons = function (sym, fix, rec) { return { conName: function (p) { return named(sym); }, conFixity: function (p) { return n(0); }, conIsRecord: function (p) { return e(rec) === true; } }; };
  H.B$$fConstructorMetaMetaCons = H.B$$fConstructorMetaCons;
  H.B$$fSelectorMetaMetaSel = function (name, unpacked, strict, decided) { return { selName: function (p) { var m = e(name); return m.t === 1 ? named(m.a[0]) : NIL; } }; };
  H.B$$fSingIMaybeJust = function (sym) { return c(1, [sym]); };
  H.B$$fSingIMaybeNothing = NOTHING;
  H.B$$fSingISymbola = function (sym) { return sym; };
  H.B$$fSingIFixityIInfixI = function (assoc, sym) { return n(1); };
  H.B$$fSingIAssociativityRightAssociative = H.B$$fSingIAssociativityLeftAssociative = H.B$$fSingIAssociativityNotAssociative = n(0);
  H.B$$fSingIBoolTrue = true;
  H.B$$fSingIBoolFalse = false;
  ["SourceUnpackednessNoSourceUnpackedness", "SourceStrictnessNoSourceStrictness", "SourceStrictnessSourceStrict", "DecidedStrictnessDecidedLazy", "DecidedStrictnessDecidedStrict", "DecidedStrictnessDecidedUnpack", "FixityIPrefixI"].forEach(function (k) { H["B$$fSingI" + k] = n(0); });
  H.B$patError = H.B$recSelError = H.B$noMethodBindingError = H.B$recConError = H.B$absentErr = function (m) { throw new HsError(String(m).split("|").join(": ")); };

