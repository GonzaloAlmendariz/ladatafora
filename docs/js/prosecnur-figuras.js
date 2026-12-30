// Figuras de las páginas de Prosecnur. El HTML sale de interactivas.py. Todos los datos son ficticios
const miles = (x) => Math.round(x).toLocaleString("en-US");
const pct = (x, d = 0) => `${x.toFixed(d)}\u00a0%`;
const lista = (xs) => (xs.length > 1 ? `${xs.slice(0, -1).join(", ")} y ${xs.at(-1)}` : (xs[0] ?? ""));
// Azar que se puede repetir: la misma semilla da siempre los mismos números
const azar = (s) => () => {
  s = (s + 0x6d2b79f5) | 0;
  let t = Math.imul(s ^ (s >>> 15), 1 | s);
  t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
};
const crear = (html) => {
  const t = document.createElement("template");
  t.innerHTML = html.trim();
  return t.content.firstElementChild;
};
// Atajos de cada figura
const partes = (f) => ({
  $: (s) => f.querySelector(s),
  $$: (s) => [...f.querySelectorAll(s)],
  dato: (k, v) => (f.querySelector(`[data-d="${k}"]`).textContent = v),
  leer: (v) => (f.querySelector(".it-lee").textContent = v),
  salida: (i, v) => (f.querySelector(`output[for="${i}"]`).textContent = v),
});
// Barras horizontales con su rótulo y su valor. La primera vez se crean y después solo cambian
function barras(caja, filas, tope) {
  while (caja.children.length < filas.length) caja.append(crear("<div><span></span><i><u></u></i><b></b></div>"));
  filas.forEach(([rotulo, valor, texto], k) => {
    const [r, i, b] = caja.children[k].children;
    r.textContent = rotulo;
    i.firstElementChild.style.width = `${tope ? (valor / tope) * 100 : 0}%`;
    b.textContent = texto;
  });
}

// Portada: los hilos de los siete módulos bajan, se cruzan y forman el logo.
// El trenzado usa la geometría del logo de la aplicación: siete hilos sobre una hélice, dentro de un huso inclinado
function mapa(f) {
  const PASA = [
    ["calculo-de-muestra", "hojas-de-ruta", "el número de entrevistas"],
    ["calculo-de-muestra", "material-de-campo", "el listado de contacto"],
    ["formularios", "monitoreo", "las preguntas y sus reglas"],
    ["formularios", "procesamiento", "el tipo y las opciones de cada pregunta"],
    ["hojas-de-ruta", "material-de-campo", "las manzanas y sus cuotas"],
    ["material-de-campo", "monitoreo", "la asignación y el código de cada caso"],
    ["hojas-de-ruta", "monitoreo", "las metas de cada distrito"],
    ["monitoreo", "procesamiento", "las respuestas aceptadas"],
    ["procesamiento", "presentaciones", "la base procesada"],
  ];
  const { $, $$ } = partes(f);
  const enlaces = $$("[data-m]"),
    claves = enlaces.map((a) => a.dataset.m),
    nombre = (k) => enlaces[claves.indexOf(k)].textContent,
    texto = $(".pg-relacion"),
    general = texto.textContent,
    lienzo = $("canvas"),
    c = lienzo.getContext("2d"),
    sitio = $(".pg-logo");
  const quieto = matchMedia("(prefers-reduced-motion: reduce)").matches;
  const rgb = (color) => {
    const k = Object.assign(document.createElement("canvas"), { width: 1, height: 1 }).getContext("2d");
    k.fillStyle = color;
    k.fillRect(0, 0, 1, 1);
    return [...k.getImageData(0, 0, 1, 1).data].slice(0, 3);
  };
  const mezcla = (a, b, t) => a.map((v, i) => Math.round(v + (b[i] - v) * t));
  const fondo = rgb(getComputedStyle(f.closest(".pg-hero")).backgroundColor);
  const tintas = enlaces.map((a) => mezcla(rgb(getComputedStyle(a).getPropertyValue("--mod")), [255, 255, 255], 0.45));
  const fuerza = claves.map(() => 1);
  let vivo = null,
    avance = quieto ? 1 : 0,
    columna,
    salidas,
    piso,
    escala,
    centro,
    W,
    H;

  const suave = (t) => {
    t = Math.max(0, Math.min(1, t));
    return t * t * t * (t * (6 * t - 15) + 10);
  };
  const llega = (t) => 0.5 - 0.5 * Math.cos(Math.PI * Math.max(0, Math.min(1, t)));
  // Curva sin quiebres que pasa cerca de los puntos de control y toca el primero y el último
  function curva(p, n) {
    const q = [p[0], p[0], ...p, p.at(-1), p.at(-1)],
      puntos = [];
    for (let k = 0; k < q.length - 3; k++)
      for (let m = 0; m < n; m++) {
        const t = m / n,
          b = [(1 - t) ** 3, 3 * t ** 3 - 6 * t * t + 4, -3 * t ** 3 + 3 * t * t + 3 * t + 1, t ** 3];
        puntos.push([0, 1].map((e) => b.reduce((v, x, r) => v + x * q[k + r][e], 0) / 6));
      }
    return puntos;
  }
  // Punto del logo. x va por el eje del huso, de -44 a 44, e y es la distancia al eje
  const GIRO = (-35 * Math.PI) / 180,
    [cos, sen] = [Math.cos(GIRO), Math.sin(GIRO)];
  const lugar = (x, y) => [centro[0] + (x * cos - y * sen) * escala, centro[1] + (x * sen + y * cos) * escala];
  // Vuelta visible del hilo i: th va de 3π/2, en el borde de arriba, a 5π/2, en el de abajo
  function banda(i, om, vuelta = 0) {
    const fase = 0.35 + om + (i * 2 * Math.PI) / 7,
      th = (q) => fase + 2 * Math.PI * q - 2 * Math.PI * vuelta,
      q0 = Math.max(0, (1.5 * Math.PI - fase) / (2 * Math.PI) + vuelta),
      q1 = Math.min(1, (2.5 * Math.PI - fase) / (2 * Math.PI) + vuelta),
      puntos = [];
    if (q1 - q0 < 0.02) return puntos;
    for (let k = 0; k <= 90; k++) {
      const t = k / 90,
        q = q1 + (q0 - q1) * t,
        sn = Math.max(0, Math.sin(Math.PI * q));
      const [x, y] = lugar(88 * q - 44, 20 * sn ** 0.85 * Math.sin(th(q)));
      // Se ensancha al entrar y termina en punta
      puntos.push({ x, y, w: 5.1 * escala * (0.4 + 0.6 * sn ** 0.6) * suave(t / 0.42) ** 0.8 * suave((1 - t) / 0.5) ** 0.75 * Math.min(1, (q1 - q0) / 0.3) });
    }
    return puntos;
  }
  function hilo(i, om) {
    // Los hilos llegan al logo en orden inverso. En la computadora, por eso, cada uno se cruza con todos los demás
    const j = 6 - i,
      b = banda(j, om),
      e = [b[0].x, b[0].y],
      ancho = Math.max(1.6, 0.42 * escala),
      n = Math.hypot(b[0].x - b[4].x, b[0].y - b[4].y),
      t = [(b[0].x - b[4].x) / n, (b[0].y - b[4].y) / n],
      // Llega al logo en la dirección de su banda. a es la distancia y d, la separación hacia afuera
      u = (a, d) => [e[0] + (t[0] * a - t[1] * d) * escala, e[1] + (t[1] * a + t[0] * d) * escala],
      s = salidas[i],
      punta = lugar(44, 0);
    let control;
    if (columna) {
      const x = W - 5 - i * ((W - Math.max(...salidas.map((q) => q[0])) - 18) / 6),
        largo = punta[1] - s[1];
      control = [s, [(s[0] + x) / 2, s[1]], [x, s[1]], [x, s[1] + largo * 0.4], ...(x > punta[0] + 3 * escala ? [[x, s[1] + largo * 0.8], [punta[0] + (3 + j * 2.5) * escala, punta[1] + (j * 4.5 - 6) * escala], u(9 + j, 1 + j * 0.7)] : [[x + (punta[0] - x) * 0.45, s[1] + largo * 0.72], u(3, -1)]), u(x > punta[0] + 3 * escala ? 5 : 1.5, 0), e];
    } else {
      const alto = punta[1] - piso,
        fin = punta[0] + W * 0.023 * Math.max(0, j - 0.8);
      control = [
        s,
        [s[0], s[1] + alto * 0.36],
        [s[0] + (fin - s[0]) * 0.36, piso + alto * 0.55],
        ...(j > 2 ? [[s[0] + (fin - s[0]) * 0.82, piso + alto * (0.72 + j * 0.012)]] : []),
        ...(j > 2 ? [[fin + W * 0.004 * j, punta[1] + (j * 3.6 - 9) * escala]] : []),
        u(12 + j * 1.3, 1 + j * 0.8),
        u(5, 0),
        e,
      ];
    }
    const c1 = curva(control, 24).map(([x, y]) => ({ x, y, w: ancho }));
    b.forEach((p, k) => (p.w = k < 45 ? Math.max(ancho, p.w) : p.w));
    return [...c1, ...b];
  }
  function trazar(pts, relleno) {
    const izq = [],
      der = [];
    pts.forEach((p, k) => {
      const a = pts[Math.max(0, k - 1)],
        b = pts[Math.min(pts.length - 1, k + 1)],
        n = Math.hypot(b.x - a.x, b.y - a.y) || 1,
        m = p.w / 2 / n;
      izq.push([p.x - (b.y - a.y) * m, p.y + (b.x - a.x) * m]);
      der.unshift([p.x + (b.y - a.y) * m, p.y - (b.x - a.x) * m]);
    });
    c.fillStyle = relleno;
    c.beginPath();
    [...izq, ...der].forEach((p) => c.lineTo(...p));
    c.fill();
  }
  // La cabeza del hilo termina en punta mientras avanza
  function hasta(pts, t) {
    if (t >= 1) return pts;
    const fin = t * (pts.length - 1),
      n = Math.floor(fin),
      van = pts.slice(0, n + 1);
    if (n < 1) return [];
    const [a, b] = [pts[n], pts[n + 1]];
    van.push({ x: a.x + (b.x - a.x) * (fin - n), y: a.y + (b.y - a.y) * (fin - n), w: a.w });
    return van.map((p, k) => ({ ...p, w: p.w * Math.min(1, Math.sqrt((van.length - 1 - k) / 22)) }));
  }
  function medir() {
    const r = f.getBoundingClientRect(),
      l = sitio.getBoundingClientRect(),
      k = Math.min(3, devicePixelRatio || 1);
    [W, H] = [r.width, r.height];
    lienzo.width = W * k;
    lienzo.height = H * k;
    c.setTransform(k, 0, 0, k, 0, 0);
    escala = l.width / 100;
    centro = [l.left - r.left + l.width / 2, l.top - r.top + l.height / 2];
    const cajas = enlaces.map((a) => a.getBoundingClientRect());
    columna = cajas[1].top > cajas[0].bottom - 2;
    piso = Math.max(...cajas.map((b) => b.bottom)) - r.top;
    salidas = cajas.map((b) => (columna ? [b.right - r.left - 1, b.top - r.top + b.height / 2] : [b.left - r.left + b.width / 2, b.bottom - r.top - 1]));
  }
  function dibujar(ahora) {
    c.clearRect(0, 0, W, H);
    // El huso gira mientras se forma y después conserva un movimiento leve
    const om = -1.1 * (1 - suave(avance)) + (quieto ? 0 : 0.07 * Math.sin(ahora / 2600) * suave(avance * 2 - 1));
    const tono = (i) => {
      const color = mezcla(fondo, tintas[i], 0.16 + 0.84 * fuerza[i]),
        [a, b] = [lugar(44, 0), lugar(-44, 0)],
        g = c.createLinearGradient(a[0], a[1], b[0], b[1]);
      g.addColorStop(0, `rgb(${color})`);
      g.addColorStop(0.5, `rgb(${mezcla(color, [255, 255, 255], 0.12 * fuerza[i])})`);
      g.addColorStop(1, `rgb(${mezcla(color, fondo, 0.18)})`);
      return g;
    };
    [6, 0].forEach((j) => {
      const i = 6 - j,
        extra = banda(j, om, j ? 1 : -1),
        t = suave((avance - 0.82) / 0.18);
      if (extra.length && t) trazar(extra.map((p) => ({ ...p, w: p.w * t })), tono(i));
    });
    tintas.forEach((_, i) => {
      const pts = hasta(hilo(i, om), llega((avance - (i % 3) * 0.03) / 0.94));
      if (pts.length < 3) return;
      trazar(pts, tono(i));
    });
  }
  let cuadro, antes, visible;
  function mover(ahora) {
    const dt = Math.min(50, ahora - (antes ?? ahora));
    antes = ahora;
    // Los hilos bajan solos hasta donde alcanza la vista y siguen al desplazarse
    const vista = (innerHeight * 0.98 - f.getBoundingClientRect().top - piso) / (H - piso),
      meta = quieto ? 1 : Math.max(0.3, Math.min(1, vista * 1.15));
    if (meta > avance) avance = Math.min(1, avance + Math.min(dt / 3200, (meta - avance) * (1 - Math.exp(-dt / 260)) + 0.00005 * dt));
    const unidos = vivo && new Set(PASA.filter((x) => x[0] === vivo || x[1] === vivo).flatMap((x) => x.slice(0, 2)));
    fuerza.forEach((v, i) => {
      const m = !vivo || claves[i] === vivo ? 1 : unidos.has(claves[i]) ? 0.62 : 0.06;
      fuerza[i] = quieto ? m : v + (m - v) * (1 - Math.exp(-dt / 140));
    });
    dibujar(ahora);
    cuadro = visible && !quieto ? requestAnimationFrame(mover) : (antes = undefined);
  }
  const pedir = () => (cuadro ??= requestAnimationFrame(mover));
  function elegir(k) {
    vivo = k;
    if (k) {
      const recibe = PASA.filter((x) => x[1] === k).map((x) => `${x[2]} de ${nombre(x[0])}`),
        entrega = PASA.filter((x) => x[0] === k).map((x) => `${x[2]} a ${nombre(x[1])}`);
      texto.textContent = `${nombre(k)}${recibe.length ? ` recibe ${lista(recibe)}` : ""}${recibe.length && entrega.length ? ", y" : ""}${entrega.length ? ` entrega ${lista(entrega)}` : ""}.`;
    } else texto.textContent = general;
    pedir();
  }
  enlaces.forEach((a) => {
    a.addEventListener("pointerenter", (e) => e.pointerType === "mouse" && elegir(a.dataset.m));
    a.addEventListener("focus", () => a.matches(":focus-visible") && elegir(a.dataset.m));
    a.addEventListener("blur", () => elegir(null));
  });
  $("ol").addEventListener("pointerleave", () => elegir(null));
  new IntersectionObserver(([e]) => {
    visible = e.isIntersecting;
    pedir();
  }).observe(f);
  const ajustar = () => {
    medir();
    pedir();
  };
  medir();
  new ResizeObserver(ajustar).observe(f);
  document.fonts.ready.then(ajustar);
}

// Selección sistemática con probabilidad proporcional al tamaño
function manzanas(f) {
  const { $, dato, leer } = partes(f);
  const r = azar(11),
    T = Array.from({ length: 40 }, () => Math.round(12 + 60 * r() ** 2)),
    total = T.reduce((a, b) => a + b),
    M = 8,
    salto = total / M;
  const caja = $(".it-manz"),
    mayor = T.indexOf(Math.max(...T)),
    menor = T.indexOf(Math.min(...T));
  caja.innerHTML = T.map((t) => `<div><b>${t}</b><span></span></div>`).join("");
  function seleccionar() {
    const u = Math.random() * salto,
      orden = T.map((_, i) => [Math.random(), i]).sort((a, b) => a[0] - b[0]);
    const van = [];
    let suma = 0,
      k = 0;
    orden.forEach(([, i]) => {
      suma += T[i];
      while (k < M && u + k * salto < suma) {
        van.push(i);
        k++;
      }
    });
    return van;
  }
  function una() {
    const van = new Set(seleccionar());
    [...caja.children].forEach((e, i) => {
      e.style.setProperty("--v", van.has(i) ? 1 : 0);
      e.classList.toggle("va", van.has(i));
      e.lastChild.textContent = "";
    });
    dato("g", van.has(mayor) ? "Seleccionada" : "No seleccionada");
    dato("c", van.has(menor) ? "Seleccionada" : "No seleccionada");
    leer(`Ocho manzanas seleccionadas de 40. En total hay ${miles(total)} viviendas.`);
  }
  function muchas() {
    const veces = T.map(() => 0);
    for (let k = 0; k < 500; k++) seleccionar().forEach((i) => veces[i]++);
    const tope = Math.max(...veces);
    [...caja.children].forEach((e, i) => {
      const v = veces[i] / tope;
      e.style.setProperty("--v", v);
      e.classList.toggle("va", v > 0.72);
      e.lastChild.textContent = pct(veces[i] / 5);
    });
    dato("g", pct(veces[mayor] / 5));
    dato("c", pct(veces[menor] / 5));
    leer(`Porcentaje de las 500 selecciones en que salió cada manzana. La mayor tiene ${T[mayor]} viviendas y la menor, ${T[menor]}.`);
  }
  f.addEventListener("una", una);
  f.addEventListener("muchas", muchas);
  una();
}

// Ruta con intervalo fijo alrededor de una manzana
function recorrido(f) {
  const { $, leer, salida } = partes(f);
  const N = 44,
    svg = $("svg"),
    casas = [];
  // 14 casas en cada lado largo y 8 en cada lado corto, en el sentido de las agujas del reloj
  const L = 36,
    X = 68,
    Y = 58;
  for (let i = 0; i < 14; i++) casas.push([X + i * L, Y, 0, -1]);
  for (let i = 0; i < 8; i++) casas.push([X + 13 * L, Y + (i + 1) * L, 1, 0]);
  for (let i = 13; i >= 0; i--) casas.push([X + i * L, Y + 9 * L, 0, 1]);
  for (let i = 8; i >= 1; i--) casas.push([X, Y + i * L, -1, 0]);
  const inicio = 6;
  function actualizar() {
    const k = +$("#r-k").value;
    salida("r-k", k);
    const van = Array.from({ length: 8 }, (_, i) => inicio + i * k);
    const lugar = new Map(van.map((v, i) => [v % N, i + 1]));
    const fuera = ([x, y, dx, dy]) => [x + L / 2 + dx * 30, y + L / 2 + dy * 30];
    const camino = [];
    for (let v = van[0]; v <= van[7]; v++) {
      const c = casas[v % N],
        a = fuera(c);
      const s = casas[(v + 1) % N];
      camino.push(a);
      if (v < van[7] && (s[2] !== c[2] || s[3] !== c[3])) {
        // Esquina: se dobla por fuera de la última casa
        const b = fuera(s);
        camino.push(c[3] ? [b[0], a[1]] : [a[0], b[1]]);
      }
    }
    svg.innerHTML =
      `<path d="M${camino.map((q) => q.join(" ")).join("L")}" class="ruta" pathLength="1" />` +
      casas.map(([x, y], i) => `<g class="${lugar.has(i) ? "va" : ""}"><rect x="${x + 2}" y="${y + 2}" width="${L - 4}" height="${L - 4}" rx="5" />${lugar.has(i) ? `<text x="${x + L / 2}" y="${y + L / 2 + 6}" text-anchor="middle">${lugar.get(i)}</text>` : ""}</g>`).join("");
    const vuelta = 7 * k + 1 > N;
    leer(`El recorrido abarca ${Math.min(N, 7 * k + 1)} de las 44 viviendas. ${k <= 3 ? "Con un intervalo corto, las entrevistas quedan en viviendas vecinas." : vuelta ? "" : "Las entrevistas quedan repartidas en la manzana."}`);
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

// Entrevistas según duración y distancia, con dos umbrales
function umbrales(f) {
  const { $, dato, salida } = partes(f);
  const r = azar(5),
    normal = () => Math.sqrt(-2 * Math.log(1 - r())) * Math.cos(2 * Math.PI * r());
  const QUIEN = ["Andrea", "Bruno", "Carla", "Diego", "Elena", "Fabio"];
  const D = [];
  // El caso de la guía: 29 cortas de una persona y 21 alejadas de otras dos
  for (let i = 0; i < 29; i++) D.push([2.3 + 2.5 * r(), 5 + 60 * r(), 1]);
  for (let i = 0; i < 21; i++) D.push([Math.max(8, 25 + 7 * normal()), 330 + 1100 * r() ** 2, i < 14 ? 3 : 4]);
  while (D.length < 498) D.push([Math.max(6, 24 + 8 * normal()), Math.min(290, 4 + 40 * Math.exp(0.9 * normal())), Math.floor(r() * 6)]);
  const lienzo = $("canvas"),
    c = lienzo.getContext("2d");
  function actualizar() {
    const t = +$("#u-t").value,
      d = +$("#u-d").value;
    salida("u-t", `${t} ${t === 1 ? "minuto" : "minutos"}`);
    salida("u-d", `${miles(d)} metros`);
    const mal = D.map(([m, x]) => m < t || x > d),
      n = mal.filter(Boolean).length;
    dato("r", n);
    dato("p", pct((n / 498) * 100, 1));
    const por = QUIEN.map((q, i) => [q, D.filter((x, k) => mal[k] && x[2] === i).length]);
    barras($(".it-barras"), por.map(([q, v]) => [q, v, v]), Math.max(30, ...por.map((x) => x[1])));
    // Dibujo
    const k = devicePixelRatio || 1,
      W = lienzo.clientWidth,
      H = lienzo.clientHeight;
    if (!W) return;
    lienzo.width = W * k;
    lienzo.height = H * k;
    c.setTransform(k, 0, 0, k, 0, 0);
    const e = getComputedStyle(f),
      [mod, tinta] = [e.getPropertyValue("--mod-h"), e.color];
    const X = (m) => 52 + (Math.min(m, 52) / 52) * (W - 66),
      Y = (x) => H - 46 - ((Math.log10(Math.max(x, 4)) - Math.log10(4)) / (Math.log10(1500) - Math.log10(4))) * (H - 80);
    c.font = `13px ${e.fontFamily}`;
    c.fillStyle = tinta;
    c.globalAlpha = 0.07;
    c.fillRect(52, 28, X(t) - 52, H - 74);
    c.fillRect(X(t), 28, W - 14 - X(t), Y(d) - 28);
    c.globalAlpha = 1;
    c.textAlign = "right";
    [10, 50, 100, 300, 1000].forEach((v) => c.fillText(miles(v), 44, Y(v) + 4));
    c.textAlign = "center";
    [0, 10, 20, 30, 40, 50].forEach((v) => c.fillText(v, X(v), H - 26));
    c.fillText("Duración en minutos", (52 + W) / 2, H - 6);
    c.textAlign = "left";
    c.fillText("Metros", 12, 19);
    D.forEach(([m, x], i) => {
      c.beginPath();
      c.arc(X(m), Y(x), mal[i] ? 5 : 3.5, 0, 7);
      c.fillStyle = mal[i] ? mod : tinta;
      c.globalAlpha = mal[i] ? 0.9 : 0.28;
      c.fill();
    });
    c.globalAlpha = 1;
    c.strokeStyle = mod;
    c.lineWidth = 2;
    c.setLineDash([6, 5]);
    c.beginPath();
    c.moveTo(X(t), 28);
    c.lineTo(X(t), H - 46);
    c.moveTo(52, Y(d));
    c.lineTo(W - 14, Y(d));
    c.stroke();
    c.setLineDash([]);
  }
  f.addEventListener("input", actualizar);
  new ResizeObserver(actualizar).observe(lienzo);
  actualizar();
}

// Las figuras se mueven solas mientras están a la vista. Los valores cambian en campos ocultos
const pon = (f, sel, v) => {
  const e = f.querySelector(sel);
  e.value = v;
  e.dispatchEvent(new Event("input", { bubbles: true }));
};
const avisa = (nombre) => (f) => f.dispatchEvent(new Event(nombre));
const valores = (sel, ...vs) => vs.map((v) => (f) => pon(f, sel, v));
const desliza = (sel, ...paradas) =>
  paradas.slice(1).flatMap((b, k) => Array.from({ length: 60 }, (_, i) => Object.assign((f) => pon(f, sel, i === 59 ? b : paradas[k] + ((b - paradas[k]) * (1 - Math.cos((Math.PI * (i + 1)) / 60))) / 2), { espera: i === 59 ? 700 : 16 })));
const MUESTRA = {
  manzanas: [avisa("una"), avisa("una"), avisa("una"), avisa("muchas")],
  recorrido: valores("#r-k", 2, 4, 5).map((p) => Object.assign(p, { espera: 1900 })),
  umbrales: desliza("#u-t", 0, 12, 5),
};
function mover(f) {
  const pasos = MUESTRA[f.dataset.it];
  let k = 0,
    reloj;
  const seguir = () => {
    const p = pasos[k];
    p(f);
    k = (k + 1) % pasos.length;
    reloj = setTimeout(seguir, k ? (p.espera ?? 1500) : 4000);
  };
  new IntersectionObserver(
    ([e]) => {
      clearTimeout(reloj);
      if (e.isIntersecting) reloj = setTimeout(seguir, 900);
    },
    { rootMargin: "-25% 0px" },
  ).observe(f);
}

const figuras = { mapa, manzanas, recorrido, umbrales };
document.querySelectorAll("[data-it]").forEach((f) => {
  const caja = f.querySelector(".it-caja");
  if (caja) caja.hidden = false;
  figuras[f.dataset.it](f);
  if (MUESTRA[f.dataset.it] && !matchMedia("(prefers-reduced-motion: reduce)").matches) mover(f);
});
