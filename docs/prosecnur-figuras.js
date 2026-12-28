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
  const tintas = enlaces.map((a) => mezcla(rgb(getComputedStyle(a).getPropertyValue("--mod")), [255, 255, 255], 0.42));
  const fuerza = claves.map(() => 1);
  let vivo = null,
    avance = quieto ? 1 : 0,
    W,
    H,
    caminos,
    escala,
    centro,
    tramo;

  const cubica = (a, b, d, e, n) =>
    Array.from({ length: n }, (_, i) => {
      const t = i / n,
        u = 1 - t;
      return [0, 1].map((k) => u ** 3 * a[k] + 3 * u * u * t * b[k] + 3 * u * t * t * d[k] + t ** 3 * e[k]);
    });
  // Punto del hilo i dentro del logo. s va de la punta de arriba (0) a la de abajo (1)
  const GIRO = (-35 * Math.PI) / 180;
  function trenza(i, s, om) {
    const q = 1 - s,
      sn = Math.sin(Math.PI * q),
      th = 0.35 + 2 * Math.PI * q + (i * 2 * Math.PI) / 7 + om,
      x = 88 * q - 44,
      y = 20 * Math.max(0, sn) ** 0.85 * Math.sin(th),
      z = Math.cos(th) * Math.max(0, sn) ** 0.35;
    return {
      x: centro[0] + (x * Math.cos(GIRO) - y * Math.sin(GIRO)) * escala,
      y: centro[1] + (x * Math.sin(GIRO) + y * Math.cos(GIRO)) * escala,
      z,
      w: (2.2 + 1.35 * (z + 1)) * (0.32 + 0.68 * Math.max(0, sn) ** 0.6) * escala,
    };
  }
  function medir() {
    const r = f.getBoundingClientRect(),
      l = sitio.getBoundingClientRect(),
      k = devicePixelRatio || 1;
    [W, H] = [r.width, r.height];
    lienzo.width = W * k;
    lienzo.height = H * k;
    c.setTransform(k, 0, 0, k, 0, 0);
    escala = l.width / 100;
    centro = [l.left - r.left + l.width / 2, l.top - r.top + l.height / 2];
    const punta = [centro[0] + 44 * Math.cos(GIRO) * escala, centro[1] + 44 * Math.sin(GIRO) * escala],
      eje = [Math.cos(GIRO), Math.sin(GIRO)];
    const cajas = enlaces.map((a) => a.getBoundingClientRect()),
      columna = cajas[1].top > cajas[0].bottom - 2,
      piso = Math.max(...cajas.map((b) => b.bottom)) - r.top;
    tramo = [piso, l.bottom - r.top];
    caminos = cajas.map((b, i) => {
      let a, giro, antes, sale;
      if (columna) {
        // Teléfono: los hilos salen por el costado y bajan juntos
        a = [b.right - r.left, b.top - r.top + b.height / 2];
        giro = [a[0] + 12 + i * ((W - a[0] - 16) / 6), piso + 10];
        antes = [giro[0] + 14, a[1] - 4];
        sale = [giro[0], a[1] + (giro[1] - a[1]) * 0.35];
        return [...cubica(a, [a[0] + 24, a[1]], sale, giro, 50), ...cubica(giro, [giro[0], giro[1] + 50], [punta[0] + eje[0] * 40, punta[1] + eje[1] * 40], punta, 50)];
      }
      a = [b.left - r.left + b.width / 2, piso];
      const alto = punta[1] - piso;
      giro = [Math.min(W - 6, punta[0] + W * 0.12) - i * W * 0.05, piso + alto * (0.56 + 0.05 * Math.sin(i * 2.4))];
      return [...cubica(a, [a[0], a[1] + alto * 0.5], [giro[0] + (a[0] - giro[0]) * 0.22, giro[1] - alto * 0.12], giro, 60), ...cubica(giro, [Math.min(W - 4, giro[0] - (a[0] - giro[0]) * 0.16), giro[1] + alto * 0.1], [punta[0] + eje[0] * alto * 0.42, punta[1] + eje[1] * alto * 0.42], punta, 60)];
    });
  }
  function cinta(pts, extra, color) {
    if (pts.length < 2) return;
    const izq = [],
      der = [];
    pts.forEach((p, k) => {
      const a = pts[Math.max(0, k - 1)],
        b = pts[Math.min(pts.length - 1, k + 1)],
        n = Math.hypot(b.x - a.x, b.y - a.y) || 1,
        m = (p.w + extra) / 2 / n;
      izq.push([p.x - (b.y - a.y) * m, p.y + (b.x - a.x) * m]);
      der.push([p.x + (b.y - a.y) * m, p.y - (b.x - a.x) * m]);
    });
    c.fillStyle = `rgb(${color})`;
    c.beginPath();
    [...izq, ...der.reverse()].forEach((p) => c.lineTo(...p));
    c.fill();
  }
  function dibujar() {
    c.clearRect(0, 0, W, H);
    // Primero bajan los hilos y después se trenzan
    const baja = Math.min(1, avance / 0.45),
      gira = Math.max(0, (avance - 0.45) / 0.55),
      om = ((-4 * Math.PI) / 7) * (1 - gira);
    caminos.forEach((pts, i) => {
      const van = pts.slice(0, Math.ceil(pts.length * baja)).map(([x, y]) => ({ x, y, w: 0.7 * escala }));
      const color = mezcla(fondo, tintas[i], 0.25 + 0.75 * fuerza[i]);
      cinta(van, 5, fondo);
      cinta(van, 0, color);
    });
    if (!gira) return;
    const N = 320,
      partes_ = [];
    caminos.forEach((_, i) => {
      let t;
      for (let j = 0; j <= N * gira; j++) {
        const p = trenza(i, j / N, om),
          lado = p.z >= 0;
        if (!t || t.lado !== lado) {
          if (t) t.pts.push(p);
          t = { i, lado, pts: [...(t ? [t.pts.at(-2)] : []), p] };
          partes_.push(t);
        } else t.pts.push(p);
      }
    });
    const pintar = ({ i, pts }) => {
      for (let j = 0; j < pts.length - 1; j += 2) {
        const luz = 0.13 + 0.87 * Math.min(1, Math.max(0, pts[j].z) * 1.5) ** 0.6;
        cinta(pts.slice(j, j + 4), 0, mezcla(fondo, tintas[i], luz * (0.25 + 0.75 * fuerza[i])));
      }
    };
    // El huso recorta las puntas de las cintas
    c.save();
    c.beginPath();
    [1, -1].forEach((lado) => {
      for (let k = 0; k <= 60; k++) {
        const q = lado > 0 ? k / 60 : 1 - k / 60,
          x = 90 * q - 45,
          y = lado * 21.6 * Math.max(0, Math.sin(Math.PI * q)) ** 0.75;
        c.lineTo(centro[0] + (x * Math.cos(GIRO) - y * Math.sin(GIRO)) * escala, centro[1] + (x * Math.sin(GIRO) + y * Math.cos(GIRO)) * escala);
      }
    });
    c.clip();
    partes_.filter((t) => !t.lado).forEach(pintar);
    partes_.filter((t) => t.lado).forEach((t) => {
      cinta(t.pts.slice(5, -5), 2.1 * escala, fondo);
      pintar(t);
    });
    c.restore();
  }
  let cuadro, antes_;
  function mover(ahora) {
    const dt = Math.min(50, ahora - (antes_ ?? ahora));
    antes_ = ahora;
    const alto = innerHeight,
      y0 = f.getBoundingClientRect().top;
    // Al desplazarse, los hilos bajan con la página
    const meta = quieto ? 1 : Math.max(0.3, Math.min(1, (alto * 0.95 - y0 - tramo[0]) / ((tramo[1] - tramo[0]) * 0.8)));
    if (avance < meta) avance = Math.min(meta, avance + dt / 2600);
    const unidos = vivo && new Set([vivo, ...PASA.filter((x) => x[0] === vivo || x[1] === vivo).flatMap((x) => x.slice(0, 2))]);
    let quedan = avance < meta;
    fuerza.forEach((v, i) => {
      const m = !vivo || claves[i] === vivo ? 1 : unidos.has(claves[i]) ? 0.7 : 0.1;
      fuerza[i] = Math.abs(m - v) < 0.01 || quieto ? m : v + (m - v) * Math.min(1, dt / 90);
      quedan ||= fuerza[i] !== m;
    });
    dibujar();
    cuadro = quedan ? requestAnimationFrame(mover) : (antes_ = undefined);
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
  addEventListener("scroll", pedir, { passive: true });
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
  paradas.slice(1).flatMap((b, k) => Array.from({ length: 24 }, (_, i) => Object.assign((f) => pon(f, sel, i === 23 ? b : paradas[k] + ((b - paradas[k]) * (1 - Math.cos((Math.PI * (i + 1)) / 24))) / 2), { espera: i === 23 ? 700 : 40 })));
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
