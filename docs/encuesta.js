// Inicio: las cuatro etapas de una encuesta, dibujadas con las mismas 120 personas.
// dibujar(t) produce siempre la misma imagen para el mismo segundo.
const caja = document.querySelector("[data-encuesta]"),
  lienzo = caja.querySelector("canvas"),
  c = lienzo.getContext("2d"),
  pasos = [...document.querySelectorAll("[data-etapa]")];

const DURA = [5.2, 5.4, 5.6, 6.8],
  INICIO = DURA.map((_, i) => DURA.slice(0, i).reduce((a, b) => a + b, 0)),
  TOTAL = DURA.reduce((a, b) => a + b, 0);
const TINTA = "#2b1420",
  MAGENTA = "#a0134f",
  AZUL = "#5263c9",
  CELDA = "#f3cf8c",
  APAGADO = "#b7b0c4";
const ZONAS = [
  { n: "Norte", N: 420 },
  { n: "Centro", N: 300 },
  { n: "Este", N: 280 },
  { n: "Sur", N: 200 },
];
const RESPUESTAS = [
  ["Todos los días", 18],
  ["Una vez por semana", 30],
  ["Una vez al mes", 36],
  ["Casi nunca", 24],
  ["Nunca", 12],
];

// Azar fijo, para que la figura sea la misma en cada visita
let semilla = 20;
const azar = () => ((semilla = (semilla * 16807) % 2147483647), semilla / 2147483647);
const mezclar = (a) => {
  for (let i = a.length - 1; i; i--) {
    const j = Math.floor(azar() * (i + 1));
    [a[i], a[j]] = [a[j], a[i]];
  }
  return a;
};

const poblacion = [],
  muestra = [];
ZONAS.forEach((z, k) => {
  z.m = [];
  // Selección aleatoria simple de una de cada diez personas en cada zona
  const elegidas = new Set(mezclar([...Array(z.N).keys()]).slice(0, z.N / 10));
  for (let i = 0; i < z.N; i++) {
    const p = { k, i, elegida: elegidas.has(i) };
    poblacion.push(p);
    if (p.elegida) {
      p.j = z.m.push(p) - 1;
      muestra.push(p);
    }
  }
});
const codigos = mezclar(RESPUESTAS.flatMap(([, n], r) => Array(n).fill(r)));
const cuenta = RESPUESTAS.map(() => 0);
muestra.forEach((p, i) => {
  p.caso = i;
  p.r = codigos[i];
  p.pila = cuenta[p.r]++;
});
mezclar([...muestra]).forEach((p, i) => (p.llega = i / 120));
const revisar = mezclar([...muestra]).slice(0, 6);
revisar.forEach((p, i) => (p.dudosa = i));

let ancho, alto, chico, letra, yBase;
function medir() {
  const dpr = Math.min(devicePixelRatio || 1, 3);
  ancho = caja.clientWidth;
  alto = lienzo.clientHeight;
  lienzo.width = ancho * dpr;
  lienzo.height = alto * dpr;
  c.setTransform(dpr, 0, 0, dpr, 0, 0);
  chico = ancho < 560;
  letra = chico ? 13 : Math.max(14, Math.min(20, ancho / 58));
  ubicar();
}

// El orden de la lista va y vuelve por las filas, como un recorrido de viviendas
const col = (i, n) => (Math.floor(i / n) % 2 ? n - 1 - (i % n) : i % n);
// Los anchos de zona evitan los múltiplos de diez: al elegir uno de cada diez se formarían líneas verticales
function ubicar() {
  const arriba = letra * (chico ? 3.1 : 3.6);
  if (chico) {
    // Cada zona en su fila, de diez en alto
    const paso = Math.min(ancho / 42, (alto - arriba - letra * 10.4) / 40);
    let y = arriba;
    ZONAS.forEach((z, k) => {
      z.x = 0;
      z.y = y + letra;
      y += letra * 1.5;
      const cols = [42, 31, 28, 21][k];
      poblacion.filter((p) => p.k === k).forEach((p) => (p.a = [col(p.i, cols) * paso + paso / 2, y + Math.floor(p.i / cols) * paso + paso / 2, paso * 0.34]));
      y += paso * 10 + letra * 0.9;
    });
    const p2 = Math.min(ancho / 14, (alto - arriba - letra * 10) / 10);
    y = arriba;
    ZONAS.forEach((z) => {
      z.x2 = 0;
      z.y2 = y + letra;
      y += letra * 1.7;
      const filas = Math.ceil(z.m.length / 14);
      z.m.forEach((p) => (p.b = [(p.j % 14) * p2 + p2 / 2, y + Math.floor(p.j / 14) * p2 + p2 / 2, p2 * 0.36]));
      y += filas * p2 + letra * 0.9;
    });
  } else {
    const cols = [14, 11, 11, 7],
      paso = Math.min(ancho / 49, (alto - arriba - letra * 2.4) / 30),
      cols2 = [4, 3, 3, 2],
      p2 = Math.min(ancho / 15, (alto - arriba - letra * 2.4) / 11);
    let x = 0,
      x2 = 0;
    ZONAS.forEach((z, k) => {
      const y = arriba + letra * 2.4,
        y2 = arriba + letra * 2.4;
      z.x = x;
      z.x2 = x2;
      z.y = z.y2 = arriba + letra;
      poblacion.filter((p) => p.k === k).forEach((p) => (p.a = [x + col(p.i, cols[k]) * paso + paso / 2, y + Math.floor(p.i / cols[k]) * paso + paso / 2, paso * 0.34]));
      z.m.forEach((p) => (p.b = [x2 + (p.j % cols2[k]) * p2 + p2 / 2, y2 + Math.floor(p.j / cols2[k]) * p2 + p2 / 2, p2 * 0.36]));
      x += (cols[k] + 2) * paso;
      x2 += (cols2[k] + 1) * p2;
    });
  }
  // Base de datos: una celda por caso, con las columnas que mejor llenan la figura
  const celda = (n) => Math.min(ancho / n, (alto - arriba - letra * 2.5) / (120 / n)),
    cols = [8, 10, 12, 15].reduce((a, b) => (celda(b) > celda(a) ? b : a)),
    p3 = celda(cols),
    x3 = (ancho - p3 * cols) / 2;
  muestra.forEach((p) => (p.c = [x3 + (p.caso % cols) * p3 + p3 / 2, arriba + letra + Math.floor(p.caso / cols) * p3 + p3 / 2, p3 * 0.43]));
  // Resultados: las mismas celdas forman las barras
  const rot = chico ? 0 : letra * 10.5,
    p4 = Math.min((ancho - rot - letra * 4) / 18, (alto - arriba - letra * (chico ? 13 : 6.5)) / 10),
    aire = letra * 0.5 + Math.max(0, Math.min(letra * 2.6, (alto - arriba - letra * (chico ? 13 : 5) - p4 * 10) / 4));
  let y = arriba + (chico ? 0 : letra * 0.6);
  RESPUESTAS.forEach((r, k) => {
    if (chico) y += letra * 1.6;
    r.y = chico ? y - letra * 0.5 : y + p4 + letra * 0.35;
    r.x = rot + Math.ceil(r[1] / 2) * p4 + letra * 0.7;
    r.yv = y + p4 + letra * 0.35;
    muestra.filter((p) => p.r === k).forEach((p) => (p.d = [rot + Math.floor(p.pila / 2) * p4 + p4 / 2, y + (p.pila % 2) * p4 + p4 / 2, p4 * 0.46]));
    y += p4 * 2 + aire;
  });
  yBase = Math.min(alto - letra * 0.4, y - aire + letra * 2.2);
}

const tramo = (t, a, b) => Math.max(0, Math.min(1, (t - a) / (b - a))),
  suave = (x) => (x < 0.5 ? 4 * x ** 3 : 1 - (-2 * x + 2) ** 3 / 2),
  entre = (a, b, x) => a + (b - a) * x;
const mezcla = (a, b, x) => {
  const n = (h) => [1, 3, 5].map((i) => parseInt(h.slice(i, i + 2), 16));
  const [p, q] = [n(a), n(b)];
  return `rgb(${p.map((v, i) => Math.round(entre(v, q[i], x))).join()})`;
};
function escribir(texto, x, y, { peso = 500, tam = letra, color = TINTA, alinear = "left", serif = false, ver = 1 } = {}) {
  if (ver <= 0) return;
  c.globalAlpha = ver;
  c.fillStyle = color;
  c.textAlign = alinear;
  c.font = `${peso} ${tam}px ${serif ? "Literata, Georgia, serif" : "Inter, system-ui, sans-serif"}`;
  // Con poco ancho, el texto se estrecha en lugar de cortarse
  c.fillText(texto, x, y, alinear === "left" ? Math.max(1, ancho - x) : undefined);
  c.globalAlpha = 1;
}

function dibujar(t) {
  c.clearRect(0, 0, ancho, alto);
  let e = INICIO.findLastIndex((x) => t >= x);
  const u = t - INICIO[e],
    titulo = { serif: true, peso: 600, tam: letra * (chico ? 1.35 : 1.6) },
    yt = titulo.tam,
    entra = tramo(u, 0.2, 0.7),
    sale = e === 3 ? 1 - tramo(u, DURA[3] - 0.5, DURA[3]) : 1;

  if (e === 0) {
    const barrido = tramo(u, 1.3, 3.5) * 1.06,
      n = muestra.filter((p) => p.i / ZONAS[p.k].N < barrido).length;
    escribir(n ? `${n} personas seleccionadas de 1200` : "1200 personas en cuatro zonas", 0, yt, { ...titulo, ver: n ? 1 : tramo(u, 0, 0.5) });
    ZONAS.forEach((z) => escribir(z.n, z.x, z.y, { peso: 600, ver: tramo(u, 0, 0.5) }));
    for (const p of poblacion) {
      const pasa = p.i / ZONAS[p.k].N < barrido,
        k = p.elegida ? tramo(barrido - p.i / ZONAS[p.k].N, 0, 0.06) : 0;
      c.globalAlpha = tramo(u, (p.i / ZONAS[p.k].N) * 0.5, (p.i / ZONAS[p.k].N) * 0.5 + 0.35);
      c.fillStyle = p.elegida && pasa ? MAGENTA : APAGADO;
      c.beginPath();
      c.arc(p.a[0], p.a[1], p.a[2] * (1 + k * 0.4), 0, 7);
      c.fill();
    }
    c.globalAlpha = 1;
    return;
  }

  if (e === 1) {
    const avance = tramo(u, 1.4, 4) * 1.06,
      hechas = muestra.filter((p) => p.llega < avance).length;
    escribir(`${hechas} de 120 encuestas completas`, 0, yt, { ...titulo, ver: entra });
    ZONAS.forEach((z) => {
      const h = z.m.filter((p) => p.llega < avance).length;
      const m = suave(tramo(u, 0, 1));
      const x = entre(z.x, z.x2, m),
        y = entre(z.y, z.y2, m);
      escribir(z.n, x, y, { peso: 600 });
      c.font = `600 ${letra}px Inter, system-ui, sans-serif`;
      const w = c.measureText(z.n).width;
      escribir(`${h} de ${z.m.length}`, x + w + letra * 0.6, y, { ver: entra });
    });
    const queda = 1 - tramo(u, 0, 0.6);
    if (queda) {
      c.globalAlpha = queda;
      c.fillStyle = APAGADO;
      for (const p of poblacion)
        if (!p.elegida) {
          c.beginPath();
          c.arc(p.a[0], p.a[1], p.a[2], 0, 7);
          c.fill();
        }
      c.globalAlpha = 1;
    }
    for (const p of muestra) {
      const m = suave(tramo(u, 0.1 + (p.j / 42) * 0.25, 1.1 + (p.j / 42) * 0.25)),
        r = entre(p.a[2] * 1.4, p.b[2], m),
        x = entre(p.a[0], p.b[0], m),
        y = entre(p.a[1], p.b[1], m),
        f = tramo(avance, p.llega, p.llega + 0.05);
      // Al salir a campo cada encuesta está pendiente: el círculo se vacía y se llena al completarla
      const lleno = u < 1.4 ? 1 - m : f;
      c.lineWidth = Math.max(1.5, r * 0.16);
      c.strokeStyle = MAGENTA;
      c.beginPath();
      c.arc(x, y, Math.max(0, r - c.lineWidth / 2), 0, 7);
      c.stroke();
      if (lleno) {
        c.fillStyle = MAGENTA;
        c.beginPath();
        c.arc(x, y, Math.max(0, r * lleno), 0, 7);
        c.fill();
      }
    }
    return;
  }

  // Procesamiento y resultados: cada persona es una celda con el código de su respuesta
  const enBase = e === 2,
    listas = enBase ? tramo(u, 2.2, 4.2) * 6 : 6,
    faltan = 6 - Math.floor(listas);
  if (enBase)
    escribir(faltan === 6 && u < 1.5 ? "Base de 120 casos" : faltan ? `${faltan} ${faltan === 1 ? "caso" : "casos"} por revisar` : "Base revisada, 120 casos", 0, yt, { ...titulo, ver: entra });
  else {
    escribir("Frecuencia de uso de la bicicleta", 0, yt, { ...titulo, ver: Math.min(entra, sale) });
    RESPUESTAS.forEach(([n, v], i) => {
      const r = RESPUESTAS[i],
        ver = Math.min(tramo(u, 0.7 + i * 0.08, 1.2 + i * 0.08), sale),
        va = Math.min(tramo(u, 1.5 + i * 0.08, 1.9 + i * 0.08), sale);
      escribir(n, 0, r.y, { ver });
      escribir(`${Math.round((v / 120) * 100)} %`, r.x, r.yv, { peso: 600, tam: letra * 1.15, ver: va });
    });
    escribir("Base: 120 personas. Datos simulados", 0, yBase, { tam: Math.max(12, letra * 0.85), ver: Math.min(tramo(u, 1.8, 2.3), sale) });
  }
  for (const p of muestra) {
    const [a, b] = enBase ? [p.b, p.c] : [p.c, p.d],
      dem = enBase ? (p.caso / 120) * 0.35 : (p.pila / 36) * 0.4,
      m = suave(tramo(u, dem, dem + 1)),
      x = entre(a[0], b[0], m),
      y = entre(a[1], b[1], m),
      r = entre(a[2], b[2], m),
      claro = enBase ? m : 1 - m,
      esquina = enBase ? entre(r, r * 0.28, m) : entre(r * 0.28, r * 0.2, m),
      duda = enBase && p.dudosa !== undefined ? tramo(u, 1.4, 1.7) * (1 - tramo(listas, p.dudosa + 0.7, p.dudosa + 1)) : 0;
    c.globalAlpha = sale;
    c.fillStyle = duda ? mezcla(CELDA, AZUL, duda) : mezcla(MAGENTA, CELDA, claro);
    c.beginPath();
    c.roundRect(x - r, y - r, r * 2, r * 2, esquina);
    c.fill();
    const cod = Math.min(claro, sale);
    if (cod > 0.5) {
      c.textBaseline = "middle";
      const sinDato = duda > 0.5;
      escribir(sinDato || (enBase && p.dudosa !== undefined && u < 1.6) ? "?" : p.r + 1, x, y + r * 0.06, { alinear: "center", peso: 600, tam: Math.max(12, r * 0.92), color: sinDato ? "#ffffff" : TINTA, ver: (cod - 0.5) * 2 });
      c.textBaseline = "alphabetic";
    }
  }
  c.globalAlpha = 1;
}

let t = 0,
  antes = 0,
  cuadro = 0,
  activa = -1;
function pintar() {
  dibujar(t);
  const e = INICIO.findLastIndex((x) => t >= x);
  if (e !== activa) {
    activa = e;
    pasos.forEach((b, i) => (i === e ? b.setAttribute("aria-current", "step") : b.removeAttribute("aria-current")));
  }
  pasos[e].style.setProperty("--avance", (t - INICIO[e]) / DURA[e]);
}
function correr(ahora) {
  t = (t + Math.max(0, Math.min(0.05, (ahora - antes) / 1000))) % TOTAL;
  antes = ahora;
  pintar();
  cuadro = requestAnimationFrame(correr);
}
pasos.forEach((b, i) =>
  b.addEventListener("click", () => {
    t = INICIO[i];
    pintar();
  }),
);
medir();
new ResizeObserver(() => {
  medir();
  pintar();
}).observe(lienzo);
document.fonts.ready.then(pintar);
new IntersectionObserver(
  ([v]) => {
    cancelAnimationFrame(cuadro);
    if (!v.isIntersecting) return;
    antes = performance.now();
    cuadro = requestAnimationFrame(correr);
  },
  { threshold: 0.2 },
).observe(caja);
// Para revisar un instante concreto
caja.ir = (s) => {
  cancelAnimationFrame(cuadro);
  t = s;
  pintar();
};
