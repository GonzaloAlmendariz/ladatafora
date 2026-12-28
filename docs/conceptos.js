// Inicio: cuatro conceptos del libro con datos simulados.
// Cada figura es una función del tiempo y devuelve el valor que muestra su control.
// Cuando la persona mueve el control, la figura usa ese valor y deja de avanzar sola.
import { indice } from "./fila.js";

const TINTA = "#2b1420",
  GRIS = "#675a62",
  LINEA = "#d9d2d6",
  MAGENTA = "#a0134f",
  AZUL = "#5263c9";

// Azar fijo, para que las figuras sean las mismas en cada visita
let semilla = 2023;
const azar = () => ((semilla = (semilla * 16807) % 2147483647), semilla / 2147483647);
const normal = () => Math.sqrt(-2 * Math.log(azar())) * Math.cos(2 * Math.PI * azar());
const tramo = (t, a, b) => Math.max(0, Math.min(1, (t - a) / (b - a)));
const suave = (x) => x * x * (3 - 2 * x);
const mezcla = (a, b, x) => {
  const n = (h) => [1, 3, 5].map((i) => parseInt(h.slice(i, i + 2), 16)),
    [p, q] = [n(a), n(b)];
  return `rgb(${p.map((v, i) => Math.round(v + (q[i] - v) * x)).join()})`;
};
// Los trazos se atenúan antes de volver a empezar, para que el ciclo no se corte
const ciclo = (t, dura) => Math.min(tramo(t % dura, 0, 0.35), 1 - tramo(t % dura, dura - 0.6, dura - 0.05));
const media = (a) => a.reduce((s, x) => s + x, 0) / a.length;

function rotulo(c, texto, x, y, { alinear = "left", peso = 500, tam = 13, color = GRIS } = {}) {
  c.font = `${peso} ${tam}px Inter, system-ui, sans-serif`;
  c.textAlign = alinear;
  c.fillStyle = color;
  c.fillText(texto, x, y);
}
function trazo(c, x1, y1, x2, y2, color, ancho = 1) {
  c.strokeStyle = color;
  c.lineWidth = ancho;
  c.beginPath();
  c.moveTo(x1, y1);
  c.lineTo(x2, y2);
  c.stroke();
}
function punto(c, x, y, r, color) {
  c.fillStyle = color;
  c.beginPath();
  c.arc(x, y, r, 0, 7);
  c.fill();
}

// Muestreo: seis selecciones de 8 personas entre 32
const MUESTRAS = Array.from({ length: 6 }, () => {
  const urna = Array.from({ length: 32 }, (_, i) => i);
  return Array.from({ length: 8 }, () => urna.splice(Math.floor(azar() * urna.length), 1)[0]);
});
function muestreo(c, w, h, t, valor) {
  const k = Math.floor(t / 4) % MUESTRAS.length,
    u = t % 4,
    elegidas = valor ? ORDEN.slice(0, valor) : MUESTRAS[k].slice(0, Math.floor(u / 0.18) + 1),
    // Cada persona toma color al ser elegida y lo pierde antes de la muestra siguiente
    tono = (i) => {
      const n = elegidas.indexOf(i);
      return n < 0 ? 0 : valor ? 1 : suave(Math.min(tramo(u - n * 0.18, 0, 0.3), 1 - tramo(u, 3.6, 3.98)));
    };
  rotulo(c, valor ? "Muestra" : `Muestra ${k + 1}`, 0, 15, { peso: 600, tam: 15, color: TINTA });
  rotulo(c, `${elegidas.length} de 32 personas`, w, 15, { alinear: "right" });
  const pw = w / 8,
    ph = (h - 30) / 4,
    r = Math.min(pw * 0.2, ph * 0.17);
  for (let i = 0; i < 32; i++) {
    const x = pw * ((i % 8) + 0.5),
      y = 30 + ph * Math.floor(i / 8) + ph * 0.3;
    c.fillStyle = mezcla(LINEA, MAGENTA, tono(i));
    punto(c, x, y, r, c.fillStyle);
    c.beginPath();
    c.roundRect(x - r * 1.7, y + r * 1.35, r * 3.4, ph * 0.36, [r * 1.6, r * 1.6, r * 0.3, r * 0.3]);
    c.fill();
  }
  return elegidas.length;
}

// Correlación: dos variables sin relación en la muestra, combinadas para obtener r exacto
const estandar = (a) => {
  const m = media(a),
    d = Math.sqrt(media(a.map((x) => (x - m) ** 2)));
  return a.map((x) => (x - m) / d);
};
const Z1 = estandar(Array.from({ length: 70 }, normal));
const Z2 = (() => {
  const z = estandar(Array.from({ length: 70 }, normal)),
    r = media(z.map((x, i) => x * Z1[i]));
  return estandar(z.map((x, i) => x - r * Z1[i]));
})();
const VALORES = [0.9, 0.5, 0, -0.5, -0.9, 0];
function correlacion(c, w, h, t, elegido) {
  const k = Math.floor(t / 3) % VALORES.length,
    de = VALORES[(k + VALORES.length - 1) % VALORES.length],
    r = elegido ?? de + (VALORES[k] - de) * suave(tramo(t % 3, 0, 1.2));
  const valor = Math.abs(r) < 0.005 ? "0.00" : r.toFixed(2).replace("-", "−");
  rotulo(c, `r = ${valor}`, 0, 15, { peso: 600, tam: 15, color: TINTA });
  const y0 = h - 1,
    alto = h - 34,
    px = (z) => w / 2 + (z * w) / 6.8,
    py = (z) => 32 + alto / 2 - (z * alto) / 6.8;
  trazo(c, 0.5, 32, 0.5, y0, LINEA);
  trazo(c, 0, y0 - 0.5, w, y0 - 0.5, LINEA);
  trazo(c, px(-2.8), py(-2.8 * r), px(2.8), py(2.8 * r), MAGENTA, 2);
  Z1.forEach((z, i) => punto(c, px(z), py(r * z + Math.sqrt(1 - r * r) * Z2[i]), 3.5, AZUL));
  return r;
}

// Grandes números: proporción acumulada de veces que sale un 3, en cinco series de 300 lanzamientos
const LANZA = 300;
const SERIES = Array.from({ length: 5 }, () => {
  let tres = 0;
  return Array.from({ length: LANZA }, (_, i) => {
    if (Math.floor(azar() * 6) === 2) tres++;
    return tres / (i + 1);
  });
});
function numeros(c, w, h, t, valor) {
  const n = valor ?? Math.max(1, Math.round(LANZA * tramo(t % 11, 0, 8) ** 1.6)),
    y0 = h - 20,
    py = (p) => y0 - (Math.min(p, 0.5) / 0.5) * (y0 - 32),
    px = (i) => (i / LANZA) * (w - 5);
  rotulo(c, `${n} ${n === 1 ? "lanzamiento" : "lanzamientos"}`, 0, 15, { peso: 600, tam: 15, color: TINTA });
  rotulo(c, "5 series", w, 15, { alinear: "right" });
  trazo(c, 0, y0, w, y0, LINEA);
  c.save();
  c.beginPath();
  c.rect(0, 30, w, y0 - 29);
  c.clip();
  c.strokeStyle = AZUL;
  c.lineWidth = 1.75;
  c.lineJoin = "round";
  const ver = valor === undefined ? ciclo(t, 11) : 1;
  c.globalAlpha = ver;
  for (const serie of SERIES) {
    c.beginPath();
    for (let i = 1; i <= n; i++) c.lineTo(px(i), py(serie[i - 1]));
    c.stroke();
  }
  c.restore();
  trazo(c, 0, py(1 / 6), w, py(1 / 6), MAGENTA, 2);
  c.globalAlpha = ver;
  for (const serie of SERIES) punto(c, px(n), py(serie[n - 1]), 3.5, AZUL);
  c.globalAlpha = 1;
  rotulo(c, "Probabilidad: 16.7 %", w, py(0.32), { alinear: "right", color: MAGENTA, peso: 600 });
  rotulo(c, "0", 0, h - 3);
  rotulo(c, `${LANZA}`, w, h - 3, { alinear: "right" });
  return n;
}

// Intervalos: 50 muestras de 40 alturas (media 170, desviación 10), con el valor t de 39 grados de libertad
const NIVELES = [
  [80, 1.304],
  [90, 1.685],
  [95, 2.023],
  [99, 2.708],
];
const INTERVALOS = Array.from({ length: 50 }, () => {
  const a = Array.from({ length: 40 }, () => 170 + 10 * normal()),
    m = media(a),
    error = Math.sqrt(a.reduce((s, x) => s + (x - m) ** 2, 0) / 39) / Math.sqrt(40);
  return { m, error };
});
function intervalos(c, w, h, t, valor) {
  const n = valor === undefined ? Math.min(50, Math.floor((t % 11) / 0.16) + 1) : 50,
    [nivel, critico] = NIVELES[valor ?? 2],
    vistos = INTERVALOS.slice(0, n).map(({ m, error }) => ({
      m,
      e: critico * error,
      contiene: Math.abs(m - 170) <= critico * error,
    })),
    si = vistos.filter((v) => v.contiene).length,
    py = (x) => 30 + (h - 32) / 2 - ((x - 170) / 13) * ((h - 32) / 2);
  rotulo(c, `${si} de ${n}`, 0, 15, { peso: 600, tam: 15, color: TINTA });
  rotulo(c, `contienen la media, ${nivel} %`, w, 15, { alinear: "right" });
  vistos.forEach((v, i) => {
    const x = ((i + 0.5) / 50) * w,
      color = v.contiene ? AZUL : MAGENTA,
      // Cada intervalo se abre desde su media
      abre = valor === undefined ? suave(tramo((t % 11) - i * 0.16, 0, 0.35)) : 1;
    c.globalAlpha = valor === undefined ? Math.min(abre, 1 - tramo(t % 11, 10.4, 10.95)) : 1;
    trazo(c, x, py(v.m - v.e * abre), x, py(v.m + v.e * abre), color, v.contiene ? 2 : 3);
    punto(c, x, py(v.m), v.contiene ? 2.2 : 3, color);
  });
  c.globalAlpha = 1;
  trazo(c, 0, py(170), w, py(170), TINTA, 1.5);
  return valor ?? 2;
}

// Orden de selección de las 32 personas para el tamaño que elija la persona
const ORDEN = (() => {
  const urna = Array.from({ length: 32 }, (_, i) => i);
  return Array.from({ length: 32 }, () => urna.splice(Math.floor(azar() * urna.length), 1)[0]);
})();

const FIGURAS = { muestreo, correlacion, numeros, intervalos };
document.querySelectorAll("canvas[data-concepto]").forEach((lienzo) => {
  const c = lienzo.getContext("2d"),
    dibujar = FIGURAS[lienzo.dataset.concepto],
    control = lienzo.parentElement.querySelector("input");
  let w, h, cuadro, antes, elegido, t = 0;
  const pintar = () => {
    // Mientras la página se acomoda, el lienzo puede medir cero
    if (!w || h < 40) return;
    c.clearRect(0, 0, w, h);
    const valor = dibujar(c, w, h, t, elegido);
    if (elegido === undefined) control.value = valor;
    if (dibujar === intervalos) control.setAttribute("aria-valuetext", `${NIVELES[control.value][0]} %`);
  };
  const correr = (ahora) => {
    t += Math.max(0, Math.min(0.05, (ahora - antes) / 1000));
    antes = ahora;
    pintar();
    cuadro = requestAnimationFrame(correr);
  };
  control.addEventListener("input", () => {
    cancelAnimationFrame(cuadro);
    elegido = Number(control.value);
    pintar();
  });
  new ResizeObserver(() => {
    const d = Math.min(3, devicePixelRatio || 1);
    [w, h] = [lienzo.clientWidth, lienzo.clientHeight];
    [lienzo.width, lienzo.height] = [w * d, h * d];
    c.setTransform(d, 0, 0, d, 0, 0);
    pintar();
  }).observe(lienzo);
  new IntersectionObserver(
    ([v]) => {
      cancelAnimationFrame(cuadro);
      if (!v.isIntersecting || elegido !== undefined) return;
      antes = performance.now();
      cuadro = requestAnimationFrame(correr);
    },
    { threshold: 0.3 },
  ).observe(lienzo);
  // Para revisar un instante concreto
  lienzo.ir = (s) => {
    cancelAnimationFrame(cuadro);
    t = s;
    pintar();
  };
});

// Teléfono: los conceptos van en una fila
const conceptos = document.querySelector(".conceptos ul");
indice(
  conceptos,
  [...conceptos.children],
  [...conceptos.querySelectorAll("h4")].map((h) => h.textContent.trim()),
);
