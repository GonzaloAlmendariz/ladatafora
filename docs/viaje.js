// Presentación de una aplicación: el avance de la página mueve la ventana, los textos y los detalles
const vj = document.querySelector("[data-viaje]");
const $$ = (s) => [...vj.querySelectorAll(s)];
const pasos = $$(".vj-paso"),
  tramo = vj.querySelector(".vj-pasos"),
  escena = vj.querySelector(".vj-escena"),
  idea = vj.querySelector(".vj-idea"),
  piezas = $$(".vj-cerca li"),
  fila = vj.querySelector(".vj-fila"),
  tarjetas = $$(".vj-fila li");
const ancha = matchMedia("(min-width: 62.5625em) and (min-height: 33em)");
const telefono = matchMedia("(max-width: 47.5em)");

const lim = (x) => Math.max(0, Math.min(1, x));
const suave = (x) => x * x * (3 - 2 * x);
const entre = (u, a, b) => suave(lim((u - a) / (b - a)));

// Cada palabra de la explicación se aclara a su turno
idea.setAttribute("aria-label", idea.textContent.trim().replace(/\s+/g, " "));
idea.innerHTML = idea.textContent
  .trim()
  .split(/\s+/)
  .map((p) => `<span aria-hidden="true">${p}</span>`)
  .join(" ");
const palabras = [...idea.children];

// Videos: se descarga el que se ve y el siguiente, y solo se reproduce el que se ve
function cargar(v) {
  if (!v) return;
  const archivo = `video/pro-${v.dataset.nombre}${telefono.matches ? "-movil" : ""}`;
  if (v.dataset.archivo === archivo) return;
  v.dataset.archivo = archivo;
  v.poster = `${archivo}.webp`;
  v.preload = "auto";
  v.src = `${archivo}.mp4`;
}
const videos = pasos.map((p) => p.querySelector("video"));
const reproducir = (v) => v.paused && v.play().catch(() => {});

let W, H, Wv, Wd, m;
function medir() {
  m = parseFloat(getComputedStyle(vj.querySelector(".vj-cab")).paddingLeft);
  if (ancha.matches) {
    W = escena.clientWidth;
    H = escena.clientHeight;
    Wv = Math.min(W - 2 * m, (H - 40) * 1.6); // ventana completa
    Wd = Math.min((W - 2 * m) * 0.735, Wv); // ventana junto al texto
    vj.style.setProperty("--ancho-v", `${Wv}px`);
    vj.style.setProperty("--ancho-t", `${W - 2 * m - Wd - m * 0.75}px`);
  } else
    pasos.forEach((p) => {
      p.style.setProperty("--texto", `${p.querySelector(".txt").offsetHeight}px`);
      p.style.setProperty("--alto", `${p.offsetHeight}px`);
    });
  mover();
}

// Pantallas de avance: la ventana crece hasta 0.7, pasa a la derecha entre 1 y 1.6, y cada función dura 1.1
const INICIO = 1.6,
  DURA = 1.1,
  CAMBIO = 0.42;
let actual = -1;
function mover() {
  const alto = innerHeight;
  const ri = idea.getBoundingClientRect();
  const p = lim((alto * 0.82 - ri.top) / (ri.height + alto * 0.22)) * (palabras.length + 6);
  palabras.forEach((s, i) => (s.style.opacity = 0.28 + 0.72 * lim((p - i) / 6)));

  if (ancha.matches) {
    const u = -(tramo.getBoundingClientRect().top - (alto - H)) / H;
    const crece = entre(u, -0.75, 0.55),
      lado = entre(u, 0.8, INICIO);
    const s = (0.62 + 0.38 * crece) * (1 - lado) + (Wd / Wv) * lado;
    const vx = ((W - Wd) / 2 - m) * lado;
    pasos.forEach((q, i) => {
      const a = INICIO + i * DURA; // empieza esta función
      const entra = i ? entre(u, a - CAMBIO, a) : 1;
      const sale = i < pasos.length - 1 ? entre(u, a + DURA - CAMBIO, a + DURA) : 0;
      const med = q.querySelector(".med").style,
        txt = q.querySelector(".txt").style;
      med.setProperty("--n", i);
      med.setProperty("--s", s - 0.04 * sale);
      med.setProperty("--vx", `${vx}px`);
      med.setProperty("--corte", `${(1 - entra) * 100}%`);
      med.setProperty("--pv", `${(1 - entra) * 22}%`);
      med.setProperty("--vm", entra > 0 && sale < 1 ? "visible" : "hidden");
      const o = i ? lim((entra - 0.5) * 2) : lim((lado - 0.55) / 0.45),
        f = lim(sale * 2);
      txt.setProperty("--o", o * (1 - f));
      txt.setProperty("--y", `${(1 - o) * 70 - f * 70}px`);
      txt.setProperty("--v", o * (1 - f) > 0 ? "visible" : "hidden");
    });
    const cerca = u > -1.2 && u < INICIO + pasos.length * DURA + 1;
    const i = cerca ? Math.max(0, Math.min(pasos.length - 1, Math.floor((u - INICIO + CAMBIO / 2) / DURA))) : -1;
    escena.style.backgroundColor = u > 0.95 ? pasos[Math.max(i, 0)].style.getPropertyValue("--fondo") : "";
    elegir(i);
  } else {
    let i = -1;
    pasos.forEach((q, k) => {
      const med = q.querySelector(".med"),
        r = q.getBoundingClientRect(),
        e = suave(lim((alto - r.top) / (alto * 0.85)));
      med.style.setProperty("--crece", 0.86 + 0.14 * e);
      med.style.setProperty("--sube", `${(1 - e) * 40}px`);
      if (r.top < alto * 0.6 && r.bottom > 0) i = k;
    });
    elegir(i);
  }
  piezas.forEach((l) => {
    const y = parseFloat(l.dataset.y || 0);
    const t = l.getBoundingClientRect().top - y;
    const n = (1 - suave(lim((alto - t) / (alto * 0.55)))) * 90;
    l.dataset.y = n;
    l.style.setProperty("--sube", `${n}px`);
  });
}
function elegir(i) {
  if (i === actual) {
    if (i >= 0) reproducir(videos[i]);
    return;
  }
  if (videos[actual]) videos[actual].pause();
  actual = i;
  if (i < 0) return;
  cargar(videos[i]);
  cargar(videos[i + 1]);
  videos[i].currentTime = 0;
  reproducir(videos[i]);
}

let pendiente = false;
addEventListener(
  "scroll",
  () => {
    if (pendiente) return;
    pendiente = true;
    requestAnimationFrame(() => {
      pendiente = false;
      mover();
    });
  },
  { passive: true },
);
addEventListener("resize", medir);
document.fonts.ready.then(medir);
medir();
cargar(videos[0]);

// Fila de las demás tareas: avanza sola al terminar cada video, hasta que la persona la mueve
const vt = tarjetas.map((t) => t.querySelector("video"));
const [antes, despues] = $$(".vj-flechas button");
let t = 0,
  visible = false,
  sola = true;
const lugar = (i) => Math.min(tarjetas[i].offsetLeft - m, fila.scrollWidth - fila.clientWidth);
function activar(i) {
  if (i !== t) vt[t].pause();
  t = i;
  tarjetas.forEach((q, k) => q.classList.toggle("activo", k === i));
  antes.disabled = i === 0;
  despues.disabled = i === tarjetas.length - 1;
  if (!visible) return;
  cargar(vt[i]);
  cargar(vt[i + 1]);
  vt[i].currentTime = 0;
  reproducir(vt[i]);
}
const ir = (i) => {
  fila.scrollTo({ left: lugar(i), behavior: "smooth" });
  activar(i);
};
antes.addEventListener("click", () => ((sola = false), ir(t - 1)));
despues.addEventListener("click", () => ((sola = false), ir(t + 1)));
vt.forEach((v, i) =>
  v.addEventListener("ended", () => {
    if (sola) ir((i + 1) % vt.length);
    else (v.currentTime = 0), reproducir(v);
  }),
);
for (const g of ["touchstart", "wheel", "keydown"])
  fila.addEventListener(g, (e) => (g !== "wheel" || Math.abs(e.deltaX) > Math.abs(e.deltaY)) && (sola = false), { passive: true });
let fin;
fila.addEventListener("scroll", () => {
  clearTimeout(fin);
  fin = setTimeout(() => {
    if (sola) return;
    let i = 0;
    tarjetas.forEach((_, k) => Math.abs(lugar(k) - fila.scrollLeft) < Math.abs(lugar(i) - fila.scrollLeft) && (i = k));
    // Al final de la fila varias tarjetas comparten posición: se conserva la elegida con las flechas
    if (i !== t && Math.abs(lugar(t) - fila.scrollLeft) > 2) activar(i);
  }, 120);
});
new IntersectionObserver(
  ([e]) => {
    visible = e.isIntersecting;
    if (visible) activar(t);
    else vt[t].pause();
  },
  { threshold: 0.35 },
).observe(fila);
vt.forEach((v) => (v.poster = `video/pro-${v.dataset.nombre}${telefono.matches ? "-movil" : ""}.webp`));
videos.forEach((v) => (v.poster = `video/pro-${v.dataset.nombre}${telefono.matches ? "-movil" : ""}.webp`));

// Si el navegador bloquea el arranque, se reintenta con el primer gesto
addEventListener("pointerdown", () => actual >= 0 && reproducir(videos[actual]), { once: true });
telefono.addEventListener("change", () => {
  [...videos, ...vt].forEach((v) => v.dataset.archivo && cargar(v));
  medir();
});
