// Presentación de cada aplicación: el avance de la página mueve la ventana y los textos
import { indice } from "./fila.js";

const ancha = matchMedia("(min-width: 62.5625em) and (min-height: 33em)");
// Con el teléfono echado también se usa el video vertical, que conserva las letras legibles
const telefono = matchMedia("(max-width: 47.5em) and (orientation: portrait), (max-width: 62.5em) and (max-height: 32.99em)");
const vertical = matchMedia("(max-width: 47.5em) and (orientation: portrait), (max-width: 29.99em)");
const lim = (x) => Math.max(0, Math.min(1, x));
const suave = (x) => x * x * (3 - 2 * x);
const entre = (u, a, b) => suave(lim((u - a) / (b - a)));

// Pantallas de avance: la ventana crece hasta 0.45, pasa a la derecha entre 0.55 e INICIO, y cada función dura DURA
const INICIO = 1.15,
  DURA = 0.56,
  CAMBIO = 0.3;

// Se descarga el video que se ve y el siguiente, y solo se reproduce el que se ve
const archivo = (v) => `video/${v.dataset.nombre}${telefono.matches ? "-movil" : ""}`;
function cargar(v) {
  if (!v || v.dataset.archivo === archivo(v)) return;
  v.dataset.archivo = archivo(v);
  v.poster = `${archivo(v)}.webp`;
  v.preload = "auto";
  const seguia = !v.paused; // al cambiar de tamaño de pantalla, el video en curso continúa
  v.src = `${archivo(v)}.mp4`;
  if (seguia) reproducir(v);
}
// La imagen de espera se pide cuando la función está por verse, y no al abrir la página
const alAcercarse = new IntersectionObserver(
  (vistos) =>
    vistos.forEach(({ target: v, isIntersecting }) => {
      if (!isIntersecting) return;
      v.poster = `${archivo(v)}.webp`;
      alAcercarse.unobserve(v);
    }),
  { rootMargin: "120% 100%" },
);
const reproducir = (v) => v.paused && v.play().catch(() => {});

function presentar(vj) {
  vj.classList.add("viva");
  const $$ = (s) => [...vj.querySelectorAll(s)];
  const pasos = $$(".vj-paso"),
    videos = pasos.map((p) => p.querySelector("video")),
    tramo = vj.querySelector(".vj-pasos"),
    escena = vj.querySelector(".vj-escena"),
    idea = vj.querySelector(".vj-idea"),
    fila = vj.querySelector(".vj-fila");
  vj.style.setProperty("--largo", INICIO + pasos.length * DURA + 0.75);

  // En computadora los nombres forman una lista: se abre la función que muestra la ventana
  const nombres = pasos.map((p) => p.querySelector("h3")),
    textos = nombres.map((n) => n.textContent.trim());
  pasos.forEach((p) => {
    const cuerpo = document.createElement("div"),
      dentro = document.createElement("div");
    cuerpo.className = "vj-cuerpo";
    dentro.append(...p.querySelectorAll(".t, .e, .c"));
    cuerpo.append(dentro);
    p.querySelector(".txt").append(cuerpo);
  });
  function ir(i) {
    const alto = scrollY + tramo.getBoundingClientRect().top - (innerHeight - H);
    scrollTo({ top: alto + (INICIO + (i + 0.3) * DURA) * H, behavior: Math.abs(i - actual) > 1 ? "instant" : "smooth" });
  }
  function ponerBotones() {
    nombres.forEach((n, i) => {
      if (ancha.matches === !!n.firstElementChild) return;
      n.textContent = "";
      if (!ancha.matches) return n.append(textos[i]);
      const b = document.createElement("button");
      b.type = "button";
      b.textContent = textos[i];
      b.setAttribute("aria-expanded", i === Math.max(actual, 0));
      b.addEventListener("click", () => ir(i));
      n.append(b);
    });
  }

  // Cada palabra de la explicación se aclara a su turno
  const frase = idea.textContent.trim().replace(/\s+/g, " ");
  idea.innerHTML = `<span class="vj-leida">${frase}</span><span aria-hidden="true">${frase
    .split(" ")
    .map((p) => `<span>${p}</span>`)
    .join(" ")}</span>`;
  const palabras = [...idea.lastElementChild.children];

  let W, H, Wv, Wd, m;
  let actual = -1;

  function medir() {
    m = parseFloat(getComputedStyle(vj.querySelector(".vj-cab")).paddingLeft);
    ponerBotones();
    if (vertical.matches) escena.tabIndex = 0;
    else escena.removeAttribute("tabindex");
    if (ancha.matches) {
      W = escena.clientWidth;
      H = escena.clientHeight;
      Wv = Math.min(W - 2 * m, (H - 40) * 1.6); // ventana completa
      Wd = Math.min((W - 2 * m) * 0.71, Wv); // ventana junto al texto
      vj.style.setProperty("--ancho-v", `${Wv}px`);
      vj.style.setProperty("--ancho-t", `${W - 2 * m - Wd - m * 0.75}px`);
    } else
      pasos.forEach((p) => {
        const fin = (p.querySelector(vertical.matches ? ".t" : ".c, .e") ?? p.querySelector(".t")).getBoundingClientRect().bottom;
        p.style.setProperty("--texto", `${fin - p.querySelector("h3").getBoundingClientRect().top}px`);
        p.style.setProperty("--alto", `${p.offsetHeight}px`);
      });
    mover();
  }

  function moverVentana(alto) {
    const u = -(tramo.getBoundingClientRect().top - (alto - H)) / H;
    const crece = entre(u, -0.75, 0.45),
      lado = entre(u, 0.55, INICIO);
    const s = (0.62 + 0.38 * crece) * (1 - lado) + (Wd / Wv) * lado;
    const vx = ((W - Wd) / 2 - m) * lado;
    const lista = entre(u, INICIO - 0.3, INICIO);
    escena.style.setProperty("--o", lista);
    escena.style.setProperty("--y", `${(1 - lista) * 40}px`);
    escena.style.setProperty("--v", lista > 0.5 ? "visible" : "hidden");
    pasos.forEach((q, i) => {
      const a = INICIO + i * DURA; // empieza esta función
      const entra = i ? entre(u, a - CAMBIO, a) : 1;
      const sale = i < pasos.length - 1 ? entre(u, a + DURA - CAMBIO, a + DURA) : 0;
      const med = q.querySelector(".med").style;
      med.setProperty("--n", i);
      med.setProperty("--s", s - 0.04 * sale);
      med.setProperty("--vx", `${vx}px`);
      med.setProperty("--corte", `${(1 - entra) * 100}%`);
      med.setProperty("--pv", `${(1 - entra) * 22}%`);
      med.setProperty("--vm", entra > 0 && sale < 1 ? "visible" : "hidden");
    });
    const cerca = u > -1.2 && u < INICIO + pasos.length * DURA + 1;
    const i = cerca ? Math.max(0, Math.min(pasos.length - 1, Math.floor((u - INICIO + CAMBIO / 2) / DURA))) : -1;
    escena.style.backgroundColor = u > 0.85 ? pasos[Math.max(i, 0)].style.getPropertyValue("--fondo") : "";
    elegir(i);
  }

  function moverTarjetas(alto) {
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

  // Teléfono: las funciones forman una fila que se desliza hacia el costado, con su cuenta y sus flechas
  const mando = document.createElement("div");
  mando.className = "vj-mando";
  const cuenta = document.createElement("p"),
    flechas = document.querySelector(".vj-flechas")?.cloneNode(true);
  mando.append(cuenta);
  if (flechas) mando.append(flechas);
  tramo.prepend(mando);
  const de = document.documentElement.lang === "en" ? "of" : "de";
  const lugarDe = (i) => Math.min(pasos[i].offsetLeft - pasos[0].offsetLeft, escena.scrollWidth - escena.clientWidth);
  let vista = 0;
  function contar() {
    cuenta.textContent = `${vista + 1} ${de} ${pasos.length}`;
    if (!flechas) return;
    flechas.children[0].setAttribute("aria-disabled", vista === 0);
    flechas.children[1].setAttribute("aria-disabled", vista === pasos.length - 1);
  }
  contar();
  [...(flechas?.children ?? [])].forEach((b, k) =>
    b.addEventListener("click", () => {
      const i = vista + (k ? 1 : -1);
      if (pasos[i]) escena.scrollTo({ left: lugarDe(i), behavior: "smooth" });
    }),
  );
  function moverFila(alto) {
    const lejos = (k) => Math.abs(lugarDe(k) - escena.scrollLeft);
    const i = pasos.reduce((a, _, k) => (lejos(k) < lejos(a) ? k : a), 0);
    if (i !== vista) {
      vista = i;
      contar();
    }
    const r = escena.getBoundingClientRect();
    elegir(r.top < alto * 0.75 && r.bottom > alto * 0.2 ? vista : -1);
  }
  indice(escena, pasos, textos);
  escena.addEventListener("scroll", () => vertical.matches && moverFila(innerHeight), { passive: true });

  function mover() {
    const alto = innerHeight,
      caja = vj.getBoundingClientRect();
    // Lejos de la vista no se calcula nada
    if (caja.bottom < -alto || caja.top > alto * 2) return elegir(-1);
    if (caja.top < alto * 0.9) cargar(videos[0]);
    const ri = idea.getBoundingClientRect();
    const p = lim((alto * 0.82 - ri.top) / (ri.height + alto * 0.22)) * (palabras.length + 6);
    palabras.forEach((s, i) => (s.style.opacity = 0.56 + 0.44 * lim((p - i) / 6)));
    if (ancha.matches) moverVentana(alto);
    else if (vertical.matches) moverFila(alto);
    else moverTarjetas(alto);
  }

  function elegir(i) {
    if (i === actual) {
      if (i >= 0) reproducir(videos[i]);
      return;
    }
    if (videos[actual]) videos[actual].pause();
    actual = i;
    if (i < 0) return;
    pasos.forEach((p, k) => {
      p.classList.toggle("abierto", k === i);
      nombres[k].firstElementChild?.setAttribute("aria-expanded", k === i);
    });
    cargar(videos[i]);
    cargar(videos[i + 1]);
    videos[i].currentTime = 0;
    reproducir(videos[i]);
  }
  pasos[0].classList.add("abierto");

  if (fila) mostrarFila(vj, fila, () => m);
  return { medir, mover, tocar: () => actual >= 0 && reproducir(videos[actual]) };
}

// Fila de las demás tareas: avanza sola al terminar cada video, hasta que la persona la mueve
function mostrarFila(vj, fila, margen) {
  const tarjetas = [...fila.children],
    videos = tarjetas.map((t) => t.querySelector("video")),
    [antes, despues] = vj.querySelectorAll(".vj-flechas button");
  let t = 0,
    visible = false,
    sola = true;
  const lugar = (i) => Math.min(tarjetas[i].offsetLeft - margen(), fila.scrollWidth - fila.clientWidth);

  // Las flechas sin destino siguen recibiendo el foco, para no perder el lugar con el teclado
  const marcarFlechas = () => {
    antes.setAttribute("aria-disabled", t === 0);
    despues.setAttribute("aria-disabled", t === tarjetas.length - 1);
  };
  marcarFlechas();

  function activar(i) {
    if (i !== t) videos[t].pause();
    t = i;
    tarjetas.forEach((q, k) => q.classList.toggle("activo", k === i));
    marcarFlechas();
    if (!visible) return;
    cargar(videos[i]);
    cargar(videos[i + 1]);
    videos[i].currentTime = 0;
    reproducir(videos[i]);
  }
  const ir = (i) => {
    fila.scrollTo({ left: lugar(i), behavior: "smooth" });
    activar(i);
  };
  indice(
    fila,
    tarjetas,
    tarjetas.map((q) => q.querySelector("h4").textContent.trim()),
    (i) => {
      sola = false;
      ir(i);
    },
  );
  antes.addEventListener("click", () => {
    sola = false;
    if (t) ir(t - 1);
  });
  despues.addEventListener("click", () => {
    sola = false;
    if (t < tarjetas.length - 1) ir(t + 1);
  });
  videos.forEach((v) =>
    v.addEventListener("ended", () => {
      if (sola) return ir((t + 1) % videos.length);
      v.currentTime = 0;
      reproducir(v);
    }),
  );
  const detener = () => (sola = false);
  fila.addEventListener("touchstart", detener, { passive: true });
  fila.addEventListener("keydown", detener);
  fila.addEventListener("wheel", (e) => Math.abs(e.deltaX) > Math.abs(e.deltaY) && detener(), { passive: true });
  let fin;
  fila.addEventListener("scroll", () => {
    clearTimeout(fin);
    fin = setTimeout(() => {
      if (sola) return;
      const lejos = (k) => Math.abs(lugar(k) - fila.scrollLeft);
      const i = tarjetas.reduce((a, _, k) => (lejos(k) < lejos(a) ? k : a), 0);
      // Al final de la fila varias tarjetas comparten posición: se conserva la elegida con las flechas
      if (i !== t && lejos(t) > 2) activar(i);
    }, 120);
  });
  new IntersectionObserver(
    ([e]) => {
      visible = e.isIntersecting;
      if (visible) activar(t);
      else videos[t].pause();
    },
    { threshold: 0.35 },
  ).observe(fila);
}

const secciones = [...document.querySelectorAll("[data-viaje]")].map(presentar);
const medir = () => secciones.forEach((s) => s.medir());
let pendiente = false;
addEventListener(
  "scroll",
  () => {
    if (pendiente) return;
    pendiente = true;
    requestAnimationFrame(() => {
      pendiente = false;
      secciones.forEach((s) => s.mover());
    });
  },
  { passive: true },
);
addEventListener("resize", medir);
document.fonts.ready.then(medir);

// Cada tamaño de pantalla tiene su propia imagen de espera y su propio video
function cambiar() {
  document.querySelectorAll("[data-viaje] video[data-nombre]").forEach((v) => {
    if (v.dataset.archivo) cargar(v);
    else if (v.poster) v.poster = `${archivo(v)}.webp`;
    else alAcercarse.observe(v);
  });
  medir();
}
telefono.addEventListener("change", cambiar);
cambiar();
// Al imprimir se necesitan todas
addEventListener("beforeprint", () => document.querySelectorAll("[data-viaje] video").forEach((v) => (v.poster = `${archivo(v)}.webp`)));

// Si el navegador bloquea el arranque, se reintenta con el primer gesto
addEventListener("pointerdown", () => secciones.forEach((s) => s.tocar()), { once: true });
