// Movimiento e interacción de la web

const $$ = (s, en = document) => [...en.querySelectorAll(s)];

// Safari en el teléfono solo aplica los estilos de :active si la página escucha los toques
document.addEventListener("touchstart", () => {}, { passive: true });

// Videos: arrancan solos al verse y se repiten
const videos = $$("[data-pelicula] video");
// Las imágenes de los videos se piden cuando la portada ya cargó
const lista = () => document.documentElement.classList.add("lista");
if (document.readyState === "complete") lista();
else addEventListener("load", lista, { once: true });
// Al girar el teléfono o cambiar el ancho, cada video toma la versión que corresponde
matchMedia("(max-width: 47.5em)").addEventListener("change", () =>
  videos.forEach((v) => {
    if (!v.querySelector("source")) return;
    v.load();
    alVerse.unobserve(v);
    alVerse.observe(v);
  }),
);
const alVerse = new IntersectionObserver(
  (vistos) =>
    vistos.forEach(({ target: v, isIntersecting }) => {
      if (isIntersecting) {
        // Safari puede elegir la versión antes de conocer el ancho de la pantalla
        const debida = $$("source", v).find((f) => !f.media || matchMedia(f.media).matches);
        if (debida && v.currentSrc && v.currentSrc !== debida.src) v.load();
        v.play().catch(() => {});
      }
      else v.pause();
    }),
  { threshold: 0.25 },
);
videos.forEach((v) => alVerse.observe(v));
// Si el navegador bloquea el arranque, se reintenta con el primer gesto
addEventListener(
  "pointerdown",
  () =>
    videos.forEach((v) => {
      alVerse.unobserve(v);
      alVerse.observe(v);
    }),
  { once: true },
);

// La barra del navegador en el teléfono, y el encabezado en Firefox, llevan el color de la portada y, después, blanco
const portada = document.querySelector("main > :first-child");
if (portada) {
  const color = (n) => getComputedStyle(document.body).getPropertyValue(n).trim();
  const barra = document.head.appendChild(Object.assign(document.createElement("meta"), { name: "theme-color" }));
  const resto = color("--papel") || "#fff";
  new IntersectionObserver(
    ([{ isIntersecting }]) => {
      barra.content = (isIntersecting && color("--cab-f")) || resto;
      document.body.classList.toggle("tras-portada", !isIntersecting);
    },
    { rootMargin: "-64px 0px 0px" },
  ).observe(portada);
}

// Pestañas: flechas del teclado y una marca que se desplaza a la elegida
function pestanas(botones, elegir) {
  botones.forEach((b, i) => {
    b.addEventListener("click", () => elegir(i));
    b.addEventListener("keydown", (e) => {
      const paso = { ArrowRight: 1, ArrowDown: 1, ArrowLeft: -1, ArrowUp: -1 }[e.key];
      if (!paso) return;
      e.preventDefault();
      const n = (i + paso + botones.length) % botones.length;
      elegir(n);
      botones[n].focus();
    });
  });
}
const marcar = (botones, i) =>
  botones.forEach((b, k) => {
    b.setAttribute("aria-selected", k === i);
    b.tabIndex = k === i ? 0 : -1;
  });
function ubicarMarca(tabs) {
  const b = tabs.querySelector("[aria-selected=true]");
  if (!b.offsetWidth) return;
  let m = tabs.querySelector(".marca-t");
  if (!m) {
    m = document.createElement("span");
    m.className = "marca-t";
    tabs.prepend(m);
    tabs.classList.add("lista");
  }
  Object.assign(m.style, {
    width: `${b.offsetWidth}px`,
    height: `${b.offsetHeight}px`,
    transform: `translate(${b.offsetLeft}px, ${b.offsetTop}px)`,
  });
}
$$("[data-visor]").forEach((v) => {
  const tabs = v.querySelector(".tabs"),
    botones = $$("[role=tab]", v);
  pestanas(botones, (i) => {
    marcar(botones, i);
    botones.forEach((b, k) => (document.getElementById(b.getAttribute("aria-controls")).hidden = k !== i));
    ubicarMarca(tabs);
  });
});
addEventListener("resize", () => $$(".tabs").forEach(ubicarMarca));

$$(".tabs").forEach(ubicarMarca);
document.fonts.ready.then(() => $$(".tabs").forEach(ubicarMarca));

// Botones para copiar la dirección de correo y la cita del libro
function agregarCopia(el, rotulo, hecho) {
  const b = document.createElement("button");
  b.type = "button";
  b.className = "copiar";
  b.textContent = rotulo;
  b.setAttribute("aria-live", "polite");
  let espera;
  b.addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(el.textContent.trim().replace(/\s+/g, " "));
      b.textContent = hecho;
    } catch {
      b.textContent = "No se pudo copiar";
    }
    clearTimeout(espera);
    espera = setTimeout(() => (b.textContent = rotulo), 2500);
  });
  el.after(b);
}
if (navigator.clipboard) {
  const correo = document.querySelector("footer .correo");
  if (correo) agregarCopia(correo, "Copiar correo", "Correo copiado");
  $$("[data-copia]").forEach((el) => agregarCopia(el, el.dataset.copia, el.dataset.copiado));
}

// En las filas que se deslizan, la tarjeta enfocada con el teclado se muestra completa
document.addEventListener("focusin", ({ target: e }) => {
  if (!e.matches(":focus-visible")) return;
  const { left, right } = e.getBoundingClientRect();
  if (left < 0 || right > document.documentElement.clientWidth)
    (e.closest("li") ?? e).scrollIntoView({ block: "nearest", inline: "center" });
});

// Al pasar de una página a otra solo se desplaza el título que está a la vista. Los demás cruzarían la pantalla
const nombrados = $$('[style*="view-transition-name"]').map((e) => [e, e.style.viewTransitionName]);
addEventListener("pageswap", () => {
  nombrados.forEach(([e]) => {
    const { top, bottom, width } = e.getBoundingClientRect();
    if (!width || bottom < 0 || top > innerHeight) e.style.viewTransitionName = "none";
  });
});
addEventListener("pageshow", ({ persisted }) => {
  if (persisted) nombrados.forEach(([e, nombre]) => (e.style.viewTransitionName = nombre));
});

// Una página incrustada se prepara en una pausa de la lectura, y no mientras la persona se desplaza
const incrustadas = document.querySelectorAll('iframe[loading="lazy"]');
if (incrustadas.length) {
  let pausa;
  const preparar = () => {
    removeEventListener("scroll", esperar);
    incrustadas.forEach((x) => (x.loading = "eager"));
  };
  const esperar = () => {
    clearTimeout(pausa);
    pausa = setTimeout(preparar, 500);
  };
  addEventListener("scroll", esperar, { passive: true });
}
