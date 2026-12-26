// Movimiento e interacción de la web

const $$ = (s, en = document) => [...en.querySelectorAll(s)];

// Videos: arrancan solos al verse y se repiten
const videos = $$("[data-pelicula] video");
// Al girar el teléfono o cambiar el ancho, cada video toma la versión que corresponde
matchMedia("(max-width: 760px)").addEventListener("change", () =>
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
      if (isIntersecting) v.play().catch(() => {});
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

// Copia de la dirección de correo
const correo = document.querySelector("footer .correo");
if (correo && navigator.clipboard) {
  const b = document.createElement("button");
  b.type = "button";
  b.className = "copiar";
  b.textContent = "Copiar correo";
  b.setAttribute("aria-live", "polite");
  let espera;
  b.addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(correo.textContent.trim());
      b.textContent = "Correo copiado";
    } catch {
      b.textContent = "No se pudo copiar";
    }
    clearTimeout(espera);
    espera = setTimeout(() => (b.textContent = "Copiar correo"), 2500);
  });
  correo.after(b);
}
