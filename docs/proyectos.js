import { ampliar } from "./ampliar.js";

// Barra de proyectos: marca el que está en pantalla y lo mantiene a la vista
const barra = document.querySelector(".barra-p");
const enlaces = [...barra.querySelectorAll("a")];
const destinos = enlaces.map((a) => document.querySelector(a.hash));
let actual = -1;

function ubicar() {
  const linea = innerHeight * 0.4;
  const i = destinos.findLastIndex((d) => d.getBoundingClientRect().top <= linea);
  if (i === actual) return;
  actual = i;
  enlaces.forEach((a, k) => (k === i ? a.setAttribute("aria-current", "true") : a.removeAttribute("aria-current")));
  if (i >= 0) barra.scrollTo({ left: enlaces[i].offsetLeft - 20, behavior: "smooth" });
}
let pendiente = false;
addEventListener(
  "scroll",
  () => {
    if (pendiente) return;
    pendiente = true;
    requestAnimationFrame(() => {
      pendiente = false;
      ubicar();
    });
  },
  { passive: true },
);
addEventListener("resize", ubicar);
ubicar();

// Una fila de tarjetas recibe el foco del teclado solo cuando se desplaza hacia los lados
const filas = [...document.querySelectorAll('ul[tabindex="0"]')];
const medir = () => filas.forEach((f) => (f.tabIndex = f.scrollWidth > f.clientWidth + 1 ? 0 : -1));
addEventListener("resize", medir);
medir();

// Pantallas y funciones de cada aplicación
ampliar(".visor figure img, .detalle li > img, .psn-det li > img");
