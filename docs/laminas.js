// Libro y capítulos en dos pestañas que se pasan hacia el costado, y aplicaciones en una fila en el teléfono
import { indice } from "./fila.js";

const apps = document.querySelector(".tres ul");
indice(apps, [...apps.children], [...apps.querySelectorAll("h3")].map((h) => h.textContent.trim()));

const carril = document.querySelector(".carril");
const laminas = [...carril.children];
let actual = 0;
const ir = (i) => carril.scrollTo({ left: i * carril.clientWidth, behavior: "smooth" });
const barra = Object.assign(document.createElement("div"), { className: "barra-l" });
const lista = Object.assign(document.createElement("div"), { className: "nombres-l" });
const nombres = laminas.map((l, i) => {
  const b = Object.assign(document.createElement("button"), { type: "button", textContent: l.dataset.lamina });
  b.addEventListener("click", () => ir(i));
  return b;
});
lista.append(...nombres);
barra.append(lista);
carril.before(barra);

const marcar = () => {
  actual = Math.round(carril.scrollLeft / carril.clientWidth);
  nombres.forEach((b, i) => (i === actual ? b.setAttribute("aria-current", "true") : b.removeAttribute("aria-current")));
  // Lo que no está a la vista no recibe el teclado
  laminas.forEach((l, i) => (l.firstElementChild.inert = i !== actual));
};
marcar();
carril.addEventListener("scroll", marcar, { passive: true });
new ResizeObserver(() => carril.scrollTo({ left: actual * carril.clientWidth, behavior: "instant" })).observe(carril);

// Con las láminas en pantalla, las flechas del teclado las pasan
addEventListener("keydown", (e) => {
  const paso = { ArrowRight: 1, ArrowLeft: -1 }[e.key];
  if (!paso || e.altKey || e.metaKey || e.ctrlKey || e.target.matches("input")) return;
  const { top, bottom } = carril.getBoundingClientRect();
  if (top > innerHeight * 0.5 || bottom < innerHeight * 0.5) return;
  e.preventDefault();
  ir(Math.max(0, Math.min(laminas.length - 1, actual + paso)));
});
