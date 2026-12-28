// Láminas que se pasan hacia el costado, y aplicaciones en una fila en el teléfono
import { indice } from "./fila.js";

const apps = document.querySelector(".tres ul");
indice(apps, [...apps.children], [...apps.querySelectorAll("h3")].map((h) => h.textContent.trim()));

const carril = document.querySelector(".carril");
const laminas = [...carril.children];
const barra = document.createElement("div");
barra.className = "barra-l";
const boton = (texto, clase, accion) => {
  const b = Object.assign(document.createElement("button"), { type: "button", textContent: texto, className: clase });
  b.addEventListener("click", accion);
  return b;
};
let actual = 0;
const ir = (i) => carril.scrollTo({ left: i * carril.clientWidth, behavior: "smooth" });
const nombres = laminas.map((l, i) => boton(l.dataset.lamina, "", () => ir(i)));
const lista = document.createElement("div");
lista.className = "nombres-l";
lista.append(...nombres);
const lugar = Object.assign(document.createElement("p"), { className: "lugar-l" });
const antes = boton("Anterior", "boton borde", () => ir(actual - 1));
const despues = boton("Siguiente", "boton", () => ir(actual + 1));
barra.append(lista, antes, lugar, despues);
carril.before(barra);

const marcar = () => {
  actual = Math.round(carril.scrollLeft / carril.clientWidth);
  nombres.forEach((b, i) => (i === actual ? b.setAttribute("aria-current", "true") : b.removeAttribute("aria-current")));
  lugar.replaceChildren(laminas[actual].dataset.lamina, Object.assign(document.createElement("span"), { textContent: `${actual + 1} de ${laminas.length}` }));
  antes.disabled = actual === 0;
  despues.disabled = actual === laminas.length - 1;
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
