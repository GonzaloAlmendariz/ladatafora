import { copiar } from "./copiar.js";

copiar(".inc-instala pre");

// Puntaje de la región elegida en el mapa o en la lista
const { regiones, general, pilares } = JSON.parse(document.getElementById("datos-inc").textContent);
const mapa = document.querySelector(".inc-mapa svg");
const lista = document.querySelector(".inc-elegir select");
const caja = document.querySelector(".inc-pilares");
const n = (v) => v.toFixed(1);
const n2 = (v) => v.toFixed(2);
const [menor, mayor] = document.querySelectorAll(".inc-leyenda span");
menor.textContent = n2(Math.min(...general));
mayor.textContent = n2(Math.max(...general));

caja.innerHTML = pilares
  .map(
    (p, k) => `<details name="pilar"${k ? "" : " open"}><summary><span>${p.n}</span><span class="siete" aria-hidden="true">${"<i></i>".repeat(7)}</span><em></em></summary>
      <ul>${p.i.map((x) => `<li><span>${x.n}</span><i aria-hidden="true"></i><em></em></li>`).join("")}</ul></details>`,
  )
  .join("");

function elegir(r) {
  lista.value = r;
  const puesto = 1 + general.filter((v) => v > general[r]).length;
  document.querySelector(".inc-general b").textContent = n2(general[r]);
  document.querySelector(".inc-elegida").innerHTML = `<span>${regiones[r]}</span> <b>${n2(general[r])}</b> <span>Puesto ${puesto} de ${regiones.length}</span>`;
  document.querySelector(".inc-lima").hidden = !regiones[r].endsWith("*");
  [...caja.children].forEach((fila, k) => {
    const p = pilares[k];
    const siete = fila.querySelector(".siete");
    siete.style.setProperty("--v", p.v[r]);
    fila.querySelector("summary em").textContent = n(p.v[r]);
    const filas = fila.querySelectorAll("li");
    p.i.forEach((x, j) => {
      siete.children[j].style.setProperty("--v", x.v[r]);
      filas[j].querySelector("i").style.setProperty("--v", x.v[r]);
      filas[j].querySelector("em").textContent = n(x.v[r]);
    });
  });
  mapa.querySelector(".elegida")?.classList.remove("elegida");
  mapa.querySelector(`[data-r="${r}"]`).classList.add("elegida");
}
lista.addEventListener("change", () => elegir(Number(lista.value)));
mapa.addEventListener("click", ({ target }) => target.dataset.r && elegir(Number(target.dataset.r)));
mapa.querySelectorAll("path").forEach((p) => {
  const nombre = document.createElementNS("http://www.w3.org/2000/svg", "title");
  nombre.textContent = `${regiones[p.dataset.r]}, ${n2(general[p.dataset.r])}`;
  p.append(nombre);
});
elegir(Number(lista.value));

// Lámina de la función que se lee o que se señala
const lamina = document.querySelector(".inc-funciones figure img");
const funciones = [...document.querySelectorAll(".inc-funciones li a")];
let actual;
async function mostrar(a) {
  if (a === actual || !lamina.offsetWidth) return;
  actual?.classList.remove("vista");
  actual = a;
  a.classList.add("vista");
  const nueva = new Image();
  nueva.src = a.querySelector("img").getAttribute("src");
  await nueva.decode().catch(() => {});
  if (a === actual) lamina.src = nueva.src;
}
const alLeer = new IntersectionObserver((v) => v.forEach((x) => x.isIntersecting && mostrar(x.target)), { rootMargin: "-45% 0px -54%" });
funciones.forEach((a) => {
  alLeer.observe(a);
  a.addEventListener("pointerenter", () => mostrar(a));
  a.addEventListener("focus", () => mostrar(a));
});
mostrar(funciones[0]);
