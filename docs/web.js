// Movimiento e interacción de la web
import { ESCENAS_CARGA } from "./escenas.js";

const quieto = matchMedia("(prefers-reduced-motion: reduce)");
const $$ = (s, en = document) => [...en.querySelectorAll(s)];

// Videos: se reproducen una vez al verse y se pueden detener o repetir
$$("[data-pelicula]").forEach((caja) => {
  const video = caja.querySelector("video"),
    boton = caja.querySelector("button");
  let detenido = quieto.matches;
  const rotular = () => {
    caja.classList.toggle("anda", !video.paused);
    boton.textContent = !video.paused ? "Pausar" : video.ended ? "Repetir" : "Reproducir";
  };
  ["play", "pause", "ended"].forEach((e) => video.addEventListener(e, rotular));
  boton.addEventListener("click", () => {
    detenido = !video.paused;
    if (video.paused) video.play();
    else video.pause();
  });
  new IntersectionObserver(
    ([e]) => {
      if (e.isIntersecting && !detenido && !video.ended) video.play().catch(() => {});
      else if (!e.isIntersecting && !video.paused) video.pause();
    },
    { threshold: 0.45 },
  ).observe(video);
  rotular();
});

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

// Recorrido por los módulos de Prosecnur, con las escenas de la propia app. Una sola pasada
$$("[data-recorrido-m]").forEach((r) => {
  const botones = $$("[role=tab]", r),
    mesa = r.querySelector(".mesa"),
    panel = r.querySelector("[role=tabpanel]"),
    desc = r.querySelector(".desc");
  let turno,
    visto = false;
  const elegir = (i, seguir = false) => {
    clearTimeout(turno);
    const b = botones[i];
    marcar(botones, i);
    botones.forEach((x) => x.classList.toggle("corre", x === b && seguir));
    b.parentElement.scrollTo({ left: b.offsetLeft - 20, behavior: quieto.matches ? "auto" : "smooth" });
    panel.setAttribute("aria-labelledby", b.id);
    desc.textContent = b.dataset.d;
    mesa.innerHTML = `<div class="escena-carga" aria-hidden="true" style="color:${b.style.getPropertyValue("--t")}"><svg viewBox="0 0 320 200">${ESCENAS_CARGA[b.dataset.c][b.dataset.e].svg()}</svg></div>`;
    if (seguir && i < botones.length - 1) turno = setTimeout(() => elegir(i + 1, true), 4400);
  };
  pestanas(botones, (i) => elegir(i));
  elegir(0);
  new IntersectionObserver(
    ([e]) => {
      if (!e.isIntersecting || visto) return;
      visto = true;
      if (!quieto.matches) elegir(0, true);
    },
    { threshold: 0.5 },
  ).observe(mesa);
});

$$(".tabs").forEach(ubicarMarca);
document.fonts.ready.then(() => $$(".tabs").forEach(ubicarMarca));
