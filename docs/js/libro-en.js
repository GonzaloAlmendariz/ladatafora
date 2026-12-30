// Página Libro: giro de la portada y videos de la Datáfora

// La portada gira un poco hacia el cursor
const seccion = document.querySelector(".portada"),
  libro = document.querySelector(".libro");
if (matchMedia("(hover: hover)").matches) {
  seccion.addEventListener("pointermove", (e) => {
    const r = seccion.getBoundingClientRect();
    libro.style.setProperty("--gx", ((e.clientX - r.left) / r.width) * 2 - 1);
    libro.style.setProperty("--gy", ((e.clientY - r.top) / r.height) * 2 - 1);
  });
  seccion.addEventListener("pointerleave", () => {
    libro.style.removeProperty("--gx");
    libro.style.removeProperty("--gy");
  });
}

// Una simulación tras otra. Al terminar un video empieza el siguiente
const cine = document.querySelector("[data-cine]"),
  video = cine.querySelector("video"),
  panel = cine.querySelector("[role=tabpanel]"),
  botones = [...cine.querySelectorAll("[role=tab]")],
  telefono = matchMedia("(max-width: 47.5em)");
let actual = 0,
  visible = false;

const reproducir = () => visible && video.play().catch(() => {});
function elegir(i) {
  actual = i;
  botones.forEach((b, k) => {
    b.setAttribute("aria-selected", k === i);
    b.tabIndex = k === i ? 0 : -1;
    b.style.setProperty("--va", 0);
  });
  const b = botones[i],
    archivo = `video/libro/df-${b.dataset.sim}${telefono.matches ? "-movil" : ""}`;
  panel.setAttribute("aria-labelledby", b.id);
  video.poster = `${archivo}.webp`;
  video.src = `${archivo}.mp4`;
  video.setAttribute("aria-label", `Using the interactive chart ${b.querySelector("b").textContent}`);
  reproducir();
}
// Pestañas: clic y flechas del teclado
const pestanas = (lista, abrir) =>
  lista.forEach((b, i) => {
    b.addEventListener("click", () => abrir(i));
    b.addEventListener("keydown", (e) => {
      const paso = { ArrowRight: 1, ArrowDown: 1, ArrowLeft: -1, ArrowUp: -1 }[e.key];
      if (!paso) return;
      e.preventDefault();
      const n = (i + paso + lista.length) % lista.length;
      abrir(n);
      lista[n].focus();
    });
  });
pestanas(botones, elegir);
video.addEventListener("ended", () => elegir((actual + 1) % botones.length));
telefono.addEventListener("change", () => elegir(actual));
(function avance() {
  if (video.duration) botones[actual].style.setProperty("--va", video.currentTime / video.duration);
  requestAnimationFrame(avance);
})();
new IntersectionObserver(
  ([e]) => {
    visible = e.isIntersecting;
    if (visible) reproducir();
    else video.pause();
  },
  { threshold: 0.25 },
).observe(panel);
// Si el navegador bloquea el arranque, se reintenta con el primer gesto
addEventListener("pointerdown", reproducir, { once: true });
elegir(0);
