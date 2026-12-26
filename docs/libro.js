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
  telefono = matchMedia("(max-width: 760px)");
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
    archivo = `video/df-${b.dataset.sim}${telefono.matches ? "-movil" : ""}`;
  panel.setAttribute("aria-labelledby", b.id);
  video.poster = `${archivo}.webp`;
  video.src = `${archivo}.mp4`;
  video.setAttribute("aria-label", `Uso de la simulación ${b.querySelector("b").textContent}`);
  reproducir();
}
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

// Gráficos del estudio de Flor: qué marcas se mueven en cada capítulo y de qué manera
const casos = document.querySelector(".casos"),
  marcas = [
    [],
    [["rect", "surge"], ["rect + text", "surge"]],
    [["rect", "sube"], ["rect + text", "surge"]],
    [["rect", "crece"], ["rect + text", "surge"]],
    [["circle", "cae"]],
    [["line:first-child", "abre"], ["circle", "surge"]],
    [["rect:nth-of-type(even)", "crece"], ["rect:nth-of-type(even) + text", "surge"]],
    [["line[stroke-width='4']", "abre"], ["circle", "surge"]],
  ],
  alLlegar = new IntersectionObserver(
    (vistos) =>
      vistos.forEach(({ target, isIntersecting }) => {
        if (!isIntersecting) return;
        target.classList.add("visto");
        alLlegar.unobserve(target);
      }),
    { threshold: 0.4 },
  );
[...casos.children].forEach((li, k) => {
  marcas[k].forEach(([cual, como]) =>
    li.querySelectorAll(`svg ${cual}`).forEach((e, i) => {
      e.classList.add(como);
      e.style.setProperty("--i", i);
    }),
  );
  alLlegar.observe(li);
});
casos.classList.add("anima");

// Las 60 personas que confían se marcan una por una
const personas = document.querySelector(".personas");
personas.classList.add("anima");
alLlegar.observe(personas);
