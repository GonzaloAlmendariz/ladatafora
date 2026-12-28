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
    archivo = `video/df-${b.dataset.sim}${telefono.matches ? "-movil" : ""}`;
  panel.setAttribute("aria-labelledby", b.id);
  video.poster = `${archivo}.webp`;
  video.src = `${archivo}.mp4`;
  video.setAttribute("aria-label", `Uso del gráfico interactivo ${b.querySelector("b").textContent}`);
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

// Simulaciones por capítulo: listas a la vista y, en el teléfono, una abierta y las demás por abrir
const listas = [...document.querySelectorAll(".simulaciones details")];
const plegar = () =>
  listas.forEach((d, i) => {
    d.open = !telefono.matches || !i;
    d.firstElementChild.tabIndex = telefono.matches ? 0 : -1;
  });
listas.forEach((d) => d.firstElementChild.addEventListener("click", (e) => telefono.matches || e.preventDefault()));
telefono.addEventListener("change", plegar);
addEventListener("beforeprint", () => listas.forEach((d) => (d.open = true)));
plegar();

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

// Gráfico por capas: cada paso agrega una línea de código y su efecto en el gráfico
const capas = document.querySelector("[data-capas]"),
  lineas = [...capas.querySelectorAll("[data-capa]")],
  hojas = [...capas.querySelectorAll(".hojas-capa img")],
  notas = [...capas.querySelectorAll("figcaption p")];
let capa = 0,
  turno;
function ponerCapa(n) {
  capa = n;
  lineas.forEach((b) => {
    const k = Number(b.dataset.capa);
    b.classList.toggle("puesta", k <= n);
    if (k === n) b.setAttribute("aria-current", "step");
    else b.removeAttribute("aria-current");
  });
  [hojas, notas].forEach((grupo) =>
    grupo.forEach((el, i) => {
      el.classList.toggle("vista", i === n - 1);
      el.setAttribute("aria-hidden", i !== n - 1);
    }),
  );
}
function seguirCapas() {
  clearTimeout(turno);
  turno = setTimeout(
    () => {
      ponerCapa((capa % hojas.length) + 1);
      seguirCapas();
    },
    capa === hojas.length ? 6000 : 3500,
  );
}
lineas.forEach((b) =>
  b.addEventListener("click", () => {
    ponerCapa(Number(b.dataset.capa));
    seguirCapas();
  }),
);
ponerCapa(1);
new IntersectionObserver(([v]) => (v.isIntersecting ? seguirCapas() : clearTimeout(turno)), { threshold: 0.3 }).observe(capas);

// Ejercicios: al elegir una opción se marca el resultado y se abre la explicación
const ejercicios = [...document.querySelectorAll("[data-ejercicio]")],
  temas = document.createElement("div");
temas.className = "temas";
temas.setAttribute("role", "tablist");
temas.setAttribute("aria-label", "Capítulo del ejercicio");
const botonesTema = ejercicios.map((e, i) => {
  const b = document.createElement("button");
  b.type = "button";
  b.setAttribute("role", "tab");
  b.textContent = e.querySelector(".cap-n").textContent;
  e.id = `ejercicio-${i + 1}`;
  b.setAttribute("aria-controls", e.id);
  temas.append(b);
  return b;
});
const elegirTema = (n) => {
  botonesTema.forEach((b, i) => {
    b.setAttribute("aria-selected", i === n);
    b.tabIndex = i === n ? 0 : -1;
  });
  ejercicios.forEach((e, i) => e.classList.toggle("elegido", i === n));
};
pestanas(botonesTema, elegirTema);
elegirTema(0);
ejercicios[0].parentElement.before(temas);

ejercicios.forEach((ejercicio) => {
  const opciones = [...ejercicio.querySelectorAll("ol button")],
    resultado = ejercicio.querySelector("[data-resultado]");
  opciones.forEach((elegida) =>
    elegida.addEventListener("click", () => {
      const bien = "correcta" in elegida.dataset;
      opciones.forEach((o) => {
        o.classList.remove("bien", "mal");
        o.lastElementChild.textContent = "";
      });
      elegida.classList.add(bien ? "bien" : "mal");
      elegida.lastElementChild.textContent = bien ? "✓" : "✕";
      ejercicio.querySelector("details").open = true;
      resultado.textContent = bien ? "Correcto." : "Incorrecto.";
    }),
  );
});
