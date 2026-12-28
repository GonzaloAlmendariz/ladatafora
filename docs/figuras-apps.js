// Figura con la idea principal de cada aplicación. El HTML sale de figuras.py
const miles = (x) => Math.round(x).toLocaleString("en-US");
const soles = (x) => `S/ ${miles(x)}`;

// Al verse por primera vez, la figura muestra un cambio por su cuenta y vuelve al inicio. Se detiene si la persona la usa
function mostrarSola(figura, pasos, espera = 2200) {
  let turno;
  const detener = () => {
    clearTimeout(turno);
    vista.disconnect();
  };
  const seguir = (i) => {
    if (i === pasos.length) return;
    pasos[i]();
    turno = setTimeout(seguir, espera, i + 1);
  };
  const vista = new IntersectionObserver(
    ([e]) => {
      if (!e.isIntersecting) return;
      vista.disconnect();
      turno = setTimeout(seguir, 900, 0);
    },
    { threshold: 0.6 },
  );
  vista.observe(figura.querySelector("[data-mirar]") ?? figura);
  ["pointerdown", "keydown", "input"].forEach((t) => figura.addEventListener(t, (e) => e.isTrusted && detener()));
}
const marcar = (figura, nombre, valor) => (figura.querySelector(`[name="${nombre}"][value="${valor}"]`).checked = true);
const elegido = (figura, nombre) => figura.querySelector(`[name="${nombre}"]:checked`).value;

// Prosecnur: el tamaño de la muestra y su reparto en manzanas
function prosecnur(figura) {
  const HECHAS = 498,
    POR_DIA = 62,
    PARECIDO = 0.067; // correlación entre vecinos: con 800 entrevistas, ocho por manzana, el margen es de 4.2 puntos
  const total = figura.querySelector("#pro-n"),
    lienzo = figura.querySelector("canvas"),
    c = lienzo.getContext("2d"),
    dato = (k, v) => (figura.querySelector(`[data-dato="${k}"]`).textContent = v);
  let antes = [],
    ahora = [],
    cuadro;

  // Lugar de cada entrevista, agrupadas por manzana
  function lugares(n, b) {
    const W = lienzo.clientWidth,
      H = lienzo.clientHeight,
      manzanas = n / b,
      dentro = b === 4 ? 2 : 4;
    const filasDentro = Math.ceil(b / dentro);
    // Separación entre puntos más grande con la que caben todas las manzanas
    let paso = 24,
      cols;
    for (; paso > 2; paso -= 0.1) {
      cols = Math.floor((W + paso) / ((dentro + 1) * paso));
      if (Math.ceil(manzanas / cols) * (filasDentro + 1) * paso - paso <= H) break;
    }
    const usado = cols * (dentro + 1) * paso - paso,
      margen = (W - usado) / 2;
    return Array.from({ length: n }, (_, i) => {
      const m = Math.floor(i / b),
        j = i % b;
      return [
        margen + ((m % cols) * (dentro + 1) + (j % dentro) + 0.5) * paso,
        (Math.floor(m / cols) * (filasDentro + 1) + Math.floor(j / dentro) + 0.5) * paso,
        paso * 0.34,
      ];
    });
  }

  function dibujar(t) {
    const k = devicePixelRatio || 1,
      W = lienzo.clientWidth,
      H = lienzo.clientHeight;
    if (lienzo.width !== Math.round(W * k)) lienzo.width = Math.round(W * k);
    if (lienzo.height !== Math.round(H * k)) lienzo.height = Math.round(H * k);
    c.setTransform(k, 0, 0, k, 0, 0);
    c.clearRect(0, 0, W, H);
    const e = 1 - (1 - t) ** 3;
    const estilo = getComputedStyle(figura);
    c.fillStyle = estilo.getPropertyValue("--dato");
    c.strokeStyle = estilo.color;
    c.lineWidth = 1;
    ahora.forEach((q, i) => {
      const p = antes[i] ?? [q[0], q[1], 0],
        [x, y, r] = q.map((v, a) => p[a] + (v - p[a]) * e);
      c.beginPath();
      if (i < HECHAS) {
        c.arc(x, y, r, 0, 7);
        c.fill();
      } else {
        c.arc(x, y, Math.max(0, r - 0.5), 0, 7);
        c.globalAlpha = 0.7;
        c.stroke();
        c.globalAlpha = 1;
      }
    });
  }

  function actualizar(mover = true) {
    const n = +total.value,
      b = +elegido(figura, "pro-b");
    dato("n", miles(n));
    dato("margen", (196 * Math.sqrt((0.25 / n) * (1 + (b - 1) * PARECIDO))).toFixed(1));
    dato("manzanas", n / b);
    dato("dias", Math.ceil(n / POR_DIA));
    dato("avance", `${Math.round((HECHAS / n) * 100)} %`);
    antes = mover ? ahora : [];
    ahora = lugares(n, b);
    if (!mover) antes = ahora;
    cancelAnimationFrame(cuadro);
    const inicio = performance.now();
    const paso = (t) => {
      const u = mover ? Math.max(0, Math.min(1, (t - inicio) / 600)) : 1;
      dibujar(u);
      if (u < 1) cuadro = requestAnimationFrame(paso);
    };
    paso(inicio);
  }
  figura.addEventListener("input", () => actualizar());
  new ResizeObserver(() => actualizar(false)).observe(lienzo);
  const poner = (n, b) => () => {
    total.value = n;
    marcar(figura, "pro-b", b);
    actualizar();
  };
  mostrarSola(figura, [poner(800, 4), poner(800, 10), poner(1200, 8), poner(800, 8)]);
}

// ArtTracker: cada nota mueve las actividades que menciona y las que dependen de ellas
function arttracker(figura) {
  const DIAS = 63; // del 4 de enero al 7 de marzo de 2027
  const PLAN = {
    protocolo: [0, 11, "Irene"],
    muestreo: [14, 25, "Mateo"],
    laboratorio: [28, 39, "Samuel"],
    informe: [42, 53, "Mateo"],
  };
  const NOTAS = {
    "": {},
    lluvias: { muestreo: [14, 32, "Mateo"], laboratorio: [35, 46, "Samuel"], informe: [49, 60, "Mateo"] },
    informe: { informe: [42, 53, "Samuel"] },
    laboratorio: { laboratorio: [28, 32, "Samuel"], informe: [35, 46, "Mateo"] },
  };
  const RESUMEN = {
    "": "Cuatro actividades, del 4 de enero al 26 de febrero.",
    lluvias: "Tres actividades cambian de fecha. El informe termina una semana después, el 5 de marzo.",
    informe: "La redacción del informe pasa de Mateo a Samuel. Las fechas no cambian.",
    laboratorio: "Dos actividades cambian de fecha. El informe termina una semana antes, el 19 de febrero.",
  };
  const fecha = (d) => {
    const f = new Date(Date.UTC(2027, 0, 4 + d));
    return `${f.getUTCDate()} ${["ene", "feb", "mar"][f.getUTCMonth()]}`;
  };
  const barra = (e, [a, z]) => {
    e.style.left = `${(a / DIAS) * 100}%`;
    e.style.width = `${((z - a + 1) / DIAS) * 100}%`;
  };
  function actualizar() {
    const nota = elegido(figura, "art-nota");
    figura.querySelectorAll("[data-actividad]").forEach((li) => {
      const base = PLAN[li.dataset.actividad],
        nuevo = NOTAS[nota][li.dataset.actividad] ?? base;
      const mueve = nuevo[0] !== base[0] || nuevo[1] !== base[1];
      li.classList.toggle("mueve", mueve);
      li.classList.toggle("pasa", nuevo[2] !== base[2]);
      li.querySelector(".fig-persona").textContent = nuevo[2];
      li.querySelector(".fig-fechas").textContent = `${fecha(nuevo[0])} al ${fecha(nuevo[1])}`;
      barra(li.querySelector("s"), base);
      barra(li.querySelector("u"), nuevo);
    });
    figura.querySelector(".fig-cambio").textContent = RESUMEN[nota];
  }
  figura.addEventListener("input", actualizar);
  actualizar();
  mostrarSola(
    figura,
    ["lluvias", "informe", "laboratorio", "lluvias"].map((n) => () => {
      marcar(figura, "art-nota", n);
      actualizar();
    }),
    2800,
  );
}

// FlowTracker: la misma compra al contado y en cuotas, en los fondos de los próximos meses
function flowtracker(figura) {
  const DISPONIBLE = 2350,
    SUMA = 550,
    TOPE = 4000;
  const compra = figura.querySelector("#flow-c"),
    meses = [...figura.querySelectorAll(".fig-meses-flow li")];
  function actualizar() {
    const monto = +compra.value,
      cuotas = +elegido(figura, "flow-p");
    figura.querySelector('[data-dato="compra"]').textContent = soles(monto);
    meses.forEach((li, i) => {
      const sin = DISPONIBLE + SUMA * i,
        queda = sin - (monto / cuotas) * Math.min(i + 1, cuotas);
      li.classList.toggle("falta", queda < 0);
      li.querySelector("b").textContent = queda < 0 ? `Faltan ${soles(-queda)}` : soles(queda);
      li.querySelector("s").style.height = `${(sin / TOPE) * 100}%`;
      li.querySelector("u").style.height = `${(Math.max(0, queda) / TOPE) * 100}%`;
    });
  }
  figura.addEventListener("input", actualizar);
  actualizar();
  const poner = (m, p) => () => {
    compra.value = m;
    marcar(figura, "flow-p", p);
    actualizar();
  };
  mostrarSola(figura, [poner(1800, 6), poner(2640, 1), poner(2640, 6), poner(1800, 1)]);
}

const figuras = { prosecnur, arttracker, flowtracker };
document.querySelectorAll("[data-figura]").forEach((f) => {
  f.querySelector(".fig-uso").hidden = false;
  figuras[f.dataset.figura](f);
});
