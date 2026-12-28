// Figuras interactivas de las páginas de Prosecnur. El HTML sale de interactivas.py. Todos los datos son ficticios
const miles = (x) => Math.round(x).toLocaleString("en-US");
const pct = (x, d = 0) => `${x.toFixed(d)}\u00a0%`;
const lista = (xs) => (xs.length > 1 ? `${xs.slice(0, -1).join(", ")} y ${xs.at(-1)}` : (xs[0] ?? ""));
// Azar que se puede repetir: la misma semilla da siempre los mismos números
const azar = (s) => () => {
  s = (s + 0x6d2b79f5) | 0;
  let t = Math.imul(s ^ (s >>> 15), 1 | s);
  t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
};
const crear = (html) => {
  const t = document.createElement("template");
  t.innerHTML = html.trim();
  return t.content.firstElementChild;
};
// Atajos de cada figura
const partes = (f) => ({
  $: (s) => f.querySelector(s),
  $$: (s) => [...f.querySelectorAll(s)],
  dato: (k, v) => (f.querySelector(`[data-d="${k}"]`).textContent = v),
  leer: (v) => (f.querySelector("[role=status]").textContent = v),
  elegido: (n) => f.querySelector(`[name="${n}"]:checked`).value,
  salida: (i, v) => (f.querySelector(`output[for="${i}"]`).textContent = v),
  accion: (n, h) => f.querySelector(`[data-a="${n}"]`).addEventListener("click", h),
});
// Barras horizontales con su rótulo y su valor. La primera vez se crean y después solo cambian
function barras(caja, filas, tope) {
  while (caja.children.length < filas.length) caja.append(crear("<div><span></span><i><u></u></i><b></b></div>"));
  filas.forEach(([rotulo, valor, texto], k) => {
    const [r, i, b] = caja.children[k].children;
    r.textContent = rotulo;
    i.firstElementChild.style.width = `${tope ? (valor / tope) * 100 : 0}%`;
    b.textContent = texto;
  });
}

// Portada: qué recibe y qué entrega cada módulo
function mapa(f) {
  const { $, $$, leer } = partes(f);
  const PASA = [
    ["calculo-de-muestra", "hojas-de-ruta", "el número de entrevistas"],
    ["calculo-de-muestra", "material-de-campo", "el listado de contacto"],
    ["formularios", "monitoreo", "las preguntas y sus reglas"],
    ["formularios", "procesamiento", "el tipo y las opciones de cada pregunta"],
    ["hojas-de-ruta", "material-de-campo", "las manzanas y sus cuotas"],
    ["material-de-campo", "monitoreo", "la asignación y el código de cada caso"],
    ["hojas-de-ruta", "monitoreo", "las metas de cada distrito"],
    ["monitoreo", "procesamiento", "las respuestas aceptadas"],
    ["procesamiento", "presentaciones", "la base procesada"],
  ];
  const svg = $("svg"),
    botones = new Map($$("button").map((b) => [b.dataset.m, b])),
    nombre = (k) => botones.get(k).textContent;
  let elegido = "hojas-de-ruta";
  function dibujar() {
    const c = svg.getBoundingClientRect();
    svg.setAttribute("viewBox", `0 0 ${c.width} ${c.height}`);
    const echado = botones.get("formularios").getBoundingClientRect().left > botones.get("calculo-de-muestra").getBoundingClientRect().left + 40;
    svg.innerHTML = PASA.map(([a, b]) => {
      const p = botones.get(a).getBoundingClientRect(),
        q = botones.get(b).getBoundingClientRect(),
        activo = a === elegido || b === elegido;
      let d;
      if (echado) {
        const x1 = p.left + p.width / 2 - c.left + 8,
          x2 = q.left + q.width / 2 - c.left - 8,
          h = Math.min(c.height - 8, 22 + (x2 - x1) * 0.2);
        d = `M${x1} 0C${x1} ${h} ${x2} ${h} ${x2} 0`;
      } else {
        const y1 = p.top + p.height / 2 - c.top + 5,
          y2 = q.top + q.height / 2 - c.top - 5,
          w = Math.min(c.width - 6, 14 + (y2 - y1) * 0.2);
        d = `M0 ${y1}C${w} ${y1} ${w} ${y2} 0 ${y2}`;
      }
      return `<path d="${d}" class="${activo ? "activo" : ""}" />`;
    }).join("");
    svg.querySelectorAll(".activo").forEach((e) => svg.append(e));
  }
  function elegir(k) {
    elegido = k;
    botones.forEach((b, m) => {
      b.setAttribute("aria-pressed", m === k);
      b.classList.toggle("unido", PASA.some(([a, z]) => (a === k && z === m) || (z === k && a === m)));
    });
    const recibe = PASA.filter((x) => x[1] === k).map((x) => `${x[2]} de ${nombre(x[0])}`),
      entrega = PASA.filter((x) => x[0] === k).map((x) => `${x[2]} a ${nombre(x[1])}`);
    leer(`${nombre(k)}${recibe.length ? ` recibe ${lista(recibe)}` : ""}${recibe.length && entrega.length ? "," : ""}${entrega.length ? `${recibe.length ? " y" : ""} entrega ${lista(entrega)}` : ""}.`);
    dibujar();
  }
  botones.forEach((b, k) => b.addEventListener("click", () => elegir(k)));
  new ResizeObserver(dibujar).observe(f);
  document.fonts.ready.then(dibujar);
  elegir(elegido);
}

// Tamaño de la muestra para una proporción del 50 %, con corrección por población finita
function tamano(f) {
  const { $, dato, elegido, salida } = partes(f);
  const muestra = (N, e, z) => {
    const k = z * z * 0.25;
    return Math.ceil((N * k) / (e * e * (N - 1) + k) - 1e-9);
  };
  const [X0, X1, Y0, Y1] = [64, 740, 360, 24];
  const x = (l) => X0 + ((l - 2) / 4) * (X1 - X0);
  function actualizar() {
    const l = +$("#t-n").value,
      e = +$("#t-e").value,
      z = +elegido("t-z");
    // Población redondeada a tres cifras
    const u = 10 ** (Math.floor(l) - 2),
      N = l === 3.27 ? 1850 : Math.round(10 ** l / u) * u,
      n = muestra(N, e / 100, z);
    salida("t-n", miles(N));
    salida("t-e", `${e} puntos`);
    dato("n", miles(n));
    dato("p", pct((n / N) * 100, n / N < 0.01 ? 2 : 1));
    const mayor = muestra(1e6, e / 100, z),
      paso = [50, 100, 200, 500, 1000, 2000].find((p) => mayor / p <= 5),
      tope = Math.ceil(mayor / paso) * paso * 1.05,
      y = (v) => Y0 - (v / tope) * (Y0 - Y1);
    let g = "";
    for (let v = 0; v <= tope; v += paso) g += `<line x1="${X0}" x2="${X1}" y1="${y(v)}" y2="${y(v)}" class="eje" /><text x="${X0 - 10}" y="${y(v) + 5}" text-anchor="end">${miles(v)}</text>`;
    [2, 3, 4, 5, 6].forEach((k) => (g += `<text x="${x(k)}" y="${Y0 + 28}" text-anchor="${k === 6 ? "end" : "middle"}">${k === 6 ? "1 millón" : miles(10 ** k)}</text>`));
    const curva = Array.from({ length: 101 }, (_, i) => `${x(2 + i * 0.04)} ${y(muestra(10 ** (2 + i * 0.04), e / 100, z))}`).join("L");
    const [px, py] = [x(l), y(n)];
    g += `<text x="${(X0 + X1) / 2}" y="${Y0 + 53}" text-anchor="middle">Población</text><path d="M${curva}" class="curva" /><path d="M${px} ${Y0}V${py}H${X0}" class="guia" /><circle cx="${px}" cy="${py}" r="8" class="punto" /><text x="${px > 640 ? px - 14 : px + 14}" y="${Math.min(py + 30, Y0 - 10)}" text-anchor="${px > 640 ? "end" : "start"}" class="fuerte">${miles(n)} encuestas</text>`;
    $("svg").innerHTML = g;
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

// Selección aleatoria simple: se ordena el marco al azar y se toman los primeros
function semilla(f) {
  const { $, leer, salida, accion } = partes(f);
  const N = 200,
    puntos = $(".it-puntos");
  puntos.innerHTML = Array.from({ length: N }, (_, i) => `<i>${i + 1}</i>`).join("");
  function actualizar() {
    const s = Math.max(1, Math.min(9999, Math.round(+$("#s-s").value) || 1)),
      n = +$("#s-n").value,
      r = azar(s);
    salida("s-n", n);
    const orden = Array.from({ length: N }, (_, i) => [r(), i]).sort((a, b) => a[0] - b[0]);
    const van = new Set(orden.slice(0, n).map((x) => x[1]));
    [...puntos.children].forEach((e, i) => e.classList.toggle("va", van.has(i)));
    leer(`Semilla ${s}. Los primeros contactos son ${lista(orden.slice(0, 5).map((x) => x[1] + 1))}.`);
  }
  const cambiar = (v) => {
    $("#s-s").value = v;
    actualizar();
  };
  accion("otra", () => cambiar(1 + Math.floor(Math.random() * 9999)));
  accion("volver", () => cambiar(2026));
  f.addEventListener("input", actualizar);
  actualizar();
}

// Un cuestionario que se responde, con sus condiciones y una restricción
function cuestionario(f) {
  const { $, accion } = partes(f);
  const P = [
    { t: "¿Usó la bicicleta en la última semana?", o: ["Sí", "No"], regla: "Aparece siempre", si: () => true },
    { t: "¿Cuántos días la usó?", num: true, regla: "Aparece si la pregunta 1 es Sí. Acepta de 1 a 7", si: (r) => r[0] === "Sí" },
    { t: "¿Qué tipo de bicicleta usó?", o: ["Propia", "Pública", "Otra"], regla: "Aparece si la pregunta 1 es Sí", si: (r) => r[0] === "Sí" },
    { t: "¿Cuál?", texto: true, regla: "Aparece si la pregunta 3 es Otra", si: (r) => r[0] === "Sí" && r[2] === "Otra" },
    { t: "¿Por qué motivo no la usó?", o: ["Distancia", "Seguridad", "Clima"], regla: "Aparece si la pregunta 1 es No", si: (r) => r[0] === "No" },
  ];
  let r = {};
  const pantalla = $(".it-pant");
  $(".it-lista").innerHTML = P.map((q) => `<li><b>${q.t}</b><span>${q.regla}</span><em></em></li>`).join("");
  pantalla.innerHTML = P.map((q, i) =>
    q.o
      ? `<fieldset><legend>${i + 1}. ${q.t}</legend>${q.o.map((o) => `<label><input type="radio" name="c-${i}" value="${o}" /><span>${o}</span></label>`).join("")}</fieldset>`
      : `<div class="campo"><label for="c-${i}">${i + 1}. ${q.t}</label><input id="c-${i}" ${q.num ? 'type="number" inputmode="numeric" aria-describedby="c-mal"' : 'type="text" autocomplete="off"'} />${q.num ? '<p id="c-mal" role="alert"></p>' : ""}</div>`,
  ).join("");
  const bloques = [...pantalla.children];
  function actualizar() {
    bloques.forEach((b, i) => {
      const e = b.querySelector("input:checked, input:not([type=radio])");
      r[i] = e ? e.value.trim() : "";
    });
    P.forEach((q, i) => {
      const va = q.si(r);
      bloques[i].hidden = !va;
      const li = $(".it-lista").children[i];
      li.classList.toggle("va", va);
      li.querySelector("em").textContent = va ? "Visible" : "Oculta";
    });
    const d = r[1],
      mal = d !== "" && !(+d >= 1 && +d <= 7 && Number.isInteger(+d));
    $("#c-mal").textContent = mal ? "El número de días debe estar entre 1 y 7." : "";
    $("#c-1").setAttribute("aria-invalid", mal);
  }
  accion("borrar", () => {
    pantalla.querySelectorAll("input").forEach((e) => (e.type === "radio" ? (e.checked = false) : (e.value = "")));
    actualizar();
  });
  pantalla.addEventListener("input", actualizar);
  pantalla.querySelector('[value="Sí"]').checked = true;
  pantalla.querySelector('[value="Otra"]').checked = true;
  $("#c-1").value = 9;
  actualizar();
}

function yo(f) {
  const { $, leer, elegido } = partes(f);
  const G = [[34, 1], [16, 1], [52, 0], [27, 1], [15, 0], [41, 0], [17, 1], [63, 1]];
  $(".it-gente").innerHTML = G.map(([e, u]) => `<li><b>${e} años</b><span>${u ? "Usa bicicleta" : "No usa bicicleta"}</span><em></em></li>`).join("");
  function actualizar() {
    const y = elegido("yo") === "y";
    let n = 0;
    G.forEach(([e, u], i) => {
      const va = y ? e >= 18 && u : e >= 18 || u;
      n += !!va;
      const li = $(".it-gente").children[i];
      li.classList.toggle("va", !!va);
      li.querySelector("em").textContent = va ? "Recibe la pregunta" : "No la recibe";
    });
    leer(`${n} de ${G.length} personas reciben la pregunta.`);
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

function filtro(f) {
  const { $$, leer } = partes(f);
  const L = {
    Arequipa: { Arequipa: ["Cayma", "Cerro Colorado", "Yanahuara"], Caylloma: ["Chivay", "Majes", "Yanque"], Islay: ["Islay", "Mejía", "Mollendo"] },
    Cusco: { Calca: ["Calca", "Lamay", "Pisac"], Cusco: ["San Sebastián", "Santiago", "Wanchaq"], Urubamba: ["Chinchero", "Maras", "Ollantaytambo"] },
    Puno: { Lampa: ["Cabanilla", "Lampa", "Pucará"], Puno: ["Acora", "Chucuito", "Puno"], "San Román": ["Cabana", "Caracoto", "Juliaca"] },
  };
  const u = $$("ul");
  let [d, p, t] = ["Cusco", "Urubamba", ""];
  const pintar = (ul, xs, v) => (ul.innerHTML = xs.map((x) => `<li><button type="button" aria-pressed="${x === v}">${x}</button></li>`).join(""));
  function actualizar(foco) {
    pintar(u[0], Object.keys(L), d);
    pintar(u[1], Object.keys(L[d]), p);
    pintar(u[2], p ? L[d][p] : [], t);
    u[2].closest("div").classList.toggle("espera", !p);
    leer(!p ? `${d} tiene ${Object.keys(L[d]).length} provincias en la lista. Falta elegir una para ver sus distritos.` : t ? `Respuesta: ${t}, provincia de ${p}, departamento de ${d}.` : `La lista muestra solo los distritos de ${p}.`);
    if (foco) [...foco[0].querySelectorAll("button")].find((b) => b.textContent === foco[1])?.focus();
  }
  u.forEach((ul, i) =>
    ul.addEventListener("click", (e) => {
      const b = e.target.closest("button");
      if (!b) return;
      const v = b.textContent;
      if (i === 0) [d, p, t] = [v, "", ""];
      if (i === 1) [p, t] = [v, ""];
      if (i === 2) t = v;
      actualizar(e.isTrusted && [ul, v]);
    }),
  );
  actualizar();
}

// Elección por pares: características al azar y conteo de elecciones por nivel
function pares(f) {
  const { $, leer, accion } = partes(f);
  const A = [
    ["Precio al mes", ["S/ 20", "S/ 40"], 0.9],
    ["Estación más cercana", ["A 3 minutos", "A 10 minutos"], 0.6],
    ["Bicicleta", ["Eléctrica", "Mecánica"], 0.25],
  ];
  let par, vistas, gana, n;
  const perfil = () => A.map(() => (Math.random() < 0.5 ? 0 : 1));
  const otro = () => {
    do par = [perfil(), perfil()];
    while (par[0].join() === par[1].join());
  };
  const valor = (q) => q.reduce((s, v, i) => s + (v ? -1 : 1) * A[i][2], 0);
  function anotar(e) {
    par.forEach((q, k) =>
      q.forEach((v, i) => {
        vistas[i][v]++;
        if (k === e) gana[i][v]++;
      }),
    );
    n++;
  }
  function pintar() {
    $(".it-planes").innerHTML = par
      .map((q, k) => `<div><h4>Plan ${"AB"[k]}</h4><dl>${q.map((v, i) => `<div><dt>${A[i][0]}</dt><dd>${A[i][1][v]}</dd></div>`).join("")}</dl><button type="button" data-e="${k}">Elegir el plan ${"AB"[k]}</button></div>`)
      .join("");
    const filas = A.flatMap(([, ns], i) => ns.map((t, v) => [t, vistas[i][v] ? (gana[i][v] / vistas[i][v]) * 100 : 0, vistas[i][v] ? pct((gana[i][v] / vistas[i][v]) * 100) : "Sin datos"]));
    barras($(".it-barras"), filas, 100);
    const dif = vistas[0][0] && vistas[0][1] ? Math.round((gana[0][0] / vistas[0][0]) * 100) - Math.round((gana[0][1] / vistas[0][1]) * 100) : 0;
    leer(n < 30 ? `${n} ${n === 1 ? "elección registrada" : "elecciones registradas"}. Con tan pocas, los porcentajes todavía cambian mucho.` : `${n} elecciones. Un plan de S/ 20 se elige ${Math.abs(dif)} puntos porcentuales ${dif >= 0 ? "más" : "menos"} que uno de S/ 40.`);
  }
  function cero() {
    vistas = A.map(() => [0, 0]);
    gana = A.map(() => [0, 0]);
    n = 0;
    otro();
    pintar();
  }
  $(".it-planes").addEventListener("click", (e) => {
    const b = e.target.closest("[data-e]");
    if (!b) return;
    const k = b.dataset.e;
    anotar(+k);
    otro();
    pintar();
    $(`[data-e="${k}"]`).focus();
  });
  accion("simular", () => {
    for (let i = 0; i < 200; i++) {
      otro();
      anotar(Math.random() < 1 / (1 + Math.exp(valor(par[1]) - valor(par[0]))) ? 0 : 1);
    }
    otro();
    pintar();
  });
  accion("cero", cero);
  cero();
}

// Selección sistemática con probabilidad proporcional al tamaño
function manzanas(f) {
  const { $, dato, leer, accion } = partes(f);
  const r = azar(11),
    T = Array.from({ length: 40 }, () => Math.round(12 + 60 * r() ** 2)),
    total = T.reduce((a, b) => a + b),
    M = 8,
    salto = total / M;
  const caja = $(".it-manz"),
    mayor = T.indexOf(Math.max(...T)),
    menor = T.indexOf(Math.min(...T));
  caja.innerHTML = T.map((t) => `<div><b>${t}</b><span></span></div>`).join("");
  function seleccionar() {
    const u = Math.random() * salto,
      orden = T.map((_, i) => [Math.random(), i]).sort((a, b) => a[0] - b[0]);
    const van = [];
    let suma = 0,
      k = 0;
    orden.forEach(([, i]) => {
      suma += T[i];
      while (k < M && u + k * salto < suma) {
        van.push(i);
        k++;
      }
    });
    return van;
  }
  function una() {
    const van = new Set(seleccionar());
    [...caja.children].forEach((e, i) => {
      e.style.setProperty("--v", van.has(i) ? 1 : 0);
      e.classList.toggle("va", van.has(i));
      e.lastChild.textContent = "";
    });
    dato("g", van.has(mayor) ? "Seleccionada" : "No seleccionada");
    dato("c", van.has(menor) ? "Seleccionada" : "No seleccionada");
    leer(`Ocho manzanas seleccionadas de 40. En total hay ${miles(total)} viviendas.`);
  }
  function muchas() {
    const veces = T.map(() => 0);
    for (let k = 0; k < 500; k++) seleccionar().forEach((i) => veces[i]++);
    const tope = Math.max(...veces);
    [...caja.children].forEach((e, i) => {
      const v = veces[i] / tope;
      e.style.setProperty("--v", v);
      e.classList.toggle("va", v > 0.72);
      e.lastChild.textContent = pct(veces[i] / 5);
    });
    dato("g", pct(veces[mayor] / 5));
    dato("c", pct(veces[menor] / 5));
    leer(`Porcentaje de las 500 selecciones en que salió cada manzana. La mayor tiene ${T[mayor]} viviendas y la menor, ${T[menor]}.`);
  }
  accion("una", una);
  accion("muchas", muchas);
  una();
}

// Ruta con intervalo fijo alrededor de una manzana
function recorrido(f) {
  const { $, leer, salida, accion } = partes(f);
  const N = 44,
    svg = $("svg"),
    casas = [];
  // 14 casas en cada lado largo y 8 en cada lado corto, en el sentido de las agujas del reloj
  const L = 36,
    X = 68,
    Y = 58;
  for (let i = 0; i < 14; i++) casas.push([X + i * L, Y, 0, -1]);
  for (let i = 0; i < 8; i++) casas.push([X + 13 * L, Y + (i + 1) * L, 1, 0]);
  for (let i = 13; i >= 0; i--) casas.push([X + i * L, Y + 9 * L, 0, 1]);
  for (let i = 8; i >= 1; i--) casas.push([X, Y + i * L, -1, 0]);
  let inicio = 6;
  function actualizar() {
    const k = +$("#r-k").value;
    salida("r-k", k);
    const van = Array.from({ length: 8 }, (_, i) => inicio + i * k);
    const lugar = new Map(van.map((v, i) => [v % N, i + 1]));
    const fuera = ([x, y, dx, dy]) => [x + L / 2 + dx * 30, y + L / 2 + dy * 30];
    const camino = [];
    for (let v = van[0]; v <= van[7]; v++) {
      const c = casas[v % N],
        a = fuera(c);
      const s = casas[(v + 1) % N];
      camino.push(a);
      if (v < van[7] && (s[2] !== c[2] || s[3] !== c[3])) {
        // Esquina: se dobla por fuera de la última casa
        const b = fuera(s);
        camino.push(c[3] ? [b[0], a[1]] : [a[0], b[1]]);
      }
    }
    svg.innerHTML =
      `<path d="M${camino.map((q) => q.join(" ")).join("L")}" class="ruta" pathLength="1" />` +
      casas.map(([x, y], i) => `<g class="${lugar.has(i) ? "va" : ""}"><rect x="${x + 2}" y="${y + 2}" width="${L - 4}" height="${L - 4}" rx="5" />${lugar.has(i) ? `<text x="${x + L / 2}" y="${y + L / 2 + 6}" text-anchor="middle">${lugar.get(i)}</text>` : ""}</g>`).join("");
    const vuelta = 7 * k + 1 > N;
    leer(`El recorrido abarca ${Math.min(N, 7 * k + 1)} de las 44 viviendas. ${k <= 3 ? "Con un intervalo corto, las entrevistas quedan en viviendas vecinas." : vuelta ? "" : "Las entrevistas quedan repartidas en la manzana."}`);
  }
  accion("otra", () => {
    let s;
    do s = Math.floor(Math.random() * N);
    while (s === inicio);
    inicio = s;
    actualizar();
  });
  f.addEventListener("input", actualizar);
  actualizar();
}

// Reparto de manzanas vecinas entre encuestadores
function equipo(f) {
  const { $, dato, salida } = partes(f);
  const M = 100,
    caja = $(".it-gridequipo");
  caja.innerHTML = "<i></i>".repeat(M);
  const cuadros = [...caja.children];
  let de = [];
  function actualizar() {
    const p = +$("#e-p").value,
      d = +$("#e-d").value;
    salida("e-p", p);
    salida("e-d", d);
    // Las que sobran se reparten de una en una, para que nadie tenga dos más que otro
    de = cuadros.map((_, i) => Math.floor((i * p) / M));
    const cuenta = Array(p).fill(0);
    de.forEach((q) => cuenta[q]++);
    cuadros.forEach((c, i) => {
      c.className = `t${de[i] % 4}`;
      c.textContent = de[i] !== de[i - 1] ? de[i] + 1 : "";
    });
    const [a, z] = [Math.min(...cuenta), Math.max(...cuenta)];
    dato("m", a === z ? a : `${a} o ${z}`);
    dato("d", Math.ceil((z * 8) / d));
  }
  const resaltar = (i) => cuadros.forEach((c, k) => c.classList.toggle("suya", i >= 0 && de[k] === de[i]));
  caja.addEventListener("pointerover", (e) => resaltar(cuadros.indexOf(e.target)));
  caja.addEventListener("pointerleave", () => resaltar(-1));
  f.addEventListener("input", actualizar);
  actualizar();
}

// Entrevistas según duración y distancia, con dos umbrales
function umbrales(f) {
  const { $, dato, salida } = partes(f);
  const r = azar(5),
    normal = () => Math.sqrt(-2 * Math.log(1 - r())) * Math.cos(2 * Math.PI * r());
  const QUIEN = ["Andrea", "Bruno", "Carla", "Diego", "Elena", "Fabio"];
  const D = [];
  // El caso de la guía: 29 cortas de una persona y 21 alejadas de otras dos
  for (let i = 0; i < 29; i++) D.push([2.3 + 2.5 * r(), 5 + 60 * r(), 1]);
  for (let i = 0; i < 21; i++) D.push([Math.max(8, 25 + 7 * normal()), 330 + 1100 * r() ** 2, i < 14 ? 3 : 4]);
  while (D.length < 498) D.push([Math.max(6, 24 + 8 * normal()), Math.min(290, 4 + 40 * Math.exp(0.9 * normal())), Math.floor(r() * 6)]);
  const lienzo = $("canvas"),
    c = lienzo.getContext("2d");
  function actualizar() {
    const t = +$("#u-t").value,
      d = +$("#u-d").value;
    salida("u-t", `${t} ${t === 1 ? "minuto" : "minutos"}`);
    salida("u-d", `${miles(d)} metros`);
    const mal = D.map(([m, x]) => m < t || x > d),
      n = mal.filter(Boolean).length;
    dato("r", n);
    dato("p", pct((n / 498) * 100, 1));
    const por = QUIEN.map((q, i) => [q, D.filter((x, k) => mal[k] && x[2] === i).length]);
    barras($(".it-barras"), por.map(([q, v]) => [q, v, v]), Math.max(30, ...por.map((x) => x[1])));
    // Dibujo
    const k = devicePixelRatio || 1,
      W = lienzo.clientWidth,
      H = lienzo.clientHeight;
    if (!W) return;
    lienzo.width = W * k;
    lienzo.height = H * k;
    c.setTransform(k, 0, 0, k, 0, 0);
    const e = getComputedStyle(f),
      [mod, tinta] = [e.getPropertyValue("--mod-h"), e.color];
    const X = (m) => 52 + (Math.min(m, 52) / 52) * (W - 66),
      Y = (x) => H - 46 - ((Math.log10(Math.max(x, 4)) - Math.log10(4)) / (Math.log10(1500) - Math.log10(4))) * (H - 80);
    c.font = `13px ${e.fontFamily}`;
    c.fillStyle = tinta;
    c.globalAlpha = 0.07;
    c.fillRect(52, 28, X(t) - 52, H - 74);
    c.fillRect(X(t), 28, W - 14 - X(t), Y(d) - 28);
    c.globalAlpha = 1;
    c.textAlign = "right";
    [10, 50, 100, 300, 1000].forEach((v) => c.fillText(miles(v), 44, Y(v) + 4));
    c.textAlign = "center";
    [0, 10, 20, 30, 40, 50].forEach((v) => c.fillText(v, X(v), H - 26));
    c.fillText("Duración en minutos", (52 + W) / 2, H - 6);
    c.textAlign = "left";
    c.fillText("Metros", 12, 19);
    D.forEach(([m, x], i) => {
      c.beginPath();
      c.arc(X(m), Y(x), mal[i] ? 5 : 3.5, 0, 7);
      c.fillStyle = mal[i] ? mod : tinta;
      c.globalAlpha = mal[i] ? 0.9 : 0.28;
      c.fill();
    });
    c.globalAlpha = 1;
    c.strokeStyle = mod;
    c.lineWidth = 2;
    c.setLineDash([6, 5]);
    c.beginPath();
    c.moveTo(X(t), 28);
    c.lineTo(X(t), H - 46);
    c.moveTo(52, Y(d));
    c.lineTo(W - 14, Y(d));
    c.stroke();
    c.setLineDash([]);
  }
  f.addEventListener("input", actualizar);
  new ResizeObserver(actualizar).observe(lienzo);
  actualizar();
}

function codigos(f) {
  const { $, leer, accion } = partes(f);
  const C = ["Ciclovías", "Estado de la pista", "Iluminación"];
  const R = [
    ["Tapar los huecos de la pista", 1, 1],
    ["Separar la ciclovía de los autos", 0, 1],
    ["Poner luces en el parque", 2, 1],
    ["Hay baches en toda la cuadra", 1],
    ["La ciclovía se corta en la avenida", 0],
    ["De noche no se ve nada", 2],
    ["Que los autos no se estacionen en la ciclovía", 0],
    ["La pista está rajada", 1],
  ];
  let v = R.map((x) => (x[2] ? x[1] : -1));
  $(".it-resp").innerHTML = R.map(([t], i) => `<li><fieldset><legend>${t}</legend>${C.map((q, k) => `<label><input type="radio" name="r-${i}" value="${k}" /><span>${q}</span></label>`).join("")}</fieldset></li>`).join("");
  function actualizar() {
    v.forEach((q, i) => f.querySelectorAll(`[name="r-${i}"]`).forEach((e) => (e.checked = +e.value === q)));
    const hay = v.filter((q) => q >= 0).length;
    barras($(".it-barras"), C.map((q, k) => {
      const n = v.filter((x) => x === k).length;
      return [q, n, hay ? `${n} (${pct((n / hay) * 100)})` : "0"];
    }), 8);
    leer(hay === R.length ? "Las ocho respuestas tienen categoría." : `${hay} de ${R.length} respuestas con categoría. ${R.length - hay === 1 ? "Falta 1" : `Faltan ${R.length - hay}`}.`);
  }
  f.addEventListener("input", (e) => {
    v[+e.target.name.slice(2)] = +e.target.value;
    actualizar();
  });
  accion("completar", () => {
    v = v.map((q, i) => (q < 0 ? R[i][1] : q));
    actualizar();
  });
  accion("cero", () => {
    v = v.map(() => -1);
    actualizar();
  });
  actualizar();
}

function pesos(f) {
  const { $, dato, salida } = partes(f);
  const G = [["18 a 29 años", 30, 52], ["30 a 59 años", 50, 34], ["60 años o más", 20, 12]];
  function actualizar() {
    const j = +$("#p-j").value;
    salida("p-j", pct(j));
    const m = [j, ((100 - j) * 5) / 7, ((100 - j) * 2) / 7];
    $("tbody").innerHTML = G.map(([g, p, u], i) => `<tr><th scope="row">${g}</th><td data-col="Muestra">${pct(m[i], 1)}</td><td data-col="Población">${pct(p)}</td><td data-col="Peso"><b>${(p / m[i]).toFixed(2)}</b></td><td data-col="Usa bicicleta">${pct(u)}</td></tr>`).join("");
    dato("s", pct(m.reduce((s, x, i) => s + (x * G[i][2]) / 100, 0), 1));
    dato("c", pct(G.reduce((s, [, p, u]) => s + (p * u) / 100, 0), 1));
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

function tablero(f) {
  const { $, dato, leer, elegido } = partes(f);
  const E = ["Muy mala", "Mala", "Regular", "Buena", "Muy buena"];
  const r = azar(21),
    D = [];
  const cual = (ps) => {
    let u = r() * ps.reduce((a, b) => a + b);
    return ps.findIndex((q) => (u -= q) < 0);
  };
  for (let i = 0; i < 320; i++) {
    const g = cual([120, 80, 74, 46]),
      b = cual([44, 32, 24]);
    D.push([g, b, cual([[10, 20, 30, 28, 12], [14, 26, 32, 20, 8], [22, 30, 26, 16, 6], [8, 18, 30, 30, 14]][g])]);
  }
  function actualizar() {
    const g = elegido("b-r"),
      b = elegido("b-b");
    const X = D.filter((x) => (g === "" || x[0] === +g) && (b === "" || x[1] === +b)),
      n = X.length;
    barras($(".it-barras"), E.map((e, k) => {
      const v = (X.filter((x) => x[2] === k).length / n) * 100;
      return [e, v, pct(v)];
    }), 50);
    dato("n", n);
    dato("m", `${(98 / Math.sqrt(n)).toFixed(1)} puntos`);
    leer(n < 30 ? "Menos de 30 casos. El tablero agrega una nota a la cifra." : "");
    f.classList.toggle("pocos", n < 30);
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

// Reglas de consistencia sobre una base pequeña
function reglas(f) {
  const { $, $$, dato, leer } = partes(f);
  const D = [
    [101, 34, 2, "Propia", 5],
    [102, 17, 1, "Propia", 3],
    [103, 45, 0, "Pública", 2],
    [104, 29, 0, "Propia", 4],
    [105, 52, 1, "", 1],
    [106, 38, 3, "Propia", 9],
    [107, 84, 1, "Pública", 2],
    [108, 26, 1, "Eléctrica", 6],
  ];
  // Cada regla devuelve las columnas que hay que señalar
  const R = [
    (d) => (d[1] < 18 || d[1] > 80 ? [1] : []),
    (d) => (d[4] < 1 || d[4] > 7 ? [4] : []),
    (d) => (d[3] === "Propia" && d[2] < 1 ? [2, 3] : []),
    (d) => (d[3] === "" ? [3] : []),
  ];
  const botones = $$("[data-r]");
  $("tbody").innerHTML = D.map((d) => `<tr>${d.map((v, i) => (i ? `<td>${v === "" ? "Sin respuesta" : v}</td>` : `<th scope="row">${v}</th>`)).join("")}</tr>`).join("");
  function actualizar() {
    let casos = 0,
      veces = 0;
    D.forEach((d, i) => {
      const mal = botones.flatMap((b, k) => (b.getAttribute("aria-pressed") === "true" && R[k](d).length ? [R[k](d)] : []));
      const col = new Set(mal.flat());
      [...$("tbody").rows[i].cells].forEach((c, k) => c.classList.toggle("mal", col.has(k)));
      casos += !!mal.length;
      veces += mal.length;
    });
    dato("c", `${casos} de ${D.length}`);
    dato("v", veces);
    leer(casos ? `${casos === 1 ? "1 caso requiere" : `${casos} casos requieren`} una decisión: mantener, corregir, vaciar o excluir.` : "Ninguna regla activa señala casos.");
  }
  botones.forEach((b) =>
    b.addEventListener("click", () => {
      b.setAttribute("aria-pressed", b.getAttribute("aria-pressed") !== "true");
      actualizar();
    }),
  );
  actualizar();
}

// Entrevistas de un día, en orden de hora, y su distancia a la manzana asignada
function jornada(f) {
  const { $, dato, leer, salida } = partes(f);
  // Una cuadra mide 100 metros y ocupa 120 unidades, con la calle incluida
  const L = 120,
    X = 20,
    Y = 0,
    M = [X + L + 12, Y + 2 * L + 12, 96, 96];
  const E = [[565, 168, 262], [610, 214, 258], [660, 236, 306], [715, 222, 350], [800, 170, 346], [860, 628, 92], [925, 158, 300], [985, 190, 252]];
  const metros = ([, x, y]) => Math.round((Math.hypot(Math.max(M[0] - x, 0, x - M[0] - M[2]), Math.max(M[1] - y, 0, y - M[1] - M[3])) / L) * 100);
  const hora = (m) => `${Math.floor(m / 60)}:${String(m % 60).padStart(2, "0")}`;
  let calles = "";
  for (let i = 0; i < 6; i++) for (let j = 0; j < 4; j++) calles += `<rect x="${X + i * L + 12}" y="${Y + j * L + 12}" width="96" height="${j === 3 ? 86 : 96}" class="${i === 1 && j === 2 ? "suya" : ""}" />`;
  function actualizar() {
    const h = +$("#j-h").value,
      van = E.filter((e) => e[0] <= h),
      u = van.at(-1);
    salida("j-h", hora(h));
    $("svg").innerHTML = `${calles}<path d="M${van.map((e) => `${e[1]} ${e[2]}`).join("L")}" class="ruta" />${van.map((e, i) => `<g class="${metros(e) > 300 ? "lejos" : ""}"><circle cx="${e[1]}" cy="${e[2]}" r="15" /><text x="${e[1]}" y="${e[2] + 6}" text-anchor="middle">${i + 1}</text></g>`).join("")}`;
    if (!van.length) $("svg .ruta").removeAttribute("d");
    dato("n", van.length);
    dato("m", van.length ? `${Math.max(...van.map(metros))} m` : "0 m");
    leer(!u ? "Todavía no hay entrevistas." : `Entrevista ${van.length}, a las ${hora(u[0])}, ${metros(u) ? `a ${metros(u)} metros de la manzana. Supera el máximo de 300 y pasa a revisión.` : "dentro de la manzana."}`);
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

// Diferencia de dos proporciones, con la prueba z de proporción conjunta
function cruce(f) {
  const { $, dato, leer, salida } = partes(f);
  const A = [0.42, 160],
    x = (p) => 60 + p * 640;
  function actualizar() {
    const B = [+$("#x-p").value / 100, +$("#x-n").value];
    salida("x-p", pct(B[0] * 100));
    salida("x-n", B[1]);
    const junta = (A[0] * A[1] + B[0] * B[1]) / (A[1] + B[1]),
      z = Math.abs(B[0] - A[0]) / Math.sqrt(junta * (1 - junta) * (1 / A[1] + 1 / B[1])),
      pocos = B[1] < 50,
      si = !pocos && z > 1.96,
      dif = Math.round(Math.abs(B[0] - A[0]) * 100);
    let g = "";
    [0, 0.25, 0.5, 0.75, 1].forEach((p) => (g += `<line x1="${x(p)}" x2="${x(p)}" y1="20" y2="270" class="eje" /><text x="${x(p)}" y="304" text-anchor="middle">${p * 100} %</text>`));
    [["Propia", ...A], ["Pública", ...B]].forEach(([t, p, n], i) => {
      const e = 1.96 * Math.sqrt((p * (1 - p)) / n),
        y = 95 + i * 115;
      g += `<g class="${i && pocos ? "pocos-c" : ""}"><text x="${x(p)}" y="${y - 24}" text-anchor="middle" class="fuerte">${t}, ${Math.round(p * 100)} %</text><path d="M${x(Math.max(0, p - e))} ${y}H${x(Math.min(1, p + e))}" class="inter" /><circle cx="${x(p)}" cy="${y}" r="11" class="punto" /></g>`;
    });
    $("svg").innerHTML = g;
    dato("d", `${dif} ${dif === 1 ? "punto" : "puntos"}`);
    dato("s", pocos ? "No se compara" : si ? "Sí" : "No");
    leer(pocos ? "El grupo tiene menos de 50 casos. El cruce lo marca y no lo compara." : si ? "La tabla señala la diferencia con una letra." : "Con estos casos, la diferencia puede deberse al azar de la muestra.");
  }
  f.addEventListener("input", actualizar);
  actualizar();
}

// Plantilla de correo que se completa con el listado
function correo(f) {
  const { $, leer, elegido } = partes(f);
  const P = [
    { nombre: "Lucía", estacion: "Parque Central", codigo: "BP-0417" },
    { nombre: "Mateo", estacion: "Malecón", codigo: "BP-0932" },
    { nombre: "", estacion: "Mercado Norte", codigo: "BP-1208" },
    { nombre: "Rosa", estacion: "Biblioteca", codigo: "BP-1641" },
  ];
  const T = ["Hola, {{nombre}}:", "Usaste la bicicleta pública en la estación {{estacion}}. Queremos conocer tu experiencia con el servicio.", "La encuesta dura ocho minutos. Este enlace es personal:", "{{enlace}}"];
  let quien = 0;
  const lista_ = $(".it-personas");
  lista_.innerHTML = P.map((p, i) => `<button type="button" data-p="${i}">${p.nombre || "Sin nombre"}<span>${p.codigo}</span></button>`).join("");
  function actualizar() {
    const p = P[quien],
      plantilla = elegido("m-v") === "p",
      D = { ...p, enlace: `encuesta.example/${p.codigo.toLowerCase()}` };
    const llenar = (t) => (plantilla || D.nombre ? t : t.replace(", {{nombre}}", "")).replace(/\{\{(\w+)\}\}/g, (m, k) => `<mark>${plantilla ? m : D[k]}</mark>`);
    $(".asunto").textContent = "Encuesta a usuarios de la bicicleta pública";
    $(".it-carta div").innerHTML = T.map((t) => `<p>${llenar(t)}</p>`).join("");
    [...lista_.children].forEach((b, i) => b.setAttribute("aria-pressed", i === quien));
    leer(plantilla ? "Los campos entre llaves se reemplazan por los datos de cada persona." : D.nombre ? `La respuesta de ${D.nombre} llegará a Monitoreo con el código ${D.codigo}.` : `Falta el nombre del contacto ${D.codigo}. El saludo queda como "Hola:".`);
  }
  lista_.addEventListener("click", (e) => {
    const b = e.target.closest("[data-p]");
    if (!b) return;
    quien = +b.dataset.p;
    actualizar();
  });
  f.addEventListener("input", actualizar);
  actualizar();
}

// Las mismas 320 personas, organizadas según la escena
function escenas(f) {
  const { $, leer, accion } = partes(f);
  const REG = [["Centro", 120], ["Norte", 80], ["Sur", 74], ["Este", 46]],
    TIPO = [["Propia", 136, 38], ["Pública", 89, 32], ["Eléctrica", 75, 17], ["Otra", 20, 8]];
  const G = [];
  TIPO.forEach(([, n, malas], t) => Array.from({ length: n }, (_, i) => G.push({ t, mala: i < malas })));
  // La región se reparte al azar, con los totales fijos
  const r = azar(8);
  const orden = G.map((_, i) => [r(), i]).sort((a, b) => a[0] - b[0]);
  let k = 0;
  REG.forEach(([, n], g) => {
    for (let i = 0; i < n; i++) G[orden[k++][1]].g = g;
  });
  const E = [
    ["Personas encuestadas", "La encuesta reunió 320 respuestas."],
    ["Región", "La región Centro reúne 120 respuestas, el 37.5 % del total."],
    ["Tipo de bicicleta", "La bicicleta propia es la más usada, con el 42.5 %."],
    ["Calificación de la ruta", "En color, quienes califican su ruta como mala o muy mala. Son 95 personas, el 29.7 %."],
  ];
  const svg = $("svg");
  svg.innerHTML = `<g class="rot"></g>${G.map(() => '<circle r="5.6" />').join("")}`;
  const puntos = [...svg.querySelectorAll("circle")];
  $(".it-guion").innerHTML = E.map(([t], i) => `<li><button type="button" data-e="${i}">${i + 1}. ${t}</button></li>`).join("");
  let e = 0;
  function actualizar() {
    const cuenta = [0, 0, 0, 0],
      grupos = e === 1 ? REG : TIPO;
    G.forEach((p, i) => {
      let x, y;
      if (!e) [x, y] = [70 + (i % 32) * 20, 110 + Math.floor(i / 32) * 24];
      else {
        const g = e === 1 ? p.g : p.t,
          n = cuenta[g]++;
        [x, y] = [34 + g * 184 + (n % 10) * 15, 350 - Math.floor(n / 10) * 15];
      }
      puntos[i].style.transform = `translate(${x}px, ${y}px)`;
      puntos[i].classList.toggle("tenue", e === 3 && !p.mala);
    });
    $(".rot").innerHTML = e ? grupos.map(([t, n, m], g) => `<text x="${28 + g * 184}" y="388" class="fuerte">${t}</text><text x="${28 + g * 184}" y="418">${pct(((e === 3 ? m / n : n / 320) * 100), 1)}</text>`).join("") : "";
    f.querySelectorAll("[data-e]").forEach((b, i) => b.setAttribute("aria-pressed", i === e));
    leer(E[e][1]);
  }
  const ir = (n) => {
    e = (n + E.length) % E.length;
    actualizar();
  };
  $(".it-guion").addEventListener("click", (v) => {
    const b = v.target.closest("[data-e]");
    if (b) ir(+b.dataset.e);
  });
  accion("ant", () => ir(e - 1));
  accion("sig", () => ir(e + 1));
  actualizar();
}

// Al verse por primera vez, cada figura se muestra sola. Se detiene en cuanto la persona la usa
const pon = (f, sel, v) => {
  const e = f.querySelector(sel);
  if (e.type === "radio") e.checked = true;
  else e.value = v;
  e.dispatchEvent(new Event("input", { bubbles: true }));
};
const marca = (nombre, v) => (f) => pon(f, `[name="${nombre}"][value="${v}"]`);
const pulsa = (sel) => (f) => f.querySelector(sel).click();
const valores = (sel, ...vs) => vs.map((v) => (f) => pon(f, sel, v));
const desliza = (sel, ...paradas) =>
  paradas.slice(1).flatMap((b, k) => Array.from({ length: 24 }, (_, i) => Object.assign((f) => pon(f, sel, i === 23 ? b : paradas[k] + ((b - paradas[k]) * (1 - Math.cos((Math.PI * (i + 1)) / 24))) / 2), { espera: i === 23 ? 700 : 40 })));
const opcion = (i, t) => (f) => [...f.querySelectorAll("ul")[i].querySelectorAll("button")].find((b) => b.textContent === t).click();
const MUESTRA = {
  mapa: ["calculo-de-muestra", "formularios", "hojas-de-ruta", "material-de-campo", "monitoreo", "procesamiento", "presentaciones"].map((m) => Object.assign(pulsa(`[data-m="${m}"]`), { espera: 2600 })),
  tamano: desliza("#t-n", 3.27, 2, 5.6, 3.27),
  semilla: valores("#s-s", 7, 512, 2026),
  cuestionario: [pulsa('[data-a="borrar"]'), marca("c-0", "Sí"), (f) => pon(f, "#c-1", 9), (f) => pon(f, "#c-1", 5), marca("c-2", "Otra"), marca("c-0", "No"), marca("c-0", "Sí")],
  yo: [marca("yo", "o"), marca("yo", "y")],
  filtro: [opcion(0, "Puno"), opcion(1, "San Román"), opcion(2, "Juliaca"), opcion(0, "Arequipa"), opcion(1, "Caylloma"), opcion(2, "Chivay")],
  pares: [pulsa('[data-a="simular"]')],
  manzanas: [pulsa('[data-a="una"]'), pulsa('[data-a="una"]'), pulsa('[data-a="muchas"]')],
  recorrido: valores("#r-k", 2, 4, 5).map((p) => Object.assign(p, { espera: 1900 })),
  equipo: desliza("#e-p", 8, 25, 8),
  umbrales: desliza("#u-t", 0, 12, 5),
  codigos: [["r-3", 1], ["r-4", 0], ["r-5", 2], ["r-6", 0], ["r-7", 1]].map((x) => marca(...x)),
  correo: [pulsa('[data-p="1"]'), pulsa('[data-p="2"]'), marca("m-v", "p"), marca("m-v", "m"), pulsa('[data-p="0"]')].map((p) => Object.assign(p, { espera: 2200 })),
  escenas: Array.from({ length: 3 }, () => (f) => f.querySelector('[data-a="sig"]').click()).map((p) => Object.assign(p, { espera: 3200 })),
  reglas: [0, 1, 2, 3].map((k) => pulsa(`[data-r="${k}"]`)).flatMap((q, k, t) => (k ? q : [(f) => t.forEach((r) => r(f)), q])),
  jornada: desliza("#j-h", 540, 1020).map((p) => Object.assign(p, { espera: 220 })),
  cruce: [...desliza("#x-n", 100, 400, 20, 100)],
  pesos: desliza("#p-j", 50, 15, 50),
  tablero: [marca("b-r", 2), marca("b-r", 3), marca("b-b", 2), marca("b-b", ""), marca("b-r", "")],
};
function mostrarSola(f) {
  const pasos = MUESTRA[f.dataset.it],
    aviso = f.querySelector("[role=status]");
  let k = 0,
    reloj;
  const parar = () => {
    clearTimeout(reloj);
    ojo.disconnect();
    aviso?.removeAttribute("aria-live");
  };
  const seguir = () => {
    if (k >= pasos.length) return parar();
    const p = pasos[k++];
    p(f);
    reloj = setTimeout(seguir, p.espera ?? 1300);
  };
  const ojo = new IntersectionObserver(
    ([e]) => {
      clearTimeout(reloj);
      if (!e.isIntersecting) return;
      aviso?.setAttribute("aria-live", "off");
      reloj = setTimeout(seguir, 900);
    },
    { rootMargin: "-35% 0px" },
  );
  ojo.observe(f);
  ["pointerdown", "keydown", "focusin"].forEach((t) => f.addEventListener(t, (e) => e.isTrusted && parar()));
}

const figuras = { mapa, tamano, semilla, cuestionario, yo, filtro, pares, manzanas, recorrido, equipo, umbrales, codigos, pesos, tablero, reglas, jornada, cruce, correo, escenas };
document.querySelectorAll("[data-it]").forEach((f) => {
  const caja = f.querySelector(".it-caja");
  if (caja) caja.hidden = false;
  figuras[f.dataset.it](f);
  if (!matchMedia("(prefers-reduced-motion: reduce)").matches) mostrarSola(f);
});
