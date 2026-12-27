// Botón que copia el código de cada bloque
export function copiar(bloques) {
  document.querySelectorAll(bloques).forEach((pre) => {
    const caja = pre.parentElement;
    const boton = document.createElement("button");
    boton.type = "button";
    boton.className = "copiar-codigo";
    boton.textContent = "Copiar";
    boton.addEventListener("click", async () => {
      try {
        await navigator.clipboard.writeText(pre.innerText.trimEnd());
        boton.textContent = "Copiado";
      } catch {
        boton.textContent = "No se pudo copiar";
      }
      setTimeout(() => (boton.textContent = "Copiar"), 2000);
    });
    caja.classList.add("con-copia");
    caja.append(boton);
  });
}
