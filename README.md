# La Datáfora

Web de Gonzalo Almendariz Villanueva: https://gonzaloalmendariz.github.io/ladatafora/

GitHub Pages publica la carpeta `docs/` de la rama `main`. Son páginas HTML que se editan directamente, sin compilación.

| Archivo | Contenido |
| --- | --- |
| `docs/index.html` | Inicio |
| `docs/cv.html` | Perfil |
| `docs/libro.html` | Presentación del libro, que se publica desde su propio repositorio, `rparaelanalisisdedatos` |
| `docs/incorer.html` y `docs/manual-incorer.html` | Paquete IncoreR y su manual |
| `docs/prosecnur.html` y `docs/guia-prosecnur.html` | Paquete Prosecnur y su guía |
| `docs/shared.css` y `docs/shared.js` | Estilos, menú, pie de página e índice de los manuales |
| `docs/img` | Portada, contraportada, ilustraciones de Flor (Rafaela Prado) y capturas |
| `docs/letras` | Tipografías Literata, Inter y JetBrains Mono, con sus licencias |

Para ver la web en la computadora:

```bash
cd docs
python3 -m http.server 8765
```

Luego se abre http://localhost:8765/

Los colores están al inicio de `docs/shared.css` y son los de la segunda edición del libro.

El repositorio es público. No se deben subir bases con datos personales. Los ejemplos usan datos simulados.
