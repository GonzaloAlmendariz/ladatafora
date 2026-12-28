# La Datáfora

Web de Gonzalo Almendariz Villanueva: https://gonzaloalmendariz.github.io/ladatafora/

GitHub Pages publica la carpeta `docs/` de la rama `main`. Son páginas HTML que se editan directamente, sin compilación.

| Archivo | Contenido |
| --- | --- |
| `docs/index.html` | Inicio |
| `docs/proyectos.html` | Prosecnur, ArtTracker, FlowTracker, IncoreR y la Datáfora Interactiva |
| `docs/proyectos.css`, `docs/proyectos.js` y `docs/img/relacion` | Barra de proyectos, libro y conceptos en común de esa página |
| `docs/libro.html` | Presentación del libro, que se publica desde su propio repositorio, `rparaelanalisisdedatos` |
| `docs/cv.html` y `docs/perfil.css` | Perfil y sus estilos propios |
| `docs/incorer.html` y `docs/manual-incorer.html` | Paquete IncoreR y su manual |
| `docs/paquete.css` | Estilos propios de la página del paquete |
| `docs/incorer-web.html` | IncoreR Web, una página con los datos incluidos que genera `incorer::explorar_incore()` |
| `docs/guia-prosecnur.html` | Guía de la aplicación Prosecnur, con sus estilos en `guia.css` y sus capturas en `img/guia/` |
| `docs/prosecnur.html` | Dirección anterior, que lleva a `proyectos.html#prosecnur` |
| `docs/web.css` y `docs/web.js` | Estilos, videos, pestañas y recorrido por los módulos |
| `docs/escenas.js` | Escenas animadas de los módulos de Prosecnur |
| `docs/manual.css` y `docs/manual.js` | Texto e índice de los manuales |
| `docs/img` y `docs/video` | Fotos, ilustraciones de Flor (Rafaela Prado), capturas y videos |
| `docs/letras` | Tipografías Literata, Inter y JetBrains Mono, con sus licencias |

El encabezado y el pie de página se repiten en cada archivo HTML. Un cambio en el menú se hace en todos.

Para ver la web en la computadora:

```bash
cd docs
python3 -m http.server 8765
```

Luego se abre http://localhost:8765/

Los colores están al inicio de `docs/web.css` y son los de la segunda edición del libro.

El repositorio es público. No se deben subir bases con datos personales. Las capturas y los videos de Prosecnur, ArtTracker y FlowTracker usan datos ficticios. IncoreR usa la base abierta del INCORE, del Instituto Peruano de Economía, que no admite usos comerciales sin autorización.
