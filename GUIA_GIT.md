# Guía rápida de Git y GitHub

- **Git**: programa en tu computadora que guarda versiones del proyecto (cada *commit* es una foto con fecha y autor).
- **GitHub**: sitio web donde se publica ese repositorio para compartirlo, trabajar en grupo y que el docente lo revise.

## Publicar (con GitHub Desktop, sin comandos)
1. Crear cuenta en github.com e instalar Git y GitHub Desktop.
2. Descomprimir el ZIP (la carpeta oculta `.git` guarda el historial: no la borres).
3. GitHub Desktop > File > Add local repository > elegir `informalidad-cusco`.
4. Publish repository > dejarlo privado.
5. En github.com > Settings > Collaborators: invitar a las compañeras y al docente.

## Cada vez que cambies algo
GitHub Desktop: escribir un resumen > **Commit** > **Push origin**.
Antes de trabajar: **Fetch / Pull origin**, para traer los cambios del grupo.

## Con comandos (alternativa)
    git config --global user.name "Tu Nombre"
    git config --global user.email "tu-correo"
    git add .
    git commit -m "Agrega microdatos EPEN y actualiza reporte"
    git remote add origin https://github.com/TU_USUARIO/informalidad-cusco.git   # solo una vez
    git push -u origin main
