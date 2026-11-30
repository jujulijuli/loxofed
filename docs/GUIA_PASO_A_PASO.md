# LOXO-MULTIPAP · Guía paso a paso para ejecutar `loxofed` en tu centro

**Para quién es:** personas del equipo de datos o de informática de cada comunidad, **sin necesidad de saber qué es Docker**. Si sabes abrir un programa, copiar ficheros y pegar un comando, puedes hacerlo.

**Cuánto tiempo lleva:** la primera vez, entre 1 y 2 horas (casi todo es instalar Docker y preparar la carpeta). Cada ejecución posterior son unos 10–40 minutos de máquina trabajando sola.

**Versión de esta guía:** loxofed 0.7.7.

---

## 0. Qué vas a hacer, en una frase

Vas a **instalar un programa (Docker)**, **cargar una imagen** que te hemos enviado (es el programa de análisis, ya preparado) y **ejecutar dos o tres órdenes** sobre tus ficheros `pacientes.csv` y `enfermedades.csv`. El resultado son unas **tablas resumidas** que nos envías.

### Qué sale de tu equipo y qué no

- **No sale ningún dato individual.** El programa se ejecuta dentro de un «contenedor» **sin conexión a internet** y con tus ficheros en **solo lectura**.
- **Lo que nos envías** son únicamente las carpetas `round1` y, más adelante, `round2`: tablas con recuentos y estimaciones agregadas. Los recuentos de menos de 10 personas se ocultan automáticamente.
- Antes de enviar, puedes abrir esas carpetas y comprobar que solo hay ficheros `.csv` y un `manifest.json`.

### Lista de comprobación rápida

| ✔ | Qué necesitas |
|---|---|
| ☐ | Un ordenador con **Windows 10/11 (64 bits)** o **Mac**, con **16 GB de RAM** o más y **40 GB libres** en disco |
| ☐ | Permisos de **administrador** para instalar programas |
| ☐ | Los ficheros `pacientes.csv` y `enfermedades.csv` del modelo común de datos |
| ☐ | Lo que te hemos enviado: `loxofed_0.7.7_image.tar.gz`, su `.md5`, `config_<tu_sitio>.yml` y `run_site.sh` |
| ☐ | Una persona de contacto del equipo LOXO (Julián Librero) por si algo falla |

---

## 1. Antes de empezar: ¿qué ordenador usar?

- **Windows:** funciona con *Docker Desktop* y *WSL2* (una función de Windows que permite ejecutar Linux dentro de Windows). Esta guía explica cómo activarlo.
- **Mac:** funciona con *Docker Desktop*. En los Mac con chip Apple (M1, M2, M3…) irá algo más lento porque la imagen está preparada para procesadores Intel; es normal.
- **Memoria (importante):** el análisis necesita memoria. Con **16 GB de RAM** en el equipo funciona si se limita el uso de la cohorte (ver apartado 5). Con 32 GB o más no hace falta limitar nada.
- **Tiempo:** el equipo debe estar **encendido, sin suspenderse y conectado a la corriente** mientras se ejecuta una ronda.

---

## 2. Instalar Docker (una sola vez)

### 2.1 En Windows

1. **Activa WSL2.** Abre el menú Inicio, escribe `PowerShell`, haz clic derecho sobre *Windows PowerShell* y elige **Ejecutar como administrador**. Escribe:

   ```
   wsl --install
   ```

   Pulsa Enter. Cuando termine, **reinicia el ordenador**. Al volver a entrar se abrirá una ventana negra de *Ubuntu* que te pedirá un **nombre de usuario** y una **contraseña** (inventa los que quieras, apúntalos; al escribir la contraseña no se ve nada, es normal).

2. **Instala Docker Desktop.** Descárgalo de la página oficial de Docker («Docker Desktop for Windows») y ejecuta el instalador con las opciones por defecto (deja marcada la casilla *Use WSL 2*). Al terminar, **abre Docker Desktop**, acepta las condiciones (si tu centro no permite la versión gratuita, consulta con tu informático) y espera a que en la esquina inferior izquierda aparezca **«Engine running»**.

3. **Conecta Docker con Ubuntu.** En Docker Desktop abre *Settings* (rueda dentada) → *Resources* → *WSL integration* y activa el interruptor de **Ubuntu**. Pulsa *Apply & restart*.

4. **Comprueba que funciona.** Abre la aplicación **Ubuntu** (menú Inicio → Ubuntu) y escribe:

   ```
   docker --version
   ```

   Debe responder algo como `Docker version 27...`. Si dice «command not found», repite el paso 3.

> **A partir de aquí, todos los comandos se escriben en la ventana de Ubuntu**, no en PowerShell ni en el Símbolo del sistema.

### 2.2 En Mac

1. Descarga **Docker Desktop for Mac** (elige la versión de tu chip: *Apple* o *Intel*; en el menú  → *Acerca de este Mac* ves cuál tienes) e instálalo arrastrándolo a *Aplicaciones*.
2. Ábrelo y espera a que diga **«Engine running»**.
3. Abre la aplicación **Terminal** y escribe `docker --version` para comprobarlo. Todos los comandos siguientes se escriben en la Terminal.

---

## 3. Limitar la memoria que usa Docker (solo Windows, una sola vez)

Por defecto Windows deja que Linux (WSL2) use hasta la mitad de la RAM. Conviene fijarlo.

1. Abre el **Bloc de notas**. Escribe estas líneas (cambia los números según tu RAM, ver tabla):

   ```
   [wsl2]
   memory=10GB
   processors=4
   swap=6GB
   ```

2. Guárdalo con el nombre **`.wslconfig`** (con el punto delante, **sin** `.txt`) en tu carpeta de usuario: `C:\Users\TU_USUARIO\`. Truco: en «Guardar como», elige *Tipo: Todos los archivos* y escribe `".wslconfig"` entre comillas.
3. Abre PowerShell y escribe `wsl --shutdown`. Después vuelve a abrir Docker Desktop.

| RAM del equipo | `memory=` | `swap=` |
|---|---|---|
| 16 GB | 10GB | 6GB |
| 32 GB | 24GB | 8GB |
| 64 GB o más | 48GB | 8GB |

`processors` es el número de núcleos que puede usar; pon la mitad o dos tercios de los que tenga tu equipo.

---

## 4. Preparar la carpeta de trabajo (una sola vez)

La idea es tener **una carpeta con todo dentro**. Así el programa encuentra las cosas solo y no hay que escribir rutas largas.

### 4.1 Estructura

```
loxofed_trabajo/
├── run_site.sh              ← el programa que lanza todo (te lo hemos enviado)
├── config.yml               ← tu configuración (te hemos enviado config_<sitio>.yml; renómbralo a config.yml)
├── loxofed_0.7.7_image.tar.gz   ← la imagen (solo se usa una vez, para cargarla)
├── datos/
│   ├── pacientes.csv
│   └── enfermedades.csv
└── consenso/                ← (vacía por ahora; la usarás en la ronda 2)
```

Los nombres `pacientes.csv` y `enfermedades.csv` deben ser **exactamente esos**.

### 4.2 Dónde crear la carpeta

- **Mac:** donde quieras, por ejemplo en `Documentos`.
- **Windows:** lo más rápido y fiable es crearla **dentro de Ubuntu**. En el Explorador de archivos, escribe en la barra de direcciones `\\wsl$\Ubuntu\home\TU_USUARIO` (con el usuario que creaste en el paso 2.1) y crea ahí la carpeta `loxofed_trabajo`. Copia dentro, arrastrando, los ficheros indicados.
  *(También funciona usar una carpeta normal de Windows como `C:\Users\...\loxofed_trabajo`, pero entonces en Ubuntu la ruta es `/mnt/c/Users/.../loxofed_trabajo` y todo va bastante más lento.)*

### 4.3 Situarte en la carpeta desde la ventana de comandos

En Ubuntu (o la Terminal del Mac) escribe, cambiando la ruta por la tuya:

```
cd ~/loxofed_trabajo
ls
```

Debes ver `config.yml`, `datos`, `run_site.sh`… Si no los ves, no estás en la carpeta correcta.

> **Si dice «bad interpreter» o «\r» al ejecutar `run_site.sh`:** el fichero se guardó con finales de línea de Windows. Corrígelo una vez con
> `sed -i 's/\r$//' run_site.sh` y vuelve a intentarlo.
> Y si dice «Permission denied»: `chmod +x run_site.sh`.

---

## 5. Cargar la imagen (una sola vez por versión)

1. **Comprueba que el fichero no se ha corrompido.** Compara este número con el que está en el fichero `.md5` que te enviamos:

   ```
   md5sum loxofed_0.7.7_image.tar.gz
   ```

   (En Mac: `md5 loxofed_0.7.7_image.tar.gz`.) Si no coinciden, vuelve a descargarlo.

2. **Cárgala en Docker** (tarda 1–3 minutos):

   ```
   gunzip -c loxofed_0.7.7_image.tar.gz | docker load
   ```

   Al final debe poner `Loaded image: loxofed:0.7.7`.

3. **Comprueba que todo está listo:**

   ```
   ./run_site.sh comprobar
   ```

   Deben salir líneas con `OK`. Si sale un `ERROR`, el mensaje te dice qué falta.

---

## 6. Editar `config.yml` (normalmente no hay que tocar casi nada)

Ábrelo con un editor de texto sencillo (Bloc de notas, Notepad++, VS Code). **No uses Word.** Lo que sí puedes necesitar cambiar:

| Línea | Qué es | Cuándo cambiarla |
|---|---|---|
| `site_id:` | Siglas de tu comunidad (p. ej. `ARA`) | Ya viene puesta |
| `cdm: cols:` | Nombres de las columnas de tus ficheros | Solo si tus columnas se llaman distinto a las del modelo común |
| `cohort: sample_n:` | Tope de personas a analizar | Ver abajo |
| `cdm: sex_map:` | Cómo está escrito el sexo (`H`/`M`) | Solo si el QC dice «sexo sin mapear» |

**Sobre `sample_n` (memoria):**

- `sample_n: ~` significa «analizar a todas las personas». Es lo ideal si tu equipo tiene memoria de sobra (32 GB o más).
- Si tu equipo tiene **16 GB** o si la ronda 2 se interrumpe por falta de memoria, pon un número, por ejemplo `sample_n: 50000`. El programa analiza una muestra aleatoria de ese tamaño y corrige las cifras por el muestreo. **Se pierde algo de precisión, pero no validez.**
- No cambies nada más del fichero (sobre todo la parte `cohort`, `model` y `structure`): tiene que ser igual en todos los centros.

> En el fichero, los espacios del principio de cada línea importan. No cambies la sangría y no uses tabuladores.

---

## 7. Paso 1: control de calidad (5 minutos)

```
./run_site.sh qc
```

Se muestra una tabla. Cada fila tiene una marca:

- **OK**: correcto.
- **WARN**: aviso que conviene mirar; no impide seguir.
- **ERROR**: hay que arreglarlo antes de continuar.

También se te mostrarán dos cosas nuevas en esta versión:

1. **Categorías del catálogo a revisar.** Verás una lista de enfermedades que faltan o tienen una frecuencia muy distinta a la esperada. **Es la comprobación más importante**: suele indicar que algún código de tu fuente de datos no se ha convertido a una de las 60 categorías del catálogo.
2. **Etiquetas que no están en el catálogo**, con una sugerencia («¿querías decir `DIABETES`?»).

Los resultados completos quedan en `salida/qc.csv` y `salida/qc_catalogo.csv`.

### Qué hacer con los avisos más habituales

| Mensaje | Qué significa | Qué hacer |
|---|---|---|
| `sexo_sin_mapear` > 0 | Hay valores de sexo distintos de `H` o `M` | Revisa la columna o añade el valor en `sex_map` del `config.yml` |
| `codigos_del_catalogo_ausentes` | Tu fichero no contiene alguna de las 60 categorías | **Avísanos antes de seguir.** Normalmente hay un mapeo incompleto en la extracción; hay que corregirlo y volver a extraer |
| Categoría `AUSENTE` o `SIN_CASOS_BASAL` | Ninguna persona tiene esa enfermedad | Igual que arriba. Si de verdad no existe (p. ej. anomalías cromosómicas en una comunidad pequeña), dínoslo |
| Categoría `MUY_BAJA` | Frecuencia muy por debajo de la de referencia | Puede ser real (otra fuente de datos) o falta de cobertura; **comenta con nosotros qué fuentes incluye tu extracción** |
| `filas_con_codigo_fuera_de_catalogo` > 0 | Hay etiquetas de enfermedad con otro nombre | Mira `salida/qc_codigos_desconocidos.csv`: sugiere la categoría correcta |
| `dx_posterior_al_exitus` > 0 | Hay diagnósticos con fecha posterior a la muerte | Es un aviso de calidad de datos; no impide seguir. Anota cuántos son |
| `ERROR` en cualquier fila | Hay un problema que impide analizar | Lee el mensaje; si no lo entiendes, envíanos la tabla |

**Si el QC da ERROR o muestra categorías ausentes, no sigas a la ronda 1 sin hablar antes con nosotros.**

---

## 8. Paso 2: ronda 1 (10–40 minutos)

```
./run_site.sh round1
```

- Verás mensajes con la hora. La parte más larga dice `aprendiendo estructura`. **No cierres la ventana ni apagues el equipo.**
- Al terminar aparece: *«Ronda 1 completa»*.
- Se crea la carpeta `salida/round1`.

### Qué enviarnos

1. Abre la carpeta `salida` y busca **`round1`**.
2. **Comprímela** en un `.zip` (Windows: clic derecho → *Enviar a → Carpeta comprimida*; Mac: clic derecho → *Comprimir*). En Ubuntu, la carpeta de `\\wsl$\Ubuntu\home\...` se abre desde el Explorador y se comprime igual.
3. Envía **solo ese `.zip`**. El `.zip` debe pesar unos cientos de KB; si pesa 0 o muy pocos bytes, algo ha ido mal (ha ocurrido alguna vez al comprimir mientras la carpeta se copiaba): vuelve a comprimir.
4. Dentro encontrarás, entre otros, `qc.csv` y `qc_catalogo.csv`. Los revisaremos juntos.

---

## 9. Paso 3: ronda 2 (después de que te enviemos la carpeta `consenso`)

El equipo central combina las rondas 1 de todos los centros y te devuelve una carpeta llamada **`consenso`**.

1. Copia esa carpeta dentro de `loxofed_trabajo`, de modo que quede `loxofed_trabajo/consenso/` (con `manifest.json` y otros ficheros dentro).
2. Ejecuta:

   ```
   ./run_site.sh round2
   ```

3. Al terminar se crean `salida/round2` y **`salida/informe_local.html`**. Ábrelo con el navegador: es el informe de tu centro (incluye una explicación de cada gráfico).
4. Comprime y envía **solo la carpeta `round2`**. El `informe_local.html` es para ti; puedes compartirlo si quieres, pero no es imprescindible.

> **Si se interrumpe por falta de memoria** (mensaje `Killed`, o el código `137`): abre `config.yml`, pon `sample_n: 50000` (o menos) y repite `./run_site.sh round2`. No hace falta repetir la ronda 1.

---

## 10. Si algo falla

| Síntoma | Causa probable | Qué hacer |
|---|---|---|
| `Docker esta instalado pero no esta en marcha` | Docker Desktop está cerrado | Ábrelo y espera a *Engine running* |
| `command not found: docker` (Windows) | Falta activar la integración con Ubuntu | Apartado 2.1, paso 3 |
| `La imagen loxofed:0.7.7 no esta cargada` | No se hizo `docker load` | Apartado 5 |
| `Falta datos/pacientes.csv` | Nombre o carpeta incorrectos | Apartado 4.1; el nombre debe ser exacto |
| `bad interpreter` / `\r` | Finales de línea de Windows | `sed -i 's/\r$//' run_site.sh` |
| `Permission denied` | El fichero no es ejecutable | `chmod +x run_site.sh` |
| `Killed` / código `137` | Memoria insuficiente | Apartado 3 (más RAM a WSL) y/o `sample_n` (apartado 6) |
| `La configuracion local no coincide (huella distinta)` | Se modificó alguna parte común del `config.yml` | Vuelve a usar el `config.yml` original que te enviamos |
| `Versiones del paquete distintas` | Hay centros con versiones diferentes | Usa exactamente la versión que te indicamos |
| Muy lento en Mac con chip Apple | La imagen es para Intel | Es normal; en *Docker Desktop → Settings* activa la emulación Rosetta si está disponible |
| Cualquier otro error | — | **Copia el texto completo de la ventana (o haz una captura) y envíanoslo.** Nunca incluyas datos de pacientes |

---

## 11. Glosario mínimo

- **Docker / contenedor:** un «programa dentro de una caja» que se ejecuta igual en cualquier ordenador. La caja no tiene internet, así que nada sale de tu equipo.
- **Imagen:** el fichero `.tar.gz` que contiene el programa ya preparado. Se carga una vez con `docker load`.
- **WSL2 / Ubuntu:** la parte de Windows que permite ejecutar Linux. Solo la usas como ventana para escribir comandos.
- **Ronda 1 y ronda 2:** en la 1 se calcula la estructura de las relaciones entre enfermedades y los descriptivos; en la 2, con la estructura acordada entre todos los centros, se estiman los efectos. Entre una y otra, el nodo central combina los resultados.
- **QC:** control de calidad de los ficheros de entrada.
- **Catálogo:** las 60 categorías de enfermedad crónica del proyecto. Cada diagnóstico de tu fichero debe llevar el nombre exacto de una de ellas.

---

**Contacto:** la persona del equipo LOXO que te envió estos ficheros (Julián Librero, Navarrabiomed).
