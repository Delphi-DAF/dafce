# Línea de Comandos

**🌍 Idioma: [English](cli.md) | Español**

[← Volver a la Guía](../GUIDE.es.md)

---

| Opción | Descripción |
|--------|-------------|
| `-h, --help` | Muestra ayuda |
| `-f, --filter <expr>` | Filtra escenarios (ver [Tags y Filtrado](tags-filtering.es.md)) |
| `-t, --tags` | Lista todos los tags con conteos |
| `-q, --query <expr>` | Muestra escenarios que coinciden (sin ejecutar) |
| `-r, --reporter <spec>` | Reporter con opciones (ver [Reporters](reporters.es.md)) |
| `--pause` | Espera tecla al finalizar |
| `--dry-run` | Lista como saltados (`~`) los escenarios que ejecutaría la ejecución, sin ejecutarlos ni ejecutar ningún hook |
| `--init` | Escribe un `MiniSpec.ini` con todas las opciones, y termina |
| `--stacktrace` | Muestra stack trace completo en errores |
| `--strict-pending` | Trata specs pendientes como fallos (exit code 1) |
| `--allow-undefined` | Los steps undefined no fijan el exit code (se siguen contando e informando) |

> 💡 `--stacktrace` requiere una librería de stack traces (JclDebug, MadExcept, EurekaLog).

Un argumento que la ejecución no conoce es un error: la ejecución se para antes de ejecutar nada,
con `Error: Unknown option: --x. Use --help to see the options.` y exit code 1. Si no, una opción
mal escrita, o un filtro sin su `-f`, ejecutaría la suite entera.

### Qué fija el exit code

Una spec **fallada** y un step **undefined** lo ponen a 1; los **pendientes** no, salvo que lo pidas
con `--strict-pending`. Un step undefined es uno cuya descripción no encontró binding —una omisión no
intencional, no trabajo en curso—, así que rompe por defecto: si no, renombrar una step definition
dejaría la suite verde mientras ese step no se ejecuta.

`--allow-undefined` es para una suite que marca un step como undefined **a propósito**, que es la
única forma de comprobar que los steps siguientes se saltan. Libera el exit code y nada más: la línea
de resumen sigue contando los undefined y el reporter sigue marcándolos. Una suite que lo necesita
puede declararlo ella misma con `MiniSpec.AllowUndefined(True)`, en vez de depender de que quien la
lance pase la bandera.

## Ejemplos

```bash
# Ayuda
MiApp.exe -h

# Ejecutar solo tests unitarios
MiApp.exe -f "@unit"

# Ver qué escenarios coinciden sin ejecutar
MiApp.exe -q "@integration"

# Listar todos los tags
MiApp.exe -t

# Ejecutar con JUnit output para CI
MiApp.exe -r junit:output=results.xml

# Dashboard en tiempo real
MiApp.exe -r live:port=8080

# Múltiples reporters simultáneamente
MiApp.exe -r console -r junit:output=results.xml -r json:output=report.json
```

## Archivo de Configuración

MiniSpec lee `MiniSpec.ini` del directorio del ejecutable, si lo hay, y no lo escribe nunca: `--init` escribe uno con los valores por defecto y el resto de opciones comentadas. Todos los ejecutables de specs de ese directorio leen el mismo archivo.

Las opciones de línea de comandos **siempre tienen prioridad** sobre el archivo. Cada filtro tiene un solo sitio: el de una ejecución va en `-f`, y `base-filter` en el archivo. `base-filter` lo aplican todas las ejecuciones, y `-f` lo estrecha: con `base-filter=~@slow`, `-f "@unit"` ejecuta los escenarios `@unit` que no son `@slow`. El informe de consola nombra los filtros que aplica una ejecución, y de dónde viene el filtro base:

```text
Filter: @unit
Base filter: ~@slow (MiniSpec.ini)
```

`filter` en el archivo es un error: la ejecución se para, y dice que lo borres o que lo escribas como `base-filter`.

Ver [Reporters](reporters.es.md) para la sintaxis completa del INI.

```ini
[minispec]
reporters=console,live
base-filter=~@slow
pause=true

[reporter.live]
port=8080
```

---

[← Reporters](reporters.es.md) | [Siguiente: Ejecuciones anidadas →](nested-runs.es.md)
