# ImageWriter 2.4.0.0 — руководство и архитектура

[English version](README.md) · [Обзор репозитория](../README.md) · [Сборка](../BUILD_CONFIGURATION.md)

## Варианты приложения

| Бинарник | Права | Назначение |
|---|---|---|
| `ImageWriter.exe` | `requireAdministrator` | Стандартный GUI для локальных операций |
| `ImageWriterPro.exe` | `asInvoker` | Pro GUI, сетевые источники и клиент установленной службы |
| `ImageWriterSvc.exe` | служба `LocalSystem` | Привилегированные операции с физическими дисками и томами |

Целевая платформа — Win32, Windows 7 или новее. Запись raw-образа уничтожает прежние данные: всегда проверяйте физическое устройство и храните резервные копии.

## Установка службы ImageWriter Pro

Поместите `install.bat`, свежесобранные `ImageWriterPro.exe` и
`ImageWriterSvc.exe` рядом и запустите:

```cmd
install.bat
```

Скрипт сам запросит права администратора, выполнит защищённую установку, проверит,
что служба `ImageWriterProSvc` запущена, и создаст общесистемные ярлыки на рабочем
столе и в меню «Пуск». Для ручной установки только службы выполните от администратора:

```cmd
ImageWriterPro.exe --install
```

Установщик:

1. создаёт защищённые каталоги Win32 Program Files и `%ProgramData%\ImageWriter\Libraries\`;
2. атомарно устанавливает Pro GUI, службу и встроенные compression DLL;
3. регистрирует quoted service path и ограниченный ACL службы;
4. останавливает `ShellHWDetection` и устанавливает для неё тип запуска `Disabled`;
5. запускает `ImageWriterProSvc`.

На 64-битной Windows Win32-приложение устанавливается в
`%ProgramFiles(x86)%\ImageWriter\`, а на 32-битной — в `%ProgramFiles%\ImageWriter\`.
Запускайте созданный установщиком ярлык: служба аутентифицирует именно этот защищённый
путь клиента. Если служба недоступна, Pro-приложение прекращает запись и предлагает
установить службу; автоматического fallback на старый elevated worker нет.

Удаление:

```cmd
ImageWriterPro.exe --uninstall
```

### Shell Hardware Detection и окна форматирования

И `install.bat`, и `ImageWriterPro.exe --install` останавливают и отключают службу
Windows `ShellHWDetection`. Это подавляет реакции AutoPlay, из-за которых Windows
может показывать несколько предложений форматирования при обнаружении Linux-разделов
на съёмном носителе.

Изменение применяется ко всей системе, сохраняется после перезагрузки и одновременно
отключает обычное обнаружение носителей AutoPlay/AutoRun для других устройств и
пользователей. Удаление ImageWriter Pro не восстанавливает прежний тип запуска:
установщик не знает, был ли он до установки Automatic, Manual или уже Disabled.

Чтобы вручную вернуть обычный автоматический запуск, выполните в командной строке
с правами администратора:

```cmd
sc.exe config ShellHWDetection start= auto
sc.exe start ShellHWDetection
```

Если до установки на компьютере намеренно использовался другой тип запуска,
восстановите именно его.

## Архитектура безопасности

```text
ImageWriterPro.exe (medium integrity, защищённый путь Program Files)
        │ аутентифицированный Named Pipe
        ▼
ImageWriterSvc.exe (LocalSystem, Session 0)
        │ серверная проверка целевого диска
        ▼
подтверждённый removable/USB-диск (никогда не системный диск Windows)
```

Pipe использует ACL уровня medium integrity. До обработки команд сервер получает PID клиента и абсолютный путь executable. IPC-кадры ограничены 8 МиБ и проверяются до выделения памяти; `READBLOCK` ограничен диапазоном 512 байт–4 МиБ.

В persistent-протоколе используются `ipcCommand`, `ipcResponse` и `ipcData`. Последовательность записи:

1. `OPENDEVICE|<PhysicalDriveN>` → `ipcResponse OK`;
2. для каждого блока: `WRITEDATA` → `READY`, затем один `ipcData` → `OK:<bytes>`;
3. `CLOSEDEVICE` → `ipcResponse OK`.

Типа `ipcControl` нет, а размер блока не зафиксирован на 4 КиБ.

## Работа в GUI

1. Выберите образ или входное устройство.
2. Выберите цель и проверьте модель, объём и диагностическую информацию.
3. При необходимости настройте block/count/seek/skip.
4. Подтвердите разрушительную операцию.
5. Проверьте лог и итоговый статус.

Проект поддерживает raw-образы, архивные входные/выходные пути, анализ MBR/GPT,
диагностику устройств, сетевые источники в Pro, прогресс, темы и сохранение настроек.
Стандартный GUI с повышенными правами может выполнять raw SMART-проверки. Обычно
неповышенный Pro GUI сейчас использует WMI-классификацию состояния; служба предоставляет
привилегированную информацию о диске и разделах, но не передаёт SMART-данные.
Конкретный формат может требовать соответствующую встроенную DLL или внешний 7-Zip.

## Состояние CLI

CLI содержит команды `--list`, `--read`, `--write`, `--verify`, `--help` и `--version`. В версии 2.4.0.0 стабильными интерфейсами автоматизации следует считать только list/help/version.

Известные дефекты:

- запись требует `--force`, но post-write `--verify` не даёт достоверной гарантии;
- `--verify` конфликтует как команда и предполагаемый флаг записи;
- read hashing сейчас возвращает `placeholder_hash`;
- создание GZIP/ZIP через CLI не готово для надёжного использования.

Не используйте эти пути для резервного копирования или CI-проверки целостности. Подробности есть в `CHANGELOG.md` и датированных audit reports.

Безопасные информационные команды:

```cmd
ImageWriter.exe --cli --version
ImageWriter.exe --cli --help
ImageWriter.exe --cli --list
```

## Сборка

Используйте Delphi 12 Athens и инициализируйте HtmlViewer submodule:

```cmd
git submodule update --init --recursive
```

В IDE последовательно соберите `ImageWriter.dproj`, `ImageWriterPro.dproj`, затем `ImageWriterSvc.dproj`. Поддерживаемого `build.bat` в репозитории нет. Детали: [BUILD_CONFIGURATION.md](../BUILD_CONFIGURATION.md).

## Структура проекта

```text
ImageWriter/
├── install.bat                   # Полная установка Pro с повышением прав
├── ImageWriter.dpr/.dproj       # Стандартный GUI
├── ImageWriterPro.dpr/.dproj    # Pro GUI
├── ImageWriterSvc.dpr/.dproj    # Windows-служба
├── src/
│   ├── MainForm.pas/.dfm        # Общий VCL UI
│   ├── IPCPipe.pas              # Named Pipe и аутентификация клиента
│   ├── ServiceIPC.pas           # Клиент службы
│   ├── WorkerCommands.pas       # Привилегированные команды и policy
│   ├── SecurityUtils.pas        # Защищённые каталоги и ACL
│   ├── *Stream.pas              # Реализации архивных потоков
│   ├── managers/                # 16 модулей бизнес-логики
│   └── studio/                  # Hash/RNG/helper-модули
├── resources/                   # Иконки, manifests, RC и собранные RES
├── lib/HtmlViewer/              # Обязательный Git submodule
├── tests/                       # Исходники DUnit и PowerShell-тестов
├── docs/                        # Актуальные руководства и заметки
├── reports/                     # Датированные снимки аудитов
└── .github/workflows/           # Структурные проверки, не Delphi build pipeline
```

`TUnixBinFile` реализован внутри `src/BinFile.pas`; отдельных `UnixBinFile.pas` и `DiskIO.pas` нет. Регистр имён в дереве важен для инструментов, хотя Windows регистронезависима.

## Тесты и CI

В репозитории есть исходники тестов, но полный DUnit runner сейчас не компилируется: в `IPCIntegrationTests.pas` после первого `end.` находится устаревший второй unit. Публичные workflows не компилируют Delphi и не запускают продуктовые тесты. Смотрите [tests/README.md](../tests/README.md) и указывайте только реально выполненные проверки.

## Каталоги настроек и данных

- пользовательские настройки: `%LOCALAPPDATA%\ImageWriter\ImageWriter.ini`;
- журналы приложения: `%LOCALAPPDATA%\ImageWriter\Logs\`;
- защищённые compression DLL: `%ProgramData%\ImageWriter\Libraries\`;
- защищённая установка Pro GUI/службы: `%ProgramFiles(x86)%\ImageWriter\` на
  64-битной Windows, `%ProgramFiles%\ImageWriter\` на 32-битной Windows.

Настройки являются данными, а не executable-кодом. DLL намеренно не загружаются из пользовательского профиля.

## Дополнительная документация

- [Политика безопасности](../SECURITY.md)
- [Диагностика накопителей](DEVICE_HEALTH_FEATURES.md)
- [Вклад в проект](../CONTRIBUTING.md)
- [История релизов](../CHANGELOG.md)
- [Аудиты безопасности и документации](../reports/)
