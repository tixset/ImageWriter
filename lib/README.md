# HtmlViewer dependency

`lib/` contains only the HtmlViewer source dependency. Compression DLL payloads
belong to `resources/` and are documented in
[resources/README.md](../resources/README.md).

## Source and download

Upstream repository: [BerndGabriel/HtmlViewer](https://github.com/BerndGabriel/HtmlViewer)

`lib/HtmlViewer` is a Git submodule required by `ImageWriter.dproj` and
`ImageWriterPro.dproj`. The parent repository records the exact revision to use;
do not replace it with an arbitrary current upstream revision.

The recommended way to obtain the complete project is:

```cmd
git clone --recurse-submodules https://github.com/tixset/ImageWriter.git
cd ImageWriter
```

For an existing clone, initialize or repair the dependency with:

```cmd
git submodule sync --recursive
git submodule update --init --recursive
```

GitHub-generated ZIP archives do not contain submodule contents. If the project was
downloaded as a ZIP, obtain a Git clone using the commands above instead of copying
an unrelated HtmlViewer release into `lib/HtmlViewer`.

Verify the checkout before building:

```cmd
git submodule status
if exist lib\HtmlViewer\source\htmlview.pas echo HtmlViewer is ready
```

The expected entry unit is `lib/HtmlViewer/source/htmlview.pas`.

## Optional Delphi IDE package

For optional IDE component installation under Delphi 12, run
`lib\HtmlViewer\install_delphi12.ps1`. The helper derives the package and source
directories from its own location and uses the current user's RAD Studio 23.0
registry settings; no repository-specific absolute path is required.
