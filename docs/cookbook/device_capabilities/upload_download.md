---
outline: [2, 4]
samples:
  - z2ui5_cl_smp_app_074
  - z2ui5_cl_smp_app_186
  - z2ui5_cl_smp_app_517
description: Upload a file into a bound attribute as a base64 data URL with the FileUploader control, and send one to the browser with the download_b64_file frontend action. With the properties, the limits and the types the download refuses.
---
# Upload, Download

Upload a file into a bound attribute, or let the browser save one that ABAP created. Both travel base64-encoded in the roundtrip.

## Upload

The custom control `z2ui5:FileUploader` wraps `sap.ui.unified.FileUploader` with an *Upload* button next to it. The browser reads the chosen file as a base64 data URL (`data:<mime>;base64,…`) into `value` and its name into `path`, then fires `upload`:

```abap
CLASS zcl_sample_upload DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.
    DATA mv_path  TYPE string.
    DATA mv_value TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_upload IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`       v = `sap.m`
              )->a( n = `xmlns:mvc`   v = `sap.ui.core.mvc`
              )->a( n = `xmlns:z2ui5` v = `z2ui5.cc`

              )->ele( `Page`
                  )->tag( n = `FileUploader` ns = `z2ui5`
                      )->a( n = `value`       v = client->_bind( mv_value )
                      )->a( n = `path`        v = client->_bind( mv_path )
                      )->a( n = `placeholder` v = `filepath here...`
                      )->a( n = `upload`      v = client->_event( `UPLOAD` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `UPLOAD` ).
      "process mv_value and mv_path here...
      client->message_box_display( `file uploaded` ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

To get the binary file in the `UPLOAD` branch, take the part after the comma of the data URL and decode it:

```abap
DATA(lv_base64) = substring_after( val = mv_value sub = `,` ).
DATA(lv_xstring) = cl_web_http_utility=>decode_x_base64( lv_base64 ).
CLEAR mv_value.
```

The whole file travels in the roundtrip: limit it with `maximumFileSize`. The `CLEAR` keeps the processed file out of the [app draft](/get_started/glossary). The field still shows the name of the uploaded file; call `view_display( )` after the upload to empty it.

### Properties and Events

| Property | |
|---|---|
| `value` | the file as a base64 data URL, written by the control |
| `path` | the file name. With `multiple`, the names of all picked files, each in quotes and separated by blanks |
| `fileType` | the extensions the picker accepts, comma-separated (`xlsx,csv`); empty accepts everything |
| `placeholder` | the text in the empty path field |
| `buttonText` | the text of the browse button |
| `icon`, `iconOnly`, `buttonOnly` | the look of the browse button, as on `sap.ui.unified.FileUploader`; default icon `sap-icon://browse-folder` |
| `uploadButtonText` | the text of the *Upload* button, default `Upload` |
| `style` | the button type of the browse button (`Emphasized`, `Transparent`, …) |
| `checkDirectUpload` | `true` sends the file right after it was picked and renders no *Upload* button |
| `multiple` | `true` lets the user pick several files; each one arrives in its own `upload` event, in order, without its own name. To get the name with each file, use the [`UploadSet`](#several-files-uploadset) |
| `maximumFileSize` | the largest file that is read, in megabytes; `0`, the default, reads every file |
| `enabled`, `visible`, `tooltip` | as on any control |

The control has three events:

- `upload`: the file arrives.
- `typeMissmatch`, spelled as on `sap.ui.unified.FileUploader`: fires for a picked file that `fileType` does not accept, with the parameters `fileName`, `fileType` and `mimeType`.
- `fileSizeExceed`: fires for a picked file over `maximumFileSize`, with the parameters `fileName` and `fileSize` (in megabytes).

A refused file is not read, and the user sees no message: bind both events and show one, with the file name from ``client->_event( val = `TOO_LARGE` arg = `${$parameters>/fileName}` )``. With `multiple`, one refused file discards the whole selection, and only the first refused file is reported.

There is no `change` event. To react to the pick itself, set `checkDirectUpload`.

### Several Files: `UploadSet`

`sap.m.upload.UploadSet` takes several files and drag and drop, but posts them to an upload endpoint. The invisible control `z2ui5:UploadSetExt` next to it reads each added file into bound properties instead:

```abap
page->tag( n = `UploadSetExt` ns = `z2ui5`
    )->a( n = `uploadSetId`     v = `uploadSet`
    )->a( n = `fileName`        v = client->_bind( file_name )
    )->a( n = `fileData`        v = client->_bind( file_data )
    )->a( n = `mediaType`       v = client->_bind( file_type )
    )->a( n = `fileSize`        v = client->_bind( file_size )
    )->a( n = `removedFileName` v = client->_bind( removed )
    )->a( n = `change`          v = client->_event( `FILE_ADDED` )
    )->a( n = `remove`          v = client->_event( `FILE_REMOVED` ) ).

page->ele( n = `UploadSet` ns = `upload`
    )->a( n = `id`            v = `uploadSet`
    )->a( n = `instantUpload` b = abap_false ).
```

- `page` is the `Page` element of the view, which declares `xmlns:upload="sap.m.upload"` and `xmlns:z2ui5="z2ui5.cc"`; `uploadSetId` is the `id` of the `UploadSet`.
- `change` fires once per file, each in a roundtrip of its own. `fileData` is a base64 data URL, as above.
- A file over the `maxFileSize` of the `UploadSet` (in megabytes) is not read.
- `remove` needs UI5 1.83. The name is in `removedFileName`.
- `instantUpload = false` keeps the files as pending items, so nothing is posted. Leave `uploadEnabled` at `true`, or no file can be added.

## Download

The frontend action `download_b64_file` lets the browser save a file. It takes two arguments:

1. the data URL, `data:<mime>;base64,<payload>`, or the URL of a file on the same host
2. the file name the browser proposes

```abap
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->tag( `Button`
                      )->a( n = `text`  v = `Download`
                      )->a( n = `press` v = client->_event( `BUTTON_DOWNLOAD` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `BUTTON_DOWNLOAD` ).

        DATA(lv_name) = `sample.png`.
        DATA(lv_content) = `data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAABgAAAAYCAYAAADgdz34AAAABHNCSVQICAgIfAhkiAAAAAlwSFlzAAAApgAAA` &&
        `KYB3X3/OAAAABl0RVh0U29mdHdhcmUAd3d3Lmlua3NjYXBlLm9yZ5vuPBoAAANCSURBVEiJtZZPbBtFFMZ/M7ubXdtdb1xSFyeilBapySVU8h8OoFaooFSqiihIVIp` &&
        `QBKci6KEg9Q6H9kovIHoCIVQJJCKE1ENFjnAgcaSGC6rEnxBwA04Tx43t2FnvDAfjkNibxgHxnWb2e/u992bee7tCa00YFsffekFY+nUzFtjW0LrvjRXrCDIAaPLlW` &&
        `0nHL0SsZtVoaF98mLrx3pdhOqLtYPHChahZcYYO7KvPFxvRl5XPp1sN3adWiD1ZAqD6XYK1b/dvE5IWryTt2udLFedwc1+9kLp+vbbpoDh+6TklxBeAi9TL0taeWpd` &&
        `mZzQDry0AcO+jQ12RyohqqoYoo8RDwJrU+qXkjWtfi8Xxt58BdQuwQs9qC/afLwCw8tnQbqYAPsgxE1S6F3EAIXux2oQFKm0ihMsOF71dHYx+f3NND68ghCu1YIoeP` &&
        `PQN1pGRABkJ6Bus96CutRZMydTl+TvuiRW1m3n0eDl0vRPcEysqdXn+jsQPsrHMquGeXEaY4Yk4wxWcY5V/9scqOMOVUFthatyTy8QyqwZ+kDURKoMWxNKr2EeqVKc` &&
        `TNOajqKoBgOE28U4tdQl5p5bwCw7BWquaZSzAPlwjlithJtp3pTImSqQRrb2Z8PHGigD4RZuNX6JYj6wj7O4TFLbCO/Mn/m8R+h6rYSUb3ekokRY6f/YukArN979jc` &&
        `W+V/S8g0eT/N3VN3kTqWbQ428m9/8k0P/1aIhF36PccEl6EhOcAUCrXKZXXWS3XKd2vc/TRBG9O5ELC17MmWubD2nKhUKZa26Ba2+D3P+4/MNCFwg59oWVeYhkzgN/` &&
        `JDR8deKBoD7Y+ljEjGZ0sosXVTvbc6RHirr2reNy1OXd6pJsQ+gqjk8VWFYmHrwBzW/n+uMPFiRwHB2I7ih8ciHFxIkd/3Omk5tCDV1t+2nNu5sxxpDFNx+huNhVT3` &&
        `/zMDz8usXC3ddaHBj1GHj/As08fwTS7Kt1HBTmyN29vdwAw+/wbwLVOJ3uAD1wi/dUH7Qei66PfyuRj4Ik9is+hglfbkbfR3cnZm7chlUWLdwmprtCohX4HUtlOcQj` &&
        `LYCu+fzGJH2QRKvP3UNz8bWk1qMxjGTOMThZ3kvgLI5AzFfo379UAAAAASUVORK5CYII=`.

        client->follow_up_action(
            val   = client->cs_event-download_b64_file
            t_arg = VALUE #( ( lv_content ) ( lv_name ) ) ).

    ENDIF.

  ENDMETHOD.
```

The frontend refuses and logs, instead of downloading:

- a URL whose scheme is not `http`, `https`, `data` or `blob`
- a data URL with an active type: `text/html`, `application/xhtml`, `text/xml` or `image/svg`. Send an XML file as `application/octet-stream`.
- a file name with an active extension, whatever type the data URL names: `.htm`, `.html`, `.shtml`, `.xht`, `.xhtml`, `.svg`, `.svgz`, `.hta`, `.mht` or `.mhtml`

Path separators, control characters and `: * ? " < > |` in the file name are replaced by `_`.

## CSV

A CSV file is text. After an upload, remove the byte order mark that Excel writes, then convert:

```abap
DATA(lv_xstring) = cl_web_http_utility=>decode_x_base64( substring_after( val = mv_value sub = `,` ) ).
CLEAR mv_value.

IF xstrlen( lv_xstring ) >= 3 AND lv_xstring(3) = cl_abap_char_utilities=>byte_order_mark_utf8.
  lv_xstring = lv_xstring+3.
ENDIF.

DATA(lo_conv) = cl_abap_conv_codepage=>create_in( ).
DATA(lv_text) = lo_conv->convert( lv_xstring ).
```

- `convert( )` raises an exception for a file that is not UTF-8. Catch it and show a message.
- Split the text at the line breaks and each line at the separator. A field in quotes may contain both, so a file with quoted fields needs a parser that reads character by character.
- On an older release without `cl_abap_conv_codepage`, use `cl_abap_codepage`.

For the download, put the byte order mark in front, or Excel shows umlauts wrong:

```abap
DATA(lo_conv) = cl_abap_conv_codepage=>create_out( ).
DATA(lv_out) = lo_conv->convert( lv_csv ).
DATA lv_bom TYPE xstring.
lv_bom = cl_abap_char_utilities=>byte_order_mark_utf8.
CONCATENATE lv_bom lv_out INTO lv_out IN BYTE MODE.

client->follow_up_action(
    val   = client->cs_event-download_b64_file
    t_arg = VALUE #( ( `data:text/csv;base64,` && cl_web_http_utility=>encode_x_base64( lv_out ) )
                     ( `rows.csv` ) ) ).
```

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Upload to the Backend (C) | [`Z2UI5_CL_SMP_APP_074`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_074.clas.abap) |
| Download to the Browser (A) | [`Z2UI5_CL_SMP_APP_186`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_186.clas.abap) |
| Upload with an UploadSet (C) | [`Z2UI5_CL_SMP_APP_517`](https://github.com/abap2UI5/samples/blob/main/src/z2ui5_cl_smp_app_517.clas.abap) |

<!-- samples:end -->
