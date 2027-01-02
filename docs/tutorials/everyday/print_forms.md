---
outline: [2, 4]
samples:
  - z2ui5_cl_smps_app_024
description: Turn an Adobe Form into a PDF from an abap2UI5 app - the generated function module between FP_JOB_OPEN and FP_JOB_CLOSE returns the PDF and does not print it. One PDF as a download or several as a ZIP, and what ADS needs.
---
# Print Forms as PDF

Render an existing Adobe Form - an invoice, a delivery note - into a PDF, and
let the user download it, mail it or print it from the browser. The form itself
does not change.

You need Standard ABAP, for the sample 7.50 or later, and Adobe Document
Services (ADS), see [What the System Needs](#what-the-system-needs). The worked
example is
`Z2UI5_CL_SMPS_APP_024` in
[abap2UI5/samples-stack](https://github.com/abap2UI5/samples-stack) (package
`14`). It renders the forms whose names the user types in, as long as their
interface needs no parameters of its own, and downloads one PDF or a ZIP. To
install it, see
[Getting the Sample](/tutorials/everyday/#getting-the-sample).

## The Shape of the App

| Step | What happens |
|---|---|
| **Find the function module** | `FP_FUNCTION_MODULE_NAME` returns the name the form generated on this system |
| **Open the job** | `FP_JOB_OPEN` with `getpdf` and `nodialog` - the PDF comes back instead of going to a printer |
| **Render** | The generated function module, with the form's data, returns the PDF in `/1BCDWB/FORMOUTPUT` |
| **Close the job** | `FP_JOB_CLOSE`, in every case |
| **Hand it over** | `download_b64_file`, or a ZIP with `cl_abap_zip` for several forms |

## Step 1: Ask for the Function Module

An Adobe Form generates a function module whose name differs from system to
system. Ask for the name, with the form name in upper case:

```abap
DATA function TYPE funcname.

TRY.
    CALL FUNCTION 'FP_FUNCTION_MODULE_NAME'
      EXPORTING
        i_name     = CONV fpname( form )
      IMPORTING
        e_funcname = function.
  CATCH cx_fp_api INTO DATA(api_error).
    error = api_error->get_text( ).
    RETURN.
ENDTRY.
```

## Step 2: Render Into a PDF, Not a Printer

Two output parameters return the file instead of printing it: `getpdf` hands
the PDF back, and `nodialog` suppresses the print dialog, which needs SAP GUI:

```abap
DATA outputpar TYPE sfpoutputparams.

outputpar-getpdf   = abap_true.
outputpar-nodialog = abap_true.

CALL FUNCTION 'FP_JOB_OPEN'
  CHANGING
    ie_outputparams = outputpar
  EXCEPTIONS
    OTHERS          = 1.
IF sy-subrc <> 0.
  error = `FP_JOB_OPEN failed - is ADS configured?`.
  RETURN.
ENDIF.
```

Then call the generated function module with the parameters of the form's
interface, plus `/1BCDWB/DOCPARAMS` in and `/1BCDWB/FORMOUTPUT` out:

```abap
DATA docparams TYPE sfpdocparams.
DATA output    TYPE fpformoutput.

CALL FUNCTION function
  EXPORTING
    /1bcdwb/docparams  = docparams
    is_order           = s_order          " your form's own parameters
  IMPORTING
    /1bcdwb/formoutput = output
  EXCEPTIONS
    OTHERS             = 1.
IF sy-subrc <> 0.
  error = |{ function } failed with sy-subrc { sy-subrc }|.
ENDIF.
```

`output-pdf` is the file. Do not leave the method on an error here: the job is
still open.

A function module that fails can leave the reason in `sy-msgid` and `sy-msgno`.
Add its text to `error`. One that fails without a message leaves the fields as
they were, so they may still hold the message of the form before. The sample
resets them before each call, in its method `message_reset( )`.

The sample does not know the form in advance, so it passes a `PARAMETER-TABLE`
with only those two parameters. A form that requires more raises
`cx_sy_dyn_call_error`; the sample shows its text in the result list.

## Step 3: Close the Job, Always

Call `FP_JOB_CLOSE` whether the rendering worked or not. An open job makes
the next `FP_JOB_OPEN` of the same session fail:

```abap
CALL FUNCTION 'FP_JOB_CLOSE'
  EXCEPTIONS
    OTHERS = 1.
```

## Step 4: Hand the PDF Over

One file goes to the browser as a download:

```abap
client->follow_up_action(
    val   = client->cs_event-download_b64_file
    t_arg = VALUE #( ( |data:application/pdf;base64,{ cl_http_utility=>encode_x_base64( pdf ) }| )
                     ( |{ to_lower( form ) }.pdf| ) ) ).
```

Several files go into one ZIP, as one download:

```abap
DATA(zip) = NEW cl_abap_zip( ).
LOOP AT t_pdf INTO DATA(s_pdf).
  zip->add( name    = |{ to_lower( replace( val = s_pdf-form sub = `/` with = `_` occ = 0 ) ) }.pdf|
            content = s_pdf-pdf ).
ENDLOOP.
DATA(zip_file) = zip->save( ).
```

The `replace( )` is for forms in a namespace: in a ZIP file the slashes of
`/ABC/INVOICE` are folders.

`zip_file` goes to the browser with the same action, as
`data:application/zip;base64,…` and with a name ending in `.zip`.

To show the PDF inside the app, use an `iframe` - see
[PDF](/cookbook/device_capabilities/pdf). To mail it, attach it as in
[Send by Mail](/tutorials/everyday/send_by_mail).

## What the System Needs

- **ADS.** The system reaches Adobe Document Services through the RFC
  destination `ADS` in `SM59`. When `FP_JOB_OPEN` fails, check this destination
  first.
- **ABAP Cloud.** The classic runtime with `FP_JOB_OPEN` is not released there.
  Use the Forms Service by Adobe through `cl_fp_ads_util`, with the form
  template and the data as XML. The rest of the app stays the same.
- **Many forms.** A few forms are fine in one roundtrip. For a whole month of
  invoices, render in a background job and offer the result for download when it
  is done
  ([Performance](/configuration/performance#work-that-outlasts-a-roundtrip)).

## Related

- [PDF](/cookbook/device_capabilities/pdf) - showing a PDF in the view.
- [Upload, Download](/cookbook/device_capabilities/upload_download) - the
  download action and the data URL types it refuses.
- [Send by Mail](/tutorials/everyday/send_by_mail) - the PDF as an attachment.

<!-- samples:start (generated by scripts/link-samples.mjs — do not edit) -->

## Working Samples

Complete apps from the [sample catalog](https://abap2ui5.github.io/samples-site/)
that use what this page describes. Each is a single class in [abap2UI5/samples](https://github.com/abap2UI5/samples)
unless its row names another of the three sample repositories — pull that repository with
[abapGit](https://abapgit.org) and start the class with `?app_start=<class>`.

| Sample | Class |
|---|---|
| Render to PDF, Download One or a ZIP — Renders Adobe Forms of the system to PDF with FP_JOB_OPEN and the generated function module - one form as a PDF download, several at once as one ZIP file | [`Z2UI5_CL_SMPS_APP_024`](https://github.com/abap2UI5/samples-stack/blob/main/src/14/z2ui5_cl_smps_app_024.clas.abap) · [samples-stack](https://github.com/abap2UI5/samples-stack), branch `14-adobe-forms` |

<!-- samples:end -->
