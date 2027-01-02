---
outline: [2, 4]
description: Show the HTML that cl_demo_output=>get( ) produces inside an abap2UI5 view with a core:HTML control and the stylesheet its class names need.
---
# Demo Output

An abap2UI5 view can show the HTML output of `CL_DEMO_OUTPUT`: build the HTML with `cl_demo_output=>get( )` and render it, together with a stylesheet, as the content of one `core:HTML` control. The stylesheet is needed because the HTML uses class names (e.g., `heading1`, `header`, `body`) that have no style definitions in the page.

::: tip
Use this for prototypes and for porting demo programs. For production apps, build UI5 views.
:::

<!-- playground: no Run button — cl_demo_output is an on-premise class the browser runtime does not implement -->
```abap
CLASS zcl_sample_demo_output DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_demo_output IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      " scoped to .demo, so the controls of the app keep their own look
      DATA(lv_style) = `<style>` &&
        `.demo table, .demo caption \{ font-family: Arial; font-size: 90%; \}` &&
        `.demo caption \{ font-weight: bold; text-align: left; \}` &&
        `.demo .heading1, .demo .heading2, .demo .heading3, .demo .heading4 \{ color: #000080; font-weight: bold; \}` &&
        `.demo .heading1 \{ font-size: 150%; \}` &&
        `.demo .heading2 \{ font-size: 135%; \}` &&
        `.demo .heading3 \{ font-size: 120%; \}` &&
        `.demo .heading4 \{ font-size: 105%; \}` &&
        `.demo .nonprop, .demo .nprpnwrp \{ font-family: Courier New; \}` &&
        `.demo .nowrap, .demo .nprpnwrp \{ white-space: nowrap; \}` &&
        `.demo tr.header \{ background-color: #D3D3D3; \}` &&
        `.demo tr.body \{ background-color: #EFEFEF; \}` &&
        `</style>`.

      " any data cl_demo_output takes - here the rows of a database table
      SELECT * FROM scarr INTO TABLE @DATA(carriers).
      DATA(lv_html) = z2ui5_cl_ui5_view_builder=>escape_literal( cl_demo_output=>get( carriers ) ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
              )->a( n = `xmlns:core` v = `sap.ui.core`

              )->ele( `Shell`
                  )->ele( `Page`
                      )->tag( n = `HTML` ns = `core`
                          )->a( n = `content` v = lv_style && `<div class="demo">` && lv_html && `</div>` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

UI5 reads a brace in an attribute value as binding syntax. So the braces of the CSS are written as `\{` and `\}`, and `escape_literal( )` does the same for the braces in the data.

## A Whole HTML Document: `z2ui5:HTMLFrame`

`core:HTML` puts markup into the page of the app, so it shares the page's styles. For a complete HTML document with its own stylesheet and with links that talk back — what `cl_gui_html_viewer` and its `SAPEVENT` are in the SAP GUI — use the custom control `z2ui5:HTMLFrame` (from 1.149.0 on): it shows the document in an iframe beside the controls of the view and raises the links and forms of the document as an event.

```abap
" PUBLIC SECTION
DATA mv_html TYPE string.

" in the view, with xmlns:z2ui5 = z2ui5.cc declared
)->tag( n = `HTMLFrame` ns = `z2ui5`
    )->a( n = `content`  v = client->_bind( mv_html )
    )->a( n = `height`   v = `40rem`
    )->a( n = `title`    v = `Report`
    )->a( n = `sapevent` v = client->_event( val   = `SAPEVENT`
                                             t_arg = VALUE #( ( `${$parameters>/action}` )
                                                              ( `${$parameters>/getdata}` )
                                                              ( `${$parameters>/postdata}` ) ) )
```

- **Bind `content`.** Written into the view as a literal, the braces of the document's CSS would be read as binding syntax. A changed value renders the frame anew.
- **A `sapevent:` link is the event.** A click on `<a href="sapevent:detail?id=4711">` raises `sapevent` with `action` = `detail` and `getdata` = `id=4711`. The submit of a `<form action="sapevent:save">` does the same; a form sent with `method="post"` hands its fields over in `postdata`, URL-encoded.
- **The control decides nothing.** The app reads the three arguments with `client->get_event_arg( )` and answers with a new `mv_html`.
- **No script runs in the document.** The frame inherits the Content Security Policy of the page, so an inline `<script>`, an `onclick=` or a `javascript:` URL in the document is refused by the browser.
- **Other links stay in the frame.** A link with `target="_blank"` opens a tab of its own; any other navigates the frame, never the app.

The properties are listed on [Custom Controls](/resources/controls#z2ui5-htmlframe).
