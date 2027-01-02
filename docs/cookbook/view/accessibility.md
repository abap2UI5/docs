---
outline: [2, 4]
description: Accessibility of abap2UI5 apps - the UI5 controls bring keyboard, screen reader and high-contrast support; the view decides labels, accessible names, landmarks and focus; what the framework itself does; and what nobody has tested.
---
# Accessibility

An abap2UI5 app is as accessible as its view. The standard UI5 controls bring
keyboard navigation, screen reader support and high-contrast themes, documented
in [Accessibility](https://ui5.sap.com/#/topic/03b914b46e624b138a6fb1b7cf2049ae)
of the UI5 documentation. The app adds what a control cannot know: which label
belongs to which field, what an icon button is called, where the focus goes.

| I want to… | Section |
| --- | --- |
| know what UI5 does for me | [What the Controls Bring](#what-the-controls-bring) |
| write an accessible view | [What the View Has to Say](#what-the-view-has-to-say) |
| move the focus or announce a change | [Focus and Announcements](#focus-and-announcements) |
| offer a high-contrast theme | [Themes](#themes) |
| know what the framework does itself | [What the Framework Does](#what-the-framework-does) |
| know what is not verified | [What Is Not Verified](#what-is-not-verified) |

## What the Controls Bring

abap2UI5 does not replace or wrap a standard UI5 control, so each keeps its
accessibility features:

- **Keyboard.** The controls can be reached and used with the keyboard: Tab
  between them, the arrow keys inside a list, a table or a segmented button,
  Enter and Space to press. UI5 documents the keys per control.
- **Screen readers.** The controls render the ARIA roles and attributes UI5
  gives them, and read their own state - selected, expanded, required,
  invalid - to assistive technology.
- **Themes.** The high-contrast themes of UI5 restyle every control, see
  [Themes](#themes).
- **The language of the page.** UI5 sets the `lang` attribute of the page, from
  which a screen reader picks its voice. It is the UI5 locale, which comes from
  the browser unless it is set, see
  [Logon Language](/configuration/setup/logon_language).

The exception: a [custom control](/advanced/extensibility/custom_control), your
own or one the framework ships, has the accessibility its author wrote into it.

## What the View Has to Say

The rules are those of any UI5 view, written as attributes in the view chain:

- **Every input has a label.** Give the `Label` the `labelFor` of the field,
  or put both into a `SimpleForm` or `Form`, which link a label to its field.
  A placeholder is not a label: it disappears when the user types.
- **Every icon-only button has a name.** Give a `Button` with an `icon` and no
  `text` a `tooltip`, or an `ariaLabelledBy` pointing at a text.
- **Every meaningful image has a text.** An `Image` is decorative by default:
  screen readers skip it and UI5 ignores its `alt`. Set `decorative` to `false`
  *and* fill `alt`.
- **A button text says what it does.** *Save order* reads well out of
  context; *OK* and *Click here* do not.
- **Color is not the only signal.** Give an `ObjectStatus` with a `state` a
  `text` and an `icon` as well, and an input with a `valueState` a
  `valueStateText`.
- **A control names its context.** `ariaLabelledBy` and `ariaDescribedBy`
  point at other controls by id. A `core:InvisibleText` is read but not shown:
  use it to name a table, a list or a toolbar without a visible title.
- **The page has landmarks.** `sap.m.Page` takes a `landmarkInfo`
  aggregation (`PageAccessibleLandmarkInfo`) whose labels a screen reader
  uses to jump between header, content and footer.
- **The browser tab has a title.** It is *abap2UI5* until the app sets its own
  with `cs_event-set_title` ([Title](/cookbook/browser_interaction/title)).

An app that does all of it:

```abap
CLASS zcl_sample_accessible DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

    DATA mv_customer TYPE string.
    DATA mv_quantity TYPE i.
    DATA mv_status   TYPE string VALUE `Not saved`.
    DATA mv_state    TYPE string VALUE `Warning`.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_sample_accessible IMPLEMENTATION.
  METHOD z2ui5_if_app~main.

    IF client->check_on_navigated( ).

      client->follow_up_action( val   = client->cs_event-set_title
                                t_arg = VALUE #( ( `Order entry` ) ) ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`      v = `sap.m`
              )->a( n = `xmlns:mvc`  v = `sap.ui.core.mvc`
              )->a( n = `xmlns:core` v = `sap.ui.core`

              )->ele( `Page`
                  )->a( n = `title` v = `Order Entry`

                  )->ele( `landmarkInfo`
                      )->tag( `PageAccessibleLandmarkInfo`
                          )->a( n = `rootLabel`    v = `Order entry`
                          )->a( n = `contentLabel` v = `Order data`
                          )->a( n = `footerLabel`  v = `Order actions`
                  )->end(

                  )->ele( `content`
                      )->tag( n = `InvisibleText` ns = `core`
                          )->a( n = `id`   v = `helpText`
                          )->a( n = `text` v = `Opens the help for this screen`

                      )->tag( `Label`
                          )->a( n = `text`     v = `Customer`
                          )->a( n = `labelFor` v = `customer`
                          )->a( n = `required` v = `true`
                      )->tag( `Input`
                          )->a( n = `id`    v = `customer`
                          )->a( n = `value` v = client->_bind( mv_customer )

                      )->tag( `Label`
                          )->a( n = `text`     v = `Quantity`
                          )->a( n = `labelFor` v = `quantity`
                      )->tag( `StepInput`
                          )->a( n = `id`    v = `quantity`
                          )->a( n = `value` v = client->_bind( mv_quantity )

                      )->tag( `ObjectStatus`
                          )->a( n = `text`  v = client->_bind( mv_status )
                          )->a( n = `state` v = client->_bind( mv_state )
                          )->a( n = `icon`  v = `sap-icon://status-inactive`
                  )->end(

                  )->ele( `footer`
                      )->ele( `OverflowToolbar`
                          )->tag( `Button`
                              )->a( n = `icon`           v = `sap-icon://sys-help`
                              )->a( n = `tooltip`        v = `Help`
                              )->a( n = `ariaDescribedBy` v = `helpText`
                              )->a( n = `press`          v = client->_event( `HELP` )
                          )->tag( `ToolbarSpacer`
                          )->tag( `Button`
                              )->a( n = `text`  v = `Save order`
                              )->a( n = `type`  v = `Emphasized`
                              )->a( n = `press` v = client->_event( `SAVE` ) ).

      client->view_display( view->stringify( ) ).

    ELSEIF client->check_on_event( `SAVE` ).
      IF mv_customer IS INITIAL.
        mv_status = `Customer missing`.
        mv_state  = `Error`.
        client->follow_up_action( val   = client->cs_event-set_focus
                                  t_arg = VALUE #( ( `customer` ) ) ).
        RETURN.
      ENDIF.
      mv_status = `Saved`.
      mv_state  = `Success`.

    ELSEIF client->check_on_event( `HELP` ).
      client->message_box_display( `Enter the customer and the quantity, then save.` ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
```

A save without a customer puts the focus into the empty field. The help button
has no text, so it gets a tooltip as its name and a hidden description.

Two tools check part of this list. Neither replaces an audit:

- The rule `missing-accessibility` of the [abap2UI5 linter](/advanced/linter)
  gives a hint on an icon-only `Button` without `text`, `tooltip` or
  `ariaLabelledBy`, and on an `Image` with `decorative` set to `false` without
  `alt` or `ariaLabelledBy`.
- `run_app` with `a11y: true` in the [MCP server](/advanced/mcp_server) checks
  the running app: inputs without a label, icon-only buttons without a tooltip,
  low contrast of text the app styles itself, controls Tab does not reach.

## Focus and Announcements

**The focus stays where it is when the view stays.** An event that only changes
bound values keeps the focus, the caret and the scroll position. So call
`view_display( )` only when the structure changes
([Performance](/configuration/performance#call-view-display-once)).

**After `view_display( )` the app decides.** A new view is new controls, and the
framework does not put the focus back. Move it with `cs_event-set_focus` to the
user's next step: the first field of a new screen, the field an error message is
about. Every request carries the control and the caret position that had the
focus, in `client->get( )-s_focus` ([Focus](/cookbook/browser_interaction/focus)).

UI5 itself moves the focus in two cases:

- On a page of the app's own, the first view after the start gets the focus on
  the first control that can take it.
- With a [page transition](/cookbook/view/definition#page-transitions), a focus
  that was in the old view moves to the new one.

**Announce what changes out of sight.** A screen reader does not read a changed
count or a finished background job by itself. The frontend action
`cs_event-control_global` with `INVISIBLE_MESSAGE` and `announce` reads a text
out without showing it, see
[Frontend Actions](/cookbook/event_navigation/frontend#calling-control-methods-on-the-frontend).
It needs UI5 1.78; an older release only logs the call to the browser console:

```abap
client->follow_up_action( val   = client->cs_event-control_global
                          t_arg = VALUE #( ( `INVISIBLE_MESSAGE` )
                                           ( `announce` )
                                           ( `3 orders released` )
                                           ( `Polite` ) ) ).
```

A message toast is gone after a few seconds. For anything the user must not
miss, use a message box, which keeps the focus until it is closed
([Message](/cookbook/translation_messages/message)).

## Themes

The high-contrast themes are `sap_horizon_hcb` (black) and `sap_horizon_hcw`
(white), and `sap_fiori_3_hcb` / `sap_fiori_3_hcw` on releases before UI5 1.102.

- **For one user:** add `sap-ui-theme=sap_horizon_hcb` to the URL of the app.
- **For everyone:** set `cs_config-theme` in the user exit
  ([Theme](/configuration/setup/theme)).

Custom CSS does not follow the theme. A color written into
[Style / CSS](/configuration/setup/style_css) stays that color in a
high-contrast theme; use the theme parameters of UI5 or leave the colors to
the controls.

## What the Framework Does

These parts of the screen and their behavior are the framework's own:

- **The busy indicator.** While a roundtrip runs, the framework shows UI5's
  global `sap.ui.core.BusyIndicator` (or sets the component busy when it is
  embedded in a page it does not own). The flag `check_no_busy` turns it off for
  one event ([Handling Events in ABAP](/cookbook/event_navigation/backend#the-per-wire-options-s-ctrl)).
- **Message boxes and toasts.** `message_box_display( )` and
  `message_toast_display( )` open `sap.m.MessageBox` and `sap.m.MessageToast`,
  UI5's own controls with UI5's own keyboard and screen reader behavior.
- **The error dialog.** An error the app does not catch opens a `sap.m.Dialog`
  with its focus on *Retry* where the step can be repeated, and on *Restart*
  otherwise. Escape does not close it. When UI5 itself cannot render, a plain
  HTML overlay takes its place, with `role="alertdialog"`, `aria-modal` and a
  label; it takes the focus and keeps it. Titles and buttons of both are in
  English, whatever the logon language.
- **The focus of an embedded app.** An app embedded in another page does not
  take the focus from the host page.
- **What it does not do.** It does not restore the focus after a
  `view_display( )`, adds no ARIA attribute to the controls of a view, and does
  not check a view for accessibility at run time.

## What Is Not Verified

**No accessibility test suite exists for abap2UI5, and no audit has been
made.** Nobody has measured an abap2UI5 app against WCAG or a national
standard, and the framework's automated tests run no accessibility checker.
This page describes the controls from the UI5 documentation and the framework
from its source, not from a test with a screen reader.

If your app has to meet a standard, test the app itself: with the
keyboard alone, with a screen reader, in a high-contrast theme, and against
the checklist your organization uses. SAP's
[accessibility documentation for UI5](https://ui5.sap.com/#/topic/03b914b46e624b138a6fb1b7cf2049ae)
has a chapter on testing each aspect.
