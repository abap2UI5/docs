---
outline: [2, 4]
description: Authorization for abap2UI5 apps at the service level or in the app class, with the authorization objects and checks you already use in ABAP.
---
# Authorization

abap2UI5 has no authorization mechanism of its own. To restrict who may run an app, use the ABAP checks in up to three places:

| Layer | Decides | Where |
|---|---|---|
| The ICF node | who reaches abap2UI5 at all | `SICF`: the field *SAP Authorization* on the node; `PFCG`: the object `S_ICF` in a role. No code |
| The HTTP handler class | a check of your own for everything behind one node | an `AUTHORITY-CHECK` in your handler class, before it calls the framework |
| The app class | which user may run this app, and which data it may show | an `AUTHORITY-CHECK` at the top of `main( )` |

Recommended: **one node per department or application area, and a check inside every app**. A node per app is not needed.

The first two rows are Standard ABAP. On ABAP Cloud there is no `SICF`: the IAM app and the business role decide who reaches the HTTP service ([S/4 Public Cloud](/configuration/s4_public_cloud#_5-give-business-users-access-optional)), and a handler of your own implements `if_http_service_extension` ([ABAP Cloud](/configuration/abap_cloud#the-handler)). The check in the app is the same.

## Service-Level
The ICF node and its handler decide **who reaches abap2UI5 at all** - not which app runs.

### The ICF node's authorization field
By default every user who can log on reaches the node. A value in its field *SAP Authorization* restricts it to users whose roles carry the authorization object `S_ICF` with that value:

1. In `SICF`, open the node of your abap2UI5 service (`/sap/bc/z2ui5`, or one of your own), tab *Service Data*, and enter a value in *SAP Authorization*, for example `Z2UI5_SALES`.
2. In `PFCG`, add `S_ICF` to the role of the users who may use the apps behind that node: `ICF_FIELD` = `SERVICE`, `ICF_VALUE` = `Z2UI5_SALES`.
3. Test with a user without that value: the ICF answers with its standard *not authorized* page, before any ABAP of yours runs.

For one node per department, [create each node](/get_started/quickstart#a-node-of-your-own) with its own *SAP Authorization* value.

::: warning Every open node starts every app
The class name a node starts comes from the browser, so a user who reaches any abap2UI5 node can send any app class to it. Give **each** active node a value, the shipped `/sap/bc/z2ui5` included, or deactivate the ones nobody uses. The launchpad app of abap2UI5 calls `/sap/bc/z2ui5`.
:::

For a check of your own beyond `S_ICF`, write a handler class that checks before it calls the framework, and enter it in the handler list of your own node:

```abap
CLASS z2ui5_cl_my_http_handler DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES if_http_extension.

ENDCLASS.

CLASS z2ui5_cl_my_http_handler IMPLEMENTATION.

  METHOD if_http_extension~handle_request.

    " may this user use the apps behind this node at all?
    AUTHORITY-CHECK OBJECT `Z_APP_AUTH`
                    ID `APP` FIELD `SALES`.

    IF sy-subrc <> 0.
      server->response->set_status( code   = 403
                                    reason = `Forbidden` ).
      RETURN.
    ENDIF.

    z2ui5_cl_ui5_http_handler=>run( server ).
  ENDMETHOD.

ENDCLASS.
```

`Z_APP_AUTH` with its field `APP` is an authorization object of your own: define it in transaction `SU21` and add it to the roles in `PFCG`. The example below uses it too.

::: warning Do not decide on `app_start` in the handler
Reading the class from the request - ``server->request->get_form_field( `app_start` )`` - to refuse the ones a user may not run does not work:

- `app_start` is at most a URL parameter of the first page request. The app itself is started by a POST that carries the class in its body. From the launchpad and from the [embed control](/advanced/fiori) the class is never in the URL at all.
- The roundtrips after the start carry no class name.
- `nav_app_call( )` changes the app without the client naming it.
:::

## App-Level
Whoever reaches the node can start any class that implements `z2ui5_if_app`: the class name comes from the browser, and the framework checks the type, not the user. So check in the app class which user may run it. That check holds however the app is started: its own page, the launchpad, a Fiori elements section, or `nav_app_call( )` from another app. A transport carries the app and its check together.

### Example: Authorization Check in an App Class
The check is the first statement of `main( )`, outside every `check_on_…( )` branch, so it runs on every roundtrip:

<!-- playground: no Run button — an authority check needs a user and roles, and the browser has neither -->
```abap
CLASS z2ui5_cl_app DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES z2ui5_if_app.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS z2ui5_cl_app IMPLEMENTATION.

  METHOD z2ui5_if_app~main.

    " before any branch: an event must not get past the check
    AUTHORITY-CHECK OBJECT `Z_APP_AUTH`
                    ID `APP` FIELD `Z2UI5_APP_001`.

    IF sy-subrc <> 0.

      " say so - a blank screen looks like a broken app
      DATA(refused) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Not authorized`

                  )->tag( `Text`
                      )->a( n = `text` v = `You are not authorized to use this app.` ).

      client->view_display( refused->stringify( ) ).
      RETURN.

    ENDIF.

    IF client->check_on_navigated( ).

      DATA(view) = z2ui5_cl_ui5_view_builder=>factory(
          )->ele( n = `View` ns = `mvc`
              )->a( n = `xmlns`     v = `sap.m`
              )->a( n = `xmlns:mvc` v = `sap.ui.core.mvc`

              )->ele( `Page`
                  )->a( n = `title` v = `Authorization`

                  )->tag( `Text`
                      )->a( n = `text` v = `You are authorized to use this app.` ).

      client->view_display( view->stringify( ) ).

    ENDIF.

  ENDMETHOD.

ENDCLASS.
```

::: warning Not only under `check_on_init( )`
The browser decides which event it sends next, and the app instance is saved even when the first roundtrip refused the user. A request that carries an event skips `check_on_init( )` and `check_on_navigated( )`, and with them a check that stands only there.
:::

If writing needs an authorization of its own, check it again in the method that writes.

## Startup Parameters Are User Input
The browser sends the startup parameters (`client->get( )-t_comp_params`, from the launchpad or the [embed control](/advanced/fiori)), the bound attributes and the event arguments. Each can hold any value, so check an order number in one of them again before you use it: may the user see *that* order, for example its sales organization, and not only run the app?

| Access | Checks the authorization |
|---|---|
| a CDS view entity with an access control | yes, through that access control |
| EML on a RAP business object with an authorization control | yes, through that authorization control |
| a plain `SELECT` on the database table | no: the app has to |
