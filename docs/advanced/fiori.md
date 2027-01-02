---
outline: [2, 3]
description: Running an abap2UI5 app inside the object page of a Fiori elements app with the embed control z2ui5.embed.Container from npm - the package, the fragment, the startup parameters and the abap2UI5 release it needs.
---
# Fiori Elements Integration

An abap2UI5 app can run inside the object page of a Fiori elements app, next to
the sections the annotations make. The control `z2ui5.embed.Container` from the
npm package
[`@abap2ui5/embed-control`](https://www.npmjs.com/package/@abap2ui5/embed-control)
sits in a fragment, is bound to the object on the page, and hands fields of
that object to the ABAP class as startup parameters.

<img width="747" height="387" alt="abap2UI5 app embedded in Fiori Elements object page" src="https://github.com/user-attachments/assets/c14d5732-3b8c-4fa5-83ab-6d188a4d87db" />

```xml
<z2ui5:Container xmlns:z2ui5="z2ui5.embed" app="Z2UI5_CL_UI5_APP_HI_WORLD" height="420px"/>
```

- **The system needs abap2UI5 1.146.0 or later.** The control also starts on
  1.145.0, but that release clears the URL hash after every roundtrip, and the
  object page goes back to the list. Before 1.145.0 there is no frontend to
  load, and the control fires `componentFailed`.
- **The frontend comes from the abap2UI5 service itself**
  (`/sap/bc/z2ui5?z2ui5-bundle`), so it always has the version of the backend.
- No controller code and no launchpad target mapping for `z2ui5` is needed.

## The package

The control comes from npm like any dependency, and is named in three places
of the Fiori elements app:

| File | Entry |
|---|---|
| `package.json` | the dependency: `npm install @abap2ui5/embed-control` |
| `ui5.yaml` | `includeDependency`, so that `ui5 build` takes the control into `dist/thirdparty/z2ui5/embed/` |
| `webapp/manifest.json` | the resourceRoot of the namespace `z2ui5.embed`: `./thirdparty/z2ui5/embed/` |

```yaml
# ui5.yaml
builder:
  settings:
    includeDependency:
      - "@abap2ui5/embed-control"
```

```json
"sap.ui5": {
  "resourceRoots": {
    "z2ui5.embed": "./thirdparty/z2ui5/embed/"
  }
}
```

The page and `/sap/bc/z2ui5` have to share an origin: the control loads the
frontend only from a path on its own server, and abap2UI5 rejects a POST from
another origin.

- **Deployed** to the system that runs abap2UI5, or behind an application
  router that routes `/sap/bc/z2ui5` to it, the app needs nothing else.
- **`ui5 serve`** needs a proxy for `/sap`, for example the npm package
  `ui5-middleware-simpleproxy`. User and password go into `.env`, as
  [`.env.example`](https://github.com/abap2UI5-addons/embed-ui5-control/blob/main/examples/fiori-elements/.env.example)
  shows. Under `framework/libraries` of `ui5.yaml`, list every UI5 library the
  embedded ABAP apps use, not only the ones of the Fiori elements app - a view
  with a `SimpleForm` needs `sap.ui.layout`.

```yaml
# ui5.yaml
server:
  customMiddleware:
    - name: ui5-middleware-simpleproxy
      afterMiddleware: compression
      mountPath: /sap
      configuration:
        baseUri: https://my-sap-system:44300/sap
```

## OData V4: a custom section

Fiori elements for OData V4 takes content of its own as a custom section of
the object page: an entry in `content.body.sections` of the page's target in
`manifest.json` (`sap.ui5/routing/targets`), and a fragment. `demo.fe` is the
app id of the example (`sap.app/id`) - put yours in its place, here and in the
fragment. `General` is the id of the facet the section follows.

```json
"CustomersObjectPage": {
  "type": "Component",
  "id": "CustomersObjectPage",
  "name": "sap.fe.templates.ObjectPage",
  "options": {
    "settings": {
      "contextPath": "/Customers",
      "content": {
        "body": {
          "sections": {
            "abap2UI5": {
              "template": "demo.fe.ext.Abap2UI5Section",
              "title": "abap2UI5",
              "position": {
                "placement": "After",
                "anchor": "General"
              }
            }
          }
        }
      }
    }
  }
}
```

The fragment `webapp/ext/Abap2UI5Section.fragment.xml` holds the control:

```xml
<core:FragmentDefinition
    xmlns:core="sap.ui.core"
    xmlns:z2ui5="z2ui5.embed">
    <z2ui5:Container
        core:require="{ Section: 'demo/fe/ext/Abap2UI5Section' }"
        app="{ path: 'ID', formatter: 'Section.app' }"
        params="{ path: 'ID', targetType: 'any', formatter: 'Section.params' }"
        height="420px"/>
</core:FragmentDefinition>
```

and `webapp/ext/Abap2UI5Section.js` decides which ABAP class runs, and with
which parameters:

```js
sap.ui.define([], () => {
  "use strict";

  return {
    app(id) {
      return id ? "Z2UI5_CL_UI5_APP_HI_WORLD" : "";
    },

    params(id) {
      return id ? { customer: id } : null;
    },
  };
});
```

- The section is bound to the object, so `ID` is the key of the customer on
  the page. Nothing starts before the page has one, and another customer ends
  the running abap2UI5 session and starts a new one with its key.
- `targetType: 'any'` is needed for `params`. An OData V4 binding converts the
  value of a service property into the type of the control property. `params` is
  an object, and an `Edm.String` does not convert into one ("Don't know how to
  format String to object"). With it, the formatter gets the key as it is.
- The control needs a height - a section gives it none of its own.

## OData V2: an object page extension

The templates for OData V2 (`sap.suite.ui.generic.template`) take content of
their own as a view extension of the object page, in
`sap.ui5/extends/extensions/sap.ui.viewExtensions` of `manifest.json`:

```json
"extends": {
  "extensions": {
    "sap.ui.viewExtensions": {
      "sap.suite.ui.generic.template.ObjectPage.view.Details": {
        "AfterFacet|Countries|General": {
          "type": "XML",
          "className": "sap.ui.core.Fragment",
          "fragmentName": "demo.fev2.ext.Abap2UI5Section",
          "sap.ui.generic.app": {
            "title": "abap2UI5"
          }
        }
      }
    }
  }
}
```

`AfterFacet|Countries|General` places a section of its own after the facet
with the id `General` of the entity set `Countries` - the id the facet has in
the metadata extension of the RAP service. The fragment hands three fields of
the country to the app:

```xml
<core:FragmentDefinition
    xmlns:core="sap.ui.core"
    xmlns:z2ui5="z2ui5.embed">
    <z2ui5:Container
        core:require="{ Section: 'demo/fev2/ext/Abap2UI5Section' }"
        app="{ parts: [ 'Country', 'Language', 'Nationality' ], formatter: 'Section.app' }"
        params="{ parts: [ 'Country', 'Language', 'Nationality' ], formatter: 'Section.params' }"
        height="420px"/>
</core:FragmentDefinition>
```

```js
sap.ui.define([], () => {
  "use strict";

  const APP = "Z2UI5_CL_UI5_APP_HI_WORLD";

  const complete = (country, language, nationality) =>
    !!country && language != null && nationality != null;

  return {
    app(country, language, nationality) {
      return complete(country, language, nationality) ? APP : "";
    },

    params(country, language, nationality) {
      return complete(country, language, nationality)
        ? { country, language, nationality }
        : null;
    },
  };
});
```

- Both formatters wait until all three fields are there. A field that arrives
  later changes `params`, and every change of `params` ends the session and
  starts the app again.
- An OData V2 binding hands over the values as they are, so a composite
  binding with a formatter is all `params` needs - no `targetType`.
- The templates keep the object page and bind it to the next object, so the
  control stays on the page. When the user opens another country, the running
  abap2UI5 session ends and the control starts a new one in place with the new
  fields.
- The control needs a height here too.

## The ABAP class

From abap2UI5 1.151.0 on, `client->get_start_param( )` reads a parameter by the
name the formatter gave it, in any case. Read it once, when the app starts -
`country` is an attribute of the class, `TYPE string`:

```abap
METHOD z2ui5_if_app~main.
  IF client->check_on_init( ).
    " params="{ country: 'AT', language: 'EN', nationality: 'Austrian' }"
    country = client->get_start_param( `country` ).
    " ... read the country, build the view
  ENDIF.
ENDMETHOD.
```

On an older release, loop over `client->get( )-t_comp_params`, a table of name
(`n`) and value (`v`):

```abap
LOOP AT client->get( )-t_comp_params INTO DATA(param).
  IF to_lower( param-n ) = `country`.
    country = param-v.
  ENDIF.
ENDLOOP.
```

Every value arrives as a string. The table also carries `app_start`, the class
the formatter named.

## Running it in production

Three things to settle before an embedded section goes live: authorizations,
upgrades and load.

### Who may start which class

The class name and the parameters come from the browser. Whoever can reach the
service node can send another class name or another key, as with `?app_start=`
on abap2UI5's own page. The framework only refuses a class that does not
implement `z2ui5_if_app`; who may run what is decided in two places (all layers:
[Authorization](/configuration/authorization)):

- **The node decides who reaches abap2UI5 at all.** Logon procedure, SSO and
  the authorization field of the node in `SICF` (checked against `S_ICF`)
  work as on any other service. A node of its own for the apps of one area -
  a handler class that calls `z2ui5_cl_ui5_http_handler=>run( server )` - is
  named in the control's `endpoint` property:
  `<z2ui5:Container endpoint="/sap/bc/z2ui5_sd" .../>`. Give every container
  on a page the same endpoint: the first one loads the frontend for all of
  them.
- **The class decides who may run it.** An `AUTHORITY-CHECK` at the top of
  `main( )`, before every `check_on_…( )` branch, with a `RETURN` when it fails.
  Under `check_on_init( )` alone a request that carries an event skips it: the
  refused app has a draft all the same, and the browser names the event. The
  check holds however the class is started - its own page, the launchpad, a
  container, or `nav_app_call( )` from another app. The node cannot make this
  decision: the class name is in the body of the POST.

The parameters are user input too: a credit check started with
`salesorder = 4711` can be started with any other number. So the class checks
the object as well, not only the app. Reading through a CDS view entity with an
access control applies that access control, and EML on the RAP business object
runs its authorization control; a plain `SELECT` on the database table checks
nothing.

```abap
METHOD z2ui5_if_app~main.

  " before any branch: an event must not get past the check
  AUTHORITY-CHECK OBJECT `Z_APP_AUTH`
                  ID `APP` FIELD `ZCL_SALES_ORDER_CREDIT_CHECK`.
  IF sy-subrc <> 0.
    client->message_box_display( text  = `You are not authorized to use this app.`
                                 type  = `error`
                                 title = `Not authorized` ).
    RETURN.
  ENDIF.

  IF client->check_on_init( ).

    " read the order through a view with access control (or EML), and
    " show nothing when the user may not see it

  ENDIF.

ENDMETHOD.
```

### Upgrades

An upgrade of abap2UI5 is an abapGit pull on the development system and a
transport to production. Test the embedded sections on the quality system, as
for a SAPUI5 upgrade. Browser and server always run the same version, because
the frontend comes from the backend.

Pin a [release](https://github.com/abap2UI5/abap2UI5/releases/) rather than
tracking `main` ([Go-Live Checklist](/configuration/productive_usage)). To keep
the embedded sections on a fixed version while development moves on, install
abap2UI5 a second time under another prefix ([Renaming](/advanced/renaming))
with a node of its own, and point the control's `endpoint` at it.

### Sessions and load

An abap2UI5 app is stateless by default
([Statefulness](/cookbook/expert_more/statefulness)): between two clicks there
is no open ABAP session. What a container keeps on the
server is its newest drafts in the table `Z2UI5_T_01` - two rows by default
(`draft_keep_per_chain`), removed after four hours (`draft_exp_time_in_hours`,
both in the [user exit](/advanced/extensibility/user_exits)).

What a page costs:

| When | Requests |
|---|---|
| The page opens | one GET for the frontend, for the whole page (a `304` once the browser has it), and one POST per container to start its app |
| The user acts in a container | one POST, from that container only |
| Another object is opened | one POST per container - a new start with the new key |
| Nobody touches the section | nothing |

The server time of a [roundtrip](/get_started/glossary) is the app's `main( )`
plus reading and writing its app draft. So read only what the section shows when
it starts, and leave the expensive part to a button. From abap2UI5 1.147.0 on,
the [roundtrip monitor](/configuration/monitoring) measures the time per class.

Do not switch an embedded app to `set_session_stateful( )`: it turns every
container into an open ABAP session with its memory for as long as the page
stays open.

## Examples

Both examples are developed in
[abap2UI5-addons/embed-ui5-control](https://github.com/abap2UI5-addons/embed-ui5-control/tree/main/examples),
next to the control itself, and run without an SAP system as well:
their OData service comes from a mock server, abap2UI5 from
[`@abap2ui5/node-runtime`](https://www.npmjs.com/package/@abap2ui5/node-runtime).

- [`fiori-elements`](https://github.com/abap2UI5-addons/embed-ui5-control/tree/main/examples/fiori-elements) -
  OData V4, list report and object page of customers, the control in two
  custom sections: two abap2UI5 apps side by side, each in a session of its
  own.
- [`fiori-elements-v2`](https://github.com/abap2UI5-addons/embed-ui5-control/tree/main/examples/fiori-elements-v2)
  - OData V2, list report and object page of countries, the control in two
  object page extensions. Its folder `abap/` holds the RAP service on `T005T`
  and the two abap2UI5 apps: `Z2UI5_CL_EMBED_COUNTRY` shows the startup
  parameters and reads the country again from the CDS view,
  `Z2UI5_CL_EMBED_LANGUAGES` lists the name of the country in every language of
  the system.

### On a system: the branch `rap`

The branch
[`rap`](https://github.com/abap2UI5-addons/embed-ui5-control/tree/rap) of
[abap2UI5-addons/embed-ui5-control](https://github.com/abap2UI5-addons/embed-ui5-control)
installs the OData V2 example with one abapGit pull: the RAP service, the
two classes, and the app as the BSP `Z2UI5_HOST_FE`, with the control.

1. Install abap2UI5 1.146.0 or later and activate its HTTP service
   `/sap/bc/z2ui5`. From 1.151.0 on the pull brings that node; on an older
   release it is the node you created yourself.
2. Pull the branch `rap` with abapGit into a new package.
3. Publish the service binding `Z2UI5_UI_EMBED_COUNTRY_O2` (ADT: open it,
   **Publish**) if the pull did not, and activate the ICF nodes
   `/sap/bc/ui5_ui5/sap/z2ui5_host_fe` and `/sap/bc/bsp/sap/z2ui5_host_fe`
   in `SICF`.
4. Open `/sap/bc/ui5_ui5/sap/z2ui5_host_fe/index.html` and pick a country.

It needs RAP view entities and OData V2 bindings - SAP S/4HANA 2020 (ABAP
7.55) or later. `T005T` is not a released API, so the view is for standard
ABAP, not ABAP Cloud.

## Superseded: `Component.create` in a controller extension

The add-on `abap2UI5-addons/fiori-elements-integration` (no longer published)
embedded abap2UI5 by hand: a controller extension registered the launchpad
integration, created the `z2ui5` component with `Component.create` and put it
into a `VBox` in a `ComponentContainer`, and a launchpad target mapping for
`z2ui5` had to exist. The control replaces all of it with a fragment bound to
the object: no controller code, no target mapping, and the parameters go in
by name, not by position. Move an app built that way to the control.
