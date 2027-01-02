---
outline: [2, 4]
description: abapGit in abap2UI5 - installing it on-premise and in ADT, how the framework and every app travel through it, and how a contribution is committed with it.
---
# abapGit

[abapGit](https://github.com/abapGit/abapGit) brings the framework and every app
into your system, and contributions back to GitHub.

## Installing abapGit

Install abapGit once per system, before you pull anything else. The
[abapGit installation guide](https://docs.abapgit.org/user-guide/getting-started/install.html)
covers both flavors: the standalone report, one program that is enough to pull
abap2UI5, and the developer version. ABAP Cloud systems — BTP ABAP Environment
and S/4 Public Cloud — use [abapGit for Eclipse](https://eclipse.abapgit.org/)
in ADT instead; the [S/4 Public Cloud](/configuration/s4_public_cloud) page
shows that pull screenshot by screenshot. Then continue with the
[Quickstart](/get_started/quickstart).

## How the framework travels

The framework is developed in an ABAP system and serialized into its GitHub
repository with abapGit. A system installs it by pulling a release tag, and
updates by switching to the newer tag and pulling again. The `src/00` to
`src/03` folders become sub-packages of the package you pick (see
[Namespaces, Renaming](/advanced/renaming#package-layout)).

## Apps as abapGit Artifacts

An abap2UI5 app is an ABAP class and therefore an abapGit object. One pull
installs every app class of a repository, with no separate frontend deployment.

## Contribution

Fork the repository on GitHub, pull your fork into a system, commit your
changes to a branch of it with abapGit (*Stage*) and open a pull request
against `main`. The checks to run before are on
[Contribution](/resources/contribution).
