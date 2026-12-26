# A project is followed inside itself, and the user wherever they point

**Decision.** Whoever wrote a project chose its files, its links and its manifests, and whoever runs a command chose the command. What the project says is followed inside the project, and what the user says wherever it leads. So a project somebody else wrote is checked, formatted, built, documented, opened in an editor and fetched for with nothing outside it changed by the toolchain. Running its program, by `run` or by `test`, is the user's word that it may do what they can.

- **The user's word** is an argument, a flag's value, a variable of the environment and the configuration of the programs a command runs. The path `--output` names, a page's directory or an executable's file, the manifest `--manifest` names and the cabinet `CURIOS_CABINET` names are each followed, through a link too, also one the project holds. What stands beneath a directory they named is not what they named. One argument is held to more: a file `format` is to rewrite, whose link may not lead out of the project, since a shell that writes out `*.crs` names files nobody chose.
- **A write or a removal goes through no link the project holds.** A link on the way to a file is refused, before anything is written. A generated file replaces a link that stands in its own place. A source or a manifest is rewritten where its link leads only inside the governing root, which is the one above the link and not above what the link leads to; a file no package governs is held to the directory it stands in.
- **A read may lead outside, since it changes nothing**, by a link or by a `path` row.

**Rationale.**

- **A user reads a project before they trust it, and these are the commands they read it with.** A tool that acts outside a project on the project's word has made that choice for them.
- **The line is who chose, and not how dangerous a thing is.** A list of dangerous places is never complete, where every path, address and text has one author.

**Rejected.** A question of trust asked at each project, which comes before the user has read anything and protects nothing after a yes. Every link in a project refused, which stops tools that lay sources out as links. A link in the way of a file taken away for it, which removes what the user or their project made. A read refused outside the project, which stops the same tools, and a `path` row, for no gain. A sandbox around each command, which every system builds otherwise, and which the programs that fetch would have to stand outside of.
