---
toc: false
editor: 
  markdown: 
    wrap: sentence
---

{{< colophon >}}

# Abstract {.unnumbered}

<!-- description: start -->

To be written.

<!-- description: end -->

<!-- This part add the table of content in the pdf -->

<!-- Add it at the end of the last chapter of the frontmatter -->

<!-- spell-check: ignore:start-->

::: {.content-visible when-format="pdf"}
\clearpage
\phantomsection
\addcontentsline{toc}{chapter}{\contentsname}
\setcounter{tocdepth}{2}
\tableofcontents

\clearpage

<!-- remove this line when you have neither a list of figures and a list of tables -->

<!-- remove this block when you don't want a list of figures -->

\phantomsection
\addcontentsline{toc}{chapter}{\listfigurename}
\listoffigures

<!-- remove this block when you don't want a list of tables -->

\phantomsection
\addcontentsline{toc}{chapter}{\listtablename}
\listoftables

<!-- keep the lines below -->
:::

<!-- spell-check: ignore:end-->
