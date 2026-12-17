# Offline checks for TESS Explorer

Run from the project root in a clean checkout. These checks read the frozen tables and compact display assets. They do not fit or tune models.

```sh
Rscript --vanilla expo/qa/modules.R
Rscript --vanilla expo/qa/server.R
Rscript --vanilla expo/qa/http.R
```

- The module test calls science.R, checks the source tables and tests 324 held-out injections, 420 drift combinations, 112 real-event pairs and 160 findings selections. Twenty selections intentionally request empty noisy-duration cells.
- The Shiny mock session checks star coordinates, quiz states, unavailable scores, algorithm positions, static documents and chart rendering. It exercises the R server without a browser.
- The optional launch test requires processx, curl, httpuv and permission to bind to loopback. It requests the landing page and local scripts and styles, then stops the temporary server. It makes no external requests.

All three passed locally on 17 December 2026. Also checked expo/www/expo.js syntax with Node. Visual layout and browser gesture checks fall outside this automated suite.
