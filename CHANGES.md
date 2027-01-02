* claferwiki Version 0.7.1, Unreleased

* For Clafer 0.7.1.

* GHC 9.8.4 is also supported: Hackage builds the package with it.

* Links point to the Java tools' renamed repository, [gsdlab/clafer-java](https://github.com/gsdlab/clafer-java) (formerly gsdlab/chocosolver).

* README: link to the current release on Hackage, the contributors, and release tags instead of the former branch `develop`.

* The default branch is now `main` instead of `master`.

* claferwiki Version 0.7.0, Dec 31, 2026

* Builds with GHC 9.12.5 (Stackage lts-25.3). gitit and hoauth2, which this snapshot does not have, are extra dependencies.

* For Clafer 0.7.0.

* claferwiki Version 0.6.1, Dec 22, 2026

* Model blocks show their escapes, `[alloy| ... |]` and `[choco| ... |]`, as written (gsdlab/claferwiki#15): `claferc --wiki` gives them as `<pre class="escape">`, which the new `.escape` rule of `static/css/clafer.css` styles. A wiki keeps its own `static/css/clafer.css` when it exists, so a deployed wiki needs the rule copied in.

* The wiki compiles models with the Java compiler, `claferc --wiki`, instead of the Haskell `clafer` library, which is no longer a build or runtime dependency. Put `claferc` on `PATH` or set `CLAFERC` to its path. All model blocks on a page compile together, errors stay attached to their blocks, and Graphviz runs only for the diagrams a page asks for. With `CLAFERC` set, `stack test` also checks the actual compiler.

* Add real Gitit and Chromium smoke coverage with Java compilation and a tested trap for any Haskell Clafer invocation. Cover cross-block links, UTF-8 downloads, diagrams and reference toggles, web-tool links, edited/invalid pages and recovery from compiler or Graphviz failures.

* Pages with Unicode in their Clafer code render also when the wiki's locale is not UTF-8, e.g., under `LANG=C` (gsdlab/clafer#130): the pipes to `dot` and the saved `.cfr` and `.html` files are UTF-8. Before, a clafer named `café` stopped the page with an internal server error (`cannot encode character '\233'`). Checked with a local gitit under `LANG=C` and a page with `café` and `"zażółć 😀"`: both graphs and both files have the text.

* claferwiki Version 0.6.0, Nov 29, 2026

Minor release with Clafer 0.6.0.

* Builds with GHC 9.12.4 (Stackage nightly-2026-11-15) and still with GHC 9.6.7.

* claferwiki Version 0.5.8, Nov 15, 2026

Minor release with Clafer 0.5.8.

* Builds with GHC 9.12.4 (Stackage nightly-2026-11-11) and still with GHC 9.6.7. The stack build uses gitit 0.16.1 of the snapshot, which can also load plugins when it is linked dynamically ([jgm/gitit#714](https://github.com/jgm/gitit/pull/714)).
* No longer depends on `MissingH`, `network-bsd`, `network`, `network-uri`, `SHA`, `time`, `mtl` and `transformers-compat`. Without a `Host` header in the request (HTTP/1.0), the links to the wiki use `localhost` and the configured port instead of the name of the machine.

* claferwiki Version 0.5.7, Nov 8, 2026

Minor release with Clafer 0.5.7.

* claferwiki Version 0.5.6, Nov 1, 2026

Minor release with Clafer 0.5.6.

* The models and their graphs show expressions with the parentheses that the grammar requires, e.g., `[ (1 + 2) * 3 = 9 ]`, which was shown as `[ 1 + 2 * 3 = 9 ]`.

* claferwiki Version 0.5.5, Oct 27, 2026

Minor release with Clafer 0.5.5.

* Models can use decimals, a new primitive type `decimal` with a fixed number of fractional digits, e.g., `cost -> decimal = 19.99`.
* The buttons for ClaferIDE, ClaferConfigurator, and ClaferMooVisualizer can link to the tools under paths, e.g., `https://wiselab.uwaterloo.ca/claferide/`: the environment variables `CLAFERIDE_URL`, `CLAFERCONFIGURATOR_URL`, and `CLAFERMOOVISUALIZER_URL` give the tools' URLs (by default, still the ports 8094, 8093, and 8092). Behind a reverse proxy, the model's URL in the links follows the headers `X-Forwarded-Proto` and `X-Forwarded-Prefix`, e.g., `https://wiselab.uwaterloo.ca/modelwiki/clafer/<page>.cfr`, so the proxy no longer needs to rewrite the links. The links no longer contain the port 80 when the wiki is reached without a port.

* claferwiki Version 0.5.4, Oct 25, 2026

Minor release with Clafer 0.5.4.

* The model graphs contain only the `svg` element of Graphviz's output, without its XML declaration, DOCTYPE and comments, which do not belong in an HTML page. HTML rewriting proxies, such as Apache's `mod_proxy_html`, mangled them and showed the graphs' double-click handler as text in the model summary.
* `custom.css` imports gitit's `highlighting.css` instead of `hk-pyg.css`, which gitit no longer provides: every page requested a missing stylesheet, and code blocks had no syntax highlighting.
* The live demo is at https://wiselab.uwaterloo.ca/modelwiki/.

[Release](https://github.com/gsdlab/claferwiki/pull/22)

* claferwiki Version 0.5.3, Oct 15, 2026

Minor release with Clafer 0.5.3.

* The buttons for ClaferIDE, ClaferConfigurator, and ClaferMooVisualizer link to the host and port that the browser used to reach the wiki (the `Host` or `X-Forwarded-Host` header), instead of the short host name of the machine, which made the links unreachable (e.g., `http://t3-necsis:8094/` instead of `http://t3-necsis.cs.uwaterloo.ca:8094/`).

[Release](https://github.com/gsdlab/claferwiki/pull/21)

* claferwiki Version 0.5.2 released on Oct 9, 2026

[Release](https://github.com/gsdlab/claferwiki/pull/20)

* claferwiki Version 0.5.1 released on Aug 24, 2023

[Release](https://github.com/gsdlab/claferwiki/pull/19)

* claferwiki Version 0.4.5 released on Mar 13, 2017

[Release](https://github.com/gsdlab/claferwiki/pull/18)

* claferwiki Version 0.4.4 released on Jun 23, 2016

[Release](https://github.com/gsdlab/claferwiki/pull/15)

* claferwiki Version 0.4.3 released on Dec 22, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/14)

* claferwiki Version 0.4.2.1 released on Oct 20, 2015

Updated to clafer 0.4.2.1, added stack instructions to README.

* claferwiki Version 0.4.2 released on Oct 16, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/13)

* claferwiki Version 0.4.1 released on Sep 1, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/12)

* claferwiki Version 0.4.0 released on Jul 28, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/11)

* claferwiki Version 0.3.10 released on April 24, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/10)

* claferwiki Version 0.3.9 released on March 06, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/9)

* claferwiki Version 0.3.8 released on January 27, 2015

[Release](https://github.com/gsdlab/claferwiki/pull/8)

* claferwiki Version 0.3.7 released on October 23, 2014

[Release](https://github.com/gsdlab/claferwiki/pull/7)

* claferwiki Version 0.3.6.1 released on July 08, 2014

[Release](https://github.com/gsdlab/claferwiki/pull/6)

* claferwiki Version 0.3.6 released on May 23, 2014

[Release](https://github.com/gsdlab/claferwiki/pull/5)

* claferwiki Version 0.3.5 released on January 20, 2014

[Release](https://github.com/gsdlab/claferwiki/pull/4)

* claferwiki Version 0.3.4 released on September 20, 2013

[Release Diff](https://github.com/gsdlab/claferwiki/compare/61a313dd9f65c0a378d97bb4e04be2464af7dbe5...b705ad9744502d15ae39d8503808914c5e798d8d)

* claferwiki Version 0.3.3 released on August 14, 2013

[Release](https://github.com/gsdlab/claferwiki/pull/1)
