# Publish the documentation

Edit the guide sources in `docs/in` and the PlantUML sources in
`docs/diagrams`. The build uses sbt, PlantUML, and Python with Markdown
and Pygments installed.

```sh
plantuml -tsvg -o ../images docs/diagrams/*.puml
sbt "docs/run"
python3 docs/pages/build.py
python3 -m http.server --directory target/gh-pages 8080
```

Review the generated Markdown and SVG changes before committing them to
`main`. mdoc may print runtime-generated object identifiers in the Tasks
guide, so exclude changes that only update those identifiers.

The `gh-pages` branch serves `target/gh-pages` as static HTML at the
repository's GitHub Pages URL. To update it, check out `gh-pages` in a
separate worktree, copy the contents of `target/gh-pages` into its root
(including `.nojekyll`), and commit and push the generated HTML and assets.
Review the worktree diff before pushing, including any files to remove
when a guide is retired.
