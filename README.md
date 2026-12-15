# Personal website (William Groff)

Source for my personal website, built with the
[distill](https://rstudio.github.io/distill/) R package in RStudio, using the
same setup as the SGSU website. The rendered site is written to `docs/`, which
GitHub Pages serves.

## Layout

| File / folder        | What it is                                             |
|----------------------|--------------------------------------------------------|
| `_site.yml`          | Site title, navbar links (jump to sections), output folder                |
| `index.Rmd`          | The whole site (single page): About, Education, Research, Teaching & Service, Contact |
| `theme.css`          | Colours, fonts, and layout                             |
| `_footer.html`       | Footer text                                            |
| `images/`            | Profile photo, project thumbnails, favicon             |
| `files/`             | Your CV (the only document the site shares)            |
| `_source_materials/` | Original source files; not published, git-ignored      |
| `docs/`              | **Generated** site. Don't edit by hand.                |

## Editing workflow in RStudio

1. Open `Personal-Website.Rproj`.
2. Edit the `.Rmd` files (or swap files in `images/` and `files/`).
3. In the **Build** pane, click **Build Website**, or run
   `rmarkdown::render_site()`. The preview opens automatically.
4. In the **Git** pane, stage everything (including `docs/`), commit, and push.
   GitHub Pages updates within a minute or two.

## Publishing on GitHub (one-time setup)

1. Create a repo named `YOUR-GITHUB-USERNAME.github.io` and push this folder.
2. In the repo, go to **Settings → Pages**. Under *Source*, choose
   **Deploy from a branch**, then branch `main` and folder `/docs`.
3. Replace `YOUR-GITHUB-USERNAME` in `_site.yml` (base_url) and `index.Rmd`, then rebuild.

## Placeholders to replace

- `images/profile.svg`: your photo. Add e.g. `images/profile.jpg` and update the path in `index.Rmd`.
- `images/project-*.svg`: project thumbnails (a figure from each project works well).
- Links in `index.Rmd`: GitHub, LinkedIn, and the supervisor links (they currently point to the department homepage).
