# Hosting MARMOT in the browser

For the person who looks after the server. This sets up MARMOT as a web page
your users log in to: they drop in FCS files, run the analysis, open the
report, download the results and explore them, all in the browser.

Everything runs on your server. No data leaves it, and gating (the optional
"Gate first" step) happens in the user's own browser.

Someone who only wants MARMOT for themselves does not need any of this. The
desktop app shows the same screens on their own computer.

## What you need

- **A Linux server with Docker.** Analyses are memory-hungry. We give each
  user's session up to 64 GB; small experiments need far less.
- **Something that logs users in and gives each one their own container.**
  This guide uses [ShinyProxy](https://www.shinyproxy.io), which does both and
  works with LDAP, OpenID Connect and others.
- **A folder on the server** that the containers can write to, for uploads
  and results.

Two things to know before you start:

- **MARMOT's web app has no login of its own.** Whoever can reach the
  container can use it and see its files. Never put it on the open internet
  without a login in front.
- **One container serves one user.** It holds one run and one set of files at
  a time. Do not share a single container between people; let ShinyProxy
  start one each.

## 1. Get the code

```bash
git clone --branch v2.0.0 https://github.com/peterleary/marmot
cd marmot
```

Use the tag of the release you want. A tag keeps the build repeatable.

**Before 2.0.0 is released** there is no such tag yet. Use the branch `v2`
in its place, here and as `MARMOT_REF` in section 2, and add
`--build-arg CACHEBUST=$(date +%s)` to that build whenever you update, so
that Docker fetches the branch afresh and does not reuse an older copy.

That rebuild is quick, because Docker keeps the packages MARMOT uses and
only fetches MARMOT itself again. To renew the packages as well, now and
then, add `--build-arg DEPS_REFRESH=$(date +%s)` too. That one takes as long
as the first build.

## 2. Build the MARMOT image

This holds R, every package MARMOT uses, Quarto and the Python tools. It is
the slow one, and the build stops with a message if any package is missing.

```bash
docker build -f docker/Dockerfile --build-arg MARMOT_REF=v2.0.0 -t marmot:2.0.0 docker/
```

`MARMOT_REF` is the tag, branch or commit of MARMOT to install. Keep it the
same as the tag you cloned.

## 3. Build the web image

This adds the screens and a small web server on top of the MARMOT image.
Allow 10 to 20 minutes the first time.

```bash
docker build -f docker/Dockerfile.web --build-arg BASE=marmot:2.0.0 -t marmot-web:2.0.0 tauri-app/
```

## 4. Try it on its own

Before touching ShinyProxy, check that the image works. Pick a spare port
(3999 here) and an empty folder:

```bash
mkdir -p /tmp/marmot-web-test
```

```bash
docker run --rm -p 3999:3838 -v /tmp/marmot-web-test:/work marmot-web:2.0.0
```

Open `http://<your server>:3999` from inside your network. You should see
MARMOT's welcome page. Stop it with Ctrl-C. This test has no login, so do
not leave it running.

## 5. A folder for uploads and results

Choose a place with room to spare. Each user gets a sub-folder of their own.

```bash
mkdir -p /srv/marmot_web
```

## 6. Add MARMOT to ShinyProxy

In ShinyProxy's `application.yml`, under `proxy.specs`:

```yaml
    - id: marmot
      display-name: MARMOT
      description: Spectral flow cytometry analysis, from FCS files to a report
      container-image: marmot-web:2.0.0
      container-volumes: [ "/srv/marmot_web/#{proxy.userId}:/work" ]
      container-memory-limit: 64G
      container-env:
        TZ: Europe/Zurich
        MARMOT_WEB_MAX_UPLOAD_MB: 2048
      heartbeat-timeout: 7200000
```

What each line is for:

| Setting | Why |
|---|---|
| `container-volumes` | Gives every user their own folder, mounted at `/work` inside the container. `#{proxy.userId}` is filled in by ShinyProxy. |
| `container-memory-limit` | The most memory one user's session may take. Lower it if your server is small. |
| `TZ` | Your time zone. It decides when "midnight" is for the daily clear-out (section 7). The image's default is `Europe/Zurich`. |
| `MARMOT_WEB_MAX_UPLOAD_MB` | The most data in one upload, in MB. The default is 2048 (2 GB). Above 1 GB the page warns the user that it will be slow; above the limit the upload is refused. |
| `heartbeat-timeout` | How long ShinyProxy keeps a container whose page has gone quiet, in milliseconds. Two hours here, so a long run is not cut off when someone closes their laptop. |

To limit who sees it, add `access-users` or `access-groups` in the usual
ShinyProxy way.

The app listens on port 3838, which ShinyProxy expects, so no port setting is
needed. It also works under ShinyProxy's sub-path without further settings.

Restart ShinyProxy to pick up the new entry. Mind that a restart can end
other people's open sessions, so choose your moment.

## How many people at once

A container per user is how ShinyProxy works for every app, so this is
nothing unusual: an idle MARMOT container costs next to nothing, and ten
people filling in their sheets at once is no trouble.

What costs is a run. Each run uses several processor cores and, for a large
experiment, tens of GB of memory, and there is no queue: every user who
presses Run starts at once. So plan for the number of runs going at the same
moment, not the number of people logged in.

- **Memory.** `container-memory-limit` is a ceiling per user, not a
  reservation. A run that hits it is stopped, and the others carry on.
  Set it so that your likely number of simultaneous runs fits in the
  server's memory.
- **Processor.** Runs going at the same time share the cores and each gets
  slower. To stop one user taking them all, add `container-cpu-limit` (a
  number of cores) to the entry.

## 7. Files are kept for a day

MARMOT's web app is a workbench and no archive, so users should download
their results the same day.

- At midnight (in the `TZ` above) the app deletes that user's uploads and
  results. A run that is still going at midnight keeps its files until the
  following midnight.
- When a container starts, it deletes anything left from before the last
  midnight.

The app can only do this while a user's container is running. For people who
do not come back, add a nightly job on the server. This one runs at 03:00 and
removes anything nobody has written to since midnight:

```bash
echo '0 3 * * * root for d in /srv/marmot_web/*/*; do [ -z "$(find "$d" -newermt "today 00:00" -print -quit)" ] && rm -rf "$d"; done' | sudo tee /etc/cron.d/marmot-web-cleanup
```

Change `/srv/marmot_web` if you chose another folder in section 5. Read the
line before you run it: it deletes files.

## 8. Check it works

Log in through ShinyProxy as an ordinary user and go through this list.

- [ ] MARMOT opens from the ShinyProxy page.
- [ ] Dropping in FCS files lists them, Upload all uploads them, and the
      five steps (your data, groups and comparisons, markers, analysis, run
      and results) can be gone through.
- [ ] With raw, ungated files, Gate first opens the gating page and hands
      the gated files back.
- [ ] The log scrolls while the run is going, and the run finishes.
- [ ] Open the report opens the report in a new tab. Download everything
      gives a zip file.
- [ ] Explore the results opens the Explorer in a new tab.
- [ ] A second user, logged in at the same time, sees none of the first
      user's files.

## Updating

When a new MARMOT release comes out, fetch it and build both images again
under the new tag, then point `container-image` at the new one:

```bash
cd marmot && git fetch --tags && git checkout v2.0.1
```

```bash
docker build -f docker/Dockerfile --build-arg MARMOT_REF=v2.0.1 -t marmot:2.0.1 docker/
```

```bash
docker build -f docker/Dockerfile.web --build-arg BASE=marmot:2.0.1 -t marmot-web:2.0.1 tauri-app/
```

Sessions that are already open keep the old image until they are closed.

## Settings

All are environment variables of the container. Only the first two are
likely to need changing.

| Variable | Default | What it does |
|---|---|---|
| `TZ` | `Europe/Zurich` | Time zone for the daily clear-out. |
| `MARMOT_WEB_MAX_UPLOAD_MB` | `2048` | Most data in one upload, in MB. |
| `MARMOT_WEB_WORK` | `/work` | Where uploads and results live inside the container. |
| `MARMOT_WEB_PORT` | `3838` | The port the app listens on. |
| `MARMOT_WEB_STATIC` | `/opt/marmot-web/dist` | Where the screens are. Leave it alone. |
| `MARMOT_WEB_RSCRIPT` | `Rscript` | Which Rscript runs the analysis. Leave it alone. |

## Without ShinyProxy

Anything that logs users in and starts one container per user will do. It
must pass on two things untouched:

- **Websockets**, which the Explorer needs.
- **Server-sent events** (the path `api/events`), which carry the live log.
  Switch off response buffering for it, or the log arrives in lumps.

## Things to know

- **The container runs as root**, so files in the work folder belong to root
  on the server. If your site does not allow that, talk to us before working
  around it: running as another user has not been tried.
- **One Explorer per user at a time.** Opening another run replaces it.
- **A user can clear their own files** at any time with "Start again" in the
  page's header.
- **Every report says how it was made.** It lists the version of MARMOT and
  of each package used.

## Licence, and help

MARMOT is free software under the GPL, version 3 or later. You may run it,
change it and pass it on under the same terms.

Questions and faults go to the issue tracker at
<https://github.com/peterleary/marmot/issues>. If you use MARMOT in published
work, please cite Kirsche, L., He, J., Müller, A., Leary, P., 2025. MARMOT: a
multifaceted R pipeline for analysing spectral flow cytometry data from
subcutaneously growing murine gastric organoids. J. Immunol. Methods 540,
113854. <https://doi.org/10.1016/j.jim.2025.113854>
