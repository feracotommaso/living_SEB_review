# Living SEB app on the department ShinyProxy server

The department server runs Shiny apps with ShinyProxy: each app is a Docker
image stored in a Harbor registry reachable through the department VPN, and
ShinyProxy starts one container per user session. The technician adds a new
app to ShinyProxy by hand; after that, pushing a new `latest` image is normally
enough, because ShinyProxy pulls the image when it starts a container.

## What the image contains

- `rocker/r-ver` R 4.5.1 with pandoc (for the HTML reports).
- The app packages, pinned through Posit Package Manager snapshots that mirror
  the library used for the shinyapps.io release (`install_packages.R`).
- The `app/` folder only. Data, codebooks and bibliography are downloaded from
  GitHub when a container starts, exactly as on shinyapps.io, so monthly data
  updates need no new image. Code changes do.
- The app listens on port 3838 and runs as a non-root user.

## Registry settings (local, not versioned)

The registry address and the Harbor project are kept out of the repository.
Copy `registry.example.psd1` to `registry.local.psd1` in this folder and fill
in the values received from the technician; `registry.local.psd1` is
Git-ignored. `-Registry` and `-Project` arguments override the file. The
Harbor project must exist first: create it in the Harbor web interface, as the
shared `library` project is not writable for ordinary users.

## Build, test and push

Run from the repository root in PowerShell, with Docker Desktop running:

```powershell
powershell -ExecutionPolicy Bypass -File .\deploy\shinyproxy\build_push.ps1 -Test
```

opens the app on <http://localhost:3838>. To publish, connect the VPN and run:

```powershell
powershell -ExecutionPolicy Bypass -File .\deploy\shinyproxy\build_push.ps1 -Push
```

The script tags the image with the `app_version` in `app/global.R` and with
`latest`, logs in to Harbor (it asks for your username and password) and pushes
both tags to `<registry>/<project>/livingsebapp`.

### Certificate errors (`x509: certificate signed by unknown authority`)

Harbor's certificate is signed by the department's internal root CA (not the
VPN CA), which Windows does not trust. Either:

1. **Trust the CA (preferred).** Obtain the internal root CA certificate
   directly from the technician, install it for the current user under
   *Trusted Root Certification Authorities*, and restart Docker Desktop.
2. **Mark the registry as insecure.** In Docker Desktop → Settings → Docker
   Engine, add `"insecure-registries": ["<registry>"]` to the JSON (mind the
   comma after the preceding entry) and Apply & restart. With the containerd
   image store enabled this is not enough: `docker login` succeeds but
   `docker push` still fails when fetching the token (`/service/token`).
   Untick Settings → General → *Use containerd for pulling and storing
   images*, restart, and rebuild (images built in the containerd store are no
   longer visible). This is the setup used for the first push (December 2026).

## After the push

The technician registers a new app in ShinyProxy by hand; until then the
ShinyProxy page shows "There are no apps available for you". Once registered,
later pushes of `latest` are picked up when ShinyProxy starts new containers.

To change the app, edit `app/` as usual (and `app_version` in `app/global.R`),
then rebuild and push. Data updates need no new image. A new R package used by
the app must also be added to `install_packages.R`; run the script with `-Test`
first to catch missing packages.

## Information for the technician

- Image: `<registry>/<project>/livingsebapp:latest` (versioned tags also pushed).
- Container port: 3838; no command override needed.
- Outbound HTTPS to `raw.githubusercontent.com` is required at start-up.
- Start-up loads the data and takes some seconds; MASEM fitting is the most
  memory-intensive operation.
