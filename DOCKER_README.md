# Docker Deployment for msmarkr Package

This branch contains the Docker configuration for deploying the MarkerTable app as a containerized service using the msmarkr R package.

## Building the Docker Image

```bash
docker build -t msmarkr-app .
```

## Running the Container

```bash
docker run -p 3838:3838 -d msmarkr-app
```

## Accessing the Application

After running the container, access the application at:
```
http://localhost:3838
```

## Key Differences from Original Docker Setup

1. **Package-based deployment**: The app is now installed and run as an R package
2. **Unified structure**: All app files are properly organized in the package structure
3. **Simplified deployment**: Uses the package's `run_markertable_app()` function

## Development Notes

- The Dockerfile installs all package dependencies and builds the package
- The shiny app files are copied from `inst/shiny-app/` to the container's working directory
- The app is launched using the package's export function: `msmarkr::run_markertable_app()`

## Environment Variables

You can customize the deployment by setting environment variables:

```bash
docker run -p 3838:3838 -e PORT=8080 -d msmarkr-app
```

Then modify the CMD in Dockerfile to use the environment variable.

## Maintenance

To update the Docker image with new package versions:
1. Pull the latest package source
2. Update the version in DESCRIPTION if needed
3. Rebuild the Docker image

## renv.lock - Reproducible Environment

The `renv.lock` file ensures reproducible Docker builds by locking all R package versions. This is critical for:

- **Consistent deployments**: Same package versions across all containers
- **Python integration**: Ensures reticulate and plotly versions compatible with Python environment
- **Production stability**: Prevents unexpected behavior from package updates

### How renv Works in Docker

1. **Dependency locking**: `renv.lock` specifies exact versions of all packages
2. **Reproducible restoration**: `renv::restore()` installs the exact same environment
3. **Fallback**: If renv restore fails, it falls back to `devtools::install()`

### Managing renv.lock

- **Update dependencies**: Run `renv::snapshot()` after adding new packages
- **Add new packages**: Use `renv::install("package-name")`
- **Check status**: Use `renv::status()` to see what's changed

### Docker Build Process

1. Installs renv package manager
2. Sets up Python environment with plotly and kaleido
3. Attempts to restore exact environment from renv.lock
4. Falls back to devtools install if needed
5. Copies the shiny app files
6. Launches the app using the installed package

### Development vs Production

- **Development**: You might want to exclude renv.lock from .dockerignore temporarily
- **Production**: Always include renv.lock for reproducible builds
