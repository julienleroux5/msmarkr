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
