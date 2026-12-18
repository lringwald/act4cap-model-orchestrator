# =============================================================================
# Dockerfile — Container image for Act4Cap Orchestrator on WKUBE cluster
# =============================================================================
FROM rocker/geospatial:4.4.1

LABEL description="Act4Cap Orchestrator: Cascading Gamble Downscaling -> SWAT+ -> Biodiversity Link"

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
      libopenblas-dev liblapack-dev ca-certificates git curl jq \
      python3 python-is-python3 python3-pip \
      python3-numpy python3-pandas python3-xarray \
      python3-rasterio python3-geopandas python3-shapely python3-rtree \
      wine64 wine \
 && pip3 install --no-cache-dir rioxarray \
 && python3 -c "import rasterio, geopandas, shapely, xarray, rioxarray, rtree; print('>>> Verified Python geospatial stack for SWAT+')" \
 && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY init.R /app/init.R
RUN Rscript /app/init.R

COPY . /app

# Code state of the repository (tools/code_state.py), computed before anything else writes into /app. Every stage stamp
# carries it (R/run_identity.R): outputs are reused only by a run of the identical code. .build_id is its short form.
RUN python3 /app/tools/code_state.py /app > /app/.code_state.json \
 && python3 -c "import json;print(json.load(open('/app/.code_state.json'))['state'][:12])" > /app/.build_id \
 && cat /app/.code_state.json

# Verify and install ACT4CAPbiodiversity package from vendored source
RUN if [ -d "/app/vendor/ACT4CAPbiodiversity" ]; then \
      R CMD INSTALL /app/vendor/ACT4CAPbiodiversity; \
    else \
      echo "ERROR: /app/vendor/ACT4CAPbiodiversity missing" >&2 && exit 1; \
    fi

# Install the vendored cascade-core engine: the submodule pin of the vendored gamble-cascade commit
# (vendor/gamble-cascade/VENDOR_PROVENANCE.json); there is no other copy.
# The commit is written into the installed DESCRIPTION (RemoteSha) of a build copy, so the run can check and record it
# (R/cascade_interface.R); the vendored files stay byte-identical to upstream.
# Upstream does not track the generated src/RcppExports.cpp (devtools::install regenerates it), so the build copy
# regenerates it with Rcpp::compileAttributes() before R CMD INSTALL; without it the C++ routines are not registered
# and the zonal swaps fail at run time. The install is then checked to register every routine R/RcppExports.R calls.
RUN set -e; \
    SRC=/app/vendor/gamble-cascade/external/cascade-core; \
    [ -f "$SRC/DESCRIPTION" ] || { echo "ERROR: vendored cascade-core missing" >&2; exit 1; }; \
    SHA="$(python3 -c 'import json;print(json.load(open("/app/vendor/gamble-cascade/VENDOR_PROVENANCE.json"))["cascade_core_commit"])')"; \
    rm -rf /tmp/cascade-core-build && cp -a "$SRC" /tmp/cascade-core-build; \
    printf 'RemoteType: git\nRemoteUrl: https://github.com/lringwald/cascade-core\nRemoteSha: %s\n' "$SHA" >> /tmp/cascade-core-build/DESCRIPTION; \
    Rscript -e "Rcpp::compileAttributes('/tmp/cascade-core-build')"; \
    [ -f /tmp/cascade-core-build/src/RcppExports.cpp ] || { echo "ERROR: compileAttributes wrote no src/RcppExports.cpp" >&2; exit 1; }; \
    R CMD INSTALL /tmp/cascade-core-build; \
    rm -rf /tmp/cascade-core-build; \
    Rscript -e "stopifnot(identical(utils::packageDescription('cascadecore')\$RemoteSha, '$SHA'))"; \
    Rscript -e "ns <- asNamespace('cascadecore'); \
      want <- grep('^_cascadecore_', unique(unlist(lapply(ls(ns), function(f) { b <- get(f, ns); if (is.function(b)) all.names(body(b)) }))), value = TRUE); \
      have <- names(getDLLRegisteredRoutines(getLoadedDLLs()[['cascadecore']])\$.Call); \
      miss <- setdiff(want, have); \
      if (!length(want) || length(miss)) stop('cascadecore native routines not registered: ', paste(if (length(miss)) miss else '(none found)', collapse = ', ')); \
      cat('cascadecore native routines registered:', paste(want, collapse = ', '), '\n')"

# Verify vendored SWAT+ Python toolkit and Wine runtime for Windows SWAT+ binary
RUN if [ ! -f "/app/vendor/act4cap-swatplus/0_run_pipeline.py" ]; then \
      echo "ERROR: /app/vendor/act4cap-swatplus/0_run_pipeline.py missing" >&2 && exit 1; \
    fi \
 && python3 -m py_compile /app/vendor/act4cap-swatplus/*.py \
 && wine64 --version

# Ensure executable permissions for unprivileged cluster runner
RUN chmod +x /app/entrypoint.sh /app/tools/gen_config.R \
 && chmod -R a+rwX /app

# Build fingerprint: the first 12 characters of the code state (written after COPY above)
RUN chmod a+r /app/.build_id /app/.code_state.json && echo "Act4Cap build id: $(cat /app/.build_id)"

# Setup entrypoint shim on system PATH
RUN printf '#!/bin/sh\nexec /app/entrypoint.sh "$@"\n' > /usr/local/bin/entrypoint.sh \
 && chmod 0755 /usr/local/bin/entrypoint.sh \
 && ln -s /usr/local/bin/entrypoint.sh /usr/local/bin/act4cap-run

ENV APP_DIR=/app
ENTRYPOINT ["/app/entrypoint.sh"]
