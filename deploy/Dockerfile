# The prebuilt server (glibc 2.43+), its client bundle and static files.
# Build it from a directory that holds this file, entrypoint.sh and app/ (see the README).
# The server links libsqlite3: check with `ldd main.exe` after adding a C library.
FROM debian:sid-slim
RUN apt-get update && apt-get install -y --no-install-recommends libsqlite3-0 ca-certificates && rm -rf /var/lib/apt/lists/*
COPY app /app
COPY entrypoint.sh /entrypoint.sh
RUN chmod +x /entrypoint.sh /app/_build/default/server/main.exe
CMD ["/entrypoint.sh"]
