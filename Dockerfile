# Stage 1: Build Lean 4 native rule engine binary
FROM debian:bookworm-slim AS lean-builder

RUN apt-get update && apt-get install -y --no-install-recommends \
    curl ca-certificates git build-essential \
    && rm -rf /var/lib/apt/lists/*

ENV ELAN_HOME=/usr/local/elan
ENV PATH="/usr/local/elan/bin:${PATH}"

WORKDIR /app
COPY lean-toolchain lakefile.toml lake-manifest.json ./

RUN curl -sSf https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh \
    | sh -s -- -y --default-toolchain none \
    && elan toolchain install "$(cat lean-toolchain)" \
    && elan default "$(cat lean-toolchain)"

COPY Main.lean Agricola.lean ./
COPY Agricola ./Agricola

RUN lake build agricola

# Stage 2: Build Vite + React + TypeScript PWA
FROM node:22-slim AS web-builder

WORKDIR /web
COPY web/package.json web/package-lock.json ./
RUN npm ci
COPY web ./
RUN npm run build

# Stage 3: Minimal Python runtime serving API + static PWA + Lean binary
FROM python:3.12-slim-bookworm AS runtime

WORKDIR /app
COPY server/requirements.txt ./server/requirements.txt
RUN pip install --no-cache-dir -r ./server/requirements.txt

COPY --from=lean-builder /app/.lake/build/bin/agricola ./.lake/build/bin/agricola
COPY server ./server
COPY --from=web-builder /web/dist ./web/dist

ENV HOST=0.0.0.0
ENV PORT=8080
ENV AUTH_MODE=firebase
ENV STORAGE_MODE=firestore
ENV PYTHONUNBUFFERED=1

EXPOSE 8080
CMD ["python3", "server/app.py"]
