FROM debian:13
RUN set -eux;\
    apt-get update;\
    env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends\
  ca-certificates\
  curl\
  g++\
  gcc\
  git\
  iverilog\
  libatomic1\
  libffi-dev\
  libgmp-dev\
  make\
  mame\
  patch\
  pkg-config\
  python3\
  unzip\
  verilator\
  xz-utils\
;\
    apt-get clean -y; rm -rf /var/lib/apt/lists/*;\
    echo DONE

# yosys, nextpnr and fpga-as: the static musl tools of a devcontainer.openxc7 release, pinned by tag
# and SHA-256 (the release's SHA256SUMS). Device databases are separate archives and not installed.
ARG OPENXC7_TAG=v0.0.3
ARG OPENXC7_SHA256_AMD64=0a0c759da6c4310b2fc6c9d1fc931187c8744753723336c734f4d69d06564406
ARG OPENXC7_SHA256_ARM64=76389fdef73519e88941b9da9fa76e738758ff45c4110f55564638fa66e576c0
RUN set -eux;\
    case "$(dpkg --print-architecture)" in\
    amd64) arch=x86_64 sha=$OPENXC7_SHA256_AMD64 ;;\
    arm64) arch=aarch64 sha=$OPENXC7_SHA256_ARM64 ;;\
    *) exit 1 ;;\
    esac;\
    url=https://github.com/TheCBaH/devcontainer.openxc7/releases/download/$OPENXC7_TAG;\
    curl -fsSL --retry 6 --retry-all-errors --retry-delay 10 -o /tmp/openxc7.tar.xz\
  "$url/openxc7-linux-$arch-musl.tar.xz";\
    echo "$sha  /tmp/openxc7.tar.xz" | sha256sum -c -;\
    mkdir -p /opt/openxc7;\
    tar -xJf /tmp/openxc7.tar.xz -C /opt/openxc7 --no-same-owner;\
    rm /tmp/openxc7.tar.xz;\
    ln -s /opt/openxc7/bin/* /usr/local/bin/;\
    yosys -V

# Node from the official tarball, checked against the release's SHASUMS256.txt.
ARG NODE_VERSION=26.15.0
ARG NODE_SHA256_AMD64=8cca2e7a67e8e7d21ba7929638b18c5ad1c77a3229c1105b687dd1522b7c3fc6
ARG NODE_SHA256_ARM64=9e5b85bcf94d014fa1790a3215f9d72974ad5832fa9f9b9459fa01d415fd30af
RUN set -eux;\
    case "$(dpkg --print-architecture)" in\
    amd64) arch=x64 sha=$NODE_SHA256_AMD64 ;;\
    arm64) arch=arm64 sha=$NODE_SHA256_ARM64 ;;\
    *) exit 1 ;;\
    esac;\
    curl -fsSL --retry 6 --retry-all-errors --retry-delay 10 -o /tmp/node.tar.xz\
  "https://nodejs.org/dist/v$NODE_VERSION/node-v$NODE_VERSION-linux-$arch.tar.xz";\
    echo "$sha  /tmp/node.tar.xz" | sha256sum -c -;\
    tar -xJf /tmp/node.tar.xz -C /usr/local --strip-components=1 --no-same-owner;\
    rm /tmp/node.tar.xz;\
    node --version

# The emsdk toolchain archive without the emsdk installer, which verifies no checksum and brings its
# own Node. EMSCRIPTEN_HASH is what emsdk's emscripten-releases-tags.json gives for EMSDK_VERSION.
ARG EMSDK_VERSION=7.0.5
ARG EMSCRIPTEN_HASH=0c579737e35d4ae5609d3984dbda51ac113f7dff
ARG EMSDK_SHA256_AMD64=7f9040402eddaa48a673ba1d4268a83b3271222fe6534d7d579f8607e715ebd0
ARG EMSDK_SHA256_ARM64=d19f4fec77700404906aa4a09a423e4f703c50832ef11761afb3b55cf78758ad
ENV PATH=/opt/emsdk/upstream/emscripten:$PATH
RUN set -eux;\
    case "$(dpkg --print-architecture)" in\
    amd64) suffix= sha=$EMSDK_SHA256_AMD64 ;;\
    arm64) suffix=-arm64 sha=$EMSDK_SHA256_ARM64 ;;\
    *) exit 1 ;;\
    esac;\
    url=https://storage.googleapis.com/webassembly/emscripten-releases-builds/linux/$EMSCRIPTEN_HASH;\
    curl -fsSL --retry 6 --retry-all-errors --retry-delay 10 -o /tmp/emsdk.tar.xz\
  "$url/wasm-binaries$suffix.tar.xz";\
    echo "$sha  /tmp/emsdk.tar.xz" | sha256sum -c -;\
    mkdir -p /opt/emsdk/upstream;\
    tar -xJf /tmp/emsdk.tar.xz -C /opt/emsdk/upstream --strip-components=1 --no-same-owner;\
    rm /tmp/emsdk.tar.xz;\
    printf "%s\n"\
  "NODE_JS = '/usr/local/bin/node'"\
  "LLVM_ROOT = '/opt/emsdk/upstream/bin'"\
  "BINARYEN_ROOT = '/opt/emsdk/upstream'"\
  "EMSCRIPTEN_ROOT = '/opt/emsdk/upstream/emscripten'"\
  > /opt/emsdk/.emscripten;\
    emcc --version | grep -F " $EMSDK_VERSION ";\
    chmod -R a+rwX /opt/emsdk/upstream/emscripten/cache

# Headless Chromium only; web tests must pin the same Playwright version.
ARG PLAYWRIGHT_VERSION=1.66.0
ENV PLAYWRIGHT_BROWSERS_PATH=/opt/ms-playwright
RUN set -eux;\
    npm install -g --no-fund --no-audit playwright@$PLAYWRIGHT_VERSION;\
    install -d -m 0777 $PLAYWRIGHT_BROWSERS_PATH $PLAYWRIGHT_BROWSERS_PATH/.links;\
    playwright install --with-deps --only-shell chromium;\
    chmod -R a+rX $PLAYWRIGHT_BROWSERS_PATH;\
    apt-get clean; rm -rf /var/lib/apt/lists/* /root/.npm;\
    playwright --version
