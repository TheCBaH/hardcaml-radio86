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
