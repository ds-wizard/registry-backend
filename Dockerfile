# libxml2 from Ubuntu's own source package, built without ICU (the distribution's links 37 MB of ICU),
# cross-compiled on the build platform so no stage of the image needs emulation
FROM --platform=$BUILDPLATFORM ubuntu:24.04 AS libxml2
ARG BUILDARCH
ARG TARGETARCH
RUN case "$TARGETARCH" in amd64) HOST=x86_64-linux-gnu ;; arm64) HOST=aarch64-linux-gnu ;; esac \
 && if [ "$BUILDARCH" = "$TARGETARCH" ]; then CC_PACKAGES="gcc libc6-dev"; else CC_PACKAGES="gcc-$(echo $HOST | tr _ -) libc6-dev-$TARGETARCH-cross"; fi \
 && sed -i 's/^Types: deb$/Types: deb deb-src/' /etc/apt/sources.list.d/ubuntu.sources \
 && apt-get update \
 && apt-get -qq -y install --no-install-recommends $CC_PACKAGES make autoconf automake libtool pkg-config dpkg-dev \
 && mkdir /src && cd /src && apt-get -qq source libxml2 \
 && cd libxml2-*/ && autoreconf -fi \
 && eval "$(DEB_HOST_ARCH=$TARGETARCH dpkg-buildflags --export=sh)" \
 && ./configure --host=$HOST --without-icu --without-python --without-zlib --without-lzma --disable-static \
 && make -j"$(nproc)" libxml2.la \
 && mkdir -p /out/usr/lib/$HOST \
 && cp -L .libs/libxml2.so.2 /out/usr/lib/$HOST/ \
 && $HOST-strip --strip-unneeded /out/usr/lib/$HOST/libxml2.so.2

# Chiseled Ubuntu 24.04: only the files of the libraries the binary loads (glibc and Python 3.12 as on
# the CI runners), no shell and no package manager; a new native dependency needs its slice here
FROM --platform=$BUILDPLATFORM ubuntu:24.04 AS rootfs
ARG BUILDARCH
ARG TARGETARCH
ARG CHISEL_VERSION=v1.5.1
RUN apt-get update \
 && apt-get -qq -y install --no-install-recommends ca-certificates curl jq zstd \
 && case "$BUILDARCH" in \
      amd64) SUM=89612f46de83e850aae11fca26a32a22cc2964891f2cc538211b906787d2b83e4496fa203a5074e06a9932f1fbe84a73 ;; \
      arm64) SUM=5beb26c4ce29741493e7481139742b1af1b087eab043d102313d9a5caaf665169678db4c980a62098376841220f15577 ;; \
    esac \
 && curl -fsSL -o /tmp/chisel.tar.gz https://github.com/canonical/chisel/releases/download/$CHISEL_VERSION/chisel_${CHISEL_VERSION}_linux_$BUILDARCH.tar.gz \
 && echo "$SUM  /tmp/chisel.tar.gz" | sha384sum -c - \
 && tar -xzf /tmp/chisel.tar.gz -C /usr/local/bin chisel \
 && mkdir /rootfs \
 && chisel cut --release ubuntu-24.04 --arch "$TARGETARCH" --root /rootfs \
      base-files_base base-files_release-info base-files_chisel base-passwd_data \
      ca-certificates_data netbase_config libc-bin_locale libc-bin_nsswitch curl_bins \
      libc6_libs libgcc-s1_libs libgmp10_libs liblzma5_libs zlib1g_libs libpq5_libs libpython3.12t64_libs \
      libpython3.12-stdlib_core libpython3.12-stdlib_all-os libpython3.12-stdlib_concurrency \
      libpython3.12-stdlib_crypto libpython3.12-stdlib_custom-interpreters libpython3.12-stdlib_data-persistence \
      libpython3.12-stdlib_data-types libpython3.12-stdlib_debug libpython3.12-stdlib_development-tools \
      libpython3.12-stdlib_distribution libpython3.12-stdlib_file-formats libpython3.12-stdlib_filesys \
      libpython3.12-stdlib_frameworks libpython3.12-stdlib_importing libpython3.12-stdlib_internet \
      libpython3.12-stdlib_ipc libpython3.12-stdlib_language libpython3.12-stdlib_markup-tools \
      libpython3.12-stdlib_multimedia libpython3.12-stdlib_net-data libpython3.12-stdlib_numeric \
      libpython3.12-stdlib_pydoc libpython3.12-stdlib_text libpython3.12-stdlib_unix libpython3.12-stdlib_extras \
 && echo 'user:x:10000:10001::/app:/usr/sbin/nologin' >> /rootfs/etc/passwd \
 && echo 'user:x:10001:' >> /rootfs/etc/group
# dpkg records of the cut packages, from the chisel manifest in the distroless layout, so image
# scanners match Ubuntu's package versions (with their backported fixes) instead of the bare binaries
RUN mkdir -p /rootfs/var/lib/dpkg/status.d && cd /rootfs \
 && zstd -dc var/lib/chisel/manifest.wall > /tmp/manifest.jsonl \
 && jq -r 'select(.kind == "package") | "\(.name) \(.version) \(.arch)"' /tmp/manifest.jsonl \
  | while read -r NAME VERSION ARCH; do \
      SOURCE=$(apt-cache show "$NAME=$VERSION" 2>/dev/null | sed -n 's/^Source: //p' | head -n 1); \
      { printf 'Package: %s\nStatus: install ok installed\nVersion: %s\nArchitecture: %s\n' "$NAME" "$VERSION" "$ARCH"; \
        [ -z "$SOURCE" ] || printf 'Source: %s\n' "$SOURCE"; } > var/lib/dpkg/status.d/$NAME; \
      jq -r --arg slice "${NAME}_" 'select(.kind == "path" and .sha256 != null and any(.slices[]; startswith($slice))) | .path[1:]' /tmp/manifest.jsonl \
        | xargs -r md5sum > var/lib/dpkg/status.d/$NAME.md5sums; \
    done

FROM scratch
COPY --from=rootfs /rootfs /
COPY --from=libxml2 /out /

WORKDIR /app

HEALTHCHECK --interval=5m --timeout=10s \
  CMD ["curl", "-f", "http://localhost:3000/"]

# Set up env
ENV LC_ALL=C.UTF-8 \
    LANG=C.UTF-8 \
    APPLICATION_CONFIG_PATH=/app/config/application.yml \
    BUILD_INFO_PATH=/app/config/build-info.yml \
    PYTHONPATH=/app/lib \
    LD_LIBRARY_PATH=/app/lib

# Add dist folder with the binary, config and native libraries - one dist per
# target architecture, each built natively (TARGETARCH is amd64 or arm64)
ARG TARGETARCH
ADD dist-$TARGETARCH /app/

USER 10000:10001

CMD ["/app/registry-server-bin"]
