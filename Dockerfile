# GHC 9.14.1, Cabal 3.16.1.0, Stack 3.11.1; Linux amd64 and arm64.
# https://github.com/haskell/docker-haskell/tree/870b06856b1f4dfc09cd710ab9c680060d25e202/9.14/slim-bookworm
FROM haskell:9.14.1-slim-bookworm@sha256:0ab6a64546d7cddfe30cea87eb1aeb9155f468c8aaf53a9b2d4d77c597a429ec

ENV LANG=C.UTF-8
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        libpcre3-dev=2:8.39-15 libsqlite3-dev=3.40.1-2+deb12u2 pkg-config=1.8.1-1 \
    && rm -rf /var/lib/apt/lists/* \
    && useradd --create-home --uid 1000 codewarrior \
    && mkdir -p /workspace /opt/haskell /opt/cabal \
    && chown codewarrior:codewarrior /workspace /opt/haskell /opt/cabal

WORKDIR /opt/haskell
USER codewarrior
ENV USER=codewarrior HOME=/home/codewarrior CABAL_DIR=/opt/cabal
ENV PATH=/opt/cabal/bin:/opt/ghc/9.14.1/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

# These are the existing public Codewars APIs, verified before extraction.
RUN curl -fsSL https://codeload.github.com/codewars/hspec-formatters-codewars/tar.gz/refs/tags/v0.3.0 -o formatter.tar.gz \
    && echo 'c7572cf25789bf5b153195813fbbb3b9509ba693bccfb1db521ee09364f8b173  formatter.tar.gz' | sha256sum -c - \
    && tar xzf formatter.tar.gz \
    && curl -fsSL https://codeload.github.com/codewars/hspec-codewars/tar.gz/refs/tags/v0.1.0 -o helpers.tar.gz \
    && echo '3c29ea2a255aef452e95655dbfbba2c168b2c44afbdad5b76729de3c0061d77b  helpers.tar.gz' | sha256sum -c - \
    && tar xzf helpers.tar.gz \
    && rm formatter.tar.gz helpers.tar.gz

# A mirror may be selected for constrained networks; Cabal still verifies Hackage signatures.
ARG HACKAGE_URL=https://hackage.haskell.org/
RUN cabal user-config init \
    && sed -i "s|url: http://hackage.haskell.org/|url: ${HACKAGE_URL}|" /opt/cabal/config \
    && cabal update

COPY --chown=codewarrior:codewarrior rootfs/opt/haskell/challenge.cabal rootfs/opt/haskell/cabal.project rootfs/opt/haskell/cabal.project.freeze ./
COPY --chown=codewarrior:codewarrior rootfs/opt/haskell/src/ src/
RUN cabal build all --enable-tests \
    && cp .ghc.environment.* environment \
    && mkdir -p /opt/cabal/bin \
    && find /opt/cabal/store -type f -path '*/bin/hspec-discover' -exec cp '{}' /opt/cabal/bin/hspec-discover ';'

# Direct ghc/runghc calls use the prebuilt package set without a runtime resolver.
ENV GHC_ENVIRONMENT=/opt/haskell/environment
COPY --chown=codewarrior:codewarrior rootfs/workspace/ /workspace/
COPY --chown=codewarrior:codewarrior rootfs/opt/haskell/smoke/ smoke/
RUN sh /opt/haskell/smoke/run.sh
WORKDIR /workspace
