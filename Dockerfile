FROM docker.io/jetpackio/devbox:latest

# Installing your devbox project
WORKDIR /code
USER root:root
RUN mkdir -p /code && chown ${DEVBOX_USER}:${DEVBOX_USER} /code
USER ${DEVBOX_USER}:${DEVBOX_USER}
COPY --chown=${DEVBOX_USER}:${DEVBOX_USER} devbox.json devbox.lock ./

RUN devbox run -- echo "Installed Packages." && nix-store --gc

COPY --chown=${DEVBOX_USER}:${DEVBOX_USER} build/clexdraw build/libbarium-ext.so ./build/

ENV FONTCONFIG_FILE=/code/.devbox/nix/profile/default/etc/fonts/fonts.conf
RUN test -x build/clexdraw && test -s build/libbarium-ext.so && test -r "$FONTCONFIG_FILE"

ENTRYPOINT ["devbox", "run", "--", "/code/build/clexdraw"]
