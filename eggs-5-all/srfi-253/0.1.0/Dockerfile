# Dockerfile for srfi-253
#
# Instructions:
#
#    docker build \
#        -f Dockerfile \
#        -t registry.gitlab.com/thatgeoguy/srfi-253:latest \
#        -t registry.gitlab.com/thatgeoguy/srfi-253:VERSION .
#
#    docker push registry.gitlab.com/thatgeoguy/srfi-253:latest
#    docker push registry.gitlab.com/thatgeoguy/srfi-253:VERSION

FROM alpine:latest
RUN set -eux; \
    # Install chicken \
    apk add make mold chicken; \
    # \
    # Install beaker (chicken-clean, chicken-lint) \
    chicken-install beaker; \
    # \
    # Dependencies for transducers \
    chicken-install r7rs; \
    # \
    # Test dependencies for transducers \
    chicken-install srfi-64;

LABEL org.opencontainers.image.authors="Jeremy Steward <jeremy@thatgeoguy.ca>"
LABEL org.opencontainers.image.version="0.3.0"
LABEL org.opencontainers.image.licenses="MIT"
LABEL org.opencontainers.image.title="SRFI-253: Data (Type-)Checking"
LABEL org.opencontainers.image.description="Docker image for srfi-253 CHICKEN port"

CMD ["sh"]
