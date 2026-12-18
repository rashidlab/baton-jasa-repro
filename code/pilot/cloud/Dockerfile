# Cloud portability prototype image (PI ruling 2026-10-21m Part 2). Build context: build_context.sh output.
#   docker build -t atbo-cloud:proto -f pilot/cloud/Dockerfile ~/pilot_r1/cloud/ctx
# Matches the shared university cluster where it is known (module load gcc/12.2.0 r/4.5.0; R lib64 build with libopenblasp-r0.3.27;
# evolveTrial compiled with g++ 12.2.0 -std=gnu++17 -g -O2 -fpic; CRAN dependencies built 2026-02-05/07):
#   base       Debian 12 (bookworm), whose system compiler is GCC 12.2.0 (the shared university cluster module version)
#   BLAS       OpenBLAS 0.3.27, pthreads build (the shared university cluster: libopenblasp-r0.3.27.so), DYNAMIC_ARCH (runtime kernel
#              dispatch; TARGET=HASWELL only sets the build baseline, since 0.3.27 cannot detect this laptop CPU)
#   R          4.5.0 from source, --enable-R-shlib, BLAS and LAPACK = that OpenBLAS (R 4.5.0's internal LAPACK
#              needs dgemmtr_, which OpenBLAS 0.3.27 lacks, so the shared university cluster's R must also use OpenBLAS LAPACK)
#   CRAN       Posit Package Manager snapshot 2026-02-06 (versions equal the shared university cluster library where recorded:
#              DiceKriging 1.6.1, hetGP 1.1.8, lhs 1.2.0, randtoolbox 2.0.5, dplyr 1.2.0, tibble 3.3.1, Rcpp 1.1.1,
#              RcppArmadillo 15.2.3-1, data.table 1.18.2.1, yaml 2.3.12); packages with compiled numerics are built
#              from source with GCC 12.2.0, the rest are snapshot binaries for bookworm
#   libraries  /opt/lib/{frozen,p6,m4,m1}: BATON v0.4.0 + one evolveTrial build each (same layout as the shared university cluster's
#              R_libs_frozen, R_libs_p6recert, R_libs_verify_m4, R_libs_verify_m1); CRAN packages in R's site library
FROM debian:bookworm@sha256:854dd8ab51d62866dbd8f5431d15ce77b12983a2a4a1e1fe43a2395dc7ef9f61

ARG DEBIAN_FRONTEND=noninteractive
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl wget git patch make perl file xz-utils bzip2 \
      gcc-12 g++-12 gfortran-12 gcc g++ gfortran \
      libpcre2-dev liblzma-dev libbz2-dev zlib1g-dev libcurl4-openssl-dev libicu-dev libssl-dev libreadline-dev \
      libxml2-dev libfontconfig1-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev libpng-dev libtiff5-dev \
      libjpeg-dev libwebp-dev libuv1-dev pkg-config tzdata locales iproute2 util-linux procps time \
 && rm -rf /var/lib/apt/lists/* \
 && gcc --version | head -1 && g++ --version | head -1

# OpenBLAS 0.3.27 (pthreads)
RUN cd /tmp && curl -fsSL -o ob.tgz https://github.com/OpenMathLib/OpenBLAS/releases/download/v0.3.27/OpenBLAS-0.3.27.tar.gz \
 && echo "aa2d68b1564fe2b13bc292672608e9cdeeeb6dc34995512e65c3b10f4599e897  ob.tgz" > ob.sha && sha256sum -c ob.sha \
 && tar xzf ob.tgz && cd OpenBLAS-0.3.27 \
 && { make -j"$(nproc)" TARGET=HASWELL DYNAMIC_ARCH=1 USE_OPENMP=0 USE_THREAD=1 NUM_THREADS=128 > /tmp/ob.log 2>&1 || { tail -40 /tmp/ob.log; exit 1; }; } \
 && make PREFIX=/opt/openblas TARGET=HASWELL DYNAMIC_ARCH=1 USE_OPENMP=0 USE_THREAD=1 NUM_THREADS=128 install > /dev/null \
 && cd / && rm -rf /tmp/ob* /tmp/OpenBLAS-0.3.27 && ls /opt/openblas/lib
ENV LD_LIBRARY_PATH=/opt/openblas/lib

# R 4.5.0 from source
RUN cd /tmp && curl -fsSL -o R.tgz https://cran.r-project.org/src/base/R-4/R-4.5.0.tar.gz \
 && echo "3b33ea113e0d1ddc9793874d5949cec2c7386f66e4abfb1cef9aec22846c3ce1  R.tgz" > R.sha && sha256sum -c R.sha \
 && tar xzf R.tgz && cd R-4.5.0 \
 && { ./configure --prefix=/opt/R/4.5.0 --enable-R-shlib --enable-memory-profiling \
      --with-blas="-L/opt/openblas/lib -lopenblas" --with-lapack --without-x --with-readline=no --with-recommended-packages \
      > /tmp/R-configure.log 2>&1 || { tail -30 /tmp/R-configure.log; exit 1; }; } \
 && { make -j"$(nproc)" > /tmp/R-make.log 2>&1 || { tail -40 /tmp/R-make.log; exit 1; }; } && make install > /dev/null \
 && cd / && rm -rf /tmp/R-4.5.0 /tmp/R.tgz && ln -s /opt/R/4.5.0/bin/R /usr/local/bin/R && ln -s /opt/R/4.5.0/bin/Rscript /usr/local/bin/Rscript \
 && Rscript -e 'cat(R.version.string, "\n"); print(La_library()); print(extSoftVersion()["BLAS"])'

# CRAN dependencies from the 2026-02-06 snapshot
COPY harness/pilot/cloud/install_cran.R /tmp/install_cran.R
RUN Rscript /tmp/install_cran.R && rm /tmp/install_cran.R

# Sources (BATON v0.4.0, evolveTrial engines, F0 worktree, harness)
COPY BATON /opt/atbo/src/BATON
COPY engine /opt/atbo/src/engine
COPY f0 /opt/atbo/f0
COPY harness /opt/atbo/harness
COPY CONTEXT_PROVENANCE.txt /opt/atbo/CONTEXT_PROVENANCE.txt

# Four libraries, each BATON v0.4.0 + one evolveTrial build (R CMD INSTALL --no-multiarch, as verify_build_lib.sbatch)
RUN set -e; mkdir -p /opt/atbo/install_logs; \
    for L in frozen:evolveTrial_422eb40 p6:evolveTrial_p6 m4:evolveTrial_m4 m1:evolveTrial_m1; do \
      lib=/opt/lib/${L%%:*}; tree=/opt/atbo/src/engine/${L#*:}; mkdir -p "$lib"; \
      R CMD INSTALL --no-multiarch -l "$lib" /opt/atbo/src/BATON > /opt/atbo/install_logs/BATON_${L%%:*}.log 2>&1; \
      R CMD INSTALL --no-multiarch -l "$lib" "$tree" > /opt/atbo/install_logs/evolveTrial_${L%%:*}.log 2>&1; \
    done; \
    git config --system --add safe.directory '*'; \
    chmod -R a-w /opt/lib /opt/atbo/src /opt/atbo/harness

COPY harness/pilot/cloud/write_manifest.sh /opt/atbo/write_manifest.sh
RUN bash /opt/atbo/write_manifest.sh > /opt/atbo/MANIFEST.txt && cat /opt/atbo/MANIFEST.txt
ENV LANG=C.UTF-8 TZ=America/New_York
WORKDIR /opt/atbo
