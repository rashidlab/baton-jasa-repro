#!/bin/bash
# write_manifest.sh -- version manifest of the image (run at build; copy kept at /opt/atbo/MANIFEST.txt).
set -euo pipefail
m() { md5sum < "$1" | cut -c1-32; }
echo "# atbo cloud image manifest $(date -Is)"
echo "## system"
echo "debian $(cat /etc/debian_version)"
echo "gcc $(gcc -dumpfullversion) | g++ $(g++ -dumpfullversion) | gfortran $(gfortran -dumpfullversion)"
dpkg-query -W -f='${Package} ${Version}\n' gcc-12 g++-12 gfortran-12 libc6 libstdc++6 libgfortran5 zlib1g libicu72 libpcre2-8-0 git
echo "openblas $(ls /opt/openblas/lib/libopenblas*.so* | xargs -n1 basename | tr '\n' ' ')"
echo "## R"
Rscript -e 'cat(R.version.string, "\n"); cat("BLAS", extSoftVersion()[["BLAS"]], "\n"); cat("LAPACK", La_library(), La_version(), "\n"); cat("CXXFLAGS", system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CXXFLAGS"), stdout = TRUE), "\n"); cat("CXX17", system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX17"), stdout = TRUE), "\n")'
echo "## sources"
cat /opt/atbo/CONTEXT_PROVENANCE.txt
echo "## libraries (BATON + evolveTrial per library)"
for L in frozen p6 m4 m1; do
  Rscript -e "for (p in c('BATON','evolveTrial')) { d <- packageDescription(p, lib.loc = '/opt/lib/$L'); x <- unlist(d[c('Version','P6RecertEvolveTrialSHA','VerifyM4PatchMD5','VerifyM4DriverMD5','VerifyM1PatchMD5','VerifyM1HtsMD5','Built')]); cat('$L', p, paste(names(x), x, sep = '=', collapse = ' | '), '\n') }"
  echo "$L evolveTrial.so $(m /opt/lib/$L/evolveTrial/libs/evolveTrial.so) evolveTrial.rdb $(m /opt/lib/$L/evolveTrial/R/evolveTrial.rdb)"
done
echo "## CRAN packages (site library)"
Rscript -e 'ip <- installed.packages(lib.loc = .Library.site[1], fields = "Built"); x <- ip[order(ip[, "Package"]), c("Package", "Version", "Built")]; cat(sprintf("%s %s | %s", x[, 1], x[, 2], x[, 3]), sep = "\n")'
echo "## base library"
Rscript -e 'ip <- installed.packages(lib.loc = .Library); cat(sprintf("%s %s", ip[, "Package"], ip[, "Version"]), sep = "\n")'
