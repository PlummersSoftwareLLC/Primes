# The checks of README.md. It is not called Dockerfile so that the benchmark does not take it for a solution.
# verify.sh builds the image of the solution, whose ROM is the one that is checked, and then this one.
FROM alto-microcode-primes:verify AS solution

FROM mcr.microsoft.com/dotnet/sdk:10.0

ARG CONTRALTO_COMMIT=35aff04cb68f60a341d92de2dcc3a6086437f536
ARG PALO_COMMIT=5998a08186660786566d16b57f386d90083012d9
ARG ALTO_FILES_COMMIT=04de73a891b9ff0d2f9b8d4824d3349e50c86ca5

RUN apt-get update && apt-get install -y --no-install-recommends gcc git libc6-dev python3 && rm -rf /var/lib/apt/lists/*

# ContrAlto 2, by Josh Dersch. Its repository has the Alto's own ROM and a disk with the operating system.
RUN git clone -q https://github.com/jdersch/Contralto2 /contralto && git -C /contralto checkout -q "${CONTRALTO_COMMIT}"

# The program that puts files on an Alto disk and takes them off.
RUN git clone -q https://github.com/hsnaves/palo /palo && git -C /palo checkout -q "${PALO_COMMIT}" \
    && gcc -O2 -I/palo/src -o /usr/local/bin/par /palo/src/par.c /palo/src/fs/*.c /palo/src/common/utils.c

# Xerox's Mu and its definitions, from the files of PARC that the Computer History Museum published.
WORKDIR /xerox
RUN curl -sSfL -o Mu.run "https://raw.githubusercontent.com/hsnaves/alto_files/${ALTO_FILES_COMMIT}/chm/_cd8_/alto/mu.run%212" \
    && curl -sSfL -o AltoConsts23.mu "https://raw.githubusercontent.com/hsnaves/alto_files/${ALTO_FILES_COMMIT}/microcode/AltoConsts23.mu"

WORKDIR /verify
COPY verify/RunInContrAlto.csproj verify/RunInContrAlto.cs ./
RUN dotnet build -c Release -p:ContrAlto=/contralto -o /runner

COPY --from=solution /sieve/rom/ /rom/
COPY sieve.mu /sieve/
COPY verify/*.py verify/checks.sh verify/listing.txt ./

ENTRYPOINT ["bash", "checks.sh"]
