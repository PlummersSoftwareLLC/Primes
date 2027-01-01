FROM alpine:3.24 AS build

# Interim simulates the Xerox Alto and has the microassembler. Only the files of those two are downloaded, at one
# commit and with no history, and they are built here from source.
ARG INTERIM_COMMIT=160ede8d36790e19baa0a74fd9d7d5cefe087059

RUN apk add --no-cache g++ git

WORKDIR /interim
RUN git init -q \
    && git remote add origin https://github.com/DiegoGomezDeck/Interim \
    && git sparse-checkout set --no-cone /cpp/Interim/ "/cpp/InterimPlatform/files/PROMImageFiles.*" /cpp/InterimPlatform/microassembler/ \
        /cpp/InterimTools/assemble-microcode.cpp \
    && git fetch -q --depth 1 --filter=blob:none origin "${INTERIM_COMMIT}" \
    && git checkout -q FETCH_HEAD

ENV CXXFLAGS="-std=c++17 -O2 -DC_CODE -I/interim/cpp/Interim -I/interim/cpp/InterimPlatform"

WORKDIR /interim/objects
RUN find ../cpp/Interim -name '*.cpp' -print0 | xargs -0 -n 4 -P "$(nproc)" g++ ${CXXFLAGS} -c \
    && ar rcs ../alto.a ./*.o

WORKDIR /sieve
COPY sieve.mu run-sieve.cpp ./
RUN g++ ${CXXFLAGS} -static ../interim/cpp/InterimTools/assemble-microcode.cpp ../interim/cpp/InterimPlatform/microassembler/*.cpp ../interim/alto.a -o assemble \
    && ./assemble sieve.mu rom \
    && g++ ${CXXFLAGS} -static run-sieve.cpp ../interim/cpp/InterimPlatform/files/PROMImageFiles.cpp ../interim/alto.a -o run-sieve

FROM alpine:3.24

WORKDIR /sieve
COPY --from=build /sieve/run-sieve ./
COPY --from=build /sieve/rom/ ./rom/

ENTRYPOINT ["./run-sieve", "rom"]
