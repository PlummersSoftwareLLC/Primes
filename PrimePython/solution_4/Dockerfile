FROM python:3.14-alpine3.24 AS build

RUN apk add --no-cache gcc musl-dev

WORKDIR /src

COPY sieve.c sieve.h ./

RUN gcc -O3 -fPIC -shared -Wall -Wextra -Werror -o libsieve.so sieve.c -lm

FROM python:3.14-alpine3.24

WORKDIR /opt/app

COPY PrimePY.py sieve.c sieve.h ./
COPY --from=build /src/libsieve.so ./libsieve.so

ENTRYPOINT ["python3", "PrimePY.py"]
