FROM gcc:15

WORKDIR /opt/app
COPY sieve.c .
# -march=native: the image is meant to run on the machine that builds it.
RUN gcc -O3 -march=native -std=gnu11 -Wall -Wextra -o sieve sieve.c -lm -pthread \
    && ./sieve --test

ENTRYPOINT [ "./sieve" ]
