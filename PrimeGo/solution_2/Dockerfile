FROM golang:1.27-alpine3.24

WORKDIR /opt/app

COPY . .

# The pbednarcik-go-hybrid entries use simd/archsimd, which only exists with this experiment on.
ENV GOEXPERIMENT=simd

RUN go generate && go build -gcflags="-B"

ENTRYPOINT [ "./primego" ]