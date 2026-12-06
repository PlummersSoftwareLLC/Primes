FROM mcr.microsoft.com/dotnet/sdk:10.0-noble AS build
WORKDIR /source

# copy csproj and restore as distinct layers
COPY *.csproj ./
RUN dotnet restore

# copy and publish app and libraries
COPY *.cs ./
COPY tools/ ./tools/
# Markers.Generated.cs holds the marking loops of the pbednarcik-hybrid entries
RUN dotnet run --file tools/GenMarkers.cs -- Markers.Generated.cs \
    && dotnet publish PrimeSieveCS.csproj -c release -o /app --no-restore

# final stage/image
FROM mcr.microsoft.com/dotnet/runtime:10.0-noble
WORKDIR /app
COPY --from=build /app .
ENTRYPOINT ["/app/PrimeSieveCS"]