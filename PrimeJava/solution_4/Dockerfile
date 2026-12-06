FROM eclipse-temurin:25-jdk-noble

WORKDIR /opt/app

COPY src src
COPY runSolution.sh .
# PrimeSieveHybrid uses the Vector API (incubator module) and, for its -unsafe entries, sun.misc.Unsafe
RUN javac --add-modules jdk.incubator.vector -Xlint:-removal src/*.java

CMD [ "sh", "runSolution.sh" ]
