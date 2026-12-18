java -cp src PrimeSieveI32 -warmup
java -cp src PrimeSieveI32 -parallel -warmup
java -cp src PrimeSieveI32C -warmup
java -cp src PrimeSieveI32C -parallel -warmup
java -cp src PrimeSieveI64 -warmup
java -cp src PrimeSieveI64 -parallel -warmup
java -cp src PrimeSieveI64C -warmup
java -cp src PrimeSieveI64C -parallel -warmup
java -cp src PrimeSieveI64PatternCalc -warmup
java -cp src PrimeSieveI64PatternCalc -parallel -warmup
java -cp src PrimeSieveI8 -warmup
java -cp src PrimeSieveI8 -parallel -warmup
java -cp src PrimeSieveI32CUnroll -warmup
java -cp src PrimeSieveI32CUnroll -parallel -warmup
java -cp src PrimeSieveStrided32Blocks -warmup
java -cp src PrimeSieveStrided32Blocks -parallel -warmup

# The pbednarcik-hybrid entries. The vector loop uses the Vector API, which is still an
# incubator module, and the JVM's warning about that is kept off stdout.
HYBRID_OPTS="--add-modules jdk.incubator.vector -Xlog:disable -Xlog:all=error:stderr"
java $HYBRID_OPTS -cp src PrimeSieveHybrid -warmup
java $HYBRID_OPTS -cp src PrimeSieveHybrid -segmented -warmup
# The same two with sun.misc.Unsafe in the "extreme" loop.
java $HYBRID_OPTS --sun-misc-unsafe-memory-access=allow -cp src PrimeSieveHybrid -unsafe -warmup
java $HYBRID_OPTS --sun-misc-unsafe-memory-access=allow -cp src PrimeSieveHybrid -unsafe -segmented -warmup
