package io.github.mmhelloworld.idrisjvm.runtime;

/**
 * Superclass of the classes generated for data constructors when the target is Java 26 or later. It holds the
 * constructor id in a field, because pattern matching mostly sees many different classes at the same place, where
 * reading a field is faster than the interface call of {@link IdrisObject#getConstructorId()}.
 *
 * <p>Classes for earlier Java versions don't extend this class and are asked for the id with the interface call. The
 * C2 compiler of those versions can lose the value of the field when it removes an allocation (JDK-8327963), so that
 * the id is read as 0. Classes that read the field are safe from that, because a Java version with the defect refuses
 * to load classes for Java 26.
 *
 * <p>Constructors that are written in Java just implement {@link IdrisObject}.
 */
public abstract class IdrisConstructor implements IdrisObject {
    private final int constructorId;

    protected IdrisConstructor(int constructorId) {
        this.constructorId = constructorId;
    }

    /**
     * Returns the constructor id of a value of any data type.
     *
     * @param value an {@link IdrisObject}
     * @return the id that {@link IdrisObject#getConstructorId()} returns for the value
     */
    public static int constructorIdOf(Object value) {
        return value instanceof IdrisConstructor
            ? ((IdrisConstructor) value).constructorId
            : ((IdrisObject) value).getConstructorId();
    }
}
