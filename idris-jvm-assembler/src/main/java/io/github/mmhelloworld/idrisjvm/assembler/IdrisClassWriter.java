package io.github.mmhelloworld.idrisjvm.assembler;

import org.objectweb.asm.ClassReader;
import org.objectweb.asm.ClassWriter;

public final class IdrisClassWriter extends ClassWriter {
    private static final String IDRIS_CONSTRUCTOR_CLASS =
        "io/github/mmhelloworld/idrisjvm/runtime/IdrisConstructor";

    public IdrisClassWriter(int flags) {
        super(flags);
    }

    public IdrisClassWriter(ClassReader classReader, int flags) {
        super(classReader, flags);
    }

    @Override
    protected String getCommonSuperClass(String type1, String type2) {
        try {
            var commonSuperClass = super.getCommonSuperClass(type1, type2);
            // The compiler's own classes get loaded here if they have the same names as the classes being
            // generated, but the two may be for different Java versions, of which only one has this superclass
            return commonSuperClass.equals(IDRIS_CONSTRUCTOR_CLASS) ? "java/lang/Object" : commonSuperClass;
        } catch (TypeNotPresentException exception) {
            return "java/lang/Object";
        }
    }
}
