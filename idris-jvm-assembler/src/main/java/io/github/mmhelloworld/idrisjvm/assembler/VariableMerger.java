package io.github.mmhelloworld.idrisjvm.assembler;

import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

import static java.util.Comparator.comparingInt;

/**
 * Accumulates variable indices and types while walking a scope's parent chain
 * (current scope first, root last). Replaces the per-variable parent-chain
 * walks in Compiler.Jvm.Asm.updateScopeVariableTypes with a single walk, and
 * the O(n) Map.containsValue index check with a HashSet lookup.
 */
public final class VariableMerger {
    private static final class Variable {
        private final String name;
        private Integer firstIndex;
        private Integer mergedIndex;
        private Object firstType;

        private Variable(String name) {
            this.name = name;
        }
    }

    private final Map<String, Variable> variables = new HashMap<>();
    private final Set<Integer> usedIndices = new HashSet<>();

    public void mergeScope(Map<String, Integer> variableIndices, Map<String, Object> variableTypes) {
        variableIndices.forEach(this::addIndex);
        variableTypes.forEach(this::addType);
    }

    public Map<String, Integer> getMergedIndices() {
        var mergedIndices = new TreeMap<String, Integer>();
        for (var variable : variables.values()) {
            if (variable.mergedIndex != null) {
                mergedIndices.put(variable.name, variable.mergedIndex);
            }
        }
        return mergedIndices;
    }

    /**
     * Types keyed by the first index found per merged name walking from the
     * current scope to the root, visited in merged-index order, first index
     * wins. {@code unknownType} is the Idris IUnknown value, passed in
     * opaquely; used when no scope in the chain has a type for the name.
     */
    public Map<Integer, Object> getMergedTypesByIndex(Object unknownType) {
        var typesByIndex = new TreeMap<Integer, Object>();
        // Merged indices are unique, so this order does not depend on the map's
        variables.values().stream()
            .filter(variable -> variable.mergedIndex != null)
            .sorted(comparingInt(variable -> variable.mergedIndex))
            .forEachOrdered(variable -> typesByIndex.putIfAbsent(variable.firstIndex,
                variable.firstType == null ? unknownType : variable.firstType));
        return typesByIndex;
    }

    private void addIndex(String name, Integer index) {
        var variable = variables.computeIfAbsent(name, Variable::new);
        if (variable.mergedIndex == null && usedIndices.add(index)) {
            variable.mergedIndex = index;
        }
        if (variable.firstIndex == null) {
            variable.firstIndex = index;
        }
    }

    private void addType(String name, Object type) {
        var variable = variables.computeIfAbsent(name, Variable::new);
        if (variable.firstType == null) {
            variable.firstType = type;
        }
    }
}
