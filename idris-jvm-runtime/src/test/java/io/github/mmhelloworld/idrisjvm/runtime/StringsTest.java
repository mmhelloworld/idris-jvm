package io.github.mmhelloworld.idrisjvm.runtime;

import org.junit.jupiter.api.Test;

import static java.util.Arrays.asList;
import static org.assertj.core.api.Assertions.assertThat;

class StringsTest {

    @Test
    void fastPack() {
        assertThat(Strings.pack(IdrisList.Nil.INSTANCE)).isEmpty();
        assertThat(Strings.pack(new IdrisList.Cons('1', new IdrisList.Cons('2', IdrisList.Nil.INSTANCE))))
            .isEqualTo("12");
        assertThat(Strings.pack(new IdrisList.Cons('1', new IdrisList.Cons('2', new IdrisList.Cons('3',
            IdrisList.Nil.INSTANCE)))))
            .isEqualTo("123");
    }

    @Test
    void concat() {
        assertThat(Strings.concat(IdrisList.Nil.INSTANCE)).isEmpty();
        assertThat(Strings.concat(IdrisList.fromIterable(asList("foo", "bar", "baz"))))
            .isEqualTo("foobarbaz");
    }

    @Test
    void pack() {
        assertThat(Strings.pack(IdrisList.Nil.INSTANCE)).isEmpty();
        assertThat(Strings.pack(IdrisList.fromIterable(asList('a', 'b', 'c'))))
            .isEqualTo("abc");
    }

    @Test
    void substring() {
        assertThat(Strings.substring(1, 3, "hello")).isEqualTo("ell");
        assertThat(Strings.substring(-2, 3, "hello")).isEqualTo("hel");
        assertThat(Strings.substring(2, -1, "hello")).isEmpty();
        assertThat(Strings.substring(10, 3, "hello")).isEmpty();
        assertThat(Strings.substring(2, Integer.MAX_VALUE, "hello")).isEqualTo("llo");
        assertThat(Strings.substring(Integer.MAX_VALUE, Integer.MAX_VALUE, "hello")).isEmpty();
    }
}