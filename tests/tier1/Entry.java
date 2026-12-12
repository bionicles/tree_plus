public record Entry<T>(T value) {
    public Entry { if (value == null) throw new IllegalArgumentException(); }
    public interface Reader {
        String read();
        private void hidden() {}
    }
    public static final int A = 1, B = 2;
    enum Local { ONE, TWO }
    @Deprecated public T get() { return value; }
}
