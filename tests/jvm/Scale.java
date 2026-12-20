package fixture;

public interface Scale {
    int apply(int x);
    default int twice(int x) { return apply(apply(x)); }
}
