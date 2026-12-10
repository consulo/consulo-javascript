type U = string | number;
type I = A & B;
type Mixed = A & B | C & D;
type Leading =
    | "a"
    | "b";
type LeadingAnd = & A & B;
type Arrays = A[] | B[K] & C;
type Conditional<T> = T extends A | B ? C & D : E | F;
declare const tuples: A<[B, A<[B, A<[B, A<[B, A<[B, A<[B, A<[B, A<[B, Z]>]>]>]>]>]>]>]>;
declare const objects: A<readonly [B, C<{ x: A<readonly [B, C<{ x: A<readonly [B, C<{ x: A<readonly [B, C<{ x: A<readonly [B, C<{ x: Z | Y }>]> }>]> }>]> }>]> }>]>;
