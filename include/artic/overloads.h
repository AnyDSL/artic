#ifndef ARTIC_OVERLOADS_H
#define ARTIC_OVERLOADS_H

#define UNARY_OVERLOADS(f) \
    f(Minus, Neg, neg_trait, neg)

#define BINARY_OVERLOADS(f) \
    f(Add, Add, add_trait, add) \
    f(Sub, Sub, sub_trait, sub) \
    f(Mul, Mul, mul_trait, mul)

#define OVERLOADS(f) \
    UNARY_OVERLOADS(f) \
    BINARY_OVERLOADS(f)

#endif // ARTIC_OVERLOADS_H
