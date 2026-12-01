#ifndef ARTIC_OVERLOADS_H
#define ARTIC_OVERLOADS_H

#define OVERLOADS(f) \
    f(Add, add_trait, add) \
    f(Sub, sub_trait, sub) \
    f(Mul, mul_trait, mul)

#endif // ARTIC_OVERLOADS_H
