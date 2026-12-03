#ifndef ARTIC_OVERLOADS_H
#define ARTIC_OVERLOADS_H

//   v    Rust like, signatures like rust core::ops
//      v Not implemented in rust, so signatures are made up.

#define UNARY_OVERLOADS(f) \
        f(Plus, Plus, plus_trait, plus) \
     f(Minus, Neg, neg_trait, neg) \
     f(Not, Not, not_trait, not) \
        /*f(PostInc, PostInc, postinc_trait, postinc) \
        f(PostDec, PostDec, postdec_trait, postdec) \
        f(PreInc, PreInc, preinc_trait, preinc) \
        f(PreDec, PreDec, predec_trait, predec) */

#define BINARY_OVERLOADS(f) \
    f(Add, Add, add_trait, add) \
    f(Sub, Sub, sub_trait, sub) \
    f(Mul, Mul, mul_trait, mul) \
    f(Div, Div, div_trait, div) \
    f(Rem, Rem, rem_trait, rem) \
        f(CmpLT, CmpLT, cmp_lt_trait, cmplt) \
        f(CmpGT, CmpGT, cmp_gt_trait, cmpgt) \
        f(CmpLE, CmpLE, cmp_le_trait, cmple) \
        f(CmpGE, CmpGE, cmp_ge_trait, cmpge) \
        f(CmpEq, CmpEq, cmp_eq_trait, cmpeq) \
        f(CmpNE, CmpNE, cmp_ne_trait, cmpne) \
    f(LShft, Shl, lshift_trait, shl) \
    f(RShft, Shr, rshift_trait, shr) \
        /*f(LogicAnd, LogicAnd, land_trait, logicand) \
        f(LogicOr, LogicOr, lor_trait, logicor) */ \
    f(And, BitAnd, and_trait, bitand) \
    f(Or, BitOr, or_trait, bitor) \
    f(Xor, BitXor, xor_trait, bitxor)

#define OVERLOADS(f) \
    UNARY_OVERLOADS(f) \
    BINARY_OVERLOADS(f)

#endif // ARTIC_OVERLOADS_H
