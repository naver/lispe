/*
 *  LispE
 *
 * Copyright 2020-present NAVER Corp.
 * The 3-Clause BSD License
 */
//
//  math.cxx
//
//


/*
 Implantation des fonctions mathématiques
 */

#include "lispe.h"
#include "elements.h"
#include "tools.h"
#include "vecte.h"
#include <algorithm>
#include <climits>

#ifdef WIN32
#define _USE_MATH_DEFINES
#endif

#include <math.h>


#ifdef INTELINTRINSICS
#ifdef WIN32
#include <intrin.h>
#else
#include <x86intrin.h>
#endif
#endif

static const double M_GOLDEN = 1.61803398874989484820458683436563811772030917980576286213544862270526046281890244970720720418939113748475;
#define lmin(x,y) x<y?x:y
//------------------------------------------------------------------------------------------
Element* range(LispE* lisp, li_long init, li_long limit, li_long inc) {
    li_long d = (limit - init) / inc;
    if (d<0)
        d *= -1;
    
    if (init > limit && inc > 0)
        inc *= -1;
    
    if (d <= 100000) {
        if (inc == 0)
            return emptylist_;
        
        //Integers ?
        Integers* range_list = lisp->provideIntegers();
        range_list->liste.reserve((long)d);
        if (inc > 0) {
            for (li_long i = init; i < limit; i += inc) {
                range_list->liste.push_back(i);
            }
        }
        else {
            for (li_long i = init; i > limit; i += inc)
                range_list->liste.push_back(i);
        }
        return range_list;
    }
    throw new Errorstack(lisp, "Error: Exceeding range");
}

Element* range(LispE* lisp, double init, double limit, double inc) {
    double d = (limit - init) / inc;
    if (d<0)
        d *= -1;
    
    if (init > limit && inc > 0)
        inc *= -1;
    
    if (d <= 100000) {
        if (inc == 0)
            return emptylist_;
        
        Numbers* range_list = lisp->provideNumbers();
        range_list->liste.reserve((long)d);
        if (inc > 0) {
            for (double i = init; i < limit; i += inc) {
                range_list->liste.push_back(i);
            }
        }
        else {
            for (double i = init; i > limit; i += inc)
                range_list->liste.push_back(i);
        }
        return range_list;
    }
    throw new Errorstack(lisp, "Error: Exceeding range");
}

Element* range(LispE* lisp, u_ustring& init, u_ustring& limit, long inc) {
    u_uchar bc = init.back();
    u_uchar ec = limit[0];

    u_uchar d = ec - bc;
    d /= inc;
    if (d<0)
        d *= -1;
    
    if (init > limit && inc > 0)
        inc *= -1;
    
    if (d <= 100000) {
        if (inc == 0)
            return emptylist_;
        
        Strings* range_list = lisp->provideStrings();
        range_list->liste.reserve((long)d);
        init = init.substr(0, init.size() - 1);
        limit = limit.substr(1, limit.size());
        u_ustring v = init + U"_" + limit;
        long pos = init.size();

        if (inc > 0) {
            for (u_uchar i = bc; i <= ec; i += inc) {
                v[pos] = i;
                range_list->liste.push_back(v);
            }
        }
        else {
            for (u_uchar i = bc; i >= ec; i += inc) {
                v[pos] = i;
                range_list->liste.push_back(v);
            }
        }
        return range_list;
    }
    throw new Errorstack(lisp, "Error: Exceeding range");
}


//------ Matrix operations ------------------------
union double32 {
public:
    
    uint32_t bits;
    float v;
    
    double32(float d) {
        v = d;
    }
};

union double64 {
public:
    
    uint64_t bits;
    double v;
    
    double64(double d) {
        v = d;
    }
};


void List::build(LispE* lisp, vecte<long>& shape, long isz, Element* res, Element* lst, long& idx) {
    long i;
    if (isz == shape.size() - 2) {
        List* l;
        long j;
        for (i = 0; i < shape[isz]; i++) {
            l = lisp->provideList();
            res->append(l);
            for (j = 0; j < shape[isz+1]; j++) {
                if (idx == lst->size())
                    idx = 0;
                l->append(lst->index(idx++)->copying(false));
            }
        }
    }
    else {
        List* l;
        for (i = 0; i < shape[isz]; i++) {
            l = lisp->provideList();
            res->append(l);
            build(lisp, shape, isz+1, l, lst, idx);
        }
    }
}

void LList::build(LispE* lisp, vecte<long>& shape, long isz, LList* res, LList* lst, u_link** idx) {
    long i;
    if (isz == shape.size() - 2) {
        LList* l;
        long j;
        for (i = 0; i < shape[isz]; i++) {
            l = new LList(liste.mark);
            res->push_front(l);
            for (j = 0; j < shape[isz+1]; j++) {
                if (*idx == NULL)
                    *idx = lst->liste.begin();
                l->push_front((*idx)->value->copying(false));
                *idx = (*idx)->next();
            }
        }
    }
    else {
        LList* l;
        for (i = 0; i < shape[isz]; i++) {
            l = new LList(liste.mark);
            build(lisp, shape, isz+1, l, lst, idx);
            res->push_front(l);
        }
    }
}
//---------------------------------------------------------------------------------------------------
void List::combine(LispE* lisp, Element* res, Element* l1, Element* l2, List* action, char& char_tensor) {
    //We combine the different level of l1 with l2
    //Whenever we reach a level where l1 or l2 ar no longer list we apply our rule
    Element* e;
    if (!l1->isList() || !l2->isList()) {
        action->in_quote(1, l1);
        action->in_quote(2, l2);
        e = action->eval(lisp);
        //If it is a number, then potentially it can be a tensor
        if (e->isNumber())
            char_tensor |= a_valuelist;
        else {
            char_tensor |= e->isPureList();            
            if (res->size())
                char_tensor |= !e->is_same_tensor(res->last(lisp));
        }

        res->append(e->copying(false));
        e->release();
        return;
    }

    if (l1->isList()) {
        //we add a new element to res
        Element* sublist;
        char c_tensor = 0;
        for (long i1 = 0; i1 < l1->size(); i1++) {
            sublist = lisp->provideList();
            e = l1->index(i1);
            c_tensor = 0;
            for (long i2 = 0; i2 < l2->size(); i2++) {
                combine(lisp, sublist, e, l2->index(i2), action, c_tensor);
            }
            if (c_tensor == a_tensor || c_tensor == a_valuelist) {
                e = sublist->index(0)->newTensor(lisp, (List*)sublist);
                if (e != sublist) {
                    sublist->release();
                    sublist = e;
                }
            }
            char_tensor |= c_tensor;
            res->append(sublist);
        }
    }
}

//------------------------------------------------------------------------------------------
float Element::checkFloat(LispE* lisp) {
    wstring s = L"Error: cannot use this element in an arithmetic expression: '";
    s += asString(lisp);
    s += L"'";
    throw new Errorstack(lisp, s);
}

double Element::checkNumber(LispE* lisp) {
    wstring s = L"Error: cannot use this element in an arithmetic expression: '";
    s += asString(lisp);
    s += L"'";
    throw new Errorstack(lisp, s);
}

li_long Element::checkInteger(LispE* lisp) {
    wstring s = L"Error: cannot use this element in an arithmetic expression: '";
    s += asString(lisp);
    s += L"'";
    throw new Errorstack(lisp, s);
}

int16_t Element::checkShort(LispE* lisp) {
    wstring s = L"Error: cannot use this element in an arithmetic expression: '";
    s += asString(lisp);
    s += L"'";
    throw new Errorstack(lisp, s);
}
//------------------------------------------------------------------------------------------
Element* Float::plus_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content += ((Float*)e)->content;
            return this;
        case t_number:
            content += ((Number*)e)->content;
            return this;
        case t_short:
            content += ((Short*)e)->content;
            return this;
        case t_integer:
            content += ((Integer*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content += content;
            release();
            return c;
        }
        default:
            return plus(lisp, e);
    }
}

Element* Float::minus_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content -= ((Float*)e)->content;
            return this;
        case t_number:
            content -= ((Number*)e)->content;
            return this;
        case t_integer:
            content -= ((Integer*)e)->content;
            return this;
        case t_short:
            content -= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = (double)content - c->content;
            release();
            return c;
        }
        default:
            return minus(lisp, e);
    }
}

Element* Float::multiply_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content *= ((Float*)e)->content;
            return this;
        case t_number:
            content *= ((Number*)e)->content;
            return this;
        case t_integer:
            content *= ((Integer*)e)->content;
            return this;
        case t_short:
            content *= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content *= content;
            release();
            return c;
        }
        default:
            return multiply(lisp, e);
    }
}

Element* Float::divide_direct(LispE* lisp, Element* e) {
    if (e->isEmpty())
        throw new Errorstack(lisp, "Error: division by zero");
    
    switch (e->type) {
        case t_float: {
            double v = ((Float*)e)->content;
            content /= v;
            return this;
        }
        case t_number: {
            double v = ((Number*)e)->content;
            content /= v;
            return this;
        }
        case t_integer: {
            double v = ((Integer*)e)->content;
            content /= v;
            return this;
        }
        case t_short: {
            float v = ((Short*)e)->content;
            content /= v;
            return this;
        }
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = (double)content / c->content;
            release();
            return c;
        }
        default:
            return divide(lisp, e);
    }
}

Element* Float::plus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->plus(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content += e->checkFloat(lisp);
        return this;
    }
    return lisp->provideFloat(content+e->checkFloat(lisp));
}

Element* Float::minus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->minus(lisp, e);
    }
    if (status != s_constant) {
        content -= e->checkFloat(lisp);
        return this;
    }
    return lisp->provideFloat(content-e->checkFloat(lisp));
}

Element* Float::multiply(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->multiply(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content *= e->checkFloat(lisp);
        return this;
    }
    return lisp->provideFloat(content*e->checkFloat(lisp));
}

Element* Float::divide(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->divide(lisp, e);
    }
    float v = e->checkFloat(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    if (status != s_constant) {
        content /= v;
        return this;
    }
    return lisp->provideFloat(content/v);
}

Element* Float::mod(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->mod(lisp, e);
    }
    
    // a real modulo: the decimal part is kept, 14.5 % 90 is 14.5 (fmod, the sign of the dividend)
    double v = e->checkNumber(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    
    if (status != s_constant) {
        content = fmod(content, v);
        return this;
    }
    return lisp->provideFloat(fmod(content, v));
}

Element* Float::power(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->power(lisp, e);
    }
    if (status != s_constant) {
        content = pow(content, e->checkFloat(lisp));
        return this;
    }
    return lisp->provideFloat(pow(content, e->checkFloat(lisp)));
}

Element* Float::bit_not(LispE* lisp)  {
    if ((int32_t)content == content) {
        int32_t c = content;
        return lisp->provideFloat(~c);
    }

    double32 d(content);
    d.bits = ~d.bits;
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    release();
    return lisp->provideFloat(d.v);
}


Element* Float::bit_and_not(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->bit_and_not(lisp, e);
    }
    
    if ((int32_t)content == content) {
        int32_t c = content;
        c &= ~e->checkInteger(lisp);
        return lisp->provideFloat(c);
    }

    double32 d(content);
    d.bits &= ~e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideFloat(d.v);
}

Element* Float::bit_and(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_and(lisp, this);
        release();
        return n;
    }
    if ((int32_t)content == content) {
        int32_t c = content;
        c &= e->checkInteger(lisp);
        return lisp->provideFloat(c);
    }
    double32 d(content);
    d.bits &= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideFloat(d.v);
}


Element* Float::bit_or(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_or(lisp, this);
        release();
        return n;
    }
    if ((int32_t)content == content) {
        int32_t c = content;
        c |= e->checkInteger(lisp);
        return lisp->provideFloat(c);
    }
    double32 d(content);
    d.bits |= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideFloat(d.v);
}

Element* Float::bit_xor(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_xor(lisp, this);
        release();
        return n;
    }
    if ((int32_t)content == content) {
        int32_t c = content;
        c ^= e->checkInteger(lisp);
        return lisp->provideFloat(c);
    }
    double32 d(content);
    d.bits ^= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideFloat(d.v);
}

Element* Float::leftshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->leftshift(lisp, e);
    }
    if ((int32_t)content == content) {
        int32_t c = content;
        c <<= e->checkInteger(lisp);
        return lisp->provideFloat(c);
    }
    double32 d(content);
    d.bits <<= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideFloat(d.v);
}

Element* Float::rightshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->rightshift(lisp, e);
    }
    
    if ((int32_t)content == content) {
        int32_t c = content;
        c >>= e->checkInteger(lisp);
        return lisp->provideFloat(c);
    }

    double32 d(content);
    d.bits >>= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideFloat(d.v);
}

Element* Number::plus_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content += ((Float*)e)->content;
            return this;
        case t_number:
            content += ((Number*)e)->content;
            return this;
        case t_integer:
            content += ((Integer*)e)->content;
            return this;
        case t_short:
            content += ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content += content;
            release();
            return c;
        }
        default:
            return plus(lisp, e);
    }
}

Element* Number::minus_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content -= ((Float*)e)->content;
            return this;
        case t_number:
            content -= ((Number*)e)->content;
            return this;
        case t_integer:
            content -= ((Integer*)e)->content;
            return this;
        case t_short:
            content -= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = content - c->content;
            release();
            return c;
        }
        default:
            return minus(lisp, e);
    }
}

Element* Number::multiply_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content *= ((Float*)e)->content;
            return this;
        case t_number:
            content *= ((Number*)e)->content;
            return this;
        case t_integer:
            content *= ((Integer*)e)->content;
            return this;
        case t_short:
            content *= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content *= content;
            release();
            return c;
        }
        default:
            return multiply(lisp, e);
    }
}

Element* Number::divide_direct(LispE* lisp, Element* e) {
    if (e->isEmpty())
        throw new Errorstack(lisp, "Error: division by zero");
    
    switch (e->type) {
        case t_float: {
            double v = ((Float*)e)->content;
            content /= v;
            return this;
        }
        case t_number: {
            double v = ((Number*)e)->content;
            content /= v;
            return this;
        }
        case t_integer: {
            double v = ((Integer*)e)->content;
            content /= v;
            return this;
        }
        case t_short: {
            double v = ((Short*)e)->content;
            content /= v;
            return this;
        }
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = content / c->content;
            release();
            return c;
        }
        default:
            return divide(lisp, e);
    }
}

Element* Number::plus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->plus(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content += e->checkNumber(lisp);
        return this;
    }
    return lisp->provideNumber(content+e->checkNumber(lisp));
}

Element* Number::minus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->minus(lisp, e);
    }
    if (status != s_constant) {
        content -= e->checkNumber(lisp);
        return this;
    }
    return lisp->provideNumber(content-e->checkNumber(lisp));
}

Element* Number::multiply(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->multiply(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content *= e->checkNumber(lisp);
        return this;
    }
    return lisp->provideNumber(content*e->checkNumber(lisp));
}

Element* Number::divide(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->divide(lisp, e);
    }
    double v = e->checkNumber(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    if (status != s_constant) {
        content /= v;
        return this;
    }
    return lisp->provideNumber(content/v);
}

Element* Number::mod(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->mod(lisp, e);
    }
    
    // a real modulo: the decimal part is kept, 14.5 % 90 is 14.5 (fmod, the sign of the dividend)
    double v = e->checkNumber(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    
    if (status != s_constant) {
        content = fmod(content, v);
        return this;
    }
    return lisp->provideNumber(fmod(content, v));
}

Element* Number::power(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->power(lisp, e);
    }
    if (status != s_constant) {
        content = pow(content, e->checkNumber(lisp));
        return this;
    }
    return lisp->provideNumber(pow(content, e->checkNumber(lisp)));
}

Element* Number::bit_not(LispE* lisp)  {
    if ((li_long)content == content) {
        long c = content;
        return lisp->provideNumber(~c);
    }

    double64 d(content);
    d.bits = ~d.bits;
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    release();
    return lisp->provideNumber(d.v);
}


Element* Number::bit_and_not(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->bit_and_not(lisp, e);
    }
    
    if ((li_long)content == content) {
        long c = content;
        c &= ~e->checkInteger(lisp);
        return lisp->provideNumber(c);
    }

    double64 d(content);
    d.bits &= ~e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideNumber(d.v);
}

Element* Number::bit_and(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_and(lisp, this);
        release();
        return n;
    }
    if ((li_long)content == content) {
        long c = content;
        c &= e->checkInteger(lisp);
        return lisp->provideNumber(c);
    }
    
    double64 d(content);
    d.bits &= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideNumber(d.v);
}


Element* Number::bit_or(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_or(lisp, this);
        release();
        return n;
    }
    if ((li_long)content == content) {
        long c = content;
        c |= e->checkInteger(lisp);
        return lisp->provideNumber(c);
    }
    double64 d(content);
    d.bits |= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideNumber(d.v);
}

Element* Number::bit_xor(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_xor(lisp, this);
        release();
        return n;
    }
    if ((li_long)content == content) {
        long c = content;
        c ^= e->checkInteger(lisp);
        return lisp->provideNumber(c);
    }
    double64 d(content);
    d.bits ^= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideNumber(d.v);
}

Element* Number::leftshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->leftshift(lisp, e);
    }
    if ((li_long)content == content) {
        long c = content;
        c <<= e->checkInteger(lisp);
        return lisp->provideNumber(c);
    }
    double64 d(content);
    d.bits <<= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideNumber(d.v);
}

Element* Number::rightshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->rightshift(lisp, e);
    }
    if ((li_long)content == content) {
        long c = content;
        c >>= e->checkInteger(lisp);
        return lisp->provideNumber(c);
    }
    double64 d(content);
    d.bits >>= e->checkInteger(lisp);
    if (status != s_constant) {
        content = d.v;
        return this;
    }
    
    return lisp->provideNumber(d.v);
}

//------------------------------------------------------------------------------------------
// Bignum: arithmetic of the longinteger_ (see elements.h)
//------------------------------------------------------------------------------------------
static const uint64_t bignum_base = 1000000000;
//Below this number of digits (in base 10^9), the school multiplication is faster than Karatsuba
static const size_t bignum_karatsuba = 40;
typedef std::vector<uint32_t> bignum_digits;

static inline void bignum_trim(bignum_digits& a) {
    while (!a.empty() && !a.back())
        a.pop_back();
}

static int bignum_compare_abs(const bignum_digits& a, const bignum_digits& b) {
    if (a.size() != b.size())
        return (a.size() < b.size())?-1:1;
    for (long i = (long)a.size() - 1; i >= 0; i--) {
        if (a[i] != b[i])
            return (a[i] < b[i])?-1:1;
    }
    return 0;
}

//a += b * base^offset
static void bignum_add_abs(bignum_digits& a, const bignum_digits& b, size_t offset = 0) {
    if (a.size() < b.size() + offset)
        a.resize(b.size() + offset, 0);
    uint64_t carry = 0;
    size_t i = 0;
    for (; i < b.size(); i++) {
        uint64_t s = (uint64_t)a[i + offset] + b[i] + carry;
        carry = (s >= bignum_base);
        a[i + offset] = (uint32_t)(carry?s - bignum_base:s);
    }
    for (i += offset; carry && i < a.size(); i++) {
        uint64_t s = (uint64_t)a[i] + carry;
        carry = (s >= bignum_base);
        a[i] = (uint32_t)(carry?s - bignum_base:s);
    }
    if (carry)
        a.push_back((uint32_t)carry);
}

//a -= b, with |a| >= |b|
static void bignum_subtract_abs(bignum_digits& a, const bignum_digits& b) {
    int64_t borrow = 0;
    size_t i = 0;
    for (; i < b.size(); i++) {
        int64_t s = (int64_t)a[i] - b[i] - borrow;
        borrow = (s < 0);
        a[i] = (uint32_t)(borrow?s + bignum_base:s);
    }
    for (; borrow && i < a.size(); i++) {
        int64_t s = (int64_t)a[i] - borrow;
        borrow = (s < 0);
        a[i] = (uint32_t)(borrow?s + bignum_base:s);
    }
    bignum_trim(a);
}

static void bignum_multiply_school(const bignum_digits& a, const bignum_digits& b, bignum_digits& r) {
    r.assign(a.size() + b.size(), 0);
    for (size_t i = 0; i < a.size(); i++) {
        if (!a[i])
            continue;
        uint64_t carry = 0;
        uint64_t ai = a[i];
        for (size_t j = 0; j < b.size(); j++) {
            uint64_t cur = r[i + j] + ai * b[j] + carry;
            r[i + j] = (uint32_t)(cur % bignum_base);
            carry = cur / bignum_base;
        }
        for (size_t k = i + b.size(); carry; k++) {
            uint64_t cur = r[k] + carry;
            r[k] = (uint32_t)(cur % bignum_base);
            carry = cur / bignum_base;
        }
    }
    bignum_trim(r);
}

//Karatsuba: a*b = z2*B^2k + z1*B^k + z0, with z1 = (a0+a1)(b0+b1) - z0 - z2
static void bignum_multiply_abs(const bignum_digits& a, const bignum_digits& b, bignum_digits& r) {
    if (a.empty() || b.empty()) {
        r.clear();
        return;
    }
    if (a.size() < bignum_karatsuba || b.size() < bignum_karatsuba) {
        bignum_multiply_school(a, b, r);
        return;
    }
    size_t k = std::max(a.size(), b.size()) / 2;
    bignum_digits a0(a.begin(), a.begin() + std::min(k, a.size()));
    bignum_digits b0(b.begin(), b.begin() + std::min(k, b.size()));
    bignum_digits a1, b1;
    if (a.size() > k)
        a1.assign(a.begin() + k, a.end());
    if (b.size() > k)
        b1.assign(b.begin() + k, b.end());
    bignum_trim(a0);
    bignum_trim(b0);
    bignum_digits z0, z1, z2;
    bignum_multiply_abs(a0, b0, z0);
    bignum_multiply_abs(a1, b1, z2);
    bignum_add_abs(a0, a1);
    bignum_add_abs(b0, b1);
    bignum_multiply_abs(a0, b0, z1);
    bignum_subtract_abs(z1, z0);
    bignum_subtract_abs(z1, z2);
    r = z0;
    bignum_add_abs(r, z1, k);
    bignum_add_abs(r, z2, 2 * k);
    bignum_trim(r);
}

//a *= m (m < base), then a += add
static void bignum_multiply_small(bignum_digits& a, uint64_t m) {
    uint64_t carry = 0;
    for (size_t i = 0; i < a.size(); i++) {
        uint64_t cur = a[i] * m + carry;
        a[i] = (uint32_t)(cur % bignum_base);
        carry = cur / bignum_base;
    }
    if (carry)
        a.push_back((uint32_t)carry);
}

//a /= d (0 < d < base); returns the remainder
static uint64_t bignum_divide_small(bignum_digits& a, uint64_t d) {
    uint64_t remainder = 0;
    for (long i = (long)a.size() - 1; i >= 0; i--) {
        uint64_t cur = a[i] + remainder * bignum_base;
        a[i] = (uint32_t)(cur / d);
        remainder = cur % d;
    }
    bignum_trim(a);
    return remainder;
}

//Knuth, The Art of Computer Programming, vol. 2, 4.3.1, algorithm D (b not empty)
static void bignum_divmod_abs(const bignum_digits& a, const bignum_digits& b, bignum_digits& q, bignum_digits& r) {
    if (bignum_compare_abs(a, b) < 0) {
        q.clear();
        r = a;
        return;
    }
    if (b.size() == 1) {
        q = a;
        uint64_t rest = bignum_divide_small(q, b[0]);
        r.clear();
        if (rest)
            r.push_back((uint32_t)rest);
        return;
    }
    size_t n = b.size();
    size_t m = a.size() - n;
    //normalisation: the leading digit of v is at least base/2
    uint64_t d = bignum_base / ((uint64_t)b[n - 1] + 1);
    bignum_digits u = a;
    bignum_digits v = b;
    bignum_multiply_small(u, d);
    bignum_multiply_small(v, d);
    u.resize(m + n + 1, 0);
    q.assign(m + 1, 0);
    uint64_t vtop = v[n - 1], vnext = v[n - 2];
    for (long j = (long)m; j >= 0; j--) {
        uint64_t num = (uint64_t)u[j + n] * bignum_base + u[j + n - 1];
        uint64_t qhat = num / vtop;
        uint64_t rhat = num % vtop;
        while (qhat >= bignum_base || qhat * vnext > rhat * bignum_base + u[j + n - 2]) {
            qhat--;
            rhat += vtop;
            if (rhat >= bignum_base)
                break;
        }
        //u[j..j+n] -= qhat * v
        uint64_t carry = 0;
        int64_t borrow = 0;
        for (size_t i = 0; i < n; i++) {
            uint64_t p = qhat * v[i] + carry;
            carry = p / bignum_base;
            int64_t t = (int64_t)u[i + j] - (int64_t)(p % bignum_base) - borrow;
            borrow = (t < 0);
            u[i + j] = (uint32_t)(borrow?t + bignum_base:t);
        }
        int64_t t = (int64_t)u[j + n] - (int64_t)carry - borrow;
        if (t < 0) {
            //qhat was one too many: v is added back
            qhat--;
            uint64_t c = 0;
            for (size_t i = 0; i < n; i++) {
                uint64_t s = (uint64_t)u[i + j] + v[i] + c;
                c = (s >= bignum_base);
                u[i + j] = (uint32_t)(c?s - bignum_base:s);
            }
            t += bignum_base + c;
            if (t >= (int64_t)bignum_base)
                t -= bignum_base;
        }
        u[j + n] = (uint32_t)t;
        q[j] = (uint32_t)qhat;
    }
    bignum_trim(q);
    r.assign(u.begin(), u.begin() + n);
    bignum_trim(r);
    bignum_divide_small(r, d);
}

void Bignum::set(li_long v) {
    digits.clear();
    negative = (v < 0);
    uint64_t u = negative?(uint64_t)(-(v + 1)) + 1:(uint64_t)v;
    while (u) {
        digits.push_back((uint32_t)(u % bignum_base));
        u /= bignum_base;
    }
}

bool Bignum::set(double d) {
    if (!std::isfinite(d))
        return false;
    d = std::trunc(d);
    if (std::fabs(d) < 9.0e18) {
        set((li_long)d);
        return true;
    }
    //exact: d = mantissa * 2^exponent, with a mantissa of 53 bits (here, exponent >= 0)
    bool neg = (d < 0);
    int exponent;
    double m = std::frexp(std::fabs(d), &exponent);
    set((li_long)std::ldexp(m, 53));
    Bignum two((li_long)2);
    two.power((uint64_t)(exponent - 53));
    multiply(two);
    negative = neg;
    return true;
}

bool Bignum::set(std::string s) {
    long i = 0, sz = s.size();
    while (i < sz && (unsigned char)s[i] <= 32)
        i++;
    bool neg = false;
    if (i < sz && (s[i] == '-' || s[i] == '+'))
        neg = (s[i++] == '-');
    long first = i;
    while (i < sz && s[i] >= '0' && s[i] <= '9')
        i++;
    long last = i;
    while (i < sz && (unsigned char)s[i] <= 32)
        i++;
    if (first == last || i != sz)
        return false;
    digits.clear();
    //from the end, nine decimal digits at a time
    for (long end = last; end > first; end -= 9) {
        long start = std::max(first, end - 9);
        uint32_t v = 0;
        for (long k = start; k < end; k++)
            v = v * 10 + (s[k] - '0');
        digits.push_back(v);
    }
    bignum_trim(digits);
    negative = neg && !digits.empty();
    return true;
}

bool Bignum::fits() const {
    if (digits.size() > 3)
        return false;
    if (digits.size() == 3 && digits[2] > 9)
        return false;
    uint64_t v = 0;
    for (long i = (long)digits.size() - 1; i >= 0; i--)
        v = v * bignum_base + digits[i];
    return negative?(v <= 9223372036854775808ULL):(v <= 9223372036854775807ULL);
}

li_long Bignum::toLong() const {
    uint64_t v = 0;
    for (long i = (long)digits.size() - 1; i >= 0; i--)
        v = v * bignum_base + digits[i];
    return negative?(li_long)(0 - v):(li_long)v;
}

double Bignum::toDouble() const {
    double v = 0;
    for (long i = (long)digits.size() - 1; i >= 0; i--)
        v = v * bignum_base + digits[i];
    return negative?-v:v;
}

std::string Bignum::toString() const {
    if (digits.empty())
        return "0";
    std::string s;
    if (negative)
        s = "-";
    s += std::to_string(digits.back());
    char buffer[16];
    for (long i = (long)digits.size() - 2; i >= 0; i--) {
        snprintf(buffer, 16, "%09u", digits[i]);
        s += buffer;
    }
    return s;
}

int Bignum::compare(const Bignum& b) const {
    if (negative != b.negative)
        return negative?-1:1;
    int c = bignum_compare_abs(digits, b.digits);
    return negative?-c:c;
}

void Bignum::add(const Bignum& b) {
    if (negative == b.negative) {
        bignum_add_abs(digits, b.digits);
        return;
    }
    //different signs: the smallest magnitude is subtracted from the largest
    if (bignum_compare_abs(digits, b.digits) >= 0)
        bignum_subtract_abs(digits, b.digits);
    else {
        bignum_digits r = b.digits;
        bignum_subtract_abs(r, digits);
        digits = r;
        negative = b.negative;
    }
    if (digits.empty())
        negative = false;
}

void Bignum::subtract(const Bignum& b) {
    Bignum m = b;
    m.negate();
    add(m);
}

void Bignum::multiply(const Bignum& b) {
    bignum_digits r;
    bignum_multiply_abs(digits, b.digits, r);
    negative = (negative != b.negative) && !r.empty();
    digits = r;
}

bool Bignum::divmod(const Bignum& b, Bignum& quotient, Bignum& remainder) const {
    if (b.digits.empty())
        return false;
    bignum_digits q, r;
    bignum_divmod_abs(digits, b.digits, q, r);
    quotient.digits = q;
    quotient.negative = (negative != b.negative) && !q.empty();
    remainder.digits = r;
    remainder.negative = negative && !r.empty();
    return true;
}

void Bignum::power(uint64_t exponent) {
    Bignum result((li_long)1);
    Bignum x = *this;
    while (exponent) {
        if (exponent & 1)
            result.multiply(x);
        exponent >>= 1;
        if (exponent)
            x.multiply(x);
    }
    *this = result;
}

//------------------------------------------------------------------------------------------
// LongInteger: the arithmetic of the longinteger_
// The other operand: a longinteger_, an integer_ or a short_ (exact), or a floating value (the result is then a number_)
// As for Integer, the value is modified in place, except for a constant
//------------------------------------------------------------------------------------------
//The other operand as a Bignum (false if it is a floating value)
static bool longinteger_operand(LispE* lisp, Element* e, Bignum& b) {
    if (e->type == t_longinteger) {
        b = ((LongInteger*)e)->content;
        return true;
    }
    if (e->isFloating())
        return false;
    b.set(e->checkInteger(lisp));
    return true;
}

static inline LongInteger* longinteger_receiver(LongInteger* l) {
    return (l->status == s_constant)?new LongInteger(l->content):l;
}

//A longinteger_ with a list: a longintegers_ of distinct copies of the value (one per element of the list), which
//then does the operation element by element (an integers_ would bring the value back to 64 bits)
static Element* longinteger_as_vector(LongInteger* v, Element* e) {
    LongIntegers* n = new LongIntegers;
    for (long i = 0; i < e->size(); i++)
        n->append(new LongInteger(v->content));
    v->release();
    return n;
}

Element* LongInteger::plus(LispE* lisp, Element* e) {
    if (e->isList())
        return longinteger_as_vector(this, e)->plus(lisp, e);
    Bignum b;
    if (!longinteger_operand(lisp, e, b)) {
        double v = content.toDouble() + e->asNumber();
        release();
        return lisp->provideNumber(v);
    }
    LongInteger* r = longinteger_receiver(this);
    r->content.add(b);
    return r;
}

Element* LongInteger::minus(LispE* lisp, Element* e) {
    if (e->isList())
        return longinteger_as_vector(this, e)->minus(lisp, e);
    Bignum b;
    if (!longinteger_operand(lisp, e, b)) {
        double v = content.toDouble() - e->asNumber();
        release();
        return lisp->provideNumber(v);
    }
    LongInteger* r = longinteger_receiver(this);
    r->content.subtract(b);
    return r;
}

Element* LongInteger::multiply(LispE* lisp, Element* e) {
    if (e->isList())
        return longinteger_as_vector(this, e)->multiply(lisp, e);
    Bignum b;
    if (!longinteger_operand(lisp, e, b)) {
        double v = content.toDouble() * e->asNumber();
        release();
        return lisp->provideNumber(v);
    }
    LongInteger* r = longinteger_receiver(this);
    r->content.multiply(b);
    return r;
}

//The integer division, toward zero
Element* LongInteger::divide(LispE* lisp, Element* e) {
    if (e->isList())
        return longinteger_as_vector(this, e)->divide(lisp, e);
    Bignum b;
    if (!longinteger_operand(lisp, e, b)) {
        double d = e->asNumber();
        if (!d)
            throw new Errorstack(lisp, "Error: division by zero");
        d = content.toDouble() / d;
        release();
        return lisp->provideNumber(d);
    }
    Bignum q, r;
    if (!content.divmod(b, q, r))
        throw new Errorstack(lisp, "Error: division by zero");
    LongInteger* res = longinteger_receiver(this);
    res->content = q;
    return res;
}

//The remainder of the integer division: it has the sign of the dividend, as for integer_
Element* LongInteger::mod(LispE* lisp, Element* e) {
    if (e->isList())
        return longinteger_as_vector(this, e)->mod(lisp, e);
    Bignum b;
    if (!longinteger_operand(lisp, e, b)) {
        double d = e->asNumber();
        if (!d)
            throw new Errorstack(lisp, "Error: division by zero");
        d = fmod(content.toDouble(), d);
        release();
        return lisp->provideNumber(d);
    }
    Bignum q, r;
    if (!content.divmod(b, q, r))
        throw new Errorstack(lisp, "Error: division by zero");
    LongInteger* res = longinteger_receiver(this);
    res->content = r;
    return res;
}

//An exponent that is a positive or null integer gives an exact longinteger_; otherwise a number_
Element* LongInteger::power(LispE* lisp, Element* e) {
    if (e->isList())
        return longinteger_as_vector(this, e)->power(lisp, e);
    Bignum b;
    if (!longinteger_operand(lisp, e, b) || b.negative) {
        double v = pow(content.toDouble(), e->asNumber());
        release();
        return lisp->provideNumber(v);
    }
    if (!b.fits())
        throw new Errorstack(lisp, "Error: exponent too large for a longinteger_");
    LongInteger* r = longinteger_receiver(this);
    r->content.power((uint64_t)b.toLong());
    return r;
}

Element* Integer::plus_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->plus(lisp, e);
    }
    switch (e->type) {
        case t_float: {
            float v = content;
            v += ((Float*)e)->content;
            release();
            return lisp->provideFloat(v);
        }
        case t_number: {
            double v = content;
            v += ((Number*)e)->content;
            release();
            return lisp->provideNumber(v);
        }
        case t_short:
            content += ((Short*)e)->content;
            return this;
        case t_integer:
            content += ((Integer*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content += content;
            release();
            return c;
        }
        default:
            return plus(lisp, e);
    }
}

Element* Integer::minus_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->minus(lisp, e);
    }
    switch (e->type) {
        case t_float: {
            float v = content;
            v -= ((Float*)e)->content;
            release();
            return lisp->provideFloat(v);
        }
        case t_number: {
            double v = content;
            v -= ((Number*)e)->content;
            release();
            return lisp->provideNumber(v);
        }
        case t_integer:
            content -= ((Integer*)e)->content;
            return this;
        case t_short:
            content -= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = (double)content - c->content;
            release();
            return c;
        }
        default:
            return minus(lisp, e);
    }
}

Element* Integer::multiply_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->multiply(lisp, e);
    }
    switch (e->type) {
        case t_float: {
            float v = content;
            v *= ((Float*)e)->content;
            release();
            return lisp->provideFloat(v);
        }
        case t_number: {
            double v = content;
            v *= ((Number*)e)->content;
            release();
            return lisp->provideNumber(v);
        }
        case t_integer:
            content *= ((Integer*)e)->content;
            return this;
        case t_short:
            content *= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content *= content;
            release();
            return c;
        }
        default:
            return multiply(lisp, e);
    }
}

Element* Integer::divide_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->divide(lisp, e);
    }
    if (e->isEmpty())
        throw new Errorstack(lisp, "Error: division by zero");
    
    switch (e->type) {
        case t_float: {
            float d = content;
            d /= ((Float*)e)->content;
            release();
            return new Float(d);
        }
        case t_number: {
            double d = content;
            d /= ((Number*)e)->content;
            release();
            return lisp->provideNumber(d);
        }
        case t_integer: {
            double d = content;
            d /= e->asNumber();
            release();
            return lisp->provideNumber(d);
        }
        case t_short: {
            double d = content;
            d /= e->asFloat();
            release();
            return lisp->provideNumber(d);
        }
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = (double)content / c->content;
            release();
            return c;
        }
        default:
            return divide(lisp, e);
    }
}

Element* Integer::plus(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->plus(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->plus(lisp, this);
        release();
        return n;
    }
    
    if (e->isFloating()) {
        release();
        return lisp->provideNumber(asNumber() + e->asNumber());
    }
    
    if (status != s_constant) {
        content += e->checkInteger(lisp);
        return this;
    }
    
    return lisp->provideInteger(content+e->checkInteger(lisp));
}

Element* Integer::minus(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->minus(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->minus(lisp, e);
    }
    
    if (e->isFloating()) {
        release();
        return lisp->provideNumber(asNumber() - e->asNumber());
    }

    if (status != s_constant) {
        content -= e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content-e->checkInteger(lisp));
}

Element* Integer::multiply(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->multiply(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->multiply(lisp, this);
        release();
        return n;
    }
    
    if (e->isFloating()) {
        release();
        return lisp->provideNumber(asNumber() * e->asNumber());
    }

    if (status != s_constant) {
        content *= e->asInteger();
        return this;
    }
    return lisp->provideInteger(content*e->asInteger());
}

Element* Integer::divide(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->divide(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->divide(lisp, e);
    }
    double v =  e->checkNumber(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    release();
    return lisp->provideNumber((double)content/v);
}


Element* Integer::mod(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->mod(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->mod(lisp, e);
    }
    if (e->isFloating()) {
        // 7 % 2.5 is 2.0, not 7 % 2
        double d = e->checkNumber(lisp);
        if (!d)
            throw new Errorstack(lisp, "Error: division by zero");
        release();
        return lisp->provideNumber(fmod((double)content, d));
    }
    li_long v =  e->checkInteger(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    
    if (status != s_constant) {
        content %= v;
        return this;
    }
    return lisp->provideInteger(content%v);
}

Element* Integer::power(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->power(lisp, e);
    }
    if (e->isList()) {
        Numbers* n = new Numbers(e->size(), content);
        return n->power(lisp, e);
    }
    double v = pow((double)content, e->checkNumber(lisp));
    release();
    return lisp->provideNumber(v);
}

Element* Integer::bit_not(LispE* lisp)  {
    if (status != s_constant) {
        content = ~content;
        return this;
    }
    release();
    return lisp->provideInteger(~content);
}


Element* Integer::bit_and(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_and(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content &= e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content&e->checkInteger(lisp));
}

Element* Integer::bit_and_not(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->bit_and_not(lisp, e);
    }
    if (status != s_constant) {
        content &= ~e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content&~e->checkInteger(lisp));
}

Element* Integer::bit_or(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_or(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content |= e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content|e->checkInteger(lisp));
}

Element* Integer::bit_xor(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_xor(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content ^= e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content^e->checkInteger(lisp));
}


Element* Integer::leftshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->leftshift(lisp, e);
    }
    if (status != s_constant) {
        content <<= e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content<<e->checkInteger(lisp));
}


Element* Integer::rightshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->rightshift(lisp, e);
    }
    if (status != s_constant) {
        content >>= e->checkInteger(lisp);
        return this;
    }
    return lisp->provideInteger(content>>e->checkInteger(lisp));
}

Element* Short::plus_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->plus(lisp, e);
    }
    switch (e->type) {
        case t_float: {
            float v = content;
            v += ((Float*)e)->content;
            release();
            return lisp->provideFloat(v);
        }
        case t_number: {
            double v = content;
            v += ((Number*)e)->content;
            release();
            return lisp->provideNumber(v);
        }
        case t_short:
            content += ((Short*)e)->content;
            return this;
        case t_integer:
            content += ((Integer*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content += content;
            release();
            return c;
        }
        default:
            return plus(lisp, e);
    }
}

Element* Short::minus_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->minus(lisp, e);
    }
    switch (e->type) {
        case t_float: {
            float v = content;
            v -= ((Float*)e)->content;
            release();
            return lisp->provideFloat(v);
        }
        case t_number: {
            double v = content;
            v -= ((Number*)e)->content;
            release();
            return lisp->provideNumber(v);
        }
        case t_integer:
            content -= ((Integer*)e)->content;
            return this;
        case t_short:
            content -= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = (double)content - c->content;
            release();
            return c;
        }
        default:
            return minus(lisp, e);
    }
}

Element* Short::multiply_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->multiply(lisp, e);
    }
    switch (e->type) {
        case t_float: {
            float v = content;
            v *= ((Float*)e)->content;
            release();
            return lisp->provideFloat(v);
        }
        case t_number: {
            double v = content;
            v *= ((Number*)e)->content;
            release();
            return lisp->provideNumber(v);
        }
        case t_integer:
            content *= ((Integer*)e)->content;
            return this;
        case t_short:
            content *= ((Short*)e)->content;
            return this;
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content *= content;
            release();
            return c;
        }
        default:
            return multiply(lisp, e);
    }
}

Element* Short::divide_direct(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->divide(lisp, e);
    }
    if (e->isEmpty())
        throw new Errorstack(lisp, "Error: division by zero");
    
    switch (e->type) {
        case t_float: {
            float d = content;
            d /= ((Float*)e)->content;
            release();
            return new Float(d);
        }
        case t_number: {
            double d = content;
            d /= ((Number*)e)->content;
            release();
            return lisp->provideNumber(d);
        }
        case t_integer: {
            double d = content;
            d /= e->asNumber();
            release();
            return lisp->provideNumber(d);
        }
        case t_short: {
            double d = content;
            d /= e->asFloat();
            release();
            return lisp->provideNumber(d);
        }
        case t_complex: {
            Complexe* c = lisp->provideComplex(((Complexe*)e)->content);
            c->content = (double)content / c->content;
            release();
            return c;
        }
        default:
            return divide(lisp, e);
    }
}

Element* Short::plus(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->plus(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->plus(lisp, this);
        release();
        return n;
    }
    
    if (e->isFloating()) {
        release();
        return lisp->provideFloat(asFloat() + e->asFloat());
    }

    if (status != s_constant) {
        content += e->checkShort(lisp);
        return this;
    }
    
    return lisp->provideShort(content+e->checkShort(lisp));
}

Element* Short::minus(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->minus(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->minus(lisp, e);
    }
    
    if (e->isFloating()) {
        release();
        return lisp->provideFloat(asFloat() - e->asFloat());
    }

    if (status != s_constant) {
        content -= e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content-e->checkShort(lisp));
}

Element* Short::multiply(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->multiply(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->multiply(lisp, this);
        release();
        return n;
    }
    
    if (e->isFloating()) {
        release();
        return lisp->provideFloat(asFloat() * e->asFloat());
    }

    if (status != s_constant) {
        content *= e->asInteger();
        return this;
    }
    return lisp->provideShort(content*e->asInteger());
}


Element* Short::divide(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->divide(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->divide(lisp, e);
    }
    double v =  e->checkNumber(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    double vv = (double)content;
    release();
    return lisp->provideNumber(vv/v);
}


Element* Short::mod(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->mod(lisp, e);
    }
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->mod(lisp, e);
    }
    long v =  e->checkShort(lisp);
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    
    if (status != s_constant) {
        content %= v;
        return this;
    }
    return lisp->provideShort(content%v);
}

Element* Short::power(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        //with a longinteger_, the operation is done on longinteger_
        Element* n = new LongInteger((li_long)content);
        release();
        return n->power(lisp, e);
    }
    if (e->isList()) {
        Numbers* n = new Numbers(e->size(), content);
        return n->power(lisp, e);
    }
    double v = pow((double)content, e->checkNumber(lisp));
    release();
    return lisp->provideNumber(v);
}

Element* Short::bit_not(LispE* lisp)  {
    if (status != s_constant) {
        content = ~content;
        return this;
    }
    release();
    return lisp->provideShort(~content);
}


Element* Short::bit_and(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_and(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content &= e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content&e->checkShort(lisp));
}

Element* Short::bit_and_not(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->bit_and_not(lisp, e);
    }
    if (status != s_constant) {
        content &= ~e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content&~e->checkShort(lisp));
}

Element* Short::bit_or(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_or(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content |= e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content|e->checkShort(lisp));
}

Element* Short::bit_xor(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->bit_xor(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content ^= e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content^e->checkShort(lisp));
}


Element* Short::leftshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->leftshift(lisp, e);
    }
    if (status != s_constant) {
        content <<= e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content<<e->checkShort(lisp));
}


Element* Short::rightshift(LispE* lisp, Element* e)  {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->rightshift(lisp, e);
    }
    if (status != s_constant) {
        content >>= e->checkShort(lisp);
        return this;
    }
    return lisp->provideShort(content>>e->checkShort(lisp));
}

Element* Complexe::plus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->plus(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content += e->asNumber();
        return this;
    }
    Complexe* c = lisp->provideComplex(content);
    c->content += e->asNumber();
    return c;
}

Element* Complexe::minus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->minus(lisp, e);
    }
    if (status != s_constant) {
        content -= e->asNumber();
        return this;
    }
    Complexe* c = lisp->provideComplex(content);
    c->content -= e->asNumber();
    return c;
}

Element* Complexe::multiply(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->copyatom(lisp, 1);
        n = n->multiply(lisp, this);
        release();
        return n;
    }
    if (status != s_constant) {
        content *= e->asNumber();
        return this;
    }
    Complexe* c = lisp->provideComplex(content);
    c->content *= e->asNumber();
    return c;
}

Element* Complexe::plus_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content += ((Float*)e)->content;
            return this;
        case t_number:
            content += ((Number*)e)->content;
            return this;
        case t_short:
            content += ((Short*)e)->content;
            return this;
        case t_integer:
            content += ((Integer*)e)->content;
            return this;
        case t_complex: {
            content += ((Complexe*)e)->content;
            return this;
        }
        default:
            return plus(lisp, e);
    }
}

Element* Complexe::minus_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content -= ((Float*)e)->content;
            return this;
        case t_number:
            content -= ((Number*)e)->content;
            return this;
        case t_integer:
            content -= ((Integer*)e)->content;
            return this;
        case t_short:
            content -= ((Short*)e)->content;
            return this;
        case t_complex: {
            content -= ((Complexe*)e)->content;
            return this;
        }
        default:
            return minus(lisp, e);
    }
}

Element* Complexe::multiply_direct(LispE* lisp, Element* e) {
    switch (e->type) {
        case t_float:
            content *= ((Float*)e)->content;
            return this;
        case t_number:
            content *= ((Number*)e)->content;
            return this;
        case t_integer:
            content *= ((Integer*)e)->content;
            return this;
        case t_short:
            content *= ((Short*)e)->content;
            return this;
        case t_complex: {
            content *= ((Complexe*)e)->content;
            return this;
        }
        default:
            return multiply(lisp, e);
    }
}

Element* Complexe::divide_direct(LispE* lisp, Element* e) {
    if (e->isEmpty())
        throw new Errorstack(lisp, "Error: division by zero");
    
    switch (e->type) {
        case t_number: {
            double v = ((Number*)e)->content;
            content /= v;
            return this;
        }
        case t_float:
        case t_integer:
        case t_short: {
            content /= e->asNumber();
            return this;
        }
        case t_complex: {
            content /= ((Complexe*)e)->content;
            return this;
        }
        default:
            return divide(lisp, e);
    }
}

Element* Complexe::divide(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->divide(lisp, e);
    }
    
    double v = e->asNumber();
    if (!v)
        throw new Errorstack(lisp, "Error: division by zero");
    
    if (status != s_constant) {
        content /= v;
        return this;
    }
    Complexe* c = lisp->provideComplex(content);
    c->content /= v;
    return c;
}

Element* Complexe::power(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        return n->power(lisp, e);
    }
    
    if (e->type == t_complex) {
        std::complex<double>& v = ((Complexe*)e)->content;
        if (status != s_constant) {
            content = pow(content, v);
            return this;
        }
        
        Complexe* c = lisp->provideComplex(0,1);
        c->content = pow(content, v);
        return c;
    }
    
    if (status != s_constant) {
        content = pow(content, e->asNumber());
        return this;
    }
    
    Complexe* c = lisp->provideComplex(0,1);
    c->content = pow(content, e->asNumber());
    return c;
}

Element* LList::bit_not(LispE* l) {
    //Two cases either e is a number or it is a list...
    if (!status) {
        for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
            it->value = it->value->bit_not(l);
        }
        return this;
    }
    LList* lst = new LList(liste.mark);
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        lst->append(it->value->bit_not(l));
    }
    release();
    return lst;
}


Element* LList::bit_and(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->bit_and(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->bit_and(lisp, e);
    }
    return this;
}

Element* LList::bit_and_not(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->bit_and_not(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->bit_and_not(lisp, e);
    }
    return this;
}


Element* LList::bit_or(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->bit_or(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->bit_or(lisp, e);
    }
    return this;
}

Element* LList::bit_xor(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->bit_xor(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->bit_xor(lisp, e);
    }
    return this;
}

Element* LList::plus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->plus(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->plus(lisp, e);
    }
    return this;
}

Element* LList::minus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->minus(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->minus(lisp, e);
    }
    return this;
}

Element* LList::multiply(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->multiply(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->multiply(lisp, e);
    }
    return this;
}

Element* LList::divide(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->divide(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->divide(lisp, e);
    }
    return this;
}

Element* LList::mod(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->mod(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->mod(lisp, e);
    }
    return this;
}

Element* LList::power(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->power(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->power(lisp, e);
    }
    return this;
}

Element* LList::leftshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->leftshift(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->leftshift(lisp, e);
    }
    return this;
}

Element* LList::rightshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        long i = 0;
        for (u_link* it = liste.begin(); i < e->size() && it != NULL; it = it->next(), i++) {
            it->value = it->value->rightshift(lisp, e->index(i));
        }
    }
    for (u_link* it = liste.begin(); it != NULL; it = it->next()) {
        it->value =  it->value->rightshift(lisp, e);
    }
    return this;
}

Element* List::bit_not(LispE* l) {
    //Two cases either e is a number or it is a list...
    if (!status) {
        for (long i = 0; i < size(); i++) {
            replacing(i, liste[i]->bit_not(l));
        }
        return this;
    }
    List* lst = l->provideList();
    for (long i = 0; i < size(); i++) {
        lst->append(liste[i]->bit_not(l));
    }
    release();
    return lst;
}


Element* List::bit_and(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->bit_and(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->bit_and(lisp, e));
    }
    return this;
}

Element* List::bit_and_not(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->bit_and_not(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->bit_and_not(lisp, e));
    }
    return this;
}


Element* List::bit_or(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->bit_or(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->bit_or(lisp, e));
    }
    return this;
}

Element* List::bit_xor(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->bit_xor(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->bit_xor(lisp, e));
    }
    return this;
}

Element* List::plus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->plus(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->plus(lisp, e));
    }
    return this;
}

Element* List::minus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->minus(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->minus(lisp, e));
    }
    return this;
}

Element* List::multiply(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->multiply(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->multiply(lisp, e));
    }
    return this;
}

Element* List::divide(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->divide(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->divide(lisp, e));
    }
    return this;
}

Element* List::mod(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->mod(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->mod(lisp, e));
    }
    return this;
}

Element* List::power(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->power(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->power(lisp, e));
    }
    return this;
}

Element* List::leftshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->leftshift(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->leftshift(lisp, e));
    }
    return this;
}

Element* List::rightshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, liste[i]->rightshift(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, liste[i]->rightshift(lisp, e));
    }
    return this;
}

Element* Floats::bit_not(LispE* l) {
    //Two cases either e is a number or it is a list...
    if (!status) {
        for (long i = 0; i < size(); i++) {
            replacingandclean(i, index(i)->bit_not(l));
        }
        return this;
    }
    double32 d(0);
    Floats* num = l->provideFloats();
    for (long i = 0; i < size(); i++) {
        d.v = liste[i];
        d.bits = ~d.bits;
        num->liste.push_back(d.v);
    }
    release();
    return num;
}


Element* Floats::bit_and(LispE* lisp, Element* e) {
    if (e == NULL) {
        double32 r(0);
        double32 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits &= r.bits;
        }
        return lisp->provideFloat(d.v);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_and(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_and(lisp, e));
    }
    return this;
}

Element* Floats::bit_and_not(LispE* lisp, Element* e) {
    if (e == NULL) {
        double32 r(0);
        double32 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits &= ~r.bits;
        }
        return lisp->provideFloat(d.v);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and_not(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_and_not(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_and_not(lisp, e));
    }
    return this;
}

Element* Floats::bit_or(LispE* lisp, Element* e) {
    if (e == NULL) {
        double32 r(0);
        double32 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits |= r.bits;
        }
        return lisp->provideFloat(d.v);
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_or(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_or(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_or(lisp, e));
    }
    return this;
}

Element* Floats::bit_xor(LispE* lisp, Element* e) {
    if (e == NULL) {
        double32 r(0);
        double32 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits ^= r.bits;
        }
        return lisp->provideFloat(d.v);
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_xor(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_xor(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_xor(lisp, e));
    }
    return this;
}



Element* Floats::plus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        return lisp->provideFloat(liste.sum());
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.plus(((Floats*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->plus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] += e->index(i)->asFloat();
        }
        return this;
    }
    liste.plus(e->asFloat());
    return this;
}

Element* Floats::minus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            d -= liste[i];
        }
        return lisp->provideFloat(d);
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.minus(((Floats*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->minus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] -= e->index(i)->asFloat();
        }
        return this;
    }
    liste.minus(e->asFloat());
    return this;
}

Element* Floats::multiply(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        return lisp->provideFloat(liste.product());
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.multiply(((Floats*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->multiply(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] *= e->index(i)->asFloat();
        }
        return this;
    }
    liste.multiply(e->asFloat());
    return this;
}

Element* Floats::divide(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (!liste[i])
                throw new Errorstack(lisp, "Error: division by zero");
            d /= liste[i];
        }
        return lisp->provideFloat(d);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->divide(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->divide(lisp, e->index(i)));
        }
        return this;
    }
    float d = e->asFloat();
    if (d == 0)
        throw new Errorstack(lisp, "Error: division by zero");
    liste.divide(d);
    return this;
}

Element* Floats::mod(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        long d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (liste[i] == 0)
                throw new Errorstack(lisp, "Error: division by zero");
            d %= (li_long)liste[i];
        }
        return lisp->provideFloat(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->mod(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->mod(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->mod(lisp, e));
    }
    return this;
}

Element* Floats::power(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            d = pow(d,liste[i]);
        }
        return lisp->provideFloat(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->power(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->power(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->power(lisp, e));
    }
    return this;
}

Element* Floats::leftshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double32 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            d.bits <<= (long)liste[i];
        }
        return lisp->provideFloat(d.v);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->leftshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->leftshift(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->leftshift(lisp, e));
    }
    return this;
}

Element* Floats::rightshift(LispE* lisp, Element* e) {
    if (e == NULL) {
        double32 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            d.bits >>= (long)liste[i];
        }
        return lisp->provideFloat(d.v);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->rightshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->rightshift(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->rightshift(lisp, e));
    }
    return this;
}

Element* Numbers::bit_not(LispE* l) {
    //Two cases either e is a number or it is a list...
    if (!status) {
        for (long i = 0; i < size(); i++) {
            replacingandclean(i, index(i)->bit_not(l));
        }
        return this;
    }
    double64 d(0);
    Numbers* num = l->provideNumbers();
    for (long i = 0; i < size(); i++) {
        d.v = liste[i];
        d.bits = ~d.bits;
        num->liste.push_back(d.v);
    }
    release();
    return num;
}


Element* Numbers::bit_and(LispE* lisp, Element* e) {
    if (e == NULL) {
        double64 r(0);
        double64 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits &= r.bits;
        }
        return lisp->provideNumber(d.v);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_and(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_and(lisp, e));
    }
    return this;
}

Element* Numbers::bit_and_not(LispE* lisp, Element* e) {
    if (e == NULL) {
        double64 r(0);
        double64 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits &= ~r.bits;
        }
        return lisp->provideNumber(d.v);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and_not(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_and_not(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_and_not(lisp, e));
    }
    return this;
}

Element* Numbers::bit_or(LispE* lisp, Element* e) {
    if (e == NULL) {
        double64 r(0);
        double64 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits |= r.bits;
        }
        return lisp->provideNumber(d.v);
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_or(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_or(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_or(lisp, e));
    }
    return this;
}

Element* Numbers::bit_xor(LispE* lisp, Element* e) {
    if (e == NULL) {
        double64 r(0);
        double64 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            r.v = liste[i];
            d.bits ^= r.bits;
        }
        return lisp->provideNumber(d.v);
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_xor(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->bit_xor(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->bit_xor(lisp, e));
    }
    return this;
}


Element* Numbers::plus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        return lisp->provideNumber(liste.sum());
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.plus(((Numbers*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->plus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] += e->index(i)->asNumber();
        }
        return this;
    }
    
    liste.plus(e->asNumber());
    return this;
}

Element* Numbers::minus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            d -= liste[i];
        }
        return lisp->provideNumber(d);
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.minus(((Numbers*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->minus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] -= e->index(i)->asNumber();
        }
        return this;
    }
    
    liste.minus(e->asNumber());
    return this;
}

Element* Numbers::multiply(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        return lisp->provideNumber(liste.product());
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.multiply(((Numbers*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->multiply(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] *= e->index(i)->asNumber();
        }
        return this;
    }
    
    liste.multiply(e->asNumber());
    return this;
}

Element* Numbers::divide(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (!liste[i])
                throw new Errorstack(lisp, "Error: division by zero");
            d /= liste[i];
        }
        return lisp->provideNumber(d);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->divide(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->divide(lisp, e->index(i)));
        }
        return this;
    }
    
    double d = e->asNumber();
    if (d == 0)
        throw new Errorstack(lisp, "Error: division by zero");
    liste.divide(d);
    return this;
}

Element* Numbers::mod(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        long d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (liste[i] == 0)
                throw new Errorstack(lisp, "Error: division by zero");
            d %= (li_long)liste[i];
        }
        return lisp->provideNumber(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->mod(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->mod(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->mod(lisp, e));
    }
    return this;
}

Element* Numbers::power(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            d = pow(d,liste[i]);
        }
        return lisp->provideNumber(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->power(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->power(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->power(lisp, e));
    }
    return this;
}

Element* Numbers::leftshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        double64 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            d.bits <<= (long)liste[i];
        }
        return lisp->provideNumber(d.v);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->leftshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->leftshift(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->leftshift(lisp, e));
    }
    return this;
}

Element* Numbers::rightshift(LispE* lisp, Element* e) {
    if (e == NULL) {
        double64 d(liste[0]);
        for (long i = 1; i < size(); i++) {
            d.bits >>= (long)liste[i];
        }
        return lisp->provideNumber(d.v);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->rightshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacingandclean(i, index(i)->rightshift(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacingandclean(i, index(i)->rightshift(lisp, e));
    }
    return this;
}

Element* Integers::bit_not(LispE* l) {
    if (!status) {
        for (long i = 0; i < size(); i++) {
            liste[i] = ~liste[i];
        }
        return this;
    }
    Integers* num = l->provideIntegers();
    for (long i = 0; i < size(); i++)
        num->liste.push_back(~liste[i]);
    release();
    return num;
}


Element* Integers::bit_and(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d &= liste[i];
        }
        return lisp->provideInteger(d);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] &= e->index(i)->asInteger();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] &= e->asInteger();
    }
    return this;
}

Element* Integers::bit_and_not(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d &= ~liste[i];
        }
        return lisp->provideInteger(d);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and_not(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] &= ~e->index(i)->asInteger();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] &= ~e->asInteger();
    }
    return this;
}


Element* Integers::bit_or(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d |= liste[i];
        }
        return lisp->provideInteger(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_or(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] |= e->index(i)->asInteger();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] |= e->asInteger();
    }
    return this;
}

Element* Integers::bit_xor(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d ^= liste[i];
        }
        return lisp->provideInteger(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_xor(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] ^= e->index(i)->asInteger();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] ^= e->asInteger();
    }
    return this;
}

Element* Integers::plus(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->plus(lisp, e);
    }
    //Two cases either e is a number or it is a list...
    if (e == NULL)
        return lisp->provideInteger(liste.sum());
    
    if (e->isList()) {
        if (e->type == type) {
            liste.plus(((Integers*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->plus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] += e->index(i)->asInteger();
        }
        return this;
    }
    
    liste.plus(e->asInteger());
    return this;
}

Element* Integers::minus(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->minus(lisp, e);
    }
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d -= liste[i];
        }
        return lisp->provideInteger(d);
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->type == type) {
            liste.minus(((Integers*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->minus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] -= e->index(i)->asInteger();
        }
        return this;
    }
    liste.minus(e->asInteger());
    return this;
}

Element* Integers::multiply(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->multiply(lisp, e);
    }
    if (e == NULL) {
        return lisp->provideInteger(liste.product());
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->type == type) {
            liste.multiply(((Integers*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->multiply(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] *= e->index(i)->asInteger();
        }
        return this;
    }
    liste.multiply(e->asInteger());
    return this;
}

Element* Integers::divide(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->divide(lisp, e);
    }
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (!liste[i])
                throw new Errorstack(lisp, "Error: division by zero");
            d /= liste[i];
        }
        return lisp->provideInteger(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->divide(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->divide(lisp, e->index(i)));
        }
        return this;
    }
    
    li_long d = e->asInteger();
    if (d == 0)
        throw new Errorstack(lisp, "Error: division by zero");
    liste.divide(d);
    return this;
}

Element* Integers::mod(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->mod(lisp, e);
    }
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (!liste[i])
                throw new Errorstack(lisp, "Error: division by zero");
            d %= liste[i];
        }
        return lisp->provideInteger(d);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->mod(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->mod(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->mod(lisp, e));
    }
    return this;
}

Element* Integers::power(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->power(lisp, e);
    }
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            d = pow(d, (double)liste[i]);
        }
        return lisp->provideInteger(d);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->power(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->power(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->power(lisp, e));
    }
    return this;
}

Element* Integers::leftshift(LispE* lisp, Element* e) {
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d <<= liste[i];
        }
        return lisp->provideInteger(d);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->leftshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] <<= e->index(i)->asInteger();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] <<= e->asInteger();
    }
    return this;
}

Element* Integers::rightshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        li_long d = liste[0];
        for (long i = 1; i < size(); i++) {
            d >>= liste[i];
        }
        return lisp->provideInteger(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->rightshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] >>= e->index(i)->asInteger();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] >>= e->asInteger();
    }
    return this;
}

Element* Shorts::bit_not(LispE* l) {
    if (!status) {
        for (long i = 0; i < size(); i++) {
            liste[i] = ~liste[i];
        }
        return this;
    }
    Shorts* num = l->provideShorts();
    for (long i = 0; i < size(); i++)
        num->liste.push_back(~liste[i]);
    release();
    return num;
}


Element* Shorts::bit_and(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d &= liste[i];
        }
        return lisp->provideShort(d);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] &= e->index(i)->asShort();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] &= e->asShort();
    }
    return this;
}

Element* Shorts::bit_and_not(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d &= ~liste[i];
        }
        return lisp->provideShort(d);
    }
    
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_and_not(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] &= ~e->index(i)->asShort();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] &= ~e->asShort();
    }
    return this;
}


Element* Shorts::bit_or(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d |= liste[i];
        }
        return lisp->provideShort(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_or(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] |= e->index(i)->asShort();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] |= e->asShort();
    }
    return this;
}

Element* Shorts::bit_xor(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d ^= liste[i];
        }
        return lisp->provideShort(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->bit_xor(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] ^= e->index(i)->asShort();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] ^= e->asShort();
    }
    return this;
}

Element* Shorts::plus(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->plus(lisp, e);
    }
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        return lisp->provideShort(liste.sum());
    }
    
    if (e->isList()) {
        if (e->type == type) {
            liste.plus(((Shorts*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->plus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] += e->index(i)->asShort();
        }
        return this;
    }
    
    liste.plus(e->asShort());
    return this;
}

Element* Shorts::minus(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->minus(lisp, e);
    }
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d -= liste[i];
        }
        return lisp->provideShort(d);
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->type == type) {
            liste.minus(((Shorts*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->minus(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] -= e->index(i)->asShort();
        }
        return this;
    }
    liste.minus(e->asShort());
    return this;
}

Element* Shorts::multiply(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->multiply(lisp, e);
    }
    if (e == NULL) {
        return lisp->provideShort(liste.product());
    }
    
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->type == type) {
            liste.multiply(((Shorts*)e)->liste, lmin(liste.size(), e->size()));
            return this;
        }
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->multiply(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] *= e->index(i)->asShort();
        }
        return this;
    }
    liste.multiply(e->asShort());
    return this;
}

Element* Shorts::divide(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->divide(lisp, e);
    }
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (!liste[i])
                throw new Errorstack(lisp, "Error: division by zero");
            d /= liste[i];
        }
        return lisp->provideShort(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->divide(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->divide(lisp, e->index(i)));
        }
        return this;
    }
    int16_t d = e->asShort();
    if (d == 0)
        throw new Errorstack(lisp, "Error: division by zero");
    liste.divide(d);
    return this;
}

Element* Shorts::mod(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->mod(lisp, e);
    }
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            if (!liste[i])
                throw new Errorstack(lisp, "Error: division by zero");
            d %= liste[i];
        }
        return lisp->provideShort(d);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->mod(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->mod(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->mod(lisp, e));
    }
    return this;
}

Element* Shorts::power(LispE* lisp, Element* e) {
    if (e != NULL && (e->type == t_longinteger || e->type == t_longintegers)) {
        //with a longinteger_, the vector becomes a longintegers_
        LongIntegers* n = new LongIntegers;
        for (long i = 0; i < liste.size(); i++)
            n->append(new LongInteger((li_long)liste[i]));
        release();
        return n->power(lisp, e);
    }
    if (e == NULL) {
        double d = liste[0];
        for (long i = 1; i < size(); i++) {
            d = pow(d, (double)liste[i]);
        }
        return lisp->provideShort(d);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->power(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            replacing(i, index(i)->power(lisp, e->index(i)));
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        replacing(i, index(i)->power(lisp, e));
    }
    return this;
}

Element* Shorts::leftshift(LispE* lisp, Element* e) {
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d <<= liste[i];
        }
        return lisp->provideShort(d);
    }
    //Two cases either e is a number or it is a list...
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->leftshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] <<= e->index(i)->asShort();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] <<= e->asShort();
    }
    return this;
}

Element* Shorts::rightshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        int16_t d = liste[0];
        for (long i = 1; i < size(); i++) {
            d >>= liste[i];
        }
        return lisp->provideShort(d);
    }
    if (e->isList()) {
        if (e->size() && e->index(0)->isList()) {
            Element* result = lisp->provideList();
            try {
                for (long i = 0; i < e->size() && i < size(); i++) {
                    result->append(index(i)->rightshift(lisp, e->index(i)));
                }
            }
            catch (Error* err) {
                result->release();
                throw err;
            }
            release();
            return result;
        }
        for (long i = 0; i < e->size() && i < size(); i++) {
            liste[i] >>= e->index(i)->asShort();
        }
        return this;
    }
    for (long i = 0; i < size(); i++) {
        liste[i] >>= e->asShort();
    }
    return this;
}

Element* Set_i::plus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 0;
    if (e == NULL) {
        for (const auto& a: ensemble) {
            d += a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a + *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            d = a + e->index(i)->asInteger();
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    li_long w = e->asInteger();
    for (const auto& a: ensemble) {
        d = a + w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::minus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d -= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a - *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            d = a - e->index(i)->asInteger();
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    li_long w = e->asInteger();
    for (const auto& a: ensemble) {
        d = a - w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::multiply(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 1;
    if (e == NULL) {
        for (const auto& a: ensemble) {
            d *= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a * *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            d = a * e->index(i)->asInteger();
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    li_long w = e->asInteger();
    for (const auto& a: ensemble) {
        d = a * w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::divide(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else {
                if (!a)
                    throw new Errorstack(lisp, "Error: division by zero");
                d /= a;
            }
        }
        return lisp->provideNumber(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            if (!*nxt) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            
            d = a / *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    double w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asNumber();
            if (!w) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            d = a / w ;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asNumber();
    if (!w) {
        delete res;
        throw new Errorstack(lisp, "Error: division by zero");
    }
    
    for (const auto& a: ensemble) {
        d = a / w;
        res->add(d);
    }
    release();
    return res;
}


Element* Set_i::mod(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        bool first = true;
        li_long d = 0;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else {
                if (!a)
                    throw new Errorstack(lisp, "Error: division by zero");
                d %= (li_long)a;
            }
        }
        return lisp->provideNumber(d);
    }
    
    double d;
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            if (!*nxt) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            
            d = (li_long)a % (li_long)*nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    li_long w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asInteger();
            if (!w) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            d = (li_long)a % w ;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asInteger();
    if (!w) {
        delete res;
        throw new Errorstack(lisp, "Error: division by zero");
    }
    
    for (const auto& a: ensemble) {
        d = (li_long)a % w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::power(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    //Two cases either e is a number or it is a list...
    double d = 1;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d = pow(d, (double)a);
        }
        return lisp->provideNumber(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = pow((double)a,*nxt);
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    double w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asNumber();
            d = pow((double)a, w) ;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asNumber();
    if (!w) {
        delete res;
        throw new Errorstack(lisp, "Error: division by zero");
    }
    
    for (const auto& a: ensemble) {
        d = pow((double)a, w);
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::bit_and_not(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d &= ~a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            res->add(a & ~*nxt);
            nxt++;
        }
        release();
        return res;
    }
    
    li_long r;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r = e->index(i)->asInteger();
            d = a & ~r;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    r = ~e->asInteger();
    for (const auto& a: ensemble) {
        d = a & r;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::bit_and(LispE* lisp, Element* e) {
    li_long d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d &= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            res->add(a & *nxt);
            nxt++;
        }
        release();
        return res;
    }
    
    li_long r;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r = e->index(i)->asInteger();
            d = a & r;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    r = e->asInteger();
    for (const auto& a: ensemble) {
        d = a & r;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::bit_or(LispE* lisp, Element* e) {
    li_long d = 0;
    if (e == NULL) {
        for (const auto& a: ensemble) {
            d |= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            res->add(a | *nxt);
            nxt++;
        }
        release();
        return res;
    }
    
    li_long r;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r = e->index(i)->asInteger();
            d = a | r;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    r = e->asInteger();
    for (const auto& a: ensemble) {
        d = a | r;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::bit_xor(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 0;
    if (e == NULL) {
        for (const auto& a: ensemble) {
            d ^= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            res->add(a ^ *nxt);
            nxt++;
        }
        release();
        return res;
    }
    
    li_long r;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r = e->index(i)->asInteger();
            d = a ^ r;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    r = e->asInteger();
    for (const auto& a: ensemble) {
        d = a ^ r;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::bit_not(LispE* lisp) {
    //Two cases either e is a number or it is a list...
    Set_i* res = lisp->provideSet_i();
    
    for (const auto& a: ensemble) {
        res->add(~a);
    }
    release();
    return res;
}

Element* Set_i::leftshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d <<= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a << *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    
    li_long w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asInteger();
            d = a << w;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asInteger();
    for (const auto& a: ensemble) {
        d = a << w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_i::rightshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    li_long d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d >>= a;
        }
        return lisp->provideInteger(d);
    }
    
    Set_i* res = lisp->provideSet_i();
    if (e->type == t_seti) {
        auto nxt = ((Set_i*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_i*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a >> *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    
    li_long w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asInteger();
            d = a >> w;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asInteger();
    for (const auto& a: ensemble) {
        d = a >> w;
        res->add(d);
    }
    release();
    return res;
}


Element* Set_n::plus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double d = 0;
    if (e == NULL) {
        for (const auto& a: ensemble) {
            d += a;
        }
        return lisp->provideNumber(d);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a + *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            d = a + e->index(i)->asNumber();
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    double w = e->asNumber();
    for (const auto& a: ensemble) {
        d = a + w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_n::minus(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d -= a;
        }
        return lisp->provideNumber(d);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a - *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            d = a - e->index(i)->asNumber();
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    double w = e->asNumber();
    for (const auto& a: ensemble) {
        d = a - w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_n::multiply(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double d = 1;
    if (e == NULL) {
        for (const auto& a: ensemble) {
            d *= a;
        }
        return lisp->provideNumber(d);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = a * *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            d = a * e->index(i)->asNumber();
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    double w = e->asNumber();
    for (const auto& a: ensemble) {
        d = a * w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_n::divide(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double d = 0;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else {
                if (!a)
                    throw new Errorstack(lisp, "Error: division by zero");
                d /= a;
            }
        }
        return lisp->provideNumber(d);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            if (!*nxt) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            
            d = a / *nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    double w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asNumber();
            if (!w) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            d = a / w ;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asNumber();
    if (!w) {
        delete res;
        throw new Errorstack(lisp, "Error: division by zero");
    }
    
    for (const auto& a: ensemble) {
        d = a / w;
        res->add(d);
    }
    release();
    return res;
}


Element* Set_n::mod(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    if (e == NULL) {
        bool first = true;
        long d = 0;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else {
                if (!a)
                    throw new Errorstack(lisp, "Error: division by zero");
                d %= (li_long)a;
            }
        }
        return lisp->provideNumber(d);
    }
    
    double d;
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            if (!*nxt) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            
            d = (li_long)a % (li_long)*nxt;
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    li_long w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asInteger();
            if (!w) {
                delete res;
                throw new Errorstack(lisp, "Error: division by zero");
            }
            d = (li_long)a % w ;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asInteger();
    if (!w) {
        delete res;
        throw new Errorstack(lisp, "Error: division by zero");
    }
    
    for (const auto& a: ensemble) {
        d = (li_long)a % w;
        res->add(d);
    }
    release();
    return res;
}

Element* Set_n::power(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    //Two cases either e is a number or it is a list...
    double d = 1;
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d = a;
                first = false;
            }
            else
                d = pow(d, a);
        }
        return lisp->provideNumber(d);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d = pow(a,*nxt);
            res->add(d);
            nxt++;
        }
        release();
        return res;
    }
    double w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asNumber();
            d = pow(a, w) ;
            res->add(d);
            i++;
        }
        release();
        return res;
    }
    w = e->asNumber();
    if (!w) {
        delete res;
        throw new Errorstack(lisp, "Error: division by zero");
    }
    
    for (const auto& a: ensemble) {
        d = pow(a, w);
        res->add(d);
    }
    release();
    return res;
}

Element* Set_n::bit_and_not(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    double64 r(0);
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d.v = a;
                first = false;
            }
            else {
                r.v = a;
                d.bits &= ~r.bits;
            }
        }
        return lisp->provideNumber(d.v);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d.v = a;
            r.v = *nxt;
            d.bits &= ~r.bits;
            res->add(d.v);
            nxt++;
        }
        release();
        return res;
    }
    
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r.v = e->index(i)->asNumber();
            d.v = a;
            d.bits &= ~r.bits;
            res->add(d.v);
            i++;
        }
        release();
        return res;
    }
    r.v = e->asNumber();
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits &= ~r.bits;
        res->add(d.v);
    }
    release();
    return res;
}

Element* Set_n::bit_and(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    double64 r(0);
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d.v = a;
                first = false;
            }
            else {
                r.v = a;
                d.bits &= r.bits;
            }
        }
        return lisp->provideNumber(d.v);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d.v = a;
            r.v = *nxt;
            d.bits &= r.bits;
            res->add(d.v);
            nxt++;
        }
        release();
        return res;
    }
    
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r.v = e->index(i)->asNumber();
            d.v = a;
            d.bits &= r.bits;
            res->add(d.v);
            i++;
        }
        release();
        return res;
    }
    r.v = e->asNumber();
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits &= r.bits;
        res->add(d.v);
    }
    release();
    return res;
}

Element* Set_n::bit_or(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    double64 r(0);
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d.v = a;
                first = false;
            }
            else {
                r.v = a;
                d.bits |= r.bits;
            }
        }
        return lisp->provideNumber(d.v);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d.v = a;
            r.v = *nxt;
            d.bits |= r.bits;
            res->add(d.v);
            nxt++;
        }
        release();
        return res;
    }
    
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r.v = e->index(i)->asNumber();
            d.v = a;
            d.bits |= r.bits;
            res->add(d.v);
            i++;
        }
        release();
        return res;
    }
    r.v = e->asNumber();
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits |= r.bits;
        res->add(d.v);
    }
    release();
    return res;
}

Element* Set_n::bit_xor(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    double64 r(0);
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d.v = a;
                first = false;
            }
            else {
                r.v = a;
                d.bits ^= r.bits;
            }
        }
        return lisp->provideNumber(d.v);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d.v = a;
            r.v = *nxt;
            d.bits ^= r.bits;
            res->add(d.v);
            nxt++;
        }
        release();
        return res;
    }
    
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            r.v = e->index(i)->asNumber();
            d.v = a;
            d.bits ^= r.bits;
            res->add(d.v);
            i++;
        }
        release();
        return res;
    }
    r.v = e->asNumber();
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits ^= r.bits;
        res->add(d.v);
    }
    release();
    return res;
}

Element* Set_n::bit_not(LispE* lisp) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    Set_n* res = lisp->provideSet_n();
    
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits = ~d.bits;
        res->add(d.v);
    }
    release();
    return res;
}

Element* Set_n::leftshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d.v = a;
                first = false;
            }
            else
                d.bits <<= (long)a;
        }
        return lisp->provideNumber(d.v);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d.v = a;
            d.bits <<= (long)*nxt;
            res->add(d.v);
            nxt++;
        }
        release();
        return res;
    }
    li_long w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asInteger();
            d.v = a;
            d.bits <<= w;
            res->add(d.v);
            i++;
        }
        release();
        return res;
    }
    w = e->asInteger();
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits <<= w;
        res->add(d.v);
    }
    release();
    return res;
}

Element* Set_n::rightshift(LispE* lisp, Element* e) {
    //Two cases either e is a number or it is a list...
    double64 d(0);
    if (e == NULL) {
        bool first = true;
        for (const auto& a: ensemble) {
            if (first) {
                d.v = a;
                first = false;
            }
            else
                d.bits >>= (long)a;
        }
        return lisp->provideNumber(d.v);
    }
    
    Set_n* res = lisp->provideSet_n();
    if (e->type == t_setn) {
        auto nxt = ((Set_n*)e)->ensemble.begin();
        for (const auto& a : ensemble) {
            if (nxt == ((Set_n*)e)->ensemble.end()) {
                release();
                return res;
            }
            d.v = a;
            d.bits >>= (long)*nxt;
            res->add(d.v);
            nxt++;
        }
        release();
        return res;
    }
    li_long w;
    if (e->isList()) {
        long i = 0;
        for (const auto& a : ensemble) {
            if (i == e->size()) {
                release();
                return res;
            }
            w = e->index(i)->asInteger();
            d.v = a;
            d.bits >>= w;
            res->add(d.v);
            i++;
        }
        release();
        return res;
    }
    w = e->asInteger();
    for (const auto& a: ensemble) {
        d.v = a;
        d.bits >>= w;
        res->add(d.v);
    }
    release();
    return res;
}

//---------------------------------------------------------------------------
//------ Arithmetic Operations
//---------------------------------------------------------------------------


Element* List::evall_divide(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    int16_t listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    long i;
    
    try {
        if (listsize == 3) {
            first_element = first_element->copyatom(lisp, 1);
            second_element = liste[2]->eval(lisp);
            first_element = first_element->divide_direct(lisp, second_element);
            if (first_element != second_element)
                second_element->release();
            return first_element;
        }
        
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '/' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    throw new Errorstack(lisp, "Error: cannot apply '/' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->divide(lisp, NULL);
                    first_element->release();
                    return lst;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->divide_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->divide_direct(lisp, lst->index(i));
                        }
                    }
                    break;
                }
            }
            lst->release();
        }
        else {
            first_element = first_element->copyatom(lisp, 1);
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->divide_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    return first_element;
}

Element* List_dividen::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    first_element = first_element->copyatom(lisp, 1);
    
    int16_t listsize = liste.size();
    Element* second_element = null_;
    
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            first_element = first_element->divide_direct(lisp, second_element);
            if (first_element != second_element)
                _releasing(second_element);
        }
    }
    catch (Error* err) {
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

//_//, _/ and _% (used by the transpilation of // and %) when a longinteger_ comes in: the computation goes on with a Bignum
//kind: 0, the division toward zero (_//); 1, the floor division (_/); 2, the modulo with the sign of the divisor (_%)
static void longinteger_integer_division(LispE* lisp, Bignum& value, Element* e, int kind) {
    Bignum d;
    if (e->type == t_longinteger)
        d = ((LongInteger*)e)->content;
    else
        d.set(e->asInteger());
    if (d.isZero())
        throw new Errorstack(lisp, (kind == 2)?"Error: modulo by zero":"Error: division by zero");
    Bignum q, r;
    value.divmod(d, q, r);
    //the remainder and the divisor have different signs: the truncation rounded the wrong way
    bool wrong_way = (!r.isZero() && r.negative != d.negative);
    if (kind == 2) {
        if (wrong_way)
            r.add(d);
        value = r;
    }
    else {
        if (kind == 1 && wrong_way)
            q.subtract(Bignum((li_long)1));
        value = q;
    }
}

Element* List_divideintegers::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    first_element = first_element->copyatom(lisp, 1);
    
    int16_t listsize = liste.size();
    Element* second_element = null_;
    li_long nom = first_element->asInteger();
    li_long quotient;
    //with a longinteger_, the computation is done on a Bignum
    bool longmode = (first_element->type == t_longinteger);
    Bignum bnom;
    if (longmode)
        bnom = ((LongInteger*)first_element)->content;
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            if (!longmode && second_element->type == t_longinteger) {
                longmode = true;
                bnom.set(nom);
            }
            if (longmode)
                longinteger_integer_division(lisp, bnom, second_element, 0);
            else {
                quotient = second_element->asInteger();
                if (!quotient)
                    throw new Errorstack(lisp, "Error: division by zero");
                nom /= quotient;
            }
            _releasing(second_element);
        }
    }
    catch (Error* err) {
        second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    if (longmode)
        return new LongInteger(bnom);
    return lisp->provideInteger(nom);
}

// Modulo with Python semantics: the result has the sign of the divisor.
// In C++ (since C++11) a % b has the sign of a, so a non-zero remainder
// whose sign differs from b must be shifted by b.
static inline li_long floormodulo(li_long a, li_long b) {
    // a % -1 is always 0, and evaluating LONG_MIN % -1 would trap on x86
    if (b == -1)
        return 0;
    li_long r = a % b;
    if (r != 0 && ((r ^ b) < 0))
        r += b;
    return r;
}

// The same with reals, as in Python: -29.5 % 90 is 60.5, 14.5 % -90 is -75.5
static inline double floormodulo(double a, double b) {
    double r = fmod(a, b);
    if (r != 0 && ((r < 0) != (b < 0)))
        r += b;
    return r;
}

Element* List_pymodintegers::eval(LispE* lisp) {
    Element* element = liste[1]->eval(lisp);
    int16_t listsize = liste.size();
    // integers stay integers; as soon as a real comes in, the modulo is computed on reals
    // (Python: 7 % 2 is 1, but -29.5 % 90 is 60.5)
    bool real = element->isFloating();
    li_long nom = real ? 0 : element->asInteger();
    double dnom = real ? element->asNumber() : 0;
    li_long quotient;
    //with a longinteger_, the computation is done on a Bignum (until a real comes in)
    bool longmode = (element->type == t_longinteger);
    Bignum bnom;
    if (longmode)
        bnom = ((LongInteger*)element)->content;
    _releasing(element);
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            element = liste[i]->eval(lisp);
            if (!real && element->isFloating()) {
                real = true;
                dnom = longmode?bnom.toDouble():(double)nom;
                longmode = false;
            }
            if (!real && !longmode && element->type == t_longinteger) {
                longmode = true;
                bnom.set(nom);
            }
            if (longmode)
                longinteger_integer_division(lisp, bnom, element, 2);
            else if (real) {
                double d = element->asNumber();
                if (!d)
                    throw new Errorstack(lisp, "Error: modulo by zero");
                dnom = floormodulo(dnom, d);
            }
            else {
                quotient = element->asInteger();
                if (!quotient)
                    throw new Errorstack(lisp, "Error: modulo by zero");
                nom = floormodulo(nom, quotient);
            }
            _releasing(element);
        }
    }
    catch (Error* err) {
        element->release();
        return lisp->check_error(this, err, idxinfo);
    }

    lisp->resetStack();
    if (real)
        return lisp->provideNumber(dnom);
    if (longmode)
        return new LongInteger(bnom);
    return lisp->provideInteger(nom);
}

// Floor division with Python semantics: the quotient is rounded towards minus infinity.
// In C++ (since C++11) a % b has the sign of a, so a non-zero remainder
// whose sign differs from b means that truncation rounded the wrong way.
static inline li_long floordivide(li_long a, li_long b) {
    li_long q = a / b;
    li_long r = a % b;
    if (r != 0 && ((r ^ b) < 0))
        --q;
    return q;
}

Element* List_floordivideintegers::eval(LispE* lisp) {
    Element* element = liste[1]->eval(lisp);
    int16_t listsize = liste.size();
    li_long nom = element->asInteger();
    li_long quotient;
    //with a longinteger_, the computation is done on a Bignum
    bool longmode = (element->type == t_longinteger);
    Bignum bnom;
    if (longmode)
        bnom = ((LongInteger*)element)->content;
    _releasing(element);
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            element = liste[i]->eval(lisp);
            if (!longmode && element->type == t_longinteger) {
                longmode = true;
                bnom.set(nom);
            }
            if (longmode)
                longinteger_integer_division(lisp, bnom, element, 1);
            else {
                quotient = element->asInteger();
                if (!quotient)
                    throw new Errorstack(lisp, "Error: division by zero");
                if (quotient == -1 && nom == LONG_MIN)
                    throw new Errorstack(lisp, "Error: integer overflow");
                nom = floordivide(nom, quotient);
            }
            _releasing(element);
        }
    }
    catch (Error* err) {
        element->release();
        return lisp->check_error(this, err, idxinfo);
    }

    lisp->resetStack();
    if (longmode)
        return new LongInteger(bnom);
    return lisp->provideInteger(nom);
}

Element* List_divide2::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    if (!first_element->isList())
        return lisp->check_error(this, new Error("Error: cannot apply '/' to one element"), idxinfo);
    
    Element* lst = first_element;
    
    try {
        lisp->checkState(this);
        switch (lst->type) {
            case t_stringbytes:
            case t_strings:
                return lisp->check_error(this, new Error("Error: cannot apply '/' to a string"), idxinfo);
            case t_floats:
            case t_shorts:
            case t_integers:
            case t_numbers:
                if (!lst->size()) {
                    first_element->release();
                    lisp->resetStack();
                    return zero_value;
                }
                lst = lst->divide(lisp, NULL);
                first_element->release();
                lisp->resetStack();
                return lst;
            case t_llist: {
                first_element = zero_value;
                u_link* u = ((LList*)lst)->liste.begin();
                if (u != NULL) {
                    first_element = u->value->copyatom(lisp, 1);
                    u = u->next();
                    while (u != NULL) {
                        first_element = first_element->divide_direct(lisp, u->value);
                        u = u->next();
                    }
                }
                lst->release();
                break;
            }
            case t_longintegers:
            case t_list: {
                first_element = zero_value;
                long listsize = lst->size();
                if (listsize) {
                    first_element = lst->index(0)->copyatom(lisp, 1);
                    for (long i = 1; i < listsize; i++) {
                        first_element = first_element->divide_direct(lisp, lst->index(i));
                    }
                }
                lst->release();
                break;
            }
        }
    }
    catch (Error* err) {
        if (lst != first_element)
            lst->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    lisp->resetStack();
    return first_element;
}

Element* List_divide3::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp)->copyatom(lisp, 1);
    Element* second_element = null_;
    
    try {
        lisp->checkState(this);
        second_element = liste[2]->eval(lisp);
        first_element = first_element->divide_direct(lisp, second_element);
        if (first_element != second_element)
            second_element->release();
    }
    catch (Error* err) {
        second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    lisp->resetStack();
    return first_element;
}


Element* List::evall_minus(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    int16_t listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    long i;
    
    try {
        if (listsize == 3) {
            first_element = first_element->copyatom(lisp, 1);
            second_element = liste[2]->eval(lisp);
            first_element = first_element->minus_direct(lisp, second_element);
            if (first_element != second_element)
                second_element->release();
            return first_element;
        }
        
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '-' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '-' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->minus(lisp, NULL);
                    first_element->release();
                    return lst;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->minus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->minus_direct(lisp, lst->index(i));
                        }
                    }
                    break;
                }
            }
            lst->release();
            return first_element;
        }
        
        first_element = first_element->copyatom(lisp, 1);
        for (i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            first_element = first_element->minus_direct(lisp, second_element);
            if (first_element != second_element)
                _releasing(second_element);
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    return first_element;
}

Element* List_minusn::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    first_element = first_element->copyatom(lisp, 1);
    
    int16_t listsize = liste.size();
    Element* second_element = null_;
    
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            first_element = first_element->minus_direct(lisp, second_element);
            if (first_element != second_element)
                _releasing(second_element);
        }
    }
    catch (Error* err) {
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

Element* List_minus2::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    if (!first_element->isList())
        return lisp->check_error(this, new Error("Error: cannot apply '-' to one element"), idxinfo);
    
    Element* lst = first_element;
    
    try {
        lisp->checkState(this);
        switch (lst->type) {
            case t_stringbytes:
            case t_strings:
                return lisp->check_error(this, new Error("Error: cannot apply '-' to a string"), idxinfo);
            case t_floats:
            case t_shorts:
            case t_integers:
            case t_numbers:
                if (!lst->size()) {
                    first_element->release();
                    lisp->resetStack();
                    return zero_value;
                }
                lst = lst->minus(lisp, NULL);
                first_element->release();
                lisp->resetStack();
                return lst;
            case t_llist: {
                first_element = zero_value;
                u_link* u = ((LList*)lst)->liste.begin();
                if (u != NULL) {
                    first_element = u->value->copyatom(lisp, 1);
                    u = u->next();
                    while (u != NULL) {
                        first_element = first_element->minus_direct(lisp, u->value);
                        u = u->next();
                    }
                }
                lst->release();
                break;
            }
            case t_longintegers:
            case t_list: {
                first_element = zero_value;
                long listsize = lst->size();
                if (listsize) {
                    first_element = lst->index(0)->copyatom(lisp, 1);
                    for (long i = 1; i < listsize; i++) {
                        first_element = first_element->minus_direct(lisp, lst->index(i));
                    }
                }
                lst->release();
                break;
            }
        }
    }
    catch (Error* err) {
        if (lst != first_element)
            lst->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    lisp->resetStack();
    return first_element;
}

Element* List_minus3::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp)->copyatom(lisp, 1);
    
    try {
        lisp->checkState(this);
        Element* second_element = liste[2]->eval(lisp);
        first_element = first_element->minus_direct(lisp, second_element);
        if (first_element != second_element)
            second_element->release();
    }
    catch (Error* err) {
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

Element* List::evall_multiply(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    int16_t listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    long i;
    
    try {
        if (listsize == 3) {
            first_element = first_element->copyatom(lisp, 1);
            second_element = liste[2]->eval(lisp);
            first_element = first_element->multiply_direct(lisp, second_element);
            if (first_element != second_element)
                second_element->release();
            return first_element;
        }
        
        
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '*' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '*' to a string");
                case t_floats: {
                    float v = ((Floats*)lst)->liste.product();
                    first_element->release();
                    return v?lisp->provideFloat(v):zero_value;
                }
                case t_shorts: {
                    int16_t v = ((Shorts*)lst)->liste.product();
                    first_element->release();
                    return v?lisp->provideShort(v):zero_value;
                }
                case t_integers: {
                    li_long v = ((Integers*)lst)->liste.product();
                    first_element->release();
                    return v?lisp->provideInteger(v):zero_value;
                }
                case t_numbers: {
                    double v = ((Numbers*)lst)->liste.product();
                    first_element->release();
                    return v?lisp->provideNumber(v):zero_value;
                }
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->multiply_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->multiply_direct(lisp, lst->index(i));
                        }
                    }
                    break;
                }
            }
            lst->release();
        }
        else {
            first_element = first_element->copyatom(lisp, 1);
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->multiply_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    return first_element;
}

Element* List_multiplyn::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    first_element = first_element->copyatom(lisp, 1);
    
    int16_t listsize = liste.size();
    Element* second_element = null_;
    
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            first_element = first_element->multiply_direct(lisp, second_element);
            if (first_element != second_element)
                _releasing(second_element);
        }
    }
    catch (Error* err) {
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

Element* List_multiply2::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    if (!first_element->isList())
        return lisp->check_error(this, new Error("Error: cannot apply '*' to one element"), idxinfo);
    
    Element* lst = first_element;
    
    try {
        lisp->checkState(this);
        switch (lst->type) {
            case t_stringbytes:
            case t_strings:
                return lisp->check_error(this, new Error("Error: cannot apply '*' to a string"), idxinfo);
            case t_floats: {
                float v = ((Floats*)lst)->liste.product();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideFloat(v):zero_value;
            }
            case t_shorts: {
                int16_t v = ((Shorts*)lst)->liste.product();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideShort(v):zero_value;
            }
            case t_integers: {
                li_long v = ((Integers*)lst)->liste.product();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideInteger(v):zero_value;
            }
            case t_numbers: {
                double v = ((Numbers*)lst)->liste.product();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideNumber(v):zero_value;
            }
            case t_llist: {
                first_element = zero_value;
                u_link* u = ((LList*)lst)->liste.begin();
                if (u != NULL) {
                    first_element = u->value->copyatom(lisp, 1);
                    u = u->next();
                    while (u != NULL) {
                        first_element = first_element->multiply_direct(lisp, u->value);
                        u = u->next();
                    }
                }
                lst->release();
                break;
            }
            case t_longintegers:
            case t_list: {
                first_element = zero_value;
                long listsize = lst->size();
                if (listsize) {
                    first_element = lst->index(0)->copyatom(lisp, 1);
                    for (long i = 1; i < listsize; i++) {
                        first_element = first_element->multiply_direct(lisp, lst->index(i));
                    }
                }
                lst->release();
                break;
            }
        }
    }
    catch (Error* err) {
        if (lst != first_element)
            lst->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

Element* List_multiply3::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp)->copyatom(lisp, 1);
    
    try {
        lisp->checkState(this);
        Element* second_element = liste[2]->eval(lisp);
        first_element = first_element->multiply_direct(lisp, second_element);
        if (first_element != second_element)
            second_element->release();
    }
    catch (Error* err) {
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

Element* List::evall_plus(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    int16_t listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    long i;
    
    try {
        if (listsize == 3) {
            first_element = first_element->copyatom(lisp, 1);
            second_element = liste[2]->eval(lisp);
            first_element = first_element->plus_direct(lisp, second_element);
            if (first_element != second_element)
                second_element->release();
            return first_element;
        }
        
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '+' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings: {
                    u_ustring v = ((Strings*)lst)->liste.sum();
                    first_element->release();
                    return (v == U"")?emptystring_:lisp->provideString(v);
                }
                case t_floats: {
                    float v = ((Floats*)lst)->liste.sum();
                    first_element->release();
                    return v?lisp->provideFloat(v):zero_value;
                }
                case t_shorts: {
                    int16_t v = ((Shorts*)lst)->liste.sum();
                    first_element->release();
                    return v?lisp->provideShort(v):zero_value;
                }
                case t_integers: {
                    li_long v = ((Integers*)lst)->liste.sum();
                    first_element->release();
                    return v?lisp->provideInteger(v):zero_value;
                }
                case t_numbers: {
                    double v = ((Numbers*)lst)->liste.sum();
                    first_element->release();
                    return v?lisp->provideNumber(v):zero_value;
                }
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->plus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->plus_direct(lisp, lst->index(i));
                        }
                    }
                    break;
                }
            }
            lst->release();
        }
        else {
            first_element = first_element->copyatom(lisp, 1);
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->plus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    return first_element;
}

Element* List_plus_python::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    first_element = first_element->copyatom(lisp, 1);
    
    int16_t listsize = liste.size();
    Element* second_element = null_;
    bool concatenate = first_element->isList();
    if (concatenate) {
        first_element = first_element->duplicate_constant(lisp);
    }
        
    
    try {
        long l;
        Element* e;
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            if (concatenate) {
                if (second_element->isList()) {
                    for (l = 0; l < second_element->size(); l++) {
                        e = second_element->value_on_index(lisp, l);
                        first_element->append(e);
                        e->release();
                    }
                }
                else
                    first_element->append(second_element);
            }
            else
                first_element = first_element->plus_direct(lisp, second_element);
            if (first_element != second_element)
                _releasing(second_element);
        }
    }
    catch (Error* err) {
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}


Element* List_plusn::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    first_element = first_element->copyatom(lisp, 1);
    
    int16_t listsize = liste.size();
    Element* second_element = null_;
    
    try {
        lisp->checkState(this);
        for (long i = 2; i < listsize; i++) {
            second_element = liste[i]->eval(lisp);
            first_element = first_element->plus_direct(lisp, second_element);
            if (first_element != second_element)
                _releasing(second_element);
        }
    }
    catch (Error* err) {
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}

Element* List_plus2::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    if (!first_element->isList())
        return lisp->check_error(this, new Error("Error: cannot apply '+' to one element"), idxinfo);
    
    Element* lst = first_element;
    
    try {
        lisp->checkState(this);
        switch (lst->type) {
            case t_stringbytes:
            case t_strings: {
                u_ustring v = ((Strings*)lst)->liste.sum();
                first_element->release();
                lisp->resetStack();
                return (v == U"")?emptystring_:lisp->provideString(v);
            }
            case t_floats: {
                float v = ((Floats*)lst)->liste.sum();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideFloat(v):zero_value;
            }
            case t_shorts: {
                int16_t v = ((Shorts*)lst)->liste.sum();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideShort(v):zero_value;
            }
            case t_integers: {
                li_long v = ((Integers*)lst)->liste.sum();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideInteger(v):zero_value;
            }
            case t_numbers: {
                double v = ((Numbers*)lst)->liste.sum();
                first_element->release();
                lisp->resetStack();
                return v?lisp->provideNumber(v):zero_value;
            }
            case t_llist: {
                first_element = zero_value;
                u_link* u = ((LList*)lst)->liste.begin();
                if (u != NULL) {
                    first_element = u->value->copyatom(lisp, 1);
                    u = u->next();
                    while (u != NULL) {
                        first_element = first_element->plus_direct(lisp, u->value);
                        u = u->next();
                    }
                }
                lst->release();
                break;
            }
            case t_longintegers:
            case t_list: {
                first_element = zero_value;
                long listsize = lst->size();
                if (listsize) {
                    first_element = lst->index(0)->copyatom(lisp, 1);
                    for (long i = 1; i < listsize; i++) {
                        first_element = first_element->plus_direct(lisp, lst->index(i));
                    }
                }
                lst->release();
                break;
            }
        }
    }
    catch (Error* err) {
        if (lst != first_element)
            lst->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    lisp->resetStack();
    return first_element;
}

Element* List_plus3::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp)->copyatom(lisp, 1);
    
    try {
        lisp->checkState(this);
        Element* second_element = liste[2]->eval(lisp);
        first_element = first_element->plus_direct(lisp, second_element);
        if (first_element != second_element)
            second_element->release();
    }
    catch (Error* err) {
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}


Element* List::evall_power(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    int16_t listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    long i;
    
    try {
        if (listsize == 3) {
            first_element = first_element->copyatom(lisp, 1);
            second_element = liste[2]->eval(lisp);
            first_element = first_element->power(lisp, second_element);
            if (first_element != second_element)
                second_element->release();
            return first_element;
        }
        
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '^^' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '^^' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->power(lisp, NULL);
                    first_element->release();
                    return lst;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->power(lisp, u->value);
                            u = u->next();
                        }
                    }
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->power(lisp, lst->index(i));
                        }
                    }
                    break;
                }
            }
            lst->release();
        }
        else {
            first_element = first_element->copyatom(lisp, 1);
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->power(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    return first_element;
}

Element* List_powern::eval(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    int16_t listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    long i;
    
    try {
        lisp->checkState(this);
        if (listsize == 3) {
            first_element = first_element->copyatom(lisp, 1);
            second_element = liste[2]->eval(lisp);
            first_element = first_element->power(lisp, second_element);
            if (first_element != second_element)
                second_element->release();
            lisp->resetStack();
            return first_element;
        }
        
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '^^' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    return lisp->check_error(this, new Error("Error: cannot apply '^^' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->power(lisp, NULL);
                    first_element->release();
                    lisp->resetStack();
                    return lst;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->power(lisp, u->value);
                            u = u->next();
                        }
                    }
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->power(lisp, lst->index(i));
                        }
                    }
                    break;
                }
            }
            lst->release();
        }
        else {
            first_element = first_element->copyatom(lisp, 1);
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->power(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return first_element;
}


Element* List_power2::eval(LispE* lisp) {
    Element* e = liste[1]->eval(lisp)->copyatom(lisp, 1);
    try {
        lisp->checkState(this);
        switch (e->type) {
            case t_float:
                ((Float*)e)->content *= ((Float*)e)->content;
                lisp->resetStack();
                return e;
            case t_number:
                ((Number*)e)->content *= ((Number*)e)->content;
                lisp->resetStack();
                return e;
            case t_integer:
                ((Integer*)e)->content *= ((Integer*)e)->content;
                lisp->resetStack();
                return e;
            case t_short:
                ((Short*)e)->content *= ((Short*)e)->content;
                lisp->resetStack();
                return e;
            case t_complex:
                ((Complexe*)e)->content *= ((Complexe*)e)->content;
                lisp->resetStack();
                return e;
            default:
                e = e->multiply_direct(lisp, e);
                lisp->resetStack();
                return e;
        }
    }
    catch(Error* err) {
        return lisp->check_error(this, err, idxinfo);
    }
}

//-------------------------------------------------------------------------------

Element* List::evall_bitandequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '&' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '&' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->bit_and(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->bit_and(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->bit_and(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->bit_and(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_bitandnotequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '&~' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '&~' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->bit_and_not(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->bit_and_not(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->bit_and_not(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->bit_and_not(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_bitorequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '|' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '|' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->bit_or(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->bit_or(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->bit_or(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->bit_or(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}



Element* List::evall_bitxorequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '^' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '^' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->bit_xor(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->bit_xor(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->bit_xor(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->bit_xor(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_divideequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '/' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '/' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->divide(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->divide_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->divide_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->divide_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_divideintegersequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '/' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '/' to a string");
                case t_llist:
                case t_list:
                case t_floats:
                case t_shorts:
                case t_numbers: {
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    Element* l = lst;
                    lst = lisp->provideIntegers();
                    for (long idx = 0; idx < l->size(); idx++)
                        lst->append(l->index(idx));
                    l->release();
                }
                case t_integers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->divide(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
            }
        }
        else {
            li_long value = first_element->asInteger();
            li_long quotient;
            //with a longinteger_, the computation is done on a Bignum
            bool longmode = (first_element->type == t_longinteger);
            Bignum bvalue;
            if (longmode)
                bvalue = ((LongInteger*)first_element)->content;

            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                if (!longmode && second_element->type == t_longinteger) {
                    longmode = true;
                    bvalue.set(value);
                }
                if (longmode)
                    longinteger_integer_division(lisp, bvalue, second_element, 0);
                else {
                    quotient = second_element->asInteger();
                    if (quotient == 0)
                        throw new Errorstack(lisp, "Error: division by zero");
                    value /= quotient;
                }
                _releasing(second_element);
            }
            first_element->release();
            first_element = longmode?(Element*)new LongInteger(bvalue):(Element*)lisp->provideInteger(value);
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List_divideequal_list::eval(LispE* lisp) {
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    List* exec = lisp->provideList();
    exec->append(liste[1]->index(0));
    exec->append(liste[1]->index(1));
    listsize = liste[1]->size();
    lisp->checkState(this);
    try {
        for (i = 2; i < listsize; i++) {
            first_element = liste[1]->index(i)->eval(lisp);
            exec->append(first_element);
        }
        first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
    }
    catch (Error* err) {
        exec->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '/' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    return lisp->check_error(this, new Error("Error: cannot apply '/' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->divide(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->divide_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->divide_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->divide_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        exec->release();
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    exec->append(first_element->quoting());
    exec->evall_set_at(lisp);
    first_element->increment();
    exec->release();
    first_element->decrementkeep();
    lisp->resetStack();
    return first_element;
}

// Modulo with Python semantics: the result has the sign of the divisor.
// Shared helper: define it once, next to floordivide.
Element* List::evall_floormoduloequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];

    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }

    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;

    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '_%' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '_%' to a string");
                case t_llist:
                case t_list:
                case t_floats:
                case t_shorts:
                case t_numbers: {
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    Element* l = lst;
                    lst = lisp->provideIntegers();
                    for (long idx = 0; idx < l->size(); idx++)
                        lst->append(l->index(idx));   // was lst->index(idx), same fix as for _/=
                    l->release();
                }
                case t_integers: {
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    // Python modulo folded from the left over the list
                    li_long v = lst->index(0)->asInteger();
                    li_long q;
                    for (long idx = 1; idx < lst->size(); idx++) {
                        q = lst->index(idx)->asInteger();
                        if (q == 0)
                            throw new Errorstack(lisp, "Error: modulo by zero");
                        v = floormodulo(v, q);
                    }
                    first_element->release();
                    first_element = lisp->provideInteger(v);
                    lst = this;
                    break;
                }
            }
        }
        else {
            // as _% : on reals as soon as a real comes in
            bool real = first_element->isFloating();
            li_long value = real ? 0 : first_element->asInteger();
            double dvalue = real ? first_element->asNumber() : 0;
            li_long quotient;
            //with a longinteger_, the computation is done on a Bignum (until a real comes in)
            bool longmode = (first_element->type == t_longinteger);
            Bignum bvalue;
            if (longmode)
                bvalue = ((LongInteger*)first_element)->content;

            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                if (!real && second_element->isFloating()) {
                    real = true;
                    dvalue = longmode?bvalue.toDouble():(double)value;
                    longmode = false;
                }
                if (!real && !longmode && second_element->type == t_longinteger) {
                    longmode = true;
                    bvalue.set(value);
                }
                if (longmode)
                    longinteger_integer_division(lisp, bvalue, second_element, 2);
                else if (real) {
                    double d = second_element->asNumber();
                    if (d == 0)
                        throw new Errorstack(lisp, "Error: modulo by zero");
                    dvalue = floormodulo(dvalue, d);
                }
                else {
                    quotient = second_element->asInteger();
                    if (quotient == 0)
                        throw new Errorstack(lisp, "Error: modulo by zero");
                    value = floormodulo(value, quotient);
                }
                _releasing(second_element);
            }
            first_element->release();
            first_element = real ? (Element*)lisp->provideNumber(dvalue) : (longmode ? (Element*)new LongInteger(bvalue) : (Element*)lisp->provideInteger(value));
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }

    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_floordivideintegersequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];

    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }

    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;

    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '_/' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '_/' to a string");
                case t_llist:
                case t_list:
                case t_floats:
                case t_shorts:
                case t_numbers: {
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    Element* l = lst;
                    lst = lisp->provideIntegers();
                    for (long idx = 0; idx < l->size(); idx++)
                        lst->append(l->index(idx));   // was lst->index(idx), see note 1
                    l->release();
                }
                case t_integers: {
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    // Python floor division folded from the left over the list
                    li_long v = lst->index(0)->asInteger();
                    li_long q;
                    for (long idx = 1; idx < lst->size(); idx++) {
                        q = lst->index(idx)->asInteger();
                        if (q == 0)
                            throw new Errorstack(lisp, "Error: division by zero");
                        if (q == -1 && v == LONG_MIN)
                            throw new Errorstack(lisp, "Error: integer overflow");
                        v = floordivide(v, q);
                    }
                    first_element->release();
                    first_element = lisp->provideInteger(v);
                    lst = this;
                    break;
                }
            }
        }
        else {
            li_long value = first_element->asInteger();
            li_long quotient;
            //with a longinteger_, the computation is done on a Bignum
            bool longmode = (first_element->type == t_longinteger);
            Bignum bvalue;
            if (longmode)
                bvalue = ((LongInteger*)first_element)->content;

            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                if (!longmode && second_element->type == t_longinteger) {
                    longmode = true;
                    bvalue.set(value);
                }
                if (longmode)
                    longinteger_integer_division(lisp, bvalue, second_element, 1);
                else {
                    quotient = second_element->asInteger();
                    if (quotient == 0)
                        throw new Errorstack(lisp, "Error: division by zero");
                    if (quotient == -1 && value == LONG_MIN)
                        throw new Errorstack(lisp, "Error: integer overflow");
                    value = floordivide(value, quotient);
                }
                _releasing(second_element);
            }
            first_element->release();
            first_element = longmode?(Element*)new LongInteger(bvalue):(Element*)lisp->provideInteger(value);
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }

    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List_divideequal_var::eval(LispE* lisp) {
    Element* first_element = liste[1];
    Element* second_element = null_;
    Element* lst = this;
    int16_t listsize = size();

    try {
        lisp->checkState(this);
        first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '/' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    return lisp->check_error(this, new Error("Error: cannot apply '/' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->divide(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->divide_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    long lstsize = lst->size();
                    if (lstsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (long i = 1; i < lstsize; i++) {
                            first_element = first_element->divide_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (long i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->divide_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return lisp->recording_back(first_element, label);
}

Element* List::evall_leftshiftequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '<<' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '<<' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->leftshift(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->leftshift(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->leftshift(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->leftshift(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_minusequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '-' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '-' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->minus(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->minus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->minus_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->minus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List_minusequal_list::eval(LispE* lisp) {
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    List* exec = lisp->provideList();
    exec->append(liste[1]->index(0));
    exec->append(liste[1]->index(1));
    listsize = liste[1]->size();
    lisp->checkState(this);
    try {
        for (i = 2; i < listsize; i++) {
            first_element = liste[1]->index(i)->eval(lisp);
            exec->append(first_element);
        }
        first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
    }
    catch (Error* err) {
        exec->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '-' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                        return lisp->check_error(this, new Error("Error: cannot apply '-' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->minus(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->minus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->minus_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->minus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        exec->release();
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    exec->append(first_element->quoting());
    exec->evall_set_at(lisp);
    first_element->increment();
    exec->release();
    first_element->decrementkeep();
    lisp->resetStack();
    return first_element;
}

Element* List_minusequal_var::eval(LispE* lisp) {
    Element* first_element = liste[1];
    Element* second_element = null_;
    Element* lst = this;
    int16_t listsize = size();

    try {
        lisp->checkState(this);
        first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '-' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    return lisp->check_error(this, new Error("Error: cannot apply '-' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->minus(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->minus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    long lstsize = lst->size();
                    if (lstsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (long i = 1; i < lstsize; i++) {
                            first_element = first_element->minus_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (long i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->minus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return lisp->recording_back(first_element, label);
}

Element* List::evall_modequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '%' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    throw new Errorstack(lisp, "Error: cannot apply '%' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->mod(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->mod(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->mod(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->mod(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}


Element* List::evall_multiplyequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '*' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    throw new Errorstack(lisp, "Error: cannot apply '*' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->multiply(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->multiply_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->multiply_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->multiply_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List_multiplyequal_list::eval(LispE* lisp) {
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    List* exec = lisp->provideList();
    exec->append(liste[1]->index(0));
    exec->append(liste[1]->index(1));
    listsize = liste[1]->size();
    lisp->checkState(this);
    try {
        for (i = 2; i < listsize; i++) {
            first_element = liste[1]->index(i)->eval(lisp);
            exec->append(first_element);
        }
        first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
    }
    catch (Error* err) {
        exec->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '*' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    return lisp->check_error(this, new Error("Error: cannot apply '*' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->multiply(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->multiply_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->multiply_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->multiply_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        exec->release();
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    exec->append(first_element->quoting());
    exec->evall_set_at(lisp);
    first_element->increment();
    exec->release();
    first_element->decrementkeep();
    lisp->resetStack();
    return first_element;
}

Element* List_multiplyequal_var::eval(LispE* lisp) {
    Element* first_element = liste[1];
    Element* second_element = null_;
    Element* lst = this;
    int16_t listsize = size();

    try {
        lisp->checkState(this);
        first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '*' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                        return lisp->check_error(this, new Error("Error: cannot apply '*' to a string"), idxinfo);
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->multiply(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->multiply_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    long lstsize = lst->size();
                    if (lstsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (long i = 1; i < lstsize; i++) {
                            first_element = first_element->multiply_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (long i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->multiply_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return lisp->recording_back(first_element, label);
}


Element* List::evall_plusequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '+' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_stringbytes:
                case t_strings:
                    if (!lst->size()) {
                        first_element->release();
                        return emptystring_;
                    }
                    lst = lst->plus(lisp, NULL);
                    first_element->release();
                    return lst;
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->plus(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->plus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->plus_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->plus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List_plusequal_list::eval(LispE* lisp) {
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    List* exec = lisp->provideList();
    exec->append(liste[1]->index(0));
    exec->append(liste[1]->index(1));
    listsize = liste[1]->size();
    lisp->checkState(this);
    try {
        for (i = 2; i < listsize; i++) {
            first_element = liste[1]->index(i)->eval(lisp);
            exec->append(first_element);
        }
        first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
    }
    catch (Error* err) {
        exec->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '+' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    if (!lst->size()) {
                        first_element->release();
                        return emptystring_;
                    }
                    lst = lst->plus(lisp, NULL);
                    first_element->release();
                    lisp->resetStack();
                    return lst;
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->plus(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->plus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->plus_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->plus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        exec->release();
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    exec->append(first_element->quoting());
    exec->evall_set_at(lisp);
    first_element->increment();
    exec->release();
    first_element->decrementkeep();
    lisp->resetStack();
    return first_element;
}

Element* List_plusequal_var::eval(LispE* lisp) {
    Element* first_element = liste[1];
    Element* second_element = null_;
    Element* lst = this;
    int16_t listsize = size();

    try {
        lisp->checkState(this);
        first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                return lisp->check_error(this, new Error("Error: cannot apply '+' to one element"), idxinfo);
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return emptystring_;
                    }
                    lst = lst->plus(lisp, NULL);
                    first_element->release();
                    lisp->resetStack();
                    return lst;
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        lisp->resetStack();
                        return zero_value;
                    }
                    lst = lst->plus(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->plus_direct(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    long lstsize = lst->size();
                    if (lstsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (long i = 1; i < lstsize; i++) {
                            first_element = first_element->plus_direct(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (long i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->plus_direct(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        return lisp->check_error(this, err, idxinfo);
    }
    
    lisp->resetStack();
    return lisp->recording_back(first_element, label);
}

Element* List::evall_rightshiftequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec;
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    
    try {
        first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '>>' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    throw new Errorstack(lisp, "Error: cannot apply '>>' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->rightshift(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->rightshift(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->rightshift(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->rightshift(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_powerequal(LispE* lisp) {
    List* exec = NULL;
    int16_t label = liste[1]->label();
    long i;
    int16_t listsize;
    Element* first_element = liste[1];
    
    if (label < l_final) {
        label = -1;
        if (liste[1]->isList() && liste[1]->index(0)->label() == l_at) {
            if (liste[1]->index(1)->label() < l_final)
                throw new Errorstack(lisp, "Error: Expecting a variable in embedded '@'");
            exec = lisp->provideList();
            exec->append(liste[1]->index(0));
            exec->append(liste[1]->index(1));
            listsize = liste[1]->size();
            try {
                for (i = 2; i < listsize; i++) {
                    first_element = liste[1]->index(i)->eval(lisp);
                    exec->append(first_element);
                }
                first_element = exec->evall_index_zero(lisp)->copyatom(lisp, s_constant);
            }
            catch (Error* err) {
                exec->release();
                throw err;
            }
        }
        else
            throw new Errorstack(lisp, "Error: Missing variable");
    }
    
    listsize = liste.size();
    Element* lst = this;
    Element* second_element = null_;
    
    try {
        if (label != -1)
            first_element = first_element->eval(lisp)->copyatom(lisp, s_constant);
        if (listsize == 2) {
            if (!first_element->isList())
                throw new Errorstack(lisp, "Error: cannot apply '^^' to one element");
            lst = first_element;
            switch (lst->type) {
                case t_strings:
                case t_stringbytes:
                    throw new Errorstack(lisp, "Error: cannot apply '^^' to a string");
                case t_floats:
                case t_shorts:
                case t_integers:
                case t_numbers:
                    if (!lst->size()) {
                        first_element->release();
                        return zero_value;
                    }
                    lst = lst->power(lisp, NULL);
                    first_element->release();
                    first_element = lst;
                    lst = this;
                    break;
                case t_llist: {
                    first_element = zero_value;
                    u_link* u = ((LList*)lst)->liste.begin();
                    if (u != NULL) {
                        first_element = u->value->copyatom(lisp, 1);
                        u = u->next();
                        while (u != NULL) {
                            first_element = first_element->power(lisp, u->value);
                            u = u->next();
                        }
                    }
                    lst->release();
                    break;
                }
                case t_longintegers:
                case t_list: {
                    first_element = zero_value;
                    listsize = lst->size();
                    if (listsize) {
                        first_element = lst->index(0)->copyatom(lisp, 1);
                        for (i = 1; i < listsize; i++) {
                            first_element = first_element->power(lisp, lst->index(i));
                        }
                    }
                    lst->release();
                    break;
                }
            }
        }
        else {
            for (i = 2; i < listsize; i++) {
                second_element = liste[i]->eval(lisp);
                first_element = first_element->power(lisp, second_element);
                if (first_element != second_element)
                    _releasing(second_element);
            }
        }
    }
    catch (Error* err) {
        if (exec != NULL) {
            exec->release();
        }
        if (lst != this)
            lst->release();
        if (first_element != second_element)
            second_element->release();
        first_element->release();
        throw err;
    }
    
    if (exec != NULL) {
        exec->append(first_element->quoting());
        exec->evall_set_at(lisp);
        first_element->increment();
        exec->release();
        first_element->decrementkeep();
        return first_element;
    }
    return lisp->recording_back(first_element, label);
}

Element* List::evall_powerequal2(LispE* lisp) {
    Element* first_element = liste[0];
    int16_t label;
    
    try {
        first_element = liste[1]->eval(lisp)->copyatom(lisp, s_constant);
        first_element = first_element->multiply_direct(lisp, first_element);
        label = liste[1]->label();
        if (label > l_final)
            return lisp->recording_back(first_element, label);
    }
    catch (Error* err) {
        first_element->release();
        throw err;
    }
    
    return first_element;
}

//------------------------------------------------------------------------------------------

typedef enum {math_fabs,math_acos,math_acosh,math_asin,math_asinh,math_atan,math_atanh,math_cbrt,math_cos,math_cosh,math_erf,math_erfc,math_exp,math_exp2,math_expm1,math_floor,math_iabs,math_lgamma,math_log,math_log10,math_log1p,math_log2,math_logb,math_nearbyint,math_rint,math_round,math_sin,math_sinh,math_sqrt,math_tan,math_tanh,math_tgamma,math_trunc, math_radian, math_degree, math_gcd, math_hcf, math_cosine, math_atan2} math;


//------------------------------------------------------------------------------------------
float cosine_similarity(vecte_a<float>& values, vecte_a<float>& v) {
    float dot_product = 0.0;
    float magnitude_A = 0.0;
    float magnitude_B = 0.0;
    
    for (size_t i = 0; i < values.size(); ++i) {
        dot_product += values[i] * v[i];
        magnitude_A += values[i] * values[i];
        magnitude_B += v[i] * v[i];
    }
    
    if (!magnitude_A || !magnitude_B)
        return 0.0;
    
    float similarity = dot_product / (std::sqrt(magnitude_A) * std::sqrt(magnitude_B));
    return similarity;
}

double cosine_similarity(vecte_a<double>& values, vecte_a<double>& v) {
    double dot_product = 0.0;
    double magnitude_A = 0.0;
    double magnitude_B = 0.0;
    
    for (size_t i = 0; i < values.size(); ++i) {
        dot_product += values[i] * v[i];
        magnitude_A += values[i] * values[i];
        magnitude_B += v[i] * v[i];
    }
    
    if (!magnitude_A || !magnitude_B)
        return 0.0;
    
    double similarity = dot_product / (std::sqrt(magnitude_A) * std::sqrt(magnitude_B));
    return similarity;
}

//------------------------------------------------------------------------------------------
li_long gcd_math(li_long a, li_long b)
{
    // Euclid's algorithm, with remainders: the version by subtractions was recursive
    // and needed as many calls as a/b (gcd 1 1000000000000 overflowed the stack),
    // and it never stopped with a negative number
    if (a < 0)
        a = -a;
    if (b < 0)
        b = -b;
    while (b) {
        li_long r = a % b;
        a = b;
        b = r;
    }
    return a;
}

li_long hcf_math(li_long x, li_long y) {
    return (!y)?x:hcf_math(y, x%y);
}

/*
 Tout d'abord on crée une nouvelle dérivation de Element
 On implante alors les méthodes "eval" et "commeChaine"
 Cette extension exporte la majorité des opérateurs mathématique
 */

class Math : public Element {
public:
    math m;
    int16_t v_val;
    Math(LispE* lisp, math s) : m(s), Element(l_lib) {
        //We chose val as variable name everywhere
        // we recover his code to speed up processing ...
        u_ustring val = U"val";
        v_val = lisp->encode(val);
    }
    
    Element* complex_math(Complexe* c) {
        std::complex<double>& v = c->content;
        switch (m) {
            case math_fabs: {
                v.real(fabs(v.real()));
                v.imag(fabs(v.imag()));
                return c;
            }
            case math_acos: {
                v = acos(v);
                return c;
            }
            case math_acosh: {
                v = acosh(v);
                return c;
            }
            case math_asin: {
                v = asin(v);
                return c;
            }
            case math_asinh: {
                v = asinh(v);
                return c;
            }
            case math_atan: {
                v = atan(v);
                return c;
            }
            case math_atanh: {
                v = atanh(v);
                return c;
            }
            case math_cbrt: {
                v.real(cbrt(v.real()));
                v.imag(cbrt(v.imag()));
                return c;
            }
            case math_cos: {
                v = cos(v);
                return c;
            }
            case math_cosh: {
                v = cosh(v);
                return c;
            }
            case math_erf: {
                v.real(erf(v.real()));
                v.imag(erf(v.imag()));
                return c;
            }
            case math_erfc: {
                v.real(erfc(v.real()));
                v.imag(erfc(v.imag()));
                return c;
            }
            case math_exp: {
                v = exp(v);
                return c;
            }
            case math_exp2: {
                v.real(exp2(v.real()));
                v.imag(exp2(v.imag()));
                return c;
            }
            case math_expm1: {
                v.real(expm1(v.real()));
                v.imag(expm1(v.imag()));
                return c;
            }
            case math_floor: {
                v.real(floor(v.real()));
                v.imag(floor(v.imag()));
                return c;
            }
            case math_lgamma: {
                v.real(lgamma(v.real()));
                v.imag(lgamma(v.imag()));
                return c;
            }
            case math_log: {
                v = log(v);
                return c;
            }
            case math_log10: {
                v = log10(v);
                return c;
            }
            case math_log2: {
                v = log10(v);
                v /= log10(2);
                return c;
            }
            case math_nearbyint: {
                v.real(nearbyint(v.real()));
                v.imag(nearbyint(v.imag()));
                return c;
            }
            case math_rint: {
                v.real(rint(v.real()));
                v.imag(rint(v.imag()));
                return c;
            }
            case math_round: {
                v.real(round(v.real()));
                v.imag(round(v.imag()));
                return c;
            }
            case math_sin: {
                v = sin(v);
                return c;
            }
            case math_sinh: {
                v = sinh(v);
                return c;
            }
            case math_sqrt: {
                v = sqrt(v);
                return c;
            }
            case math_tan: {
                v = tan(v);
                return c;
            }
            case math_tanh: {
                v = tanh(v);
                return c;
            }
            case math_tgamma: {
                v.real(tgamma(v.real()));
                v.imag(tgamma(v.imag()));
                return c;
            }
            case math_trunc: {
                v.real(trunc(v.real()));
                v.imag(trunc(v.imag()));
                return c;
            }
            case math_radian: {
                v /= 180;
                v *= M_PI;
                return c;
            }
            case math_degree: {
                v *= 180;
                v /= M_PI;
                return c;
            }
            default:
                c->release();
                throw new Error("Error: Cannot apply this method on a complex value.");
        }
    }
    
    Element* eval(LispE* lisp) {
        Element* val_v = lisp->get_variable(v_val);
        if (val_v->type == t_complex) {
            Complexe* c = new Complexe(((Complexe*)val_v)->content);
            return complex_math(c);
        }
        double v;
        switch (m) {
            case math_fabs: {
                v = val_v->asNumber();
                v = fabs(v);
                return lisp->provideNumber(v);
            }
            case math_iabs: {
                li_long v = val_v->asInteger();
                v = (v < 0)?v*-1:v;
                return lisp->provideInteger(v);
            }
            case math_acos: {
                v = val_v->asNumber();
                v = acos(v);
                return lisp->provideNumber(v);
            }
            case math_acosh: {
                v = val_v->asNumber();
                v = acosh(v);
                return lisp->provideNumber(v);
            }
            case math_asin: {
                v = val_v->asNumber();
                v = asin(v);
                return lisp->provideNumber(v);
            }
            case math_asinh: {
                v = val_v->asNumber();
                v = asinh(v);
                return lisp->provideNumber(v);
            }
            case math_atan: {
                v = val_v->asNumber();
                v = atan(v);
                return lisp->provideNumber(v);
            }
            case math_atanh: {
                v = val_v->asNumber();
                v = atanh(v);
                return lisp->provideNumber(v);
            }
            case math_cbrt: {
                v = val_v->asNumber();
                v = cbrt(v);
                return lisp->provideNumber(v);
            }
            case math_cos: {
                v = val_v->asNumber();
                v = cos(v);
                return lisp->provideNumber(v);
            }
            case math_cosh: {
                v = val_v->asNumber();
                v = cosh(v);
                return lisp->provideNumber(v);
            }
            case math_erf: {
                v = val_v->asNumber();
                v = erf(v);
                return lisp->provideNumber(v);
            }
            case math_erfc: {
                v = val_v->asNumber();
                v = erfc(v);
                return lisp->provideNumber(v);
            }
            case math_exp: {
                v = val_v->asNumber();
                v = exp(v);
                return lisp->provideNumber(v);
            }
            case math_exp2: {
                v = val_v->asNumber();
                v = exp2(v);
                return lisp->provideNumber(v);
            }
            case math_expm1: {
                v = val_v->asNumber();
                v = expm1(v);
                return lisp->provideNumber(v);
            }
            case math_floor: {
                v = val_v->asNumber();
                v = floor(v);
                return lisp->provideNumber(v);
            }
            case math_lgamma: {
                v = val_v->asNumber();
                v = lgamma(v);
                return lisp->provideNumber(v);
            }
            case math_log: {
                v = val_v->asNumber();
                v = log(v);
                return lisp->provideNumber(v);
            }
            case math_log10: {
                v = val_v->asNumber();
                v = log10(v);
                return lisp->provideNumber(v);
            }
            case math_log1p: {
                v = val_v->asNumber();
                v = log1p(v);
                return lisp->provideNumber(v);
            }
            case math_log2: {
                v = val_v->asNumber();
                v = log2(v);
                return lisp->provideNumber(v);
            }
            case math_logb: {
                v = val_v->asNumber();
                v = logb(v);
                return lisp->provideNumber(v);
            }
            case math_nearbyint: {
                v = val_v->asNumber();
                v = nearbyint(v);
                return lisp->provideNumber(v);
            }
            case math_rint: {
                v = val_v->asNumber();
                v = rint(v);
                return lisp->provideNumber(v);
            }
            case math_round: {
                v = val_v->asNumber();
                v = round(v);
                return lisp->provideNumber(v);
            }
            case math_sin: {
                v = val_v->asNumber();
                v = sin(v);
                return lisp->provideNumber(v);
            }
            case math_sinh: {
                v = val_v->asNumber();
                v = sinh(v);
                return lisp->provideNumber(v);
            }
            case math_sqrt: {
                v = val_v->asNumber();
                v = sqrt(v);
                return lisp->provideNumber(v);
            }
            case math_tan: {
                v = val_v->asNumber();
                v = tan(v);
                return lisp->provideNumber(v);
            }
            case math_tanh: {
                v = val_v->asNumber();
                v = tanh(v);
                return lisp->provideNumber(v);
            }
            case math_tgamma: {
                v = val_v->asNumber();
                v = tgamma(v);
                return lisp->provideNumber(v);
            }
            case math_trunc: {
                v = val_v->asNumber();
                v = trunc(v);
                return lisp->provideNumber(v);
            }
            case math_radian: {
                v = val_v->asNumber();
                v = M_PI*(v / 180);
                return lisp->provideNumber(v);
            }
            case math_degree: {
                v = val_v->asNumber();
                v = (v * 180) / M_PI;
                return lisp->provideNumber(v);
            }
            case math_gcd: {
                li_long v = val_v->asInteger();
                li_long vv = lisp->get_variable(U"vaal")->asInteger();
                return lisp->provideInteger(gcd_math(v,vv));
            }
            case math_hcf: {
                li_long v = val_v->asInteger();
                li_long vv = lisp->get_variable(U"vaal")->asInteger();
                return lisp->provideInteger(hcf_math(v,vv));
            }
            case math_atan2: {
                //(atan2 y x): the angle of the point (x, y), between -π and π, in the right quadrant
                v = val_v->asNumber();
                double x = lisp->get_variable(U"valx")->asNumber();
                return lisp->provideNumber(atan2(v, x));
            }
            case math_cosine: {
                Element* valb = lisp->get_variable(U"valb");
                if (valb->label() != val_v->label() || valb->size() != val_v->size())
                    throw new Errorstack(lisp, "Error: expected 'floats' or 'numbers' or same size lists");
                if (valb->label() == t_floats) {
                    float v = cosine_similarity(((Floats*)val_v)->liste, ((Floats*)valb)->liste);
                    return lisp->provideFloat(v);
                }
                if (valb->label() == t_numbers) {
                    double v = cosine_similarity(((Numbers*)val_v)->liste, ((Numbers*)valb)->liste);
                    return lisp->provideNumber(v);
                }
                throw new Errorstack(lisp, "Error: Incompatible types, expected 'floats' or 'numbers'");
            }
        }
        return zero_value;
    }
    
    //We use this instruction to return a description of the instruction
    //in effect, just do: (print getenv) to get this information
    wstring asString(LispE* lisp) {
        switch (m) {
            case math_fabs: {
                return L"compute the absolute value of a float type number";
            }
            case math_iabs: {
                return L"compute the absolute value of an integer type number";
            }
            case math_acos: {
                return L"compute the arc cosine";
            }
            case math_acosh: {
                return L"compute the hyperbolic arc cosine";
            }
            case math_asin: {
                return L"compute the arc sine";
            }
            case math_asinh: {
                return L"compute the hyperbolic sine arc";
            }
            case math_atan: {
                return L"compute the arc tangent";
            }
            case math_atanh: {
                return L"compute the hyperbolic arc tangent";
            }
            case math_cbrt: {
                return L"compute the cubic root";
            }
            case math_cos: {
                return L"compute the cosine";
            }
            case math_cosh: {
                return L"compute the hyperbolic cosine";
            }
            case math_erf: {
                return L"compute the error function";
            }
            case math_erfc: {
                return L"compute the complementary error function";
            }
            case math_exp: {
                return L"returns the high e to the required power";
            }
            case math_exp2: {
                return L"returns 2 high to the required power";
            }
            case math_expm1: {
                return L"Returns high e to the required power minus 1";
            }
            case math_floor: {
                return L"returns the nearest lower integer";
            }
            case math_gcd:
                return L"return Greater Common Divison";
            case math_hcf:
                return L"return Higher Common Factor";
            case math_lgamma: {
                return L"compute the natural logarithm of the absolute value of the gamma function";
            }
            case math_log: {
                return L"compute the natural logarithm (in base e)";
            }
            case math_log10: {
                return L"compute the decimal logarithm (base 10)";
            }
            case math_log1p: {
                return L"compute the natural logarithm (base e) of 1 plus the given number";
            }
            case math_log2: {
                return L"compute the binary logarithm (base 2)";
            }
            case math_logb: {
                return L"extracts the exponent of a number";
            }
            case math_nearbyint: {
                return L"returns the nearest integer using the current rounding method";
            }
            case math_rint: {
                return L"returns the nearest integer using current rounding method with exception if the result is different";
            }
            case math_round: {
                return L"returns the nearest integer, following the rounding rules";
            }
            case math_sin: {
                return L"compute the sine";
            }
            case math_sinh: {
                return L"compute the hyperbolic sine";
            }
            case math_sqrt: {
                return L"compute the square root";
            }
            case math_tan: {
                return L"compute the tangent";
            }
            case math_tanh: {
                return L"compute the hyperbolic tangent";
            }
            case math_tgamma: {
                return L"compute the gamma function";
            }
            case math_trunc: {
                return L"returns the nearest integer whose absolute value is smaller";
            }
            case math_radian: {
                return L"convert a value in 'degree' into 'radian'";
            }
            case math_degree: {
                return L"convert a value in 'radian' into 'degree'";
            }
            case math_cosine: {
                return L"Returns the cosine similarity between two vectors";
            }
            case math_atan2: {
                return L"compute the arc tangent of y/x, in the right quadrant: (atan2 y x)";
            }
        }
        return L"";
    }
};


//We are also going to implement the body of the call
void moduleMaths(LispE* lisp) {
    //We first create the body of the function
    lisp->extension("deflib √ (val)", new Math(lisp, math_sqrt));
    lisp->extension("deflib ∛ (val)", new Math(lisp, math_cbrt));
    lisp->extension("deflib fabs (val)", new Math(lisp, math_fabs));
    lisp->extension("deflib acos (val)", new Math(lisp, math_acos));
    lisp->extension("deflib acosh (val)", new Math(lisp, math_acosh));
    lisp->extension("deflib asin (val)", new Math(lisp, math_asin));
    lisp->extension("deflib asinh (val)", new Math(lisp, math_asinh));
    lisp->extension("deflib atan (val)", new Math(lisp, math_atan));
    lisp->extension("deflib atanh (val)", new Math(lisp, math_atanh));
    lisp->extension("deflib cbrt (val)", new Math(lisp, math_cbrt));
    lisp->extension("deflib cos (val)", new Math(lisp, math_cos));
    lisp->extension("deflib cosh (val)", new Math(lisp, math_cosh));
    lisp->extension("deflib erf (val)", new Math(lisp, math_erf));
    lisp->extension("deflib erfc (val)", new Math(lisp, math_erfc));
    lisp->extension("deflib exp (val)", new Math(lisp, math_exp));
    lisp->extension("deflib exp2 (val)", new Math(lisp, math_exp2));
    lisp->extension("deflib expm1 (val)", new Math(lisp, math_expm1));
    lisp->extension("deflib floor (val)", new Math(lisp, math_floor));
    lisp->extension("deflib gcd (val vaal)", new Math(lisp, math_gcd));
    lisp->extension("deflib hcf (val vaal)", new Math(lisp, math_hcf));
    lisp->extension("deflib iabs (val)", new Math(lisp, math_iabs));
    lisp->extension("deflib lgamma (val)", new Math(lisp, math_lgamma));
    lisp->extension("deflib log (val)", new Math(lisp, math_log));
    lisp->extension("deflib log10 (val)", new Math(lisp, math_log10));
    lisp->extension("deflib log1p (val)", new Math(lisp, math_log1p));
    lisp->extension("deflib log2 (val)", new Math(lisp, math_log2));
    lisp->extension("deflib logb (val)", new Math(lisp, math_logb));
    lisp->extension("deflib nearbyint (val)", new Math(lisp, math_nearbyint));
    lisp->extension("deflib rint (val)", new Math(lisp, math_rint));
    lisp->extension("deflib round (val)", new Math(lisp, math_round));
    lisp->extension("deflib sin (val)", new Math(lisp, math_sin));
    lisp->extension("deflib sinh (val)", new Math(lisp, math_sinh));
    lisp->extension("deflib sqrt (val)", new Math(lisp, math_sqrt));
    lisp->extension("deflib tan (val)", new Math(lisp, math_tan));
    lisp->extension("deflib tanh (val)", new Math(lisp, math_tanh));
    lisp->extension("deflib tgamma (val)", new Math(lisp, math_tgamma));
    lisp->extension("deflib trunc (val)", new Math(lisp, math_trunc));
    lisp->extension("deflib radian (val)", new Math(lisp, math_radian));
    lisp->extension("deflib degree (val)", new Math(lisp, math_degree));
    
    lisp->extension("deflib cosine (val valb)", new Math(lisp, math_cosine));
    lisp->extension("deflib atan2 (val valx)", new Math(lisp, math_atan2));
    
    u_ustring nom = U"_pi";
    Element* value = lisp->provideNumber(M_PI);
    lisp->recordingunique(value, lisp->encode(nom));
    nom = U"π";
    lisp->recordingunique(value, lisp->encode(nom));
    
    nom = U"_tau";
    value = lisp->provideNumber(2 * M_PI);
    lisp->recordingunique(value, lisp->encode(nom));
    nom = U"τ";
    lisp->recordingunique(value, lisp->encode(nom));
    
    nom = U"_e";
    value = lisp->provideNumber(M_E);
    lisp->recordingunique(value, lisp->encode(nom));
    nom = U"ℯ";
    lisp->recordingunique(value, lisp->encode(nom));
    
    nom = U"_phi";
    value = lisp->provideNumber(M_GOLDEN);
    lisp->recordingunique(value, lisp->encode(nom));
    nom = U"ϕ";
    lisp->recordingunique(value, lisp->encode(nom));
    
}

Element* Floats::matrix_product(LispE* lisp, Element* mat, long sh, long sh10, long sh21) {
    Floats* m2 = (Floats*)mat;
    
    Floats* result = lisp->provideFloats();
    result->liste.reserve(sh10 * sh21);

    long sz = size();
    long szf = m2->size();
    long i, j, k;
    vecte_a<float> transpose(szf);
    float v;

    for (i = 0; i < sh21; i++) {
        for (j = 0; j < sh; j++) {
            transpose.push_raw(m2->liste[i+j*sh21]);
        }
    }
    
    for (i = 0; i < sz; i += sh) {
        for (j = 0; j < szf; j += sh) {
            v = 0;
            for (k = 0; k < sh; k++) {
                v += liste[k + i] * transpose[k + j];
            }
            result->liste.push_raw(v);
        }
    }
    
    Integers* shapes = lisp->provideIntegers();
    shapes->liste.push_back(sh10);
    shapes->liste.push_back(sh21);
    
    List* l = lisp->provideList();
    l->append(shapes);
    l->append(result);
    return l;
}

Element* Numbers::matrix_product(LispE* lisp, Element* mat, long sh, long sh10, long sh21) {
    Numbers* m2 = (Numbers*)mat;
    
    Numbers* result = lisp->provideNumbers();
    result->liste.reserve(sh10 * sh21);

    long sz = size();
    long szf = m2->size();
    long i, j, k;
    vecte_a<double> transpose(szf);
    double v;

    transpose.reserve(szf);
    
    for (i = 0; i < sh21; i++) {
        for (j = 0; j < sh; j++) {
            transpose.push_raw(m2->liste[i+j*sh21]);
        }
    }
    
    for (i = 0; i < sz; i += sh) {
        for (j = 0; j < szf; j += sh) {
            v = 0;
            for (k = 0; k < sh; k++) {
                v += liste[k + i] * transpose[k + j];
            }
            result->liste.push_raw(v);
        }
    }

    Integers* shapes = lisp->provideIntegers();
    shapes->liste.push_back(sh10);
    shapes->liste.push_back(sh21);
    
    List* l = lisp->provideList();
    l->append(shapes);
    l->append(result);
    return l;
}

Element* Shorts::matrix_product(LispE* lisp, Element* mat, long sh, long sh10, long sh21) {
    Shorts* m2 = (Shorts*)mat;
    
    Shorts* result = lisp->provideShorts();
    result->liste.reserve(sh10 * sh21);

    long sz = size();
    long szf = m2->size();
    long i, j, k;
    vecte_a<short> transpose(szf);
    short v;

    transpose.reserve(szf);
    
    for (i = 0; i < sh21; i++) {
        for (j = 0; j < sh; j++) {
            transpose.push_raw(m2->liste[i+j*sh21]);
        }
    }
    
    for (i = 0; i < sz; i += sh) {
        for (j = 0; j < szf; j += sh) {
            v = 0;
            for (k = 0; k < sh; k++) {
                v += liste[k + i] * transpose[k + j];
            }
            result->liste.push_raw(v);
        }
    }

    Integers* shapes = lisp->provideIntegers();
    shapes->liste.push_back(sh10);
    shapes->liste.push_back(sh21);
    
    List* l = lisp->provideList();
    l->append(shapes);
    l->append(result);
    return l;
}

Element* Integers::matrix_product(LispE* lisp, Element* mat, long sh, long sh10, long sh21) {
    Integers* m2 = (Integers*)mat;
    
    Integers* result = lisp->provideIntegers();
    result->liste.reserve(sh10 * sh21);

    long sz = size();
    long szf = m2->size();
    long i, j, k;
    vecte_a<li_long> transpose(szf);
    li_long v;

    transpose.reserve(szf);
    
    for (i = 0; i < sh21; i++) {
        for (j = 0; j < sh; j++) {
            transpose.push_raw(m2->liste[i+j*sh21]);
        }
    }
    
    for (i = 0; i < sz; i += sh) {
        for (j = 0; j < szf; j += sh) {
            v = 0;
            for (k = 0; k < sh; k++) {
                v += liste[k + i] * transpose[k + j];
            }
            result->liste.push_raw(v);
        }
    }

    Integers* shapes = lisp->provideIntegers();
    shapes->liste.push_back(sh10);
    shapes->liste.push_back(sh21);
    
    List* l = lisp->provideList();
    l->append(shapes);
    l->append(result);
    return l;
}
//------------------------------------------------------------------------
// Negation of elements
// Lists and dictionaries are negated element by element: (1 0 1) -> (0 1 0)
//------------------------------------------------------------------------
Element* Element::negate(LispE* lisp) {
    return booleans_[!Boolean()];
}

Element* Float::negate(LispE* lisp) {
    return booleans_[!content];
}

Element* Number::negate(LispE* lisp) {
    return booleans_[!content];
}

Element* Integer::negate(LispE* lisp) {
    return booleans_[!content];
}

Element* Short::negate(LispE* lisp) {
    return booleans_[!content];
}

Element* Complexe::negate(LispE* lisp) {
    return booleans_[!Boolean()];
}

Element* Set_n::negate(LispE* lisp) {
    List* n = lisp->provideList();
    for (const auto& a: ensemble) {
        n->append(booleans_[!a]);
    }
    return n;
}

Element* Set_i::negate(LispE* lisp) {
    List* n = lisp->provideList();
    for (const auto& a: ensemble) {
        n->append(booleans_[!a]);
    }
    return n;
}

Element* Set_s::negate(LispE* lisp) {
    List* n = lisp->provideList();
    for (const auto& a: ensemble)
        n->append(booleans_[!a.size()]);
    return n;
}

Element* Set::negate(LispE* lisp) {
    Set* n = lisp->provideSet();
    for (const auto& a: dictionary) {
        n->dictionary[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* Dictionary::negate(LispE* lisp) {
    Dictionary* n = lisp->provideDictionary();
    for (const auto& a: dictionary) {
        n->dictionary[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* Dictionary_i::negate(LispE* lisp) {
    Dictionary_i* n = lisp->provideDictionary_i();
    for (const auto& a: dictionary) {
        n->dictionary[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* Dictionary_n::negate(LispE* lisp) {
    Dictionary_n* n = lisp->provideDictionary_n();
    for (const auto& a: dictionary) {
        n->dictionary[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* Tree::negate(LispE* lisp) {
    Tree* n = lisp->provideTree();
    for (const auto& a: tree) {
        n->tree[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* Tree_i::negate(LispE* lisp) {
    Tree_i* n = lisp->provideTree_i();
    for (const auto& a: tree) {
        n->tree[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* Tree_n::negate(LispE* lisp) {
    Tree_n* n = lisp->provideTree_n();
    for (const auto& a: tree) {
        n->tree[a.first] = a.second->negate(lisp);
    }
    return n;
}

Element* LList::negate(LispE* lisp) {
    LList* l = new LList(liste.mark);
    
    u_link* a = liste.last();
    if (a == NULL)
        return l;
    
    u_link* tail = NULL;
    bool cyclic = (a->_next != NULL);
    
    for (; a != NULL; a = a->previous()) {
        l->push_front(a->value->negate(lisp), a->isFinal());
        if (cyclic) {
            tail = l->liste.first;
            cyclic = false;
        }
    }
    
    if (tail != NULL) {
        //there is a cycle
        //we need to reproduce it...
        l->liste.first->_previous = tail;
        tail->_next = l->liste.first;
    }
    
    return l;
}

static int neg_[] = {0,1};
Element* Floats::negate(LispE* lisp) {
    Floats* n = lisp->provideFloats();
    for (long i = 0; i < size(); i++) {
        n->liste.push_back(neg_[!liste[i]]);
    }
    return n;
}

Element* Integers::negate(LispE* lisp) {
    Integers* n = lisp->provideIntegers();
    for (long i = 0; i < size(); i++) {
        n->liste.push_back(neg_[!liste[i]]);
    }
    return n;
}

Element* Numbers::negate(LispE* lisp) {
    Numbers* n = lisp->provideNumbers();
    for (long i = 0; i < size(); i++) {
        n->liste.push_back(neg_[!liste[i]]);
    }
    return n;
}

Element* Shorts::negate(LispE* lisp) {
    Shorts* n = lisp->provideShorts();
    for (long i = 0; i < size(); i++) {
        n->liste.push_back(neg_[!liste[i]]);
    }
    return n;
}

Element* Strings::negate(LispE* lisp) {
    List* n = lisp->provideList();
    for (long i = 0; i < size(); i++) {
        n->append(booleans_[!liste[i].size()]);
    }
    return n;
}

Element* Stringbytes::negate(LispE* lisp) {
    List* n = lisp->provideList();
    for (long i = 0; i < size(); i++) {
        n->append(booleans_[!liste[i].size()]);
    }
    return n;
}

Element* List::negate(LispE* lisp) {
    List* n = lisp->provideList();
    for (long i = 0; i < size(); i++) {
        n->append(liste[i]->negate(lisp));
    }
    return n;
}


Element* List::evall_equal(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    Element* second_element;
    char test = true;

    try {
        lisp->setStack();
        for (long i = 2; i < size(); i++) {
            second_element = liste[i]->eval(lisp);
            if (!first_element->isequal(lisp, second_element)) {
                test = false;
                break;
            }
            first_element->release();
            first_element = second_element;
        }
        
        first_element->release();
    }
    catch (Error* err) {
        first_element->release();
        lisp->resetStack();
        throw err;
    }

    lisp->resetStack();
    return booleans_[test];
}

Element* List::evall_equalonezero(LispE* lisp) {
    Element* l1 = liste[1]->eval(lisp);
    Element* l2 = null_;
    Element* res = NULL;
    
    try {
        lisp->setStack();
        l2 = liste[2]->eval(lisp);
        
        res = l1->comparison(lisp, l2);
        
        l1->release();
        l2->release();
    }
    catch (Error* err) {
        l1->release();
        l2->release();
        if (res != NULL)
            res->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return res;
}

Element* List::evall_different(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    char test;
    
    try {
        lisp->setStack();
        Element* second_element = liste[2]->eval(lisp);
        test = first_element->isequal(lisp, second_element);
        first_element->release();
        second_element->release();
    }
    catch (Error* err) {
        first_element->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return booleans_[!test];
}

Element* List::evall_lower(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    Element* second_element;
    Integers* res = NULL;
    Element* test;
    int16_t listsize = size();
    
    try {
        lisp->setStack();
        if (listsize == 3) {
            second_element = liste[2]->eval(lisp);
            if (booleans_[0] == zero_value && first_element->isList() && second_element->isList()) {
                res = lisp->provideIntegers();
                for (long i = 0; i < first_element->size() && i < second_element->size(); i++) {
                    res->liste.push_back((first_element->index(i)->less(lisp, second_element->index(i))->Boolean()));
                }
                first_element->release();
                second_element->release();
                lisp->resetStack();
                return res;
            }
            test = first_element->less(lisp, second_element);
            first_element->release();
            second_element->release();
            lisp->resetStack();
            return test;
        }
        
        test = true_;
        for (long i = 2; i < listsize && test->Boolean(); i++) {
            second_element = liste[i]->eval(lisp);
            test = first_element->less(lisp, second_element);
            first_element->release();
            first_element = second_element;
        }
        first_element->release();
    }
    catch (Error* err) {
        if (res != NULL)
            res->release();
        first_element->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return test;
}

Element* List::evall_compare(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    Element* second_element;
    Element* test;
    
    try {
        lisp->setStack();
        second_element = liste[2]->eval(lisp);
        test = first_element->compare(lisp, second_element);
        first_element->release();
        second_element->release();
    }
    catch (Error* err) {
        first_element->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return test;
}

Element* List::evall_greater(LispE* lisp) {
    Element* first_element = liste[1]->eval(lisp);
    
    Integers* res = NULL;
    Element* test;
    
    Element* second_element;
    int16_t listsize = size();
    
    try {
        lisp->setStack();
        if (listsize == 3) {
            second_element = liste[2]->eval(lisp);
            if (booleans_[0] == zero_value && first_element->isList() && second_element->isList()) {
                res = lisp->provideIntegers();
                for (long i = 0; i < first_element->size() && i < second_element->size(); i++) {
                    res->liste.push_back((first_element->index(i)->more(lisp, second_element->index(i))->Boolean()));
                }
                first_element->release();
                second_element->release();
                lisp->resetStack();
                return res;
            }
            test = first_element->more(lisp, second_element);
            first_element->release();
            second_element->release();
            lisp->resetStack();
            return test;
        }
        
        test = true_;
        for (long i = 2; i < listsize && test->Boolean() ; i++) {
            second_element = liste[i]->eval(lisp);
            test = first_element->more(lisp, second_element);
            first_element->release();
            first_element = second_element;
        }
        first_element->release();
    }
    catch (Error* err) {
        if (res != NULL)
            res->release();
        first_element->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return test;
}

Element* List::evall_lowerorequal(LispE* lisp)  {
    Element* first_element = liste[1]->eval(lisp);
    
    Element* second_element;
    Integers* res = NULL;
    Element* test;
    
    int16_t listsize = size();
    try {
        lisp->setStack();
        if (listsize == 3) {
            second_element = liste[2]->eval(lisp);
            if (booleans_[0] == zero_value && first_element->isList() && second_element->isList()) {
                res = lisp->provideIntegers();
                for (long i = 0; i < first_element->size() && i < second_element->size(); i++) {
                    res->liste.push_back((first_element->index(i)->lessorequal(lisp, second_element->index(i))->Boolean()));
                }
                first_element->release();
                second_element->release();
                lisp->resetStack();
                return res;
            }
            test = first_element->lessorequal(lisp, second_element);
            first_element->release();
            second_element->release();
            lisp->resetStack();
            return test;
        }
        
        test = true_;
        for (long i = 2; i < listsize && test->Boolean() ; i++) {
            second_element = liste[i]->eval(lisp);
            test = first_element->lessorequal(lisp, second_element);
            first_element->release();
            first_element = second_element;
        }
        first_element->release();
    }
    catch (Error* err) {
        if (res != NULL)
            res->release();
        first_element->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return test;
}

Element* List::evall_greaterorequal(LispE* lisp)  {
    Element* first_element = liste[1]->eval(lisp);
    
    Element* second_element;
    Integers* res = NULL;
    Element* test;
    int16_t listsize = size();
    
    try {
        lisp->setStack();
        if (listsize == 3) {
            second_element = liste[2]->eval(lisp);
            if (booleans_[0] == zero_value && first_element->isList() && second_element->isList()) {
                res = lisp->provideIntegers();
                for (long i = 0; i < first_element->size() && i < second_element->size(); i++) {
                    res->liste.push_back((first_element->index(i)->moreorequal(lisp, second_element->index(i))->Boolean()));
                }
                first_element->release();
                second_element->release();
                lisp->resetStack();
                return res;
            }
            test = first_element->moreorequal(lisp, second_element);
            first_element->release();
            second_element->release();
            lisp->resetStack();
            return test;
        }
        
        test = true_;
        for (long i = 2; i < listsize && test->Boolean(); i++) {
            second_element = liste[i]->eval(lisp);
            test = first_element->moreorequal(lisp, second_element);
            first_element->release();
            first_element = second_element;
        }
        first_element->release();
    }
    catch (Error* err) {
        if (res != NULL)
            res->release();
        first_element->release();
        lisp->resetStack();
        throw err;
    }
    
    lisp->resetStack();
    return test;
}
