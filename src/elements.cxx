/*
 *  LispE
 *
 * Copyright 2020-present NAVER Corp.
 * The 3-Clause BSD License
 */
//
//  elements.cxx
//
//

#include "lispe.h"
#include "tools.h"
#include <math.h>
#include <algorithm>

//------------------------------------------------------------------------------------------
binSetIter::binSetIter(binSet& b) {
    indexes = b.indexes;
    tsize = b.tsize;
    base = b.base;
    idx = 0;
    filter = indexes[0];
    nb = base << binBits;
}

void binSetIter::set(binSet& b) {
    indexes = b.indexes;
    tsize = b.tsize;
    base = b.base;
    idx = 0;
    filter = indexes[0];
    nb = base << binBits;
}
//------------------------------------------------------------------------------------------
Returnpool::Returnpool(LispE* l) : lisp(l), Element(l_return) {
    value = null_;
}
//------------------------------------------------------------------------------------------
Rankloop::Rankloop(LispE* lp, List* l) : List(l,0) {
    last = false;
    type = l_irank;
    lisp = lp;
    index_value = null_;
    lst = l;
    max_iterator = 0;
}
//------------------------------------------------------------------------------------------
int16_t Element::function_label(LispE* lisp) {
    throw new Errorstack(lisp, "Error: Not a function or a data structure");
}

//------------------------------------------------------------------------------------------

void Element::copyfrom(Element* x) {
    throw new Error("Error: Can only copy list on list, sharing the same type");
}

//------------------------------------------------------------------------------------------
Element* Element::matrix_product(LispE* lisp, Element* m2, long, long, long) {
    throw new Errorstack(lisp, "Error: '+*' only apply to numerical vectors");
}
//------------------------------------------------------------------------------------------
#ifdef LISPE_WASM
Errorstack::Errorstack(LispE* lisp, string m) : Error(m) {
    message = L"";
    message = lisp->stackString() + L"\n";
    s_utf8_to_unicode(message, m, m.size());
}

Errorstack::Errorstack(LispE* lisp, wstring m) : Error(m) {
    message = lisp->stackString();
    message += L"\n" + m;
}


Errorstack::Errorstack(LispE* lisp, u_ustring m) : Error(m) {
    wstring mm = lisp->stackString() + L"\n";
    message = _u_to_w(mm);
    message += _u_to_w(m);
}
#endif
//------------------------------------------------------------------------------------------

Element* String::charge(LispE* lisp, string chemin) {
    std::ifstream f(chemin.c_str(),std::ios::in|std::ios::binary);
    if (f.fail()) {
        string erreur = "Unknown file: ";
        erreur += chemin;
        throw new Errorstack(lisp, erreur);
    }
    
    string ch = "";
    string ln;
    while (!f.eof()) {
        getline(f, ln);
        ch += ln + "\n";
    }
    
    content = U"";
    s_utf8_to_unicode(content, ch, ch.size());
    return this;
}

Element* Stringbyte::charge(LispE* lisp, string chemin) {
    std::ifstream f(chemin.c_str(),std::ios::in|std::ios::binary);
    if (f.fail()) {
        string erreur = "Unknown file: ";
        erreur += chemin;
        throw new Errorstack(lisp, erreur);
    }
    
    content = "";
    string ln;
    while (!f.eof()) {
        getline(f, ln);
        content += ln + "\n";
    }
    
    return this;
}

Element* String::chargebin(LispE* lisp, string chemin) {
    std::ifstream f(chemin.c_str(),std::ios::in|std::ios::binary);
    if (f.fail()) {
        string erreur = "Unknown file: ";
        erreur += chemin;
        throw new Errorstack(lisp, erreur);
    }

    Shorts* s = lisp->provideShorts();
    string ln;
    long i;
    while (!f.eof()) {
        getline(f, ln);
        for (i = 0; i < ln.size(); i++)
            s->liste.push_back((uchar)ln[i]);
    }
    
    return s;
}
    
//------------------------------------------------------------------------------------------
Element* Float::duplicate_constant(LispE* lisp) {
    return !status?this:lisp->provideFloat(content);
}

Element* Number::duplicate_constant(LispE* lisp) {
    return !status?this:lisp->provideNumber(content);
}

Element* Short::duplicate_constant(LispE* lisp) {
    return !status?this:lisp->provideShort(content);
}

Element* Complexe::duplicate_constant(LispE* lisp) {
    return !status?this:lisp->provideComplex(content);
}

Element* Integer::duplicate_constant(LispE* lisp) {
    return !status?this:lisp->provideInteger(content);
}

Element* String::duplicate_constant(LispE* lisp) {
    return !status?this:lisp->provideString(content);
}

Element* Longstring::duplicate_constant(LispE* lisp) {
    return !status?this:new Longstring(content);
}

Element* Stringbyte::duplicate_constant(LispE* lisp) {
    return !status?this:new Stringbyte(content);
}

//------------------------------------------------------------------------------------------
Element* String::to_strings(LispE* lisp) {
    Strings* result = lisp->provideStrings();
    u_ustring localvalue;
    long sz = content.size();
    long pos = 0;
    //we split the string into an array of characters
    while (pos < sz) {
        lisp->handlingutf8->getchar(content, localvalue, pos);
        result->liste.push_back(localvalue);
    }
    return result;
}

Element* Stringbyte::to_strings(LispE* lisp) {
    Stringbytes* result = new Stringbytes();
    string localvalue;
    long sz = content.size();
    long pos = 0;
    //we split the string into an array of characters
    while (pos < sz) {
        lisp->handlingutf8->getchar(content, localvalue, pos);
        result->liste.push_back(localvalue);
    }
    return result;
}
//------------------------------------------------------------------------------------------

Element* Float::copyatom(LispE* lisp, uint16_t s) {
    return (status < s)?this:lisp->provideFloat(content);
}

Element* Number::copyatom(LispE* lisp, uint16_t s) {
    return (status < s)?this:lisp->provideNumber(content);
}


Element* Integer::copyatom(LispE* lisp, uint16_t s) {
    return (status < s)?this:lisp->provideInteger(content);
}

Element* String::copyatom(LispE* lisp, uint16_t s) {
    return (status < s)?this:lisp->provideString(content);
}

Element* Stringbyte::copyatom(LispE* lisp, uint16_t s) {
    return (status < s)?this:new Stringbyte(content);
}

Element* Dictionary::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Dictionary* d = lisp->provideDictionary();
    Element* e;
    for (const auto& a: dictionary) {
        e = a.second->copying(false);
        d->dictionary[a.first] = e;
        e->increment();
    }
    return d;
}

Element* Dictionary_json::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Dictionary_json* d = new Dictionary_json;
    d->the_keys = the_keys;
    Element* e;
    for (const auto& a: dictionary) {
        e = a.second->copying(false);
        d->dictionary[a.first] = e;
        e->increment();
    }
    return d;
}

Element* Dictionary_n::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Dictionary_n* d = lisp->provideDictionary_n();
    Element* e;
    for (const auto& a: dictionary) {
        e = a.second->copying(false);
        d->dictionary[a.first] = e;
        e->increment();
    }
    return d;
}

Element* Dictionary_i::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Dictionary_i* d = lisp->provideDictionary_i();
    Element* e;
    for (const auto& a: dictionary) {
        e = a.second->copying(false);
        d->dictionary[a.first] = e;
        e->increment();
    }
    return d;
}

Element* Tree::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Tree* d = lisp->provideTree();
    Element* e;
    for (const auto& a: tree) {
        e = a.second->copying(false);
        d->tree[a.first] = e;
        e->increment();
    }
    return d;
}

Element* Tree_n::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Tree_n* d = lisp->provideTree_n();
    Element* e;
    for (const auto& a: tree) {
        e = a.second->copying(false);
        d->tree[a.first] = e;
        e->increment();
    }
    return d;
}

Element* Tree_i::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Tree_i* d = lisp->provideTree_i();
    Element* e;
    for (const auto& a: tree) {
        e = a.second->copying(false);
        d->tree[a.first] = e;
        e->increment();
    }
    return d;
}


Element* Set_s::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Set_s* st = lisp->provideSet_s();
    st->ensemble = ensemble;
    return st;
}

Element* Set_i::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Set_i* st = lisp->provideSet_i();
    st->ensemble = ensemble;
    return st;
}

Element* Set_n::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Set_n* st = lisp->provideSet_n();
    st->ensemble = ensemble;
    return st;
}

Element* Set::copyatom(LispE* lisp, uint16_t s) {
    if (status < s)
        return this;
    
    Set* st = lisp->provideSet();
    st->dictionary = dictionary;
    for (const auto& a : st->dictionary)
        a.second->increment();
    return st;
}

Element* List::copyatom(LispE* lisp, uint16_t s) {
    if (liste.shared(status) < s)
        return this;
    
    List* l = lisp->provideList();
    for (long i = 0; i < liste.size(); i++) {
        l->append(liste[i]->copyatom(lisp, s));
    }
    //The release here needs a bit of explanation
    //the current list could be a cdr on a new list
    //which means that shared would return a value > 1
    release();
    return l;
}

Element* Floats::copyatom(LispE* lisp, uint16_t s) {
    if (liste.shared(status) < s)
        return this;
    
    Floats* f = lisp->provideFloats(this);
    release();
    return f;
}

Element* Numbers::copyatom(LispE* lisp, uint16_t s) {
    if (liste.shared(status) < s)
        return this;
    
    Numbers* n = lisp->provideNumbers(this);
    release();
    return n;
}

Element* Integers::copyatom(LispE* lisp, uint16_t s) {
    if (liste.shared(status) < s)
        return this;
    
    Integers* i = lisp->provideIntegers(this);
    release();
    return i;
}

Element* Strings::copyatom(LispE* lisp, uint16_t s) {
    if (liste.shared(status) < s)
        return this;
    
    Strings* sl = lisp->provideStrings(this);
    release();
    return sl;
}

Element* Stringbytes::copyatom(LispE* lisp, uint16_t s) {
    if (liste.shared(status) < s)
        return this;
    
    Stringbytes* sl = new Stringbytes(this);
    release();
    return sl;
}

//------------------------------------------------------------------------------------------
void Quotedpool::release() {
    if (!status) {
        value->decrement();
        lisp->quoted_pool.push_max(lisp->max_size, this);
    }
}

void Quotedpool::decrement() {
    status -= not_protected();
    if (!status) {
        value->decrement();
        lisp->quoted_pool.push_max(lisp->max_size, this);
    }
}

void Quotedpool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status) {
        value->decrement();
        lisp->quoted_pool.push_max(lisp->max_size, this);
    }
}

void Floatpool::decrement() {
    status -= not_protected();
    if (!status)
        lisp->float_pool.push_max(lisp->larger_max_size, this);
}

void Floatpool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status)
        lisp->float_pool.push_max(lisp->larger_max_size, this);
}

void Floatpool::release() {
    if (!status)
        lisp->float_pool.push_max(lisp->larger_max_size, this);
}

void Numberpool::decrement() {
    status -= not_protected();
    if (!status)
        lisp->number_pool.push_max(lisp->larger_max_size, this);
}

void Numberpool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status)
        lisp->number_pool.push_max(lisp->larger_max_size, this);
}

void Numberpool::release() {
    if (!status)
        lisp->number_pool.push_max(lisp->larger_max_size, this);
}

void Returnpool::decrement() {
    status -= not_protected();
    if (!status)
        lisp->return_pool.push_max(lisp->max_size, this);
}

void Returnpool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status)
        lisp->return_pool.push_max(lisp->max_size, this);
}

void Returnpool::release() {
    if (!status)
        lisp->return_pool.push_max(lisp->max_size, this);
}

void Integerpool::decrement() {
    status -= not_protected();
    if (!status) {
        lisp->integer_pool.push_max(lisp->larger_max_size, this);
    }
}

void Integerpool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status) {
        lisp->integer_pool.push_max(lisp->larger_max_size, this);
    }
}

void Integerpool::release() {
    if (!status) {
        lisp->integer_pool.push_max(lisp->larger_max_size, this);
    }
}

void Complexepool::decrement() {
    status -= not_protected();
    if (!status) {
        lisp->complex_pool.push_max(lisp->max_size, this);
    }
}

void Complexepool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status) {
        lisp->complex_pool.push_max(lisp->max_size, this);
    }
}

void Complexepool::release() {
    if (!status) {
        lisp->complex_pool.push_max(lisp->max_size, this);
    }
}

void Infiniterangenumber::release() {
    if (!status) {
        lisp->rangenumber_pool.push_max(lisp->larger_max_size, this);
    }
}

void Infiniterangeinteger::release() {
    if (!status) {
        lisp->rangeinteger_pool.push_max(lisp->larger_max_size, this);
    }
}

void Infiniterangenumber::decrement() {
    status -= not_protected();
    if (!status) {
        lisp->rangenumber_pool.push_max(lisp->larger_max_size, this);
    }
}

void Infiniterangenumber::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status) {
        lisp->rangenumber_pool.push_max(lisp->larger_max_size, this);
    }
}

void Infiniterangeinteger::decrement() {
    status -= not_protected();
    if (!status) {
        lisp->rangeinteger_pool.push_max(lisp->larger_max_size, this);
    }
}

void Infiniterangeinteger::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status) {
        lisp->rangeinteger_pool.push_max(lisp->larger_max_size, this);
    }
}


void Stringpool::decrement() {
    status -= not_protected();
    if (!status) {
        content = U"";
        lisp->string_pool.push_max(lisp->larger_max_size, this);
    }
}

void Stringpool::decrementstatus(uint16_t nb) {
    status -= nb * not_protected();
    if (!status) {
        content = U"";
        lisp->string_pool.push_max(lisp->larger_max_size, this);
    }
}

void Stringpool::release() {
    if (!status) {
        content = U"";
        lisp->string_pool.push_max(lisp->larger_max_size, this);
    }
}

Element* Floatpool::fullcopy() {
    if (lisp->create_no_pool_element)
        return new Number(content);
    return lisp->provideFloat(content);
}

Element* Floatpool::copyatom(LispE* lsp, uint16_t s) {
    return (status < s)?this:lsp->provideFloat(content);
}

Element* Floatpool::copying(bool duplicate) {
    //If we are in a thread preparation, then we
    //copy it as non pool objects
    //to avoid pool objects to access a lisp thread environment
    //through the wrong lisp pointer
    if (lisp->create_no_pool_element)
        return new Float(content);
    
    if (!status)
        return this;
    return lisp->provideFloat(content);
}

Element* Numberpool::fullcopy() {
    if (lisp->create_no_pool_element)
        return new Number(content);
    return lisp->provideNumber(content);
}

Element* Numberpool::copyatom(LispE* lsp, uint16_t s) {
    return (status < s)?this:lsp->provideNumber(content);
}

Element* Numberpool::copying(bool duplicate) {
    //If we are in a thread preparation, then we
    //copy it as non pool objects
    //to avoid pool objects to access a lisp thread environment
    //through the wrong lisp pointer
    if (lisp->create_no_pool_element)
        return new Number(content);
    
    if (!status)
        return this;
    return lisp->provideNumber(content);
}

Element* Integerpool::fullcopy() {
    if (lisp->create_no_pool_element)
        return new Integer(content);
    return lisp->provideInteger(content);
}

Element* Integerpool::copyatom(LispE* lsp, uint16_t s) {
    return (status < s)?this:lsp->provideInteger(content);
}

Element* Integerpool::copying(bool duplicate) {
    //If we are in a thread preparation, then we
    //copy it as non pool objects
    //to avoid pool objects to access a lisp thread environment
    //through the wrong lisp pointer
    if (lisp->create_no_pool_element)
        return new Integer(content);
    
    if (!status)
        return this;
    
    return lisp->provideInteger(content);
}

Element* Complexepool::fullcopy() {
    if (lisp->create_no_pool_element)
        return new Complexe(content);
    return lisp->provideComplex(content);
}

Element* Complexepool::copyatom(LispE* lsp, uint16_t s) {
    return (status < s)?this:lsp->provideComplex(content);
}

Element* Complexepool::copying(bool duplicate) {
    //If we are in a thread preparation, then we
    //copy it as non pool objects
    //to avoid pool objects to access a lisp thread environment
    //through the wrong lisp pointer
    if (lisp->create_no_pool_element)
        return new Complexe(content);
    
    if (!status)
        return this;
    
    return lisp->provideComplex(content);
}

Element* Constfloat::copying(bool duplicate) {
    if (!provide || lisp->create_no_pool_element)
        return new Number(content);
    return lisp->provideFloat(content);
}

Element* Constfloat::fullcopy() {
    if (!provide || lisp->create_no_pool_element)
        return new Number(content);
    return lisp->provideFloat(content);
}

Element* Constfloat::copyatom(LispE* lsp, uint16_t s) {
    return lsp->provideFloat(content);
}

Element* Constfloat::duplicate_constant(LispE* lisp) {
    return lisp->provideFloat(content);
}

Element* Constnumber::copying(bool duplicate) {
    if (!provide || lisp->create_no_pool_element)
        return new Number(content);
    return lisp->provideNumber(content);
}

Element* Constnumber::fullcopy() {
    if (!provide || lisp->create_no_pool_element)
        return new Number(content);
    return lisp->provideNumber(content);
}

Element* Constnumber::copyatom(LispE* lsp, uint16_t s) {
    return lsp->provideNumber(content);
}

Element* Constnumber::duplicate_constant(LispE* lisp) {
    return lisp->provideNumber(content);
}

Element* Constinteger::fullcopy() {
    if (!provide || lisp->create_no_pool_element)
        return new Integer(content);
    return lisp->provideInteger(content);
}

Element* Constinteger::copyatom(LispE* lsp, uint16_t s) {
    return lsp->provideInteger(content);
}

Element* Constinteger::duplicate_constant(LispE* lisp) {
    return lisp->provideInteger(content);
}

Element* Constinteger::copying(bool duplicate) {
    if (!provide || lisp->create_no_pool_element)
        return new Integer(content);
    return lisp->provideInteger(content);
}

Element* Constshort::fullcopy() {
    return new Short(content);
}

Element* Constshort::copyatom(LispE* lsp, uint16_t s) {
    return lsp->provideShort(content);
}

Element* Constshort::duplicate_constant(LispE* lisp) {
    return lisp->provideShort(content);
}

Element* Constshort::copying(bool duplicate) {
    return new Short(content);
}

Element* Conststring::copying(bool duplicate) {
    if (!provide || lisp->create_no_pool_element)
        return new String(content);
    return lisp->provideString(content);
}

Element* Conststring::fullcopy() {
    if (!provide || lisp->create_no_pool_element)
        return new String(content);
    return lisp->provideString(content);
}

Element* Conststring::copyatom(LispE* lsp, uint16_t s) {
    return lsp->provideString(content);
}

Element* Conststring::duplicate_constant(LispE* lisp) {
    return lisp->provideString(content);
}

Element* Conststringbyte::copying(bool duplicate) {
    return new Stringbyte(content);
}

Element* Conststringbyte::fullcopy() {
    return new Stringbyte(content);
}

Element* Conststringbyte::copyatom(LispE* lsp, uint16_t s) {
    return new Stringbyte(content);
}

Element* Conststringbyte::duplicate_constant(LispE* lisp) {
    return new Stringbyte(content);
}

Element* Stringpool::fullcopy() {
    if (lisp->create_no_pool_element)
        return new String(content);
    return lisp->provideString(content);
}

Element* Stringpool::copyatom(LispE* lsp, uint16_t s) {
    return (status < s)?this:lsp->provideString(content);
}

Element* Stringpool::copying(bool duplicate) {
    //If we are in a thread preparation, then we
    //copy it as non pool objects
    //to avoid pool objects to access a lisp thread environment
    //through the wrong lisp pointer
    if (lisp->create_no_pool_element)
        return new String(content);
    
    if (!status)
        return this;
    
    return lisp->provideString(content);
}

//------------------------------------------------------------------------------------------
Infinitelist::Infinitelist(LispE* lisp) : Element(t_list) {
    value = null_;
}

Cyclelist::Cyclelist(LispE* lisp) : Element(t_list) {
    value = null_;
    idx = 0;
}

Dictionary_as_buffer::Dictionary_as_buffer(LispE* lisp) : Element(t_dictionary) {
    dico = lisp->provideDictionary();
    choice = true;
}

//------------------------------------------------------------------------------------------
Element* Element::eval_lambda_min(LispE* lisp) {
    throw new Errorstack(lisp, "Error: this is not a lambda function");
}
//------------------------------------------------------------------------------------------
Element* Element::minimum(LispE* lisp) {
    throw new Errorstack(lisp, "Error: cannot find the minimum for this object");
}

//------------------------------------------------------------------------------------------
Element* Element::maximum(LispE* lisp) {
    throw new Errorstack(lisp, "Error: cannot find the maximum for this object");
}

//------------------------------------------------------------------------------------------

Element* Element::minmax(LispE* lisp) {
    throw new Errorstack(lisp, "Error: cannot find the minmax for this object");
}

//------------------------------------------------------------------------------------------
void Element::flatten(LispE* lisp, List* l) {
    l->append(this);
}

void Element::flatten(LispE* lisp, Numbers* l) {
    l->append(this);
}

void Element::flatten(LispE* lisp, Integers* l) {
    l->append(this);
}

void Element::flatten(LispE* lisp, Shorts* l) {
    l->append(this);
}

void Element::flatten(LispE* lisp, Strings* l) {
    l->append(this);
}

void Element::flatten(LispE* lisp, Stringbytes* l) {
    l->append(this);
}

//------------------------------------------------------------------------------------------

void Element::prettyfying(LispE* lisp, string& code, long mx) {
    List* l = NULL;
    if (type_element() == t_list) {
        l = (List*)this;
        if (l->usermark()) {
            code += "...";
            return;
        }
        l->setusermark(true);
    }
    
    if (isList()) {
        if (size() == 0) {
            code += " ()";
            if (l)
                l->setusermark(false);
            return;
        }
        
        int16_t type = index(0)->type;
        Element* params;

        long i;

        if (isFunctions.check(type) || type == l_class) {
            code += "(";
            code += lisp->toString(type);
            code += " ";
            code += index(1)->toString(lisp);
            code += " ";
            params = index(2);
            if (type == l_defpat || type == l_defpred || type == l_defprol) {
                code += "(";
                string local;
                for (i = 0; i < params->size(); i++) {
                    if (i)
                        code += " ";
                    local = params->index(i)->toString(lisp);
                    if (params->index(i)->isString())
                        local = doublequoted(local);
                    if (local[0] == '(') {
                        local[0] = '[';
                        local.back() = ']';
                    }
                    code += local;
                }
                code += ")";
                i = 3;
            }
            else {
                if (type == l_lambda)
                    i = 2;
                else {
                    code += params->toString(lisp);
                    i = 3;
                }
            }
            
            code += "\n";
            for (; i < size(); i++) {
                index(i)->prettyfying(lisp, code, mx);
            }
            code += ")\n";
            if (l)
                l->setusermark(false);
            return;
        }
        
        if (type == l_loop || type == l_mloop || type == l_lloop) {
            code += "(";
            //The command name
            code += lisp->toString(type);
            code += " ";
            //Iterative variables
            code += index(1)->toString(lisp);
            code += " ";
            params = index(2);
            if (params->isList()) {
                code += "\n";
                params->prettyfying(lisp, code, mx);
            }
            else {
                code += params->toString(lisp);
                code += "\n";
            }
            for (i = 3; i < size(); i++) {
                index(i)->prettyfying(lisp, code, mx);
            }
            code += ")\n";
            if (l)
                l->setusermark(false);
            return;
        }
                
        i = 0;
        if (type == l_if || type == l_check || type == l_ncheck || type == l_ife) {
            code += "(";
            code += index(i++)->toString(lisp);
            code += " ";
            string condition = index(i++)->toString(lisp);
            if (condition.size() >= mx) {
                index(i-1)->prettyfying(lisp, code, mx);
            }
            else {
                code += condition;
                code += "\n";
            }
            for (; i < size(); i++) {
                index(i)->prettyfying(lisp, code, mx);
            }
            code += ")\n";
            if (l)
                l->setusermark(false);
            return;
        }
        
        string local = toString(lisp);
        if (local.size() < mx) {
            code += local;
            code += "\n";
            if (l)
                l->setusermark(false);
            return;
        }
        
        code += "(";
        
        if (type == l_while || type == l_setq || type == l_setg || type == l_loopcount || type == l_key || type == l_keyn || type == l_setqi || type == l_setqv || type == l_setqequal) {
            code += index(i++)->toString(lisp);
            code += " ";
            string condition = index(i++)->toString(lisp);
            if (condition.size() >= mx) {
                index(i-1)->prettyfying(lisp, code, mx);
            }
            else {
                code += condition;
                code += "\n";
            }
        }
        else {
            if (type > t_error && type < l_final) {
                code += index(i++)->toString(lisp);
                i = 1;
            }
            code += "\n";
        }
        
        for (; i < size(); i++) {
            index(i)->prettyfying(lisp, code, mx);
            if (code.back() != '\n')
                code += "\n";
        }
        code += ")\n";
        if (l)
            l->setusermark(false);
        return;
    }
    if (isString()) {
        if (type == t_longstring)
            code += longstringquoted(toString(lisp));
        else
            code += doublequoted(toString(lisp));
    }
    else {
        if (isDictionary()) {
            string local = toString(lisp);
            if (local.size() < 50) {
                code += local;
                if (l)
                    l->setusermark(false);
                return;
            }
            code += "{\n";
            if (type == t_dictionary) {
                std::unordered_map<u_ustring, Element*>& dico = ((Dictionary*)this)->dictionary;
                u_ustring key;
                for (const auto& a: dico) {
                    local = "";
                    key = a.first;
                    s_unicode_to_utf8(local, key);
                    code += local;
                    code += ":";
                    a.second->prettyfying(lisp, code, mx);
                    if (code.back() != '\n')
                        code += "\n";
                }
                code += "}\n";
                if (l)
                    l->setusermark(false);
                return;
            }
            unordered_map<double, Element*>& dico = ((Dictionary_n*)this)->dictionary;
            for (const auto& a: dico) {
                local = convertToString(a.first);
                code += local;
                code += ":";
                a.second->prettyfying(lisp, code, mx);
                if (code.back() != '\n')
                    code += "\n";
            }
            code += "}\n";
            if (l)
                l->setusermark(false);
            return;
        }
        else
            code += toString(lisp);
        
        if (l)
            l->setusermark(false);
    }
}

//(defpat action ( [Take 'x] [Take y] )(if (check_object position x) (block (push belongings x) (println "Ok we have picked up" x)) (println "Cannot pick up the" x)))
//(prettify '((12 3) (4 5 6) (8 9 10) (12 3) (4 5 6) (8 9 10) (12 3) (4 5 6) (8 9 10)))

string Element::prettify(LispE* lisp, long mx) {
    if (isString())
        return toString(lisp);
    
    string code;
    prettyfying(lisp, code, mx);
    string body;
    IndentCode(code, body, GetBlankSize(), true, false);
    return body;
}

//------------------------------------------------------------------------------------------
Element* Element::invert_sign(LispE* lisp) {
    throw new Errorstack(lisp, "Error: Cannot invert this object");
}

Element* Float::invert_sign(LispE* lisp) {
    if (!status) {
        content *= -1;
        return this;
    }
    return lisp->provideFloat(content * -1);
}

Element* Number::invert_sign(LispE* lisp) {
    if (!status) {
        content *= -1;
        return this;
    }
    return lisp->provideNumber(content * -1);
}

Element* Short::invert_sign(LispE* lisp) {
    if (!status) {
        content *= -1;
        return this;
    }
    return lisp->provideShort(content * -1);
}

Element* Complexe::invert_sign(LispE* lisp) {
    if (!status) {
        content *= -1;
        return this;
    }
    Complexe* c = lisp->provideComplex(content);
    c->content *= -1;
    return c;
}

//------------------------------------------------------------------------------------------
// LongInteger: comparisons and conversions (the arithmetic is in maths.cxx)
//------------------------------------------------------------------------------------------
int LongInteger::compare_with(Element* e) {
    if (e->type == t_longinteger)
        return content.compare(((LongInteger*)e)->content);
    if (e->isFloating()) {
        //exact: the integer part of the floating value is compared as a Bignum, then its fractional part
        double d = e->asNumber();
        if (std::isnan(d))
            return 2;
        if (std::isinf(d))
            return (d > 0)?-1:1;
        Bignum b;
        b.set(d);
        int c = content.compare(b);
        if (c)
            return c;
        double fraction = d - std::trunc(d);
        return (fraction > 0)?-1:(fraction < 0);
    }
    if (e->isNumber())
        return content.compare(Bignum(e->asInteger()));
    return 2;
}

bool LongInteger::egal(Element* e) {
    return (compare_with(e) == 0);
}

Element* LongInteger::equal(LispE* lisp, Element* e) {
    return booleans_[compare_with(e) == 0];
}

Element* LongInteger::less(LispE* lisp, Element* e) {
    return booleans_[compare_with(e) == -1];
}

Element* LongInteger::lessorequal(LispE* lisp, Element* e) {
    int c = compare_with(e);
    return booleans_[c == -1 || c == 0];
}

Element* LongInteger::more(LispE* lisp, Element* e) {
    return booleans_[compare_with(e) == 1];
}

Element* LongInteger::moreorequal(LispE* lisp, Element* e) {
    int c = compare_with(e);
    return booleans_[c == 0 || c == 1];
}

Element* LongInteger::compare(LispE* lisp, Element* e) {
    int c = compare_with(e);
    if (c == 2)
        throw new Errorstack(lisp, "Error: cannot compare these values");
    return lisp->delegation->_COMPARE_BOOLEANS[(c == 0) + (c < 0) * 2];
}

Element* LongInteger::invert_sign(LispE* lisp) {
    if (!status) {
        content.negate();
        return this;
    }
    LongInteger* r = new LongInteger(content);
    r->content.negate();
    return r;
}

Element* LongInteger::negate(LispE* lisp) {
    return booleans_[content.isZero()];
}

li_long LongInteger::checkInteger(LispE* lisp) {
    if (!content.fits())
        throw new Errorstack(lisp, "Error: this longinteger_ is too large for an integer_");
    return content.toLong();
}

int16_t LongInteger::checkShort(LispE* lisp) {
    return (int16_t)checkInteger(lisp);
}

Element* Integer::invert_sign(LispE* lisp) {
    if (!status) {
        content *= -1;
        return this;
    }
    return lisp->provideInteger(content * -1);
}

//------------------------------------------------------------------------------------------
//This method returns the needed instructions to build the dictionary
Element* Dictionary_as_list::dictionary(LispE* lisp) {
    Element* keycmd;
    List* last_element = lisp->provideList();
    
    if (!choice || keyvalues.size() != valuevalues.size()) {
        if (valuevalues.size() == 0) {
            //We create a set...
            if (type == t_float || type == t_number)
                keycmd = lisp->delegation->_SET_NUMBERS;
            else {
                if (type == t_short || type == t_integer)
                    keycmd = lisp->delegation->_SET_INTEGERS;
                else
                    keycmd = lisp->delegation->_SET_STRINGS;
            }
            //We generate: (set k v k' v' k" v"...)
            last_element->append(keycmd);
            for (long i = 0; i < keyvalues.size(); i++)
                last_element->append(keyvalues[i]);
        }
        else {
            last_element->release();
            throw new Errorstack(lisp, "Error: dictionary has a different number of key/value");
        }
    }
    else {
        if (type == t_float || type == t_number)
            keycmd = lisp->delegation->_DICO_NUMBER;
        else {
            if (type == t_short || type == t_integer)
                keycmd = lisp->delegation->_DICO_INTEGER;
            else
                keycmd = lisp->delegation->_DICO_STRING;
        }
        
        //We generate: (key k v k' v' k" v"...)
        last_element->append(keycmd);
        for (long i = 0; i < keyvalues.size(); i++) {
            last_element->append(keyvalues[i]);
            last_element->append(valuevalues[i]);
        }
    }
    
    try {
        //See below for some explanations
        keycmd = last_element->eval(lisp);
        last_element->release();
        return keycmd;
    }
    catch (Error* err) {
        err->release();
        return last_element;
    }
}

//A little bit of explanation here
//When a dictionary is created with actual values in its description.
//It has no variables for instance, then we create the actual dictionary by calling eval on (key ...)
//However, the values in it can be regular values that must be stored in the garbage.
//However, there is a catch, when using eval on a string, we will store these values here in the garbage.
//We do not want these values to be protected... However, they will be removed from the garbage in eval and
//never be deleted. We set their status with a specific value: s_inside to avoid this problem.

//------------------------------------------------------------------------------------------

void Dictionary_as_list::append(LispE* lisp, u_ustring& k) {
    append(lisp->provideString(k));
}

void Dictionary_as_list::append(LispE* lisp, double v) {
    append(lisp->provideNumber(v));
}

void Dictionary_as_list::append(LispE* lisp, li_long v) {
    append(lisp->provideInteger(v));
}

void Dictionary_as_buffer::append(LispE* lisp, u_ustring& k) {
    if (choice)
        key = k;
    else {
        dico->dictionary[key] = lisp->provideString(k);
        reversechoice();
    }
}

void Dictionary_as_buffer::append(LispE* lisp, double v) {
    if (choice)
        key = convertToUString(v);
    else {
        dico->dictionary[key] = lisp->provideNumber(v);
        reversechoice();
    }
}

void Dictionary_as_buffer::append(LispE* lisp, li_long v) {
    if (choice)
        key = convertToUString(v);
    else {
        dico->dictionary[key] = lisp->provideInteger(v);
        reversechoice();
    }
}

//------------------------------------------------------------------------------------------
Element* Element::rank(LispE* lisp, vecte<long>& positions) {
    throw new Errorstack(lisp, "Error: cannot apply 'rank' to this element");
}

//------------------------------------------------------------------------------------------

Element* Element::loop(LispE* lisp, int16_t label,  List* code) {
    return null_;
}

Element* String::loop(LispE* lisp, int16_t label, List* code) {
    long i_loop;
    Element* e = null_;
    String* element = lisp->provideString();
    lisp->recording(element, label);
    
    long sz = code->liste.size();
    long i = 0;
    u_ustring localvalue;
    long szc = content.size();
    increment();
    while (i < szc) {
        lisp->handlingutf8->getchar(content, localvalue, i);
        e->release();
        e = lisp->get_variable(label);
        if (e != element) {
            if (e->type != t_string && e->type != t_longstring) {
                e = lisp->provideString(localvalue);
                lisp->recording(e, label);
            }
            else
                ((String*)e)->content = localvalue;
            element = (String*)e;
        }
        else
            element->content = localvalue;
        e = null_;
        //We then execute our instructions
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            //the break is local, the return is global to a function
            decrementkeep();
            if (e->isBreak())
                return null_;
            return e;
        }
    }
    decrementkeep();
    return e;
}

Element* Stringbyte::loop(LispE* lisp, int16_t label, List* code) {
    long i_loop;
    Element* e = null_;
    Stringbyte* element = new Stringbyte();
    lisp->recording(element, label);
    increment();
    long sz = code->liste.size();
    long i = 0;
    string localvalue;
    long szc = content.size();
    while (i < szc) {
        lisp->handlingutf8->getchar(content, localvalue, i);
        e->release();
        e = lisp->get_variable(label);
        if (e != element) {
            if (e->type != t_stringbyte) {
                e = new Stringbyte(localvalue);
                lisp->recording(e, label);
            }
            else
                ((Stringbyte*)e)->content = localvalue;
            element = (Stringbyte*)e;
        }
        else
            element->content = localvalue;
        e = null_;
        //We then execute our instructions
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            decrementkeep();
            //the break is local, the return is global to a function
            if (e->isBreak())
                return null_;
            return e;
        }
    }
    decrementkeep();
    return e;
}


void* Rankloop::begin_iter() {
    i_nxt = 0;
    return null_;
}

Element* Rankloop::next_iter(LispE* lisp, void* iter) {
    if (i_nxt == max_iterator)
        return emptyatom_;
    
    Element* rank;
    if (last)
        rank = lst->rank(lisp, positions);
    else {
        positions.push_back(i_nxt);
        rank = lst->rank(lisp, positions);
        positions.pop_back();
    }
    i_nxt++;
    return rank;
}

Element* Rankloop::next_iter_exchange(LispE* lisp, void* iter)  {
    if (i_nxt == max_iterator)
        return emptyatom_;
    
    Element* rank;
    if (last)
        rank = lst->rank(lisp, positions);
    else {
        positions.push_back(i_nxt);
        rank = lst->rank(lisp, positions);
        positions.pop_back();
    }
    i_nxt++;
    return rank;
}

Element* Rankloop::loop(LispE* lisp, int16_t label, List* code) {
    long i_loop;
    Element* e = null_;
    lisp->recording(null_, label);
    long sz = code->liste.size();
    Element* ranks = null_;
    for (long i = 0; i < max_iterator; i++) {
        if (last)
            ranks = lst->rank(lisp, positions);
        else {
            positions.push_back(i);
            ranks = lst->rank(lisp, positions);
            positions.pop_back();
        }
        lisp->replacestackvalue(ranks, label);
        _releasing(e);
        //We then execute our instructions
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            if (e->isBreak())
                return null_;
            return e;
        }
    }
    return e;
}

Element* Infiniterangenumber::loop(LispE* lisp, int16_t label, List* code) {
    if (!increment)
        throw new Errorstack(lisp, "Error: increment cannot be 0");
    long i_loop;
    Element* e = null_;
    long sz = code->liste.size();
    double value = initial_value;
    
    Number* element = lisp->provideNumber(0);
    lisp->recording(element, label);
    
    char check = 0;
    if (!infinite_loop) {
        if (increment < 0)
            check = -1;
        else
            check = 1;
    }
    
    while (!lisp->hasStopped() && compare(check, value)) {
        e->release();
        e = lisp->get_variable(label);
        if (e != element) {
            if (e->type != t_number) {
                e = lisp->provideNumber(value);
                lisp->recording(e, label);
            }
            else
                ((Number*)e)->content = value;
            element = (Number*)e;
        }
        else
            element->content = value;
        e = null_;
        //We then execute our instructions
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            if (e->isBreak())
                return null_;
            return e;
        }
        value += increment;
    }
    return e;
}

Element* Infiniterangeinteger::loop(LispE* lisp, int16_t label, List* code) {
    if (!increment)
        throw new Errorstack(lisp, "Error: increment cannot be 0");
    
    long i_loop;
    Element* e = null_;
    long sz = code->liste.size();
    long value = initial_value;
    char check = 0;
    if (!infinite_loop) {
        if (increment < 0)
            check = -1;
        else
            check = 1;
    }
    Integer* element = lisp->provideInteger(value);
    lisp->recording(element, label);

    while (!lisp->hasStopped() && compare(check, value)) {
        e->release();
        e = lisp->get_variable(label);
        if (e != element) {
            if (e->type != t_integer) {
                e = lisp->provideInteger(value);
                lisp->recording(e, label);
            }
            else
                ((Integer*)e)->content = value;
            element = (Integer*)e;
        }
        else
            element->content = value;
        e = null_;
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            if (e->isBreak())
                return null_;
            return e;
        }
        value += increment;
    }
    return e;
}

Element* Infinitelist::loop(LispE* lisp, int16_t label, List* code) {
    long i_loop;
    Element* e = null_;
    long sz = code->liste.size();
    Element* element = value->eval(lisp);
    lisp->recording(element, label);
    
    while (!lisp->hasStopped()) {
        _releasing(e);
        //We then execute our instructions
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            if (e->isBreak())
                return null_;
            return e;
        }
    }
    return e;
}

Element* Cyclelist::loop(LispE* lisp, int16_t label, List* code) {
    long i_loop;
    Element* e = null_;
    lisp->recording(null_, label);
    long sz = code->liste.size();
    Element* element = value->eval(lisp);
    if (element->type != t_list) {
        element->release();
        throw new Errorstack(lisp, "Error: we can only cycle on list");
    }
    List* values = (List*)element;
    long sze = values->liste.size();
    long i = 0;
    //We then execute our instructions
    while (!lisp->hasStopped()) {
        element = values->liste[i]->copying(false);
        lisp->replacestackvalue(element, label);
        _releasing(e);
        if ((++i) >= sze)
            i = 0;
        for (i_loop = 3; i_loop < sz && e->type != l_return && e->type != l_continue; i_loop++) {
            e->release();
            e = code->liste[i_loop]->eval(lisp);
        }
        if (e->type == l_return) {
            if (e->isBreak())
                return null_;
            return e;
        }
    }
    return e;
}

/*
 In this case variables are in a list...
 (loop (x y z) lx ly lz ...)
 
 (loop [x y z] '(1 3 4) '(5 6 7) '(9 10 13) (println (+ x y z)))
 */

//------------------------------------------------------------------------------------------
Element* s_findall(LispE* lisp, string& s, string& sub, long from) {
    long sz = sub.size();
    if (!sz)
        return emptylist_;
    
    long pos = s.find(sub, from);
    if (pos == -1)
        return emptylist_;
    Integers* liste = lisp->provideIntegers();
    while (pos != -1) {
        liste->liste.push_back(pos);
        pos=s.find(sub,pos+sz);
    }
    return liste;
}

Element* s_findall(LispE* lisp, wstring& s, wstring& sub, long from) {
    long sz = sub.size();
    if (!sz)
        return emptylist_;
    
    long pos = s.find(sub, from);
    if (pos == -1)
        return emptylist_;
    Integers* liste = lisp->provideIntegers();
    while (pos != -1) {
        liste->liste.push_back(pos);
        pos=s.find(sub,pos+sz);
    }
    return liste;
}

Element* s_findall(LispE* lisp, u_ustring& s, u_ustring& sub, long from) {
    long sz = sub.size();
    if (!sz)
        return emptylist_;
    
    long pos = s.find(sub, from);
    if (pos == -1)
        return emptylist_;
    Integers* liste = lisp->provideIntegers();
    while (pos != -1) {
        liste->liste.push_back(pos);
        pos=s.find(sub,pos+sz);
    }
    return liste;
}

Element* s_count(LispE* lisp, string& s, string& sub, long from) {
    long sz = sub.size();
    if (!sz)
        return zero_value;
    
    long pos = s.find(sub, from);
    if (pos == -1)
        return zero_value;
    long nb = 0;
    while (pos != -1) {
        nb++;
        pos=s.find(sub,pos+sz);
    }
    return lisp->provideInteger(nb);
}

Element* s_count(LispE* lisp, u_ustring& s, u_ustring& sub, long from) {
    long sz = sub.size();
    if (!sz)
        return zero_value;
    
    long pos = s.find(sub, from);
    if (pos == -1)
        return zero_value;
    long nb = 0;
    while (pos != -1) {
        nb++;
        pos=s.find(sub,pos+sz);
    }
    return lisp->provideInteger(nb);
}

//------------------------------------------------------------------------------------------
Element* Element::insert(LispE* lisp, Element* e, long ix) {
    return null_;
}

Element* Element::insert_with_compare(LispE* lisp, Element* e, List& comparison) {
    throw new Errorstack(lisp, "Error: insertion impossible");
}

void String::push_element(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        content += value->asUString(lisp);
        value->release();
    }
}

void String::push_element_true(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        if (value->label() > 1) {
            content += value->asUString(lisp);
            value->release();
        }
    }
}

void String::push_element_front(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        content.insert(0, value->asUString(lisp));
        value->release();
    }
}

void String::push_element_back(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        content += value->asUString(lisp);
        value->release();
    }
}

Element* String::insert(LispE* lisp, Element* e, long ix) {
    u_ustring res;
    if (ix < 0)
        res = lisp->handlingutf8->u_insert_sep(content, e->asUString(lisp));
    else {
        if (ix >= content.size())
            res = content + e->asUString(lisp);
        else {
            res = content;
            res.insert(ix, e->asUString(lisp));
        }
    }
    return lisp->provideString(res);
}

Element* String::insert_with_compare(LispE* lisp, Element* e, List& comparison) {
    long end = size();
    String* result = lisp->provideString(content);
    if (!end) {
        result->content += e->asUString(lisp);
        return result;
    }
    
    String* ct = lisp->provideString();
    
    comparison.in_quote(2, ct);
    
    Element* test = NULL;

    long pos = 0;
    long previous = 0;
    while (pos < end) {
        lisp->handlingutf8->getchar(content, ct->content, pos);
        test = comparison.eval(lisp);
        if (test->Boolean()) {
            result->content.insert(previous, e->asUString(lisp));
            break;
        }
        previous = pos;
    }
    return result;
}

Element* String::rotate(LispE* lisp, long nb) {
    //In this case, we rotate our list by nb elements
    //If nb is negative we rotate to the right
    //+1: (a b c d) -> (d a b c)
    //-1: (a b c d) -> (b c d a)
    long sz = size();
    if (sz <= 1)
        return this;
    
    long i;
    if (nb > 0) {
        nb = nb % sz;
        if (!nb)
            return this;
        String* reverse = lisp->provideString();
        for (i = nb; i < sz; i++)
            reverse->content += content[i];
        for (i = 0; i < nb; i++)
            reverse->content += content[i];
        return reverse;
    }
    nb = (nb*-1) % sz;
    if (!nb)
        return this;
    String* reverse = lisp->provideString();
    for (i = sz - nb; i < sz; i++)
        reverse->content += content[i];
    for (i = nb; i < sz; i++)
        reverse->content += content[i-nb];
    return reverse;
}

Element* String::rotating(LispE* lisp, bool left) {
    if (content.size() <= 1)
        return this;
    
    String* s = new String(L"");
    if (left) {
        s->content = content.substr(1,content.size());
        s->content += content[0];
        return s;
    }
    s->content = content.back();
    s->content += content.substr(0, content.size()-1);
    return s;
}
//------------------------------------------------------------------------------------
void Stringbyte::push_element(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        content += value->toString(lisp);
        value->release();
    }
}

void Stringbyte::push_element_true(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        if (value->label() > 1) {
            content += value->toString(lisp);
            value->release();
        }
    }
}

void Stringbyte::push_element_front(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        content.insert(0, value->toString(lisp));
        value->release();
    }
}

void Stringbyte::push_element_back(LispE* lisp, List* l) {
    Element* value;
    for (long i = 2; i < l->size(); i++) {
        value = l->liste[i]->eval(lisp);
        content += value->toString(lisp);
        value->release();
    }
}

Element* Stringbyte::insert(LispE* lisp, Element* e, long ix) {
    string res;
    if (ix < 0)
        res = lisp->handlingutf8->insert_sep(content, e->toString(lisp));
    else {
        if (ix >= size())
            res = content + e->toString(lisp);
        else {
            res = content;
            ix  = lisp->handlingutf8->charTobyte(content, ix);
            res.insert(ix, e->toString(lisp));
        }
    }
    return new Stringbyte(res);
}

Element* Stringbyte::insert_with_compare(LispE* lisp, Element* e, List& comparison) {
    long end = size();
    Stringbyte* result = new Stringbyte(content);
    if (!end) {
        result->content += e->toString(lisp);
        return result;
    }
    
    Stringbyte* ct = new Stringbyte();
    
    comparison.in_quote(2, ct);
    
    Element* test = NULL;
    long pos = 0;
    long previous = 0;
    while (pos < end) {
        lisp->handlingutf8->getchar(content, ct->content, pos);
        test = comparison.eval(lisp);
        if (test->Boolean()) {
            result->content.insert(previous, e->toString(lisp));
            break;
        }
        previous = pos;
    }
    return result;
}

Element* Stringbyte::rotate(LispE* lisp, long nb) {
    //In this case, we rotate our list by nb elements
    //If nb is negative we rotate to the right
    //+1: (a b c d) -> (d a b c)
    //-1: (a b c d) -> (b c d a)
    long sz = content.size();
    if (sz <= 1)
        return this;
    
    long i;
    if (nb > 0) {
        nb = nb % sz;
        if (!nb)
            return this;
        Stringbyte* reverse = new Stringbyte();
        nb = lisp->handlingutf8->charTobyte(content, nb);
        for (i = nb; i < sz; i++)
            reverse->content += content[i];
        for (i = 0; i < nb; i++)
            reverse->content += content[i];
        return reverse;
    }
    nb = (nb*-1) % sz;
    if (!nb)
        return this;
    Stringbyte* reverse = new Stringbyte();
    nb = lisp->handlingutf8->charTobyte(content, nb);
    for (i = sz - nb; i < sz; i++)
        reverse->content += content[i];
    for (i = nb; i < sz; i++)
        reverse->content += content[i-nb];
    return reverse;
}

Element* Stringbyte::rotating(LispE* lisp, bool left) {
    if (content.size() <= 1)
        return this;
    
    Stringbyte* s = new Stringbyte();
    long nb;
    if (left) {
        nb = lisp->handlingutf8->charTobyte(content, 0);
        s->content = content.substr(nb + 1,content.size());
        s->content += content[0];
        return s;
    }
    s->content = content.back();
    nb = size_c(content) - 1;
    nb = lisp->handlingutf8->charTobyte(content, nb);
    s->content += content.substr(0, nb);
    return s;
}
//------------------------------------------------------------------------------------------

Element* Element::thekeys(LispE* lisp) {
    return emptylist_;
}

Element* String::thekeys(LispE* lisp) {
    Integers* keys = lisp->provideIntegers();
    for (long i = 0; i< size(); i++) {
        keys->liste.push_back(i);
    }
    return keys;
}

Element* Stringbyte::thekeys(LispE* lisp) {
    Integers* keys = lisp->provideIntegers();
    for (long i = 0; i< size(); i++) {
        keys->liste.push_back(i);
    }
    return keys;
}

Element* Element::thevalues(LispE* lisp) {
    return emptylist_;
}

//------------------------------------------------------------------------------------------
Element* Element::Boolean(LispE* lisp) {
    return booleans_[Boolean()];
}

//------------------------------------------------------------------------------------------
Element* Element::next_iter(LispE* lisp, void* it) {
    return emptyatom_;
}

Element* Element::next_iter_exchange(LispE* lisp, void* it) {
    return emptyatom_;
}

//------------------------------------------------------------------------------------------
//------------------------------------------------------------------------------------------
Element* Element::search_element(LispE* lisp, Element* valeur, long ix) {
    return null_;
}

Element* String::search_element(LispE* lisp, Element* valeur, long ix) {
    u_ustring val = valeur->asUString(lisp);
    ix =  content.find(val, ix);
    return (ix == -1)?null_:lisp->provideInteger(ix);
}

Element* Stringbyte::search_element(LispE* lisp, Element* valeur, long ix) {
    string val = valeur->toString(lisp);
    //ix is a character position, like the result: it is converted into a byte position
    if (ix > 0) {
        ix = lisp->handlingutf8->charTobyte(content, ix);
        if (ix == -1)
            return null_;
    }
    ix =  content.find(val, ix);
    return (ix == -1)?null_:lisp->provideInteger(lisp->handlingutf8->byteTochar(content, ix));
}

//------------------------------------------------------------------------------------------
bool Element::check_element(LispE* lisp, Element* valeur) {
    return false;
}

bool String::check_element(LispE* lisp, Element* valeur) {
    u_ustring val = valeur->asUString(lisp);
    return (content.find(val, 0) != -1);
}

bool Stringbyte::check_element(LispE* lisp, Element* valeur) {
    string val = valeur->toString(lisp);
    return (content.find(val, 0) != -1);
}

//------------------------------------------------------------------------------------------

Element* Element::checkkey(LispE* lisp, Element* e) {
    return null_;
}

//------------------------------------------------------------------------------------------
Element* Element::replace_all_elements(LispE* lisp, Element* valeur, Element* remp) {
    return zero_value;
}

Element* String::replace_all_elements(LispE* lisp, Element* valeur, Element* remp) {
    u_ustring cherche = valeur->asUString(lisp);
    u_ustring remplacement = remp->asUString(lisp);
    long nb = nb_ureplacestring(content,cherche, remplacement);
    return lisp->provideInteger(nb);
}

Element* Stringbyte::replace_all_elements(LispE* lisp, Element* valeur, Element* remp) {
    string cherche = valeur->toString(lisp);
    string remplacement = remp->toString(lisp);
    long nb = nb_replacestring(content,cherche, remplacement);
    return lisp->provideInteger(nb);
}

//------------------------------------------------------------------------------------------
Element* Element::search_all_elements(LispE* lisp, Element* valeur, long ix) {
    return emptylist_;
}

Element* String::search_all_elements(LispE* lisp, Element* valeur, long ix) {
    u_ustring val = valeur->asUString(lisp);
    ix =  content.find(val, ix);
    return s_findall(lisp,content, val, ix);
}

Element* Stringbyte::search_all_elements(LispE* lisp, Element* valeur, long ix) {
    string val = valeur->toString(lisp);
    long sz = val.size();
    if (!sz)
        return emptylist_;
    //ix is a character position, like the results: it is converted into a byte position
    if (ix > 0) {
        ix = lisp->handlingutf8->charTobyte(content, ix);
        if (ix == -1)
            return emptylist_;
    }
    long pos = content.find(val, ix);
    if (pos == -1)
        return emptylist_;
    //each byte position is turned into a character position, counting from the previous one
    Integers* liste = lisp->provideIntegers();
    long last_byte = 0;
    long last_char = 0;
    string sub;
    while (pos != -1) {
        sub = content.substr(last_byte, pos - last_byte);
        last_char += lisp->handlingutf8->byteTochar(sub, sub.size());
        last_byte = pos;
        liste->liste.push_back(last_char);
        pos = content.find(val, pos + sz);
    }
    return liste;
}

//------------------------------------------------------------------------------------------
Element* Element::count_all_elements(LispE* lisp, Element* valeur, long ix) {
    return zero_value;
}

Element* String::count_all_elements(LispE* lisp, Element* valeur, long ix) {
    u_ustring val = valeur->asUString(lisp);
    ix =  content.find(val, ix);
    return s_count(lisp,content, val, ix);
}

Element* Stringbyte::count_all_elements(LispE* lisp, Element* valeur, long ix) {
    string val = valeur->toString(lisp);
    //ix is a character position: it is converted into a byte position
    if (ix > 0) {
        ix = lisp->handlingutf8->charTobyte(content, ix);
        if (ix == -1)
            return zero_value;
    }
    ix =  content.find(val, ix);
    return s_count(lisp,content, val, ix);
}

//------------------------------------------------------------------------------------------
Element* Element::list_and(LispE* lisp, Element* value) {
    return this;
}

Element* String::list_and(LispE* lisp, Element* value) {
    String* result = lisp->provideString();
    u_ustring val = value->asUString(lisp);
    for (long i = 0; i < content.size(); i++) {
        if (val.find(content[i]) != -1 && result->content.find(content[i]) == -1)
            result->content += content[i];
    }
    return result;
}

Element* Stringbyte::list_and(LispE* lisp, Element* value) {
    Stringbyte* result = new Stringbyte();
    string val = value->toString(lisp);
    for (long i = 0; i < content.size(); i++) {
        if (val.find(content[i]) != -1 && result->content.find(content[i]) == -1)
            result->content += content[i];
    }
    return result;
}

//------------------------------------------------------------------------------------------
Element* Element::list_or(LispE* lisp, Element* value) {
    return this;
}

Element* String::list_or(LispE* lisp, Element* value) {
    String* result = lisp->provideString();
    u_ustring val = value->asUString(lisp);
    long i;
    for (i = 0; i < content.size(); i++) {
        if (result->content.find(content[i]) == -1)
            result->content += content[i];
    }
    
    for (i = 0; i < val.size(); i++) {
        if (result->content.find(val[i]) == -1)
            result->content += val[i];
    }
    
    return result;
}

Element* Stringbyte::list_or(LispE* lisp, Element* value) {
    Stringbyte* result = new Stringbyte();
    string val = value->toString(lisp);
    long i;
    for (i = 0; i < content.size(); i++) {
        if (result->content.find(content[i]) == -1)
            result->content += content[i];
    }
    
    for (i = 0; i < val.size(); i++) {
        if (result->content.find(val[i]) == -1)
            result->content += val[i];
    }
    
    return result;
}

//------------------------------------------------------------------------------------------
Element* Element::list_xor(LispE* lisp, Element* value) {
    return this;
}

Element* String::list_xor(LispE* lisp, Element* value) {
    String* intersection = (String*)list_and(lisp, value);
    
    String* result = lisp->provideString();
    u_ustring val = value->asUString(lisp);
    long i;
    for (i = 0; i < content.size(); i++) {
        if (intersection->content.find(content[i]) == -1 && result->content.find(content[i]) == -1)
            result->content += content[i];
    }
    
    for (i = 0; i < val.size(); i++) {
        if (intersection->content.find(val[i]) == -1 && result->content.find(val[i]) == -1)
            result->content += val[i];
    }
    intersection->release();
    return result;
}

Element* Stringbyte::list_xor(LispE* lisp, Element* value) {
    Stringbyte* intersection = (Stringbyte*)list_and(lisp, value);
    
    Stringbyte* result = new Stringbyte();
    string val = value->toString(lisp);
    long i;
    for (i = 0; i < content.size(); i++) {
        if (intersection->content.find(content[i]) == -1 && result->content.find(content[i]) == -1)
            result->content += content[i];
    }
    
    for (i = 0; i < val.size(); i++) {
        if (intersection->content.find(val[i]) == -1 && result->content.find(val[i]) == -1)
            result->content += val[i];
    }
    intersection->release();
    return result;
}

//------------------------------------------------------------------------------------------
Element* Element::search_reverse(LispE* lisp, Element* valeur, long ix) {
    return null_;
}

Element* String::search_reverse(LispE* lisp, Element* valeur, long ix) {
    u_ustring val = valeur->asUString(lisp);
    ix =  content.rfind(val, content.size() - ix);
    return (ix == -1)?null_:lisp->provideInteger(ix);
}

Element* Stringbyte::search_reverse(LispE* lisp, Element* valeur, long ix) {
    string val = valeur->toString(lisp);
    //ix is a number of characters, counted from the end, as in String::search_reverse:
    //the search starts at character (size - ix), converted into a byte position
    long from = string::npos;
    if (ix > 0) {
        long nb = lisp->handlingutf8->byteTochar(content, content.size()) - ix;
        if (nb >= 0)
            from = lisp->handlingutf8->charTobyte(content, nb);
    }
    else
        from = content.size() - ix;
    ix =  content.rfind(val, from);
    if (ix == -1)
        return null_;
    return lisp->provideInteger(lisp->handlingutf8->byteTochar(content, ix));
}

//------------------------------------------------------------------------------------------
Element* Element::reverse(LispE* lisp, bool duplicate) {
    return emptylist_;
}

Element* Float::reverse(LispE* lisp, bool duplicate) {
    return lisp->provideFloat(content*-1);
}

Element* Number::reverse(LispE* lisp, bool duplicate) {
    return lisp->provideNumber(content*-1);
}

Element* Short::reverse(LispE* lisp, bool duplicate) {
    return lisp->provideShort(content*-1);
}

Element* Complexe::reverse(LispE* lisp, bool duplicate) {
    Complexe* c = lisp->provideComplex(content);
    c->content *= -1;
    return c;
}

Element* Integer::reverse(LispE* lisp, bool duplicate) {
    return lisp->provideInteger(content*-1);
}

Element* String::reverse(LispE* lisp, bool duplicate) {
    u_ustring resultat;
    long sz = content.size();
    long pos = 0;
    //we split the string into an array of characters
    u_ustring localvalue;
    while (pos < sz) {
        lisp->handlingutf8->getchar(content, localvalue, pos);
        resultat = localvalue + resultat;
    }

    if (duplicate)
        return lisp->provideString(resultat);
    
    content = resultat;
    return this;
}

Element* Stringbyte::reverse(LispE* lisp, bool duplicate) {
    string resultat;
    long sz = content.size();
    long pos = 0;
    //we split the string into an array of characters
    string localvalue;
    while (pos < sz) {
        lisp->handlingutf8->getchar(content, localvalue, pos);
        resultat = localvalue + resultat;
    }

    if (duplicate)
        return new Stringbyte(resultat);
    
    content = resultat;
    return this;
}

// duplicate is not taking into account for LList
// there are two many cases where it creates dangling structures...

//------------------------------------------------------------------------------------------
Element* Element::protected_index(LispE* lisp,li_long i) {
    return null_;
}

Element* Element::protected_index(LispE* lisp, u_ustring&) {
    return null_;
}

Element* Element::protected_index(LispE* lisp, double k) {
    return null_;
}

Element* String::protected_index(LispE* lisp,li_long i) {
    if (i >= 0 && i < content.size())
        return lisp->provideString(content[i]);
    return null_;
}

Element* Stringbyte::protected_index(LispE* lisp,li_long i) {
    if (i >= 0 && i < size()) {
        string res;
        lisp->handlingutf8->getAtchar(content, res, i);
        return new Stringbyte(res);
    }
    return null_;
}

//------------------------------------------------------------------------------------------
Element* Element::last_element(LispE* lisp) {
    return null_;
}

Element* String::last_element(LispE* lisp) {
    if (!content.size())
        return null_;
    wchar_t c = content.back();
    return lisp->provideString(c);
}

Element* Stringbyte::last_element(LispE* lisp) {
    if (!content.size())
        return null_;
    long sz = size() - 1;
    string res;
    lisp->handlingutf8->getAtchar(content, res, sz);
    return new Stringbyte(res);
}

//------------------------------------------------------------------------------------------
Element* Element::value_on_index(LispE* lisp, long i) {
    return null_;
}

Element* String::value_on_index(LispE* lisp, long i) {
    if (i >= 0 && i < content.size())
        return lisp->provideString(content[i]);
    return null_;
}

Element* Stringbyte::value_on_index(LispE* lisp, long i) {
    if (i >= 0 && i < content.size())
        return new Stringbyte(content[i]);
    return null_;
}

Element* Element::value_from_index(LispE* lisp, long i) {
    return null_;
}

Element* String::value_from_index(LispE* lisp, long i) {
    return lisp->provideString(content[i]);
}

Element* Stringbyte::value_from_index(LispE* lisp, long i) {
    return new Stringbyte(content[i]);
}

//------------------------------------------------------------------------------------------

Element* Element::value_on_index(wstring& k, LispE* lisp) {
    return null_;
}

Element* Element::value_on_index(u_ustring& k, LispE* lisp) {
    return null_;
}

//------------------------------------------------------------------------------------------

Element* Element::value_on_index(double k, LispE* lisp) {
    return null_;
}

//------------------------------------------------------------------------------------------

Element* Element::value_on_index(LispE* lisp, Element* i) {
    return null_;
}

Element* String::value_on_index(LispE* lisp, Element* ix) {
    long i = ix->checkInteger(lisp);
    if (i < 0)
        i = content.size() + i;
    
    if (i >= 0 && i < content.size())
        return lisp->provideString(content[i]);
    return null_;
}

Element* Stringbyte::value_on_index(LispE* lisp, Element* ix) {
    long i = ix->checkInteger(lisp);
    if (i < 0)
        i = content.size() + i;
    
    if (i >= 0 && i < content.size())
        return new Stringbyte(content[i]);
    return null_;
}

//------------------------------------------------------------------------------------------
Element* Element::protected_index(LispE* lisp,Element*) {
    throw new Errorstack(lisp, "Error: value cannot be access through index");
}

Element* String::protected_index(LispE* lisp, Element* ix) {
    long i = ix->checkInteger(lisp);
    
    if (i < 0)
        i = content.size() + i;
    
    if (i >= 0 && i < content.size())
        return lisp->provideString(content[i]);
    throw new Errorstack(lisp, "Error: index out of bounds");
}

Element* Stringbyte::protected_index(LispE* lisp, Element* ix) {
    long i = ix->checkInteger(lisp);
    
    long sz = size();
    if (i < 0)
        i = sz + i;
    
    if (i >= 0 && i < sz) {
        string res;
        lisp->handlingutf8->getAtchar(content, res, i);
        return new Stringbyte(res);
    }
    throw new Errorstack(lisp, "Error: index out of bounds");
}

//------------------------------------------------------------------------------------------
Element* Element::join_in_list(LispE* lisp, u_ustring& sep) {
    throw new Errorstack(lisp, "Error: 'join' can only be used for lists");
}

//------------------------------------------------------------------------------------------
Element* Element::charge(LispE* lisp, string chemin) {
    return emptyatom_;
}

Element* Element::chargebin(LispE* lisp, string chemin) {
    return emptylist_;
}

//------------------------------------------------------------------------------------------
Element* Element::replace(LispE* lisp, long i, Element* e) {
    throw new Errorstack(lisp, "Error: cannot modify this element");
}

Element* String::replace(LispE* lisp, Element* idx, Element* e) {
    if (idx->isString()) {
        u_ustring src = idx->asUString(lisp);
        long i = content.find(src);
        if (i == -1)
            return this;
        content = content.substr(0,i) + e->asUString(lisp) + content.substr(i + src.size(), content.size());
        return this;
    }
    return replace(lisp, idx->asInteger(), e);
}

Element* String::replace(LispE* lisp, long i, Element* e) {
    if (i < 0) {
        i += content.size();
        if (i < 0)
            throw new Errorstack(lisp, "Error: index out of bounds");
    }
    
    if (i >= content.size()) {
        content += e->asUString(lisp);
    }
    else {
        u_ustring c = content.substr(0, i);
        c += e->asUString(lisp);
        c += content.substr(i+1, content.size());
        content = c;
    }
    return this;
}

Element* Stringbyte::replace(LispE* lisp, Element* idx, Element* e) {
    if (idx->isString()) {
        string src = idx->toString(lisp);
        long i = content.find(src);
        if (i == -1)
            return this;
        content = content.substr(0,i) + e->toString(lisp) + content.substr(i + src.size(), content.size());        
        return this;
    }
    return replace(lisp, idx->asInteger(), e);
}

Element* Stringbyte::replace(LispE* lisp, long i, Element* e) {
    if (i < 0) {
        i += content.size();
        if (i < 0)
            throw new Errorstack(lisp, "Error: index out of bounds");
    }

    if (i >= content.size()) {
        content += e->toString(lisp);
    }
    else {
        string c = content.substr(0, i);
        c += e->toString(lisp);
        c += content.substr(i+1, content.size());
        content = c;
    }
    return this;
}

//------------------------------------------------------------------------------------------

wstring Infinitelist::asString(LispE* lisp) {
    wstring tampon(L"(repeat ");
    tampon += value->asString(lisp);
    tampon += L")";
    return tampon;
}

wstring Cyclelist::asString(LispE* lisp) {
    wstring tampon(L"(cycle ");
    tampon += value->asString(lisp);
    tampon += L")";
    return tampon;
}

wstring Infiniterangenumber::asString(LispE* lisp) {
    std::wstringstream str;
    str << L"(irange " << initial_value << " " << increment << L")";
    return str.str();
}

wstring Infiniterangeinteger::asString(LispE* lisp) {
    std::wstringstream str;
    str << L"(irange " << initial_value << " " << increment << L")";
    return str.str();
}

wstring Error::asString(LispE* lisp) {
    if (lisp != NULL && lisp->delegation->i_current_file != -1) {
        string s = lisp->delegation->allfiles_names[lisp->delegation->i_current_file];
        wstring w;
        s_utf8_to_unicode(w, s, s.size());
        std::wstringstream msg;
        if (lisp->delegation->i_parenthesis_stack.size() > 1) {
            msg << message << L" in: " << w << ":\n";
            for (auto& i : lisp->delegation->i_parenthesis_stack) {
                msg << L" opening not closed, line: " << i << "\n";
            }
        }
        else {
            if (lisp->delegation->i_parenthesis_stack.size() == 1) {
                long i = lisp->delegation->i_parenthesis_stack.back();
                msg << message << L" in: " << w << ":\n";
                if (i < 0)
                    msg << L" One closing parenthesis too many, line: " << i*-1 << "\n";
                else
                    msg << L" opening not closed, line: " << i << "\n";
            }
            else
                msg << message << L", line: " << lisp->delegation->i_current_line << L" in: " << w;
        }
        return msg.str();
    }
    else
        return message;
}
//------------------------------------------------------------------------------------------
u_ustring Atomefonction::asUString(LispE* lisp) {
    return lisp->asUString(function_label);
}

u_ustring Infinitelist::asUString(LispE* lisp) {
    u_ustring tampon(U"(repeat ");
    tampon += value->asUString(lisp);
    tampon += U")";
    return tampon;
}

u_ustring Cyclelist::asUString(LispE* lisp) {
    u_ustring tampon(U"(cycle ");
    tampon += value->asUString(lisp);
    tampon += U")";
    return tampon;
}

//------------------------------------------------------------------------------------------
bool Element::check_arity(LispE* lisp, unsigned long arity) {
    if (type == t_atom)
        return eval(lisp)->check_arity(lisp, arity);
    if (type < l_final)
        return lisp->delegation->sameArity(type, arity);
    return false;
}

//------------------------------------------------------------------------------------------

//------------------------------------------------------------------------------------------
Element* Element::equal(LispE* lisp, Element* e) {
    return booleans_[(e==this)];
}

Element* Atome::equal(LispE* lisp, Element* e) {
    return booleans_[(e->label() == atome)];
}

Element* Maybe::equal(LispE* lisp, Element* e) {
    return booleans_[(e->label() == t_error)];
}

Element* String::equal(LispE* lisp, Element* e) {
    return booleans_[((e->type == t_string || e->type == t_longstring) && content == ((String*)e)->content)];
}

Element* Stringbyte::equal(LispE* lisp, Element* e) {
    return booleans_[(e->type == t_stringbyte && content == ((Stringbyte*)e)->content)];
}

Element* Number::equal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[e->egal(this)];
    return booleans_[(e->isNumber() && content == e->asNumber())];
}

Element* Float::equal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[e->egal(this)];
    return booleans_[(e->isNumber() && content == e->asFloat())];
}

Element* Short::equal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[e->egal(this)];
    return booleans_[(e->isFloating()?asFloat() == e->asFloat():(e->isNumber() && content == e->asShort()))];
}

Element* Complexe::equal(LispE* lisp, Element* e) {
    return booleans_[(e->type == t_complex && content == ((Complexe*)e)->content)];
}

Element* Integer::equal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[e->egal(this)];
    return booleans_[(e->isFloating()?asNumber() == e->asNumber():(e->isNumber() && content == e->asInteger()))];
}

bool Element::egal(Element* e) {
    return (e==this);
}

bool Atome::egal(Element* e) {
    return (e->label() == atome);
}

bool Maybe::egal(Element* e) {
    return (e->label() == t_error);
}

bool String::egal(Element* e) {
    return ((e->type == t_string || e->type == t_longstring) && content == ((String*)e)->content);
}

bool Stringbyte::egal(Element* e) {
    return (e->type == t_stringbyte && content == ((Stringbyte*)e)->content);
}

bool Number::egal(Element* e) {
    if (e->type == t_longinteger)
        return e->egal(this);
    return (e->isNumber() && content == e->asNumber());
}

bool Float::egal(Element* e) {
    if (e->type == t_longinteger)
        return e->egal(this);
    return (e->isNumber() && content == e->asFloat());
}

bool Short::egal(Element* e) {
    if (e->type == t_longinteger)
        return e->egal(this);
    return (e->isFloating()?asFloat() == e->asFloat():(e->isNumber() && content == e->asShort()));
}

bool Complexe::egal(Element* e) {
   return (e->type == t_complex && content == ((Complexe*)e)->content);
}

                      
bool Integer::egal(Element* e) {
    if (e->type == t_longinteger)
        return e->egal(this);
    return(e->isFloating()?asNumber() == e->asNumber():(e->isNumber() && content == e->asInteger()));
}

//------------------------------------------------------------------------------------------
Element* Element::less(LispE* lisp, Element* e) {
    return False_;
}

Element* Element::compare(LispE* lisp, Element* e) {
    return null_;
}

Element* Element::lessorequal(LispE* lisp, Element* e){
    return False_;
}

Element* Element::more(LispE* lisp, Element* e) {
    return False_;
}

Element* Element::moreorequal(LispE* lisp, Element* e) {
    return False_;
}

Element* String::less(LispE* lisp, Element* e) {
    return booleans_[content < e->asUString(lisp)];
}

Element* String::compare(LispE* lisp, Element* e) {
    u_ustring v = e->asUString(lisp);
    int16_t test = (content == v) + (content < v) * 2;
    return lisp->delegation->_COMPARE_BOOLEANS[test];
}

Element* String::lessorequal(LispE* lisp, Element* e){
    return booleans_[content <= e->asUString(lisp)];
}

Element* String::more(LispE* lisp, Element* e) {
    return booleans_[content > e->asUString(lisp)];
}

Element* String::moreorequal(LispE* lisp, Element* e) {
    return booleans_[content >= e->asUString(lisp)];
}

Element* Stringbyte::less(LispE* lisp, Element* e) {
    return booleans_[content < e->toString(lisp)];
}

Element* Stringbyte::compare(LispE* lisp, Element* e) {
    string v = e->toString(lisp);
    int16_t test = (content == v) + (content < v) * 2;
    return lisp->delegation->_COMPARE_BOOLEANS[test];
}

Element* Stringbyte::lessorequal(LispE* lisp, Element* e){
    return booleans_[content <= e->toString(lisp)];
}

Element* Stringbyte::more(LispE* lisp, Element* e) {
    return booleans_[content > e->toString(lisp)];
}

Element* Stringbyte::moreorequal(LispE* lisp, Element* e) {
    return booleans_[content >= e->toString(lisp)];
}


Element* Number::less(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) == 1];
    return booleans_[content < e->asNumber()];
}

Element* Number::compare(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        int c = ((LongInteger*)e)->compare_with(this);
        if (c == 2)
            throw new Errorstack(lisp, "Error: cannot compare these values");
        c = -c;
        return lisp->delegation->_COMPARE_BOOLEANS[(c == 0) + (c < 0) * 2];
    }
    double v = e->asNumber();
    int16_t test = (content == v) + (content < v) * 2;
    return lisp->delegation->_COMPARE_BOOLEANS[test];
}

Element* Float::less(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) == 1];
    return booleans_[content < e->asFloat()];
}

Element* Float::compare(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        int c = ((LongInteger*)e)->compare_with(this);
        if (c == 2)
            throw new Errorstack(lisp, "Error: cannot compare these values");
        c = -c;
        return lisp->delegation->_COMPARE_BOOLEANS[(c == 0) + (c < 0) * 2];
    }
    float v = e->asFloat();
    int16_t test = (content == v) + (content < v) * 2;
    return lisp->delegation->_COMPARE_BOOLEANS[test];
}

Element* Float::lessorequal(LispE* lisp, Element* e){
    if (e->type == t_longinteger) {
        int c = ((LongInteger*)e)->compare_with(this);
        return booleans_[c == 0 || c == 1];
    }
    return booleans_[content <= e->asFloat()];
}

Element* Number::lessorequal(LispE* lisp, Element* e){
    if (e->type == t_longinteger) {
        int c = ((LongInteger*)e)->compare_with(this);
        return booleans_[c == 0 || c == 1];
    }
    return booleans_[content <= e->asNumber()];
}

Element* Float::more(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) == -1];
    return booleans_[content > e->asFloat()];
}

Element* Number::more(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) == -1];
    return booleans_[content > e->asNumber()];
}

Element* Float::moreorequal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        int c = ((LongInteger*)e)->compare_with(this);
        return booleans_[c == 0 || c == -1];
    }
    return booleans_[content >= e->asFloat()];
}

Element* Number::moreorequal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        int c = ((LongInteger*)e)->compare_with(this);
        return booleans_[c == 0 || c == -1];
    }
    return booleans_[content >= e->asNumber()];
}

Element* Integer::less(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) > 0];
    return (e->isFloating()?booleans_[asNumber() < e->asNumber()]:booleans_[content < e->asInteger()]);
}

Element* Integer::compare(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        int c = -((LongInteger*)e)->compare_with(this);
        return lisp->delegation->_COMPARE_BOOLEANS[(c == 0) + (c < 0) * 2];
    }
    li_long v = e->asInteger();
    int16_t test = (content == v) + (content < v) * 2;
    return lisp->delegation->_COMPARE_BOOLEANS[test];
}


char compare_complex(std::complex<double>& c, std::complex<double>& v, char cmp) {
    switch (cmp) {
        case 0:
            return (c.real() < v.real() && c.imag() < v.imag());
        case 1:
            return (c.real() <= v.real() && c.imag() <= v.imag());
        case 2:
            return (c.real() > v.real() && c.imag() > v.imag());
        case 3:
            return (c.real() >= v.real() && c.imag() >= v.imag());
        default:
            return ((c == v) + 2*(c.real() < v.real() && c.imag() < v.imag()));
    }
}

Element* Complexe::less(LispE* lisp, Element* e) {
    return booleans_[e->type == t_complex && compare_complex(content, ((Complexe*)e)->content, 0) == -1];
}

Element* Short::compare(LispE* lisp, Element* e) {
    if (e->type == t_longinteger) {
        int c = -((LongInteger*)e)->compare_with(this);
        return lisp->delegation->_COMPARE_BOOLEANS[(c == 0) + (c < 0) * 2];
    }
    int16_t v = e->asShort();
    int16_t test = (content == v) + (content < v) * 2;
    return lisp->delegation->_COMPARE_BOOLEANS[test];
}

Element* Complexe::compare(LispE* lisp, Element* e) {
    if (e->type == t_complex) {
        int16_t test = compare_complex(content, ((Complexe*)e)->content, 4);
        return lisp->delegation->_COMPARE_BOOLEANS[test];
    }
    else
        throw new Errorstack(lisp, "Error: cannot compare these values");
}

Element* Short::less(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) > 0];
    return (e->isFloating()?booleans_[asFloat() < e->asFloat()]:booleans_[content < e->asShort()]);
}

Element* Short::lessorequal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) >= 0];
    return (e->isFloating()?booleans_[asFloat() <= e->asFloat()]:booleans_[content <= e->asShort()]);
}

Element* Complexe::lessorequal(LispE* lisp, Element* e) {
    return booleans_[e->type == t_complex && compare_complex(content, ((Complexe*)e)->content, 1) == -1];
}

Element* Integer::lessorequal(LispE* lisp, Element* e){
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) >= 0];
    return (e->isFloating()?booleans_[asNumber() <= e->asNumber()]:booleans_[content <= e->asInteger()]);
}

Element* Integer::more(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) < 0];
    return (e->isFloating()?booleans_[asNumber() > e->asNumber()]:booleans_[content > e->asInteger()]);}

Element* Integer::moreorequal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) <= 0];
    return (e->isFloating()?booleans_[asNumber() >= e->asNumber()]:booleans_[content >= e->asInteger()]);
}

Element* Short::more(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) < 0];
    return (e->isFloating()?booleans_[asFloat() > e->asFloat()]:booleans_[content > e->asShort()]);
}

Element* Complexe::more(LispE* lisp, Element* e) {
    return booleans_[e->type == t_complex && compare_complex(content, ((Complexe*)e)->content, 2) == -1];
}

Element* Short::moreorequal(LispE* lisp, Element* e) {
    if (e->type == t_longinteger)
        return booleans_[((LongInteger*)e)->compare_with(this) <= 0];
    return (e->isFloating()?booleans_[asFloat() >= e->asFloat()]:booleans_[content >= e->asShort()]);
}

Element* Complexe::moreorequal(LispE* lisp, Element* e) {
    return booleans_[e->type == t_complex && compare_complex(content, ((Complexe*)e)->content, 3) == -1];
}

//------------------------------------------------------------------------------------------
Element* Element::plus(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '+' with these operands");
}

Element* Element::bit_not(LispE* lisp) {
    throw new Errorstack(lisp, "Error: cannot evaluate '~' for this operand");
}

Element* Element::bit_and(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '&' with these operands");
}

Element* Element::bit_and_not(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '&' with these operands");
}

Element* Element::bit_or(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '|' with these operands");
}

Element* Element::bit_xor(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '^' with these operands");
}

Element* Element::minus(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '-' with these operands");
}

Element* Element::multiply(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '*' with these operands");
}

Element* Element::divide(LispE* lisp, Element* e)  {
    throw new Errorstack(lisp, "Error: cannot evaluate '/' with these operands");
}

Element* Element::mod(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '%' with these operands");
}

Element* Element::power(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '^^' with these operands");
}

Element* Element::leftshift(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '<<' with these operands");
}

Element* Element::rightshift(LispE* lisp, Element* e) {
    throw new Errorstack(lisp, "Error: cannot evaluate '>>' with these operands");
}

Element* String::plus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->plus(lisp, e);
    }
    
    if (status != s_constant) {
        content += e->asUString(lisp);
        return this;
    }
    u_ustring c = content + e->asUString(lisp);
    return lisp->provideString(c);
}

Element* Stringbyte::plus(LispE* lisp, Element* e) {
    if (e->isList()) {
        Element* n = e->newInstance(this);
        release();
        return n->plus(lisp, e);
    }
    
    if (status != s_constant) {
        content += e->toString(lisp);
        return this;
    }
    string c = content + e->toString(lisp);
    return new Stringbyte(c);
}

//------------------------------------------------------------------------------------------
Element* Element::extraction(LispE* lisp, List* l) {
    return null_;
}

Element* String::extraction(LispE* lisp, List* liste) {
    Element* e_from = liste->liste[2];
    
    long from;
    long firstisString = -1;
    int16_t nxt = 3;
    int16_t ty;
    switch (e_from->label()) {
        case l_minus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-'");
            break;
        case l_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '+'");
            break;
        case l_minus_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-+'");
            break;
        default:
            e_from = e_from->eval(lisp);
            ty = e_from->type;
    }
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.find(ch);
            if (from == -1)
                return emptystring_;
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_plus_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.find(ch);
            if (from == -1)
                return emptystring_;
            firstisString = ch.size();
            break;
        }
        case t_minus_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return emptystring_;
            //We skip the first characters
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_minus_plus_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return emptystring_;
            firstisString = ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            from = e_from->asInteger();
            if (from < 0)
                from = content.size() + from;
            break;
        default:
            e_from->release();
            throw new Errorstack(lisp, "Error: cannot use the first position in 'extract'");
    }
    
    e_from->release();
    
    if (from < 0 || from >= content.size())
        return emptystring_;
    
    Element* e_upto;
    if (nxt == liste->size()) {
        e_upto = terminal_;
        ty = l_terminal;
    }
    else
        e_upto = liste->liste[nxt];
    
    switch (e_upto->label()) {
        case l_minus:
            if (nxt == liste->size() - 1) {
                e_upto = terminal_;
                ty = l_terminal;
            }
            else {
                e_upto = liste->liste[nxt+1]->eval(lisp);
                ty = e_upto->type;
                if (ty == t_string || ty == t_longstring)
                    ty = t_minus_string;
                else
                    throw new Errorstack(lisp, "Error: Wrong value after second operator: '-'");
            }
            break;
        case l_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_upto->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '+'");
            break;
        case l_minus_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '-+'");
            break;
        case l_terminal:
            break;
        default:
            e_upto = e_upto->eval(lisp);
            ty = e_upto->type;
    }
    
    long upto;
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            if (firstisString == -1) firstisString = 0;
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return emptystring_;
            break;
        }
        case t_plus_string: {
            if (firstisString == -1) firstisString = 0;
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return emptystring_;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_minus_string: {
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return emptystring_;
            break;
        }
        case t_minus_plus_string: {
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return emptystring_;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            upto = e_upto->asInteger();
            if (firstisString != -1 && upto > 0) {
                //in this case upto is a number of characters, not a position
                upto += from + firstisString;
            }
            else {
                if (upto < 0) {
                    //We start from the end...
                    upto = content.size() + upto;
                }
            }
            break;
        case l_terminal:
            upto = content.size();
            break;
        default:
            e_upto->release();
            throw new Errorstack(lisp, "Error: cannot use the second position in 'extract'");
    }
    
    e_upto->release();
    if (upto <= from)
        return emptystring_;
    
    if (upto > content.size())
        upto = content.size();
    u_ustring remplace = content.substr(from, upto - from);
    return lisp->provideString(remplace);
}

Element* Stringbyte::extraction(LispE* lisp, List* liste) {
    Element* e_from = liste->liste[2];
    
    long from;
    long firstisString = -1;
    int16_t nxt = 3;
    int16_t ty;
    switch (e_from->label()) {
        case l_minus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-'");
            break;
        case l_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '+'");
            break;
        case l_minus_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-+'");
            break;
        default:
            e_from = e_from->eval(lisp);
            ty = e_from->type;
    }
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            string ch = e_from->toString(lisp);
            from = content.find(ch);
            if (from == -1)
                return emptystring_;
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_plus_string: {
            string ch = e_from->toString(lisp);
            from = content.find(ch);
            if (from == -1)
                return emptystring_;
            firstisString = ch.size();
            break;
        }
        case t_minus_string: {
            string ch = e_from->toString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return emptystring_;
            //We skip the first characters
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_minus_plus_string: {
            string ch = e_from->toString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return emptystring_;
            firstisString = ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            //We transform an character position into a byte position
            from = lisp->handlingutf8->charTobyte(content, e_from->asInteger());
            if (from < 0)
                from = content.size() + from;
            break;
        default:
            e_from->release();
            throw new Errorstack(lisp, "Error: cannot use the first position in 'extract'");
    }
    
    e_from->release();
    
    if (from < 0 || from >= content.size())
        return emptystring_;
    
    Element* e_upto;
    if (nxt == liste->size()) {
        e_upto = terminal_;
        ty = l_terminal;
    }
    else
        e_upto = liste->liste[nxt];
    
    switch (e_upto->label()) {
        case l_minus:
            if (nxt == liste->size() - 1) {
                e_upto = terminal_;
                ty = l_terminal;
            }
            else {
                e_upto = liste->liste[nxt+1]->eval(lisp);
                ty = e_upto->type;
                if (ty == t_string || ty == t_longstring)
                    ty = t_minus_string;
                else
                    throw new Errorstack(lisp, "Error: Wrong value after second operator: '-'");
            }
            break;
        case l_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_upto->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '+'");
            break;
        case l_minus_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '-+'");
            break;
        case l_terminal:
            break;
        default:
            e_upto = e_upto->eval(lisp);
            ty = e_upto->type;
    }
    
    long upto;
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            if (firstisString == -1) firstisString = 0;
            string ch = e_upto->toString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return emptystring_;
            break;
        }
        case t_plus_string: {
            if (firstisString == -1) firstisString = 0;
            string ch = e_upto->toString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return emptystring_;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_minus_string: {
            string ch = e_upto->toString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return emptystring_;
            break;
        }
        case t_minus_plus_string: {
            string ch = e_upto->toString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return emptystring_;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            upto = lisp->handlingutf8->charTobyte(content, e_upto->asInteger());
            if (firstisString != -1 && upto > 0) {
                //in this case upto is a number of characters, not a position
                upto += from + firstisString;
            }
            else {
                if (upto < 0) {
                    //We start from the end...
                    upto = content.size() + upto;
                }
            }
            break;
        case l_terminal:
            upto = content.size();
            break;
        default:
            e_upto->release();
            throw new Errorstack(lisp, "Error: cannot use the second position in 'extract'");
    }
    
    e_upto->release();
    if (upto <= from)
        return emptystring_;
    
    if (upto > content.size())
        upto = content.size();
    string remplace = content.substr(from, upto - from);
    return new Stringbyte(remplace);
}
//------------------------------------------------------------------------------------------
Element* Element::replace_in(LispE* lisp, List* l) {
    return this;
}

Element* String::replace_in(LispE* lisp, List* liste) {
    Element* e_from = liste->liste.back()->eval(lisp);
    u_ustring last = e_from->asUString(lisp);
    e_from->release();
    
    e_from = liste->liste[2];
    
    long from;
    long firstisString = -1;
    int16_t nxt = 3;
    int16_t ty;
    switch (e_from->label()) {
        case l_minus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-'");
            break;
        case l_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '+'");
            break;
        case l_minus_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-+'");
            break;
        default:
            e_from = e_from->eval(lisp);
            ty = e_from->type;
    }
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.find(ch);
            if (from == -1)
                return this;
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_plus_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.find(ch);
            if (from == -1)
                return this;
            firstisString = ch.size();
            break;
        }
        case t_minus_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return this;
            //We skip the first characters
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_minus_plus_string: {
            u_ustring ch = e_from->asUString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return this;
            firstisString = ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            from = e_from->asInteger();
            if (from < 0)
                from = content.size() + from;
            break;
        default:
            e_from->release();
            throw new Errorstack(lisp, "Error: cannot use the first position in 'setrange'");
    }
    
    e_from->release();
    
    if (from < 0 || from >= content.size())
        return this;
    
    Element* e_upto;
    if (nxt == liste->size() - 1) {
        e_upto = terminal_;
        ty = l_terminal;
    }
    else
        e_upto = liste->liste[nxt];
    
    switch (e_upto->label()) {
        case l_minus:
            if (nxt == liste->size() - 1) {
                e_upto = terminal_;
                ty = l_terminal;
            }
            else {
                e_upto = liste->liste[nxt+1]->eval(lisp);
                ty = e_upto->type;
                if (ty == t_string || ty == t_longstring)
                    ty = t_minus_string;
                else
                    throw new Errorstack(lisp, "Error: Wrong value after second operator: '-'");
            }
            break;
        case l_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_upto->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '+'");
            break;
        case l_minus_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '-+'");
            break;
        case l_terminal:
            break;
        default:
            e_upto = e_upto->eval(lisp);
            ty = e_upto->type;
    }
    
    long upto;
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            if (firstisString == -1) firstisString = 0;
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return this;
            break;
        }
        case t_plus_string: {
            if (firstisString == -1) firstisString = 0;
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return this;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_minus_string: {
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return this;
            break;
        }
        case t_minus_plus_string: {
            u_ustring ch = e_upto->asUString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return this;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            upto = e_upto->asInteger();
            if (firstisString != -1 && upto > 0) {
                //in this case upto is a number of characters, not a position
                upto += from + firstisString;
            }
            else {
                if (upto < 0) {
                    //We start from the end...
                    upto = content.size() + upto;
                }
            }
            break;
        case l_terminal:
            upto = content.size();
            break;
        default:
            e_upto->release();
            throw new Errorstack(lisp, "Error: cannot use the second position in 'setrange'");
    }
    
    e_upto->release();
    if (upto <= from)
        return this;
    
    if (upto > content.size())
        upto = content.size();
    u_ustring result = content.substr(0, from);
    result += last;
    result += content.substr(upto, content.size());
    return lisp->provideString(result);
}

Element* Stringbyte::replace_in(LispE* lisp, List* liste) {
    Element* e_from = liste->liste.back()->eval(lisp);
    string last = e_from->toString(lisp);
    e_from->release();
    
    e_from = liste->liste[2];
    
    long from;
    long firstisString = -1;
    int16_t nxt = 3;
    int16_t ty;
    switch (e_from->label()) {
        case l_minus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-'");
            break;
        case l_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '+'");
            break;
        case l_minus_plus:
            e_from = liste->liste[3]->eval(lisp);
            nxt = 4;
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after first operator: '-+'");
            break;
        default:
            e_from = e_from->eval(lisp);
            ty = e_from->type;
    }
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            string ch = e_from->toString(lisp);
            from = content.find(ch);
            if (from == -1)
                return this;
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_plus_string: {
            string ch = e_from->toString(lisp);
            from = content.find(ch);
            if (from == -1)
                return this;
            firstisString = ch.size();
            break;
        }
        case t_minus_string: {
            string ch = e_from->toString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return this;
            //We skip the first characters
            from += ch.size();
            firstisString = 0;
            break;
        }
        case t_minus_plus_string: {
            string ch = e_from->toString(lisp);
            from = content.rfind(ch, content.size());
            if (from == -1)
                return this;
            firstisString = ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            from = lisp->handlingutf8->charTobyte(content, e_from->asInteger());
            if (from < 0)
                from = content.size() + from;
            break;
        default:
            e_from->release();
            throw new Errorstack(lisp, "Error: cannot use the first position in 'setrange'");
    }
    
    e_from->release();
    
    if (from < 0 || from >= content.size())
        return this;
    
    Element* e_upto;
    if (nxt == liste->size() - 1) {
        e_upto = terminal_;
        ty = l_terminal;
    }
    else
        e_upto = liste->liste[nxt];
    
    switch (e_upto->label()) {
        case l_minus:
            if (nxt == liste->size() - 1) {
                e_upto = terminal_;
                ty = l_terminal;
            }
            else {
                e_upto = liste->liste[nxt+1]->eval(lisp);
                ty = e_upto->type;
                if (ty == t_string || ty == t_longstring)
                    ty = t_minus_string;
                else
                    throw new Errorstack(lisp, "Error: Wrong value after second operator: '-'");
            }
            break;
        case l_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_upto->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '+'");
            break;
        case l_minus_plus:
            e_upto = liste->liste[nxt+1]->eval(lisp);
            ty = e_from->type;
            if (ty == t_string || ty == t_longstring)
                ty = t_minus_plus_string;
            else
                throw new Errorstack(lisp, "Error: Wrong value after second operator: '-+'");
            break;
        case l_terminal:
            break;
        default:
            e_upto = e_upto->eval(lisp);
            ty = e_upto->type;
    }
    
    long upto;
    
    switch (ty) {
        case t_stringbyte:
        case t_longstring:
        case t_string: {
            if (firstisString == -1) firstisString = 0;
            string ch = e_upto->toString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return this;
            break;
        }
        case t_plus_string: {
            if (firstisString == -1) firstisString = 0;
            string ch = e_upto->toString(lisp);
            upto = content.find(ch, from + firstisString);
            if (upto == -1)
                return this;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_minus_string: {
            string ch = e_upto->toString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return this;
            break;
        }
        case t_minus_plus_string: {
            string ch = e_upto->toString(lisp);
            upto = content.rfind(ch, content.size());
            if (upto == -1)
                return this;
            //All characters are integrated
            upto += ch.size();
            break;
        }
        case t_float:
        case t_short:
        case t_integer:
        case t_number:
            upto = lisp->handlingutf8->charTobyte(content, e_upto->asInteger());
            if (firstisString != -1 && upto > 0) {
                //in this case upto is a number of characters, not a position
                upto += from + firstisString;
            }
            else {
                if (upto < 0) {
                    //We start from the end...
                    upto = content.size() + upto;
                }
            }
            break;
        case l_terminal:
            upto = content.size();
            break;
        default:
            e_upto->release();
            throw new Errorstack(lisp, "Error: cannot use the second position in 'setrange'");
    }
    
    e_upto->release();
    if (upto <= from)
        return this;
    
    if (upto > content.size())
        upto = content.size();
    string result = content.substr(0, from);
    result += last;
    result += content.substr(upto, content.size());
    return new Stringbyte(result);
}
//------------------------------------------------------------------------------------------
void Listincode::protecting(bool protection, LispE* lisp) {
    if (protection) {
        if (status == s_constant)
            status = s_protect;
    }
    else {
        if (status == s_protect) {
            status = s_constant;
            //lisp->storeforgarbage(this);
        }
    }
    
    for (long i = 0; i < liste.size(); i++)
        liste[i]->protecting(protection, lisp);
}
//------------------------------------------------------------------------------------------

//------------------------------------------------------------------------------------------
Element* Element::asList(LispE* lisp, List* l) {
    l->append(copying(false));
    return l;
}

Element* String::asList(LispE* lisp, List* courant) {
    Tokenizer parse;
    
    parse.asList = true;
    lisp_code retour = lisp->segmenting(content, parse);
    if (!parse.tokens.size())
        return emptylist_;
    
    long index = 0;
    switch (retour) {
        case e_error_brace:
            throw new Errorstack(lisp, "Error: braces do not balance");
        case e_error_bracket:
            throw new Errorstack(lisp, "Error: brackets do not balance");
        case e_error_parenthesis:
            throw new Errorstack(lisp, "Error: parentheses do not balance");
        case e_error_string:
            throw new Errorstack(lisp, "Error: missing end of string");
        default:
            index = 0;
    }
    
    return lisp->syntaxTree(courant, parse, index, false);
}

Element* Stringbyte::asList(LispE* lisp, List* courant) {
    Tokenizer parse;
    
    parse.asList = true;
    u_ustring c = asUString(lisp);
    lisp_code retour = lisp->segmenting(c, parse);
    if (!parse.tokens.size())
        return emptylist_;
    
    long index = 0;
    switch (retour) {
        case e_error_brace:
            throw new Errorstack(lisp, "Error: braces do not balance");
        case e_error_bracket:
            throw new Errorstack(lisp, "Error: brackets do not balance");
        case e_error_parenthesis:
            throw new Errorstack(lisp, "Error: parentheses do not balance");
        case e_error_string:
            throw new Errorstack(lisp, "Error: missing end of string");
        default:
            index = 0;
    }
    
    return lisp->syntaxTree(courant, parse, index, false);
}


//------------------------------------------------------------------------------------------
//For running car/cdr, everything that is not List is an error
Element* Element::cadr(LispE* lisp, Element*) {
    throw new Errorstack(lisp, "Error: No more elements to traverse with 'cad..r'");
}

Element* Element::car(LispE* lisp) {
    u_ustring err = U"Error: You cannot apply 'car' to: '";
    err += asUString(lisp);
    err += U"'";
    throw new Errorstack(lisp, err);
}

Element* Element::cdr(LispE* lisp) {
    u_ustring err = U"Error: You cannot apply 'cdr' to: '";
    err += asUString(lisp);
    err += U"'";
    throw new Errorstack(lisp, err);
}

Element* String::car(LispE* lisp) {
    if (content.size() == 0)
        throw new Errorstack(lisp, "Error: Empty string");
    return lisp->provideString(content[0]);
}

Element* String::cdr(LispE* lisp) {
    if (content.size() == 0)
        throw new Errorstack(lisp, "Error: Empty string");
    u_ustring w = content.substr(1, content.size()-1);
    return lisp->provideString(w);
}

Element* Stringbyte::car(LispE* lisp) {
    if (content.size() == 0)
        throw new Errorstack(lisp, "Error: Empty string");
    long i = 0;
    return new Stringbyte(lisp->handlingutf8->getachar(content, i));
}

Element* Stringbyte::cdr(LispE* lisp) {
    if (content.size() == 0)
        throw new Errorstack(lisp, "Error: Empty string");
    long i = c_test_utf8(content, 0) + 1;
    string w = content.substr(i, content.size()-i);
    return new Stringbyte(w);
}

Element* Element::cadr(LispE* lisp, u_ustring& actions) {
    u_ustring err = U"Error: You cannot apply 'car' or 'cdr' to: '";
    err += asUString(lisp);
    err += U"'";
    throw new Errorstack(lisp, err);
}

//cadr and cdr do not take into account cycles
//They are bounded by the number of times cdr is called...
//Beware that in the case of recursive calls, you cannot
//expect cadr to return an empty list if there is a cycle within
//This is the main difference with loop, which will detect a cycle and stop

Element* String::cadr(LispE* lisp, u_ustring& action) {
    long pos = 0;
    long sz = size();
    long i;
    u_ustring u;
    
    for (i = action.size() - 1; i>= 0; i--) {
        if (action[i] == 'a') {
            if (i)
                throw new Errorstack(lisp, "Error: cannot apply 'car/cdr' to one character");
            u = content[pos];
            return lisp->provideString(u);
        }
        else {
            if (pos == sz)
                throw new Errorstack(lisp, "Error: No more elements to traverse with 'cad..r'");
            pos++;
        }
    }
    
    if (pos) {
        if (pos == sz)
            return null_;
        u = content.substr(pos, sz);
        return lisp->provideString(u);
    }
    
    return null_;
}


Element* Stringbyte::cadr(LispE* lisp, u_ustring& action) {
    long pos = 0;
    long sz = size();
    long i;
    string u;
    
    for (i = action.size() - 1; i>= 0; i--) {
        if (action[i] == 'a') {
            if (i)
                throw new Errorstack(lisp, "Error: cannot apply 'car/cdr' to one character");
            u = lisp->handlingutf8->getachar(content, pos);
            return new Stringbyte(u);
        }
        else {
            if (pos >= sz)
                throw new Errorstack(lisp, "Error: No more elements to traverse with 'cad..r'");
            pos += c_test_utf8(content, pos) + 1;
        }
    }
    
    if (pos) {
        if (pos >= sz)
            return null_;
        u = content.substr(pos, sz);
        return new Stringbyte(u);
    }
    
    return null_;
}

//Note that cycles are not taken into account here
//If the next element points inside the list again
//then cdr will return the list at this point...
//There is potentially a infinite potential loop
//in the list...

Element* Infiniterangenumber::car(LispE* lisp) {
    return lisp->provideNumber(initial_value);
}

Element* Infiniterangenumber::cdr(LispE* lisp) {
    return lisp->providerange_Number(initial_value+increment, increment);
}

Element* Infiniterangeinteger::car(LispE* lisp) {
    return lisp->provideInteger(initial_value);
}

Element* Infiniterangeinteger::cdr(LispE* lisp) {
    return lisp->providerange_Integer(initial_value+increment, increment);
}


Element* String::next_iter(LispE* lisp, void* it) {
    long* n = (long*)it;
    if (n[0] == content.size())
        return emptyatom_;
    u_uchar u = content[n[0]];
    n[0]++;
    return lisp->provideString(u);
}

Element* String::next_iter_exchange(LispE* lisp, void* it) {
    long* n = (long*)it;
    if (n[0] == content.size())
        return emptyatom_;
    u_uchar u = content[n[0]];
    n[0]++;
    return lisp->provideString(u);
}

Element* Stringbyte::next_iter(LispE* lisp, void* it) {
    long* n = (long*)it;
    if (n[0] == content.size())
        return emptyatom_;
    string u;
    lisp->handlingutf8->getchar(content, u, n[0]);
    return new Stringbyte(u);
}

Element* Stringbyte::next_iter_exchange(LispE* lisp, void* it) {
    long* n = (long*)it;
    if (n[0] == content.size())
        return emptyatom_;
    string u;
    lisp->handlingutf8->getchar(content, u, n[0]);
    return new Stringbyte(u);
}

Element* Element::bytes(LispE* lisp) {
    return emptylist_;
}

Element* String::bytes(LispE* lisp) {
    uchar* s = (uchar*)content.c_str();
    Shorts* lst = lisp->provideShorts();
    
    long sz = content.size()*4;
    
    for (long i = 0; i < sz; i++)
        lst->liste.push_back(s[i]);
    return lst;
}

Element* Stringbyte::bytes(LispE* lisp) {
    uchar* s = (uchar*)content.c_str();
    Shorts* lst = lisp->provideShorts();
    
    long sz = content.size();
    
    for (long i = 0; i < sz; i++)
        lst->liste.push_back(s[i]);
    return lst;
}

