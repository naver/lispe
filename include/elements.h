/*
 *  LispE
 *
 * Copyright 2020-present NAVER Corp.
 * The 3-Clause BSD License
 */
//  elements.h
//
//

#ifndef elements_h
#define elements_h

#include "tools.h"
#include "vecte.h"
#include <set>
#include <complex>
#include <cmath>
#include <cstdint>

//#define MACDEBUG 1

extern binHash<bool> isFunctions;

#ifdef MACDEBUG
extern std::recursive_mutex lock_indexes;
extern vector<Element*> __indexes;
#endif

//The status to be able to manage the life cycle of an object
const uint16_t s_destructible =  0;
//The 14th bit is set to 1 in protect mode (see LispE::eval)
const uint16_t s_protect = 0x4000;
//The 14th and the 15th bits are set to 1 in constant mode
const uint16_t s_constant = 0xC000;

class LispE;
class Listincode;
class Numbers;
class Integers;
class Floats;
class Shorts;
class Strings;
class Stringbytes;
class ITEM;

void increment_total();
void decrement_total();

#define sent_error(e) throw new Errorstack(lisp, e)
#define sent_error_0(e) throw new Errorstack(lisp, e)
#define sent_error_e(e) throw new Errorstack(lisp, e)
#define sent_error_n(e) throw new Errorstack(lisp, e)


typedef enum {
    //Default values
    v_null, v_emptylist, v_emptyatom, v_false, v_true, v_mainspace, v_cut, v_into,
    
    //Default types
    t_emptystring, t_operator, t_atom,
    t_short, t_integer, t_longinteger, t_float, t_number, t_complex,
    t_string, t_plus_string, t_minus_string, t_minus_plus_string, t_stringbyte, t_longstring, 
    t_set, t_setn, t_seti, t_sets, t_floats, t_shorts, t_integers, t_longintegers, t_numbers, t_strings, t_stringbytes,
    t_list, t_llist,
    t_matrix_string, t_matrix_stringbyte, t_matrix_short, t_matrix_number, t_matrix_float, t_matrix_integer,
    t_tensor_string, t_tensor_stringbyte, t_tensor_short, t_tensor_number, t_tensor_float, t_tensor_integer,
    t_dictionary, t_dictionaryi, t_dictionaryn, t_dictionaryjson,
    t_tree, t_treei, t_treen,
    t_heap, t_data, t_maybe,
    t_error, t_function, t_library_function, t_predicate, t_pattern, t_lambda, t_thread,
    t_action, t_condition, t_conditiontake, t_conditiondrop, t_initialisation, t_counter, t_countertake, t_counterdrop, t_code,
    t_call, t_call_lambda, t_eval, t_fileelement, t_class, t_class_instance, t_forced,
    
    //System instructions
    l_void, l_set_max_stack_size, l_addr_, l_trace, l_eval, l_use, l_terminal, l_link, l_unlink, l_debug_function, 
    l_next, l_compose, l_enumerate, l_record_in_stack, l_force, l_stop, l_memory,
    
    //Default Lisp instructions
    l_number, l_float, l_format, l_string, l_stringbyte, l_short, l_integer, l_longinteger, l_atom, l_complex, l_real, l_imaginary, l_bytes, l_aslongstring,
        
    l_withclass, l_lambda, l_class, l_this, l_from, l_defun, l_dethread, l_deflib, l_deflibpat, l_defpred, l_defprederr,  l_defprol, l_defpat, l_defmacro, l_defspace, l_space, l_lib, l_self,l_label, l_toclean,

    //threads
    l_lock, l_waiton, l_trigger, l_threadstore, l_threadretrieve, l_threadclear, l_threadspace, l_thread,
    
    //Recording in the stack or in memory
    l_sleep, l_wait, l_infix,
#ifdef LISPE_WASM
    l_evaljs, l_evaljsi, l_evaljsd, l_evaljsb, l_evaljsj, l_evaljsli, l_evaljsld, l_evaljslf, l_evaljssync, l_evaljsc, l_asyncjsc,
#endif

    l_set_const, l_setq, l_setqv, l_setqi, l_setg, l_setqequal, l_seth, l_at, l_set_at, l_extract, l_set_range, l_at_shape, l_set_shape, l_let,
    l_setfast, l_getfast,
    l_block, l_root, l_elapse, l_code,
    l_if, l_iftest, l_ife,  l_ncheck, l_check, l_cond, l_select, l_switch,
    l_catch, l_throw, l_maybe, l_pattern,
    
    //Check values
    l_atomp, l_numberp, l_consp, l_emptyp, l_zerop, l_nullp, l_stringp, l_containerp, l_boundp,
    l_quote, l_quoted, l_emptylist,
    //Numerical operations
    l_sign, l_signp, l_minus_plus,
    l_plus, l_minus, l_multiply, l_divide, l_divideintegers, l_floordivide, l_pluspython,
    l_leftshift, l_rightshift,
    l_bitand, l_bitor, l_bitxor, l_bitandnot,
    l_bitnot, l_power, l_mod, l_floormod,
    l_listand, l_listor, l_listxor,
    
    l_plusequal, l_minusequal, l_multiplyequal,  l_powerequal,
    l_leftshiftequal, l_rightshiftequal,
    l_bitandequal, l_bitandnotequal, l_bitorequal, l_bitxorequal,
    l_divideequal,l_divideintegersequal, l_modequal, l_floordivideintegersequal, l_floormoduloequal,
    l_concatenate, l_sum, l_product, l_stringf, l_size, l_tally,
    l_andvalue, l_and, l_or, l_orvalue, l_xor, l_not, l_eq, l_neq,
    l_equal, l_equalonezero, l_different, l_lower, l_greater, l_lowerorequal,l_greaterorequal, l_minmax, l_min, l_max, l_compare,
    
    l_innerproduct, 
    l_matrix_string, l_matrix_stringbyte, l_matrix_short, l_matrix_number, l_tensor_number, l_matrix_integer,
    l_tensor_string, l_tensor_stringbyte, l_tensor_short, l_tensor_integer, l_matrix_float, l_tensor_float,
    l_outerproduct, l_factorial, l_iota, l_iota0,
    l_reduce, l_scan, l_backreduce, l_backscan, l_rho, l_rank, l_irank, l_mask, 
    l_member, l_transpose, l_invert, l_determinant, l_solve, l_ludcmp, l_lubksb,
    l_plusmultiply,
    
    //Comparisons
        
    l_in, l_in_it, l_search, l_revertsearch, l_count, l_replaceall, l_searchall, l_cyclic, l_car, l_cdr, l_cadr, l_last, l_flip, l_swap,
    l_fread, l_fwrite, l_fappend, l_fget, l_fput, l_fsize, l_fseek, l_ftell, l_fopen, l_fclose,
    l_bread, l_bwrite, l_bappend,
    
    //mutable operations
    l_key, l_keyn, l_keyi, l_keys, l_values, l_pop, l_popfirst, l_poplast, l_popvalue,
    l_to_list, l_to_llist, l_to_tensor, l_list, l_llist, l_heap, l_cons, l_consb, l_conspoint, l_flatten, l_nconc, l_nconcn,
    l_pushtrue, l_push, l_pushfirst, l_pushlast, l_insert, l_extend,
    l_unique, l_clone, l_rotate,
    l_numbers, l_floats, l_shorts, l_integers, l_longintegers, l_strings, l_stringbytes,
    l_set, l_setn, l_seti, l_sets,
    l_dictionary, l_dictionaryi, l_dictionaryn,
    l_tree, l_treei, l_treen,
    
    //Display values
    l_print, l_println, l_printerr, l_printerrln, l_prettify, l_bodies,
    
    l_mark, l_resetmark,
    l_while, l_loop, l_loopcount, l_range, l_rangein, l_irange, l_irangein, l_mloop, l_lloop,
    l_atoms, l_atomise, l_join, l_sort, l_whilein,
    l_compile, l_load, l_input, l_getchar, l_pipe, l_type,  l_return, l_break, l_continue, l_reverse,
    l_apply, l_over, l_slice, l_shift,
    l_maplist, l_filterlist, l_droplist, l_takelist, l_takenb, l_scanlist,
    l_mapcar, l_filtercar, l_dropcar, l_takecar,
    l_checking, l_data, l_replicate, l_data_eval,
    
    l_map, l_filter, l_take, l_repeat, l_cycle, l_drop, l_takewhile, l_dropwhile,
    l_for, l_foldl, l_scanl, l_foldr, l_scanr, l_foldl1, l_scanl1, l_foldr1, l_scanr1,
    
    l_zip, l_zipwith, l_version,
    l_var0, l_var1, l_var2, l_var3, l_var4, l_var5, l_var6, l_var7, l_var8, l_var9, l_varA, l_varB, l_varC, l_varD, l_varE, l_varF,
    c_opening, c_closing, c_opening_bracket, c_closing_bracket, c_opening_data_brace, c_opening_brace, c_closing_brace, c_colon, c_point,
    e_error_brace, e_error_bracket, e_error_parenthesis, e_error_string, e_no_error,
    t_comment,
    //added at the end, to keep the other codes stable
    l_prefix,
    l_final
} lisp_code;

//------------------------------------------------------------------------------------------

const unsigned long P_NONE = 1 << 0;
const unsigned long P_ONE = 1 << 1;
const unsigned long P_TWO = 1 << 2;
const unsigned long P_THREE = 1 << 3;
const unsigned long P_FOUR = 1 << 4;
const unsigned long P_FIVE = 1 << 5;
const unsigned long P_SIX = 1 << 6;
const unsigned long P_SEVEN = 1 << 7;
const unsigned long P_EIGHT = 1 << 8;
const unsigned long P_NINE = 1 << 9;
const unsigned long P_TEN = 1 << 10;
const unsigned long P_ELEVEN = 1 << 11;
const unsigned long P_TWELVE = 1 << 12;
const unsigned long P_THIRTEEN = 1 << 13;
const unsigned long P_FOURTEEN = 1 << 14;
const unsigned long P_FIFTEEN = 1 << 15;
const unsigned long P_FULL = -1;
const unsigned long P_ATLEASTONE = P_FULL^P_NONE;
const unsigned long P_ATLEASTTWO = P_ATLEASTONE^P_ONE;
const unsigned long P_ATLEASTTHREE = P_ATLEASTTWO^P_TWO;
const unsigned long P_ATLEASTFOUR = P_ATLEASTTHREE^P_THREE;
const unsigned long P_ATLEASTFIVE = P_ATLEASTFOUR^P_FOUR;
const unsigned long P_ATLEASTSIX = P_ATLEASTFIVE^P_FIVE;
const unsigned long P_ATLEASTSEVEN = P_ATLEASTSIX^P_SIX;
const unsigned long P_ATLEASTEIGHT = P_ATLEASTSEVEN^P_SEVEN;
const unsigned long P_ATLEASTNINE = P_ATLEASTEIGHT^P_EIGHT;
const unsigned long P_ATLEASTTEN = P_ATLEASTNINE^P_NINE;
const unsigned long P_ATLEASTELEVEN = P_ATLEASTTEN^P_TEN;
const unsigned long P_ATLEASTTWELVE = P_ATLEASTELEVEN^P_ELEVEN;
const unsigned long P_ATLEASTTHIRTEEN = P_ATLEASTTWELVE^P_TWELVE;
const unsigned long P_ATLEASTFOURTEEN = P_ATLEASTTHIRTEEN^P_THIRTEEN;
const unsigned long P_ATLEASTFIFTEEN = P_ATLEASTFOURTEEN^P_FOURTEEN;

inline const unsigned long _arity(long sz) {
    return (sz > 15)?P_FULL:1<<sz;
}
//------------------------------------------------------------------------------------------
#define false_ lisp->n_false
#define true_ lisp->n_true
#define null_ lisp->n_null

#define True_ lisp->isTrue()
#define False_ lisp->isFalse()

#define quote_ lisp->delegation->_QUOTE

#define into_stack_ lisp->delegation->_INTO_STACK
#define emptyatom_ lisp->delegation->_EMPTYATOM
#define emptystring_ lisp->delegation->_EMPTYSTRING
#define emptylist_ lisp->delegation->_EMPTYLIST
#define emptydictionary_ lisp->delegation->_EMPTYDICTIONARY

#define minusone_ lisp->delegation->_MINUSONE
#define zero_value lisp->n_zero
#define one_value lisp->n_one
#define two_value lisp->delegation->_TWO

#define booleans_ lisp->delegation->_BOOLEANS[lisp->select_bool_as_one]
#define numbools_ lisp->delegation->_NUMERICAL_BOOLEANS

#define terminal_ lisp->delegation->_TERMINAL

#define separator_ lisp->delegation->_LISTSEPARATOR

#define error_lispe lisp->delegation->_ERROR
#define break_ lisp->delegation->_BREAK

#define check_mismatch -2
#define check_ok -1

#define thrown_error lisp->delegation->current_error
//------------------------------------------------------------------------------------------
#define _releasing(f) f->release();f=null_
//------------------------------------------------------------------------------------------
class List;

class Element {
public:
    
    int16_t type;
    uint16_t status;
    
#ifdef MACDEBUG
    long __idx;
    lisp_code __lc;
#endif
    
    Element(int16_t ty) {
        increment_total();

        type = ty;
        status = s_destructible;

#ifdef MACDEBUG
        __lc = (lisp_code)type;
        lock_indexes.lock();
        __idx = __indexes.size();
        __indexes.push_back(this);
        lock_indexes.unlock();
#endif
    }
    
    Element(int16_t ty, uint16_t s) {
        type = ty;
        status = s;

#ifdef MACDEBUG
        __lc = (lisp_code)type;
        lock_indexes.lock();
        __idx = __indexes.size();
        __indexes.push_back(this);
        lock_indexes.unlock();
#endif
    }
    
    virtual ~Element() {
        decrement_total();
#ifdef MACDEBUG
        lock_indexes.lock();
        __indexes[__idx] = NULL;
        lock_indexes.unlock();
#endif
    }
    
    virtual void clean() {}
    virtual bool garbageable() {
        return true;
    }
    
    virtual bool incode() {
        return false;
    }

    void generate_body_from_macro(LispE* lisp, Listincode* code, binHash<Element*>& dico_variables);
    void replaceVariableNames(LispE* lisp, binHash<Element*>& names);
    bool replaceVariableNames(LispE* lisp);

    virtual Element* next_element() {
        return this;
    }
    
    virtual bool isArgumentFunction() {
        return false;
    }

    virtual bool isMultiple() {
        return false;
    }

    virtual bool isFile() {
        return false;
    }

    virtual Element* transformargument(LispE* lisp) {
        return this;
    }

    inline bool is_protected() {
        return (status & s_protect);
    }

    inline bool not_protected() {
        return !(status & s_protect);
    }

    virtual void increment() {
        status += not_protected();
    }

    virtual void incrementstatus(uint16_t nb) {
        status += nb * not_protected();
    }
    
    virtual void decrement() {
        status -= not_protected();
        if (!status)
            delete this;
    }

    virtual void decrementstatus(uint16_t nb) {
        status -= nb * not_protected();
        if (!status)
            delete this;
    }
    
    virtual void check_body(LispE* lisp, Element** e) {}
    
    //The status is decremented without destroying the element.
    virtual void decrementkeep() {
        status -= not_protected();
    }

    virtual Element* bytes(LispE* lisp);
    
    virtual void garbaging_values(LispE*) {}
    
    virtual char isPureList() {
        return 0;
    }
    
    virtual bool isTensor() {
        return false;
    }

    virtual bool isMatrix() {
        return false;
    }

    virtual bool checkListofTensor() {
        return false;
    }
    
    virtual void copyfrom(Element* x);
    
    virtual char isPureList(long& x, long& y) {
        return 0;
    }
    
    virtual bool isNULL() {
        return false;
    }
    
    virtual bool is_same_tensor(Element* a) {
        return false;
    }
    
    virtual void setShape() {}
    virtual void getShape(vecte<long>& sz) {}

    virtual Element* newTensor(LispE* lisp, List* l) {
        return this;
    }

    virtual Element* newTensor(bool nb, LispE* lisp, List* l = NULL) {
        return this;
    }

    virtual void sorting(LispE*, List* f) {}    
    virtual Element* transposed(LispE* lisp) {
        return this;
    }

    virtual Element* invert_sign(LispE* lisp);
    
    virtual Element* rotate(LispE* lisp, long axis) {
        return reverse(lisp, true);
    }

    virtual bool is_quote() {
        return false;
    }

    virtual bool is_straight_eval() {
        return false;
    }

    virtual Element* asList(LispE* lisp, List* l);
    virtual Element* asDictionary(LispE*) {
        return this;
    }
    
    virtual void concatenate(LispE* lisp, Element* e) {}

    virtual void swap(long, long) {}
    
    virtual Element* last_element(LispE* lisp);
    virtual Element* last(LispE*) {
        return this;
    }
    
    virtual Element* unique(LispE* lisp) {
        return this;
    }

    virtual Element* rotating(LispE* lisp, bool left) {
        return this;
    }

    virtual void set_from(Element* c, long i) {}
    virtual void set_from(Element* c, long i, long j) {}

    virtual void set_in(LispE* lisp, Element* c, long i) {}

    virtual void append(LispE* lisp, u_ustring& k) {}
    virtual void append(LispE* lisp, double v) {}
    virtual void append(LispE* lisp, li_long v) {}
    virtual Element* eval_infix(LispE* lisp) {
        return this;
    }
    virtual Element* evall_infix(LispE* lisp) {
        return this;
    }
    virtual Element* change_to_n() {
        return this;
    }
    virtual Element* negate(LispE* lisp);
    
    virtual void push_element(LispE* lisp, List* l);
    virtual void push_element_true(LispE* lisp, List* l);
    virtual void push_element_front(LispE* lisp, List* l);
    virtual void push_element_back(LispE* lisp, List* l);
    
    virtual int infoIdx() {
        return 0;
    }
    
    /*
     Duplication is forced
     unless it is for status == s_destructible
     copy is used in operations such as
     plus, minus etc. as a receptacle for calculations
     and return this object as the result of the calculation.
     If the status is s_destructible, this
     means that we can use this object as a receptacle for the calculation
     Thus in the following code:
     (setq r 100)
     (+ r 10 20)
     We want to prevent 'r' from changing its value, knowing that r->status == s_label
     
     We also use copy to stack:
     
     (setq r '(1 2 3))
     (setq l r) # call for copy, r will be duplicated
     (setq r 10) # the value of l is not lost
     
     We also use copy to manage list mutability cases.
     and dictionaries.
     unless it is for status == s_destructible
     Thus in the following code:
     
     (setq l '(1 2 3))
     (push l 10)
     
     We want to prevent the saved list: '(1 2 3) from being modified.
     Without a copy, we risk a side effect, if this code is
     in a function. So we will call 'copy' in the setq...
     
     */

    virtual bool element_container(Element* e) {
        return false;
    }
    
    Element* duplicate_for_thread();
    
    virtual Element* duplicate() {
        if (!status)
            return this;
        return copying(true);
    }
    
    virtual Element* fullcopy() {
        return copying(true);
    }

    virtual Element* copyatom(LispE* lisp, uint16_t s) {
        return this;
    }

    virtual Element* newInstance() {
        return this;
    }

    virtual Element* pureInstance() {
        return newInstance();
    }

    virtual Element* newInstance(Element* v) {
        return this;
    }

    virtual bool checkShape(long depth, vecte<long>& sz) {
        return false;
    }

    virtual bool structuredList(long depth, vecte<long>& sz, short& element_type) {
        return false;
    }
    
    virtual Element* copying(bool duplicate = true) {
        return this;
    }
    
    virtual Element* rank(LispE* lisp, vecte<long>&);
    
    //We only duplicate constant containers...
    virtual Element* duplicate_constant(LispE* lisp) {
        return this;
    }

    virtual Element* duplicate_cdr(LispE* lisp) {
        return this;
    }

    virtual void flatten(LispE*, List* l);
    virtual void flatten(LispE*, Numbers* l);
    virtual void flatten(LispE*, Integers* l);
    virtual void flatten(LispE*, Strings* l);
    virtual void flatten(LispE*, Stringbytes* l);
    virtual void flatten(LispE*, Shorts* l);
    virtual void flatten(LispE*, Floats* l);
    
    virtual Element* matrix_product(LispE* lisp, Element* mat, long sh, long sh10, long sh21);
    
    virtual void* begin_iter() {
        return NULL;
    }
    virtual Element* next_iter(LispE* lisp, void* it);
    virtual Element* next_iter_exchange(LispE* lisp, void* it);
    virtual void clean_iter(void* it) {}
    
    virtual bool check_element(LispE* lisp, Element* element_value);
    virtual Element* search_element(LispE*, Element* element_value, long idx);
    virtual Element* search_all_elements(LispE*, Element* element_value, long idx);
    virtual Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    virtual Element* count_all_elements(LispE*, Element* element_value, long idx);
    virtual Element* search_reverse(LispE*, Element* element_value, long idx);
    
    virtual Element* list_and(LispE*, Element* value);
    virtual Element* list_xor(LispE*, Element* value);
    virtual Element* list_or(LispE*, Element* value);

    virtual bool compare_string(LispE* lisp, u_ustring& u) {
        return (u == asUString(lisp));
    }
    
    virtual char check_match(LispE* lisp, Element* value) {
        return check_ok*(value == this);
    }
    
    virtual bool check_arity(LispE* lisp, unsigned long);
    virtual void setmark(bool v) {}
    virtual bool mark() {return false;}
    virtual void setusermark(bool v) {}
    virtual bool usermark() {return false;}
    virtual void resetusermark() {}
    
    virtual bool unify_kleene(LispE* lisp, Element* value, Element* current, long& i, long& r, bool record) {
        return (i < value->size() && unify(lisp, value->index(i), record));
    }
    virtual bool equal_item(ITEM* i, long home) {
        return false;
    }
    
    virtual bool isequal(LispE* lisp, Element* value);
    virtual Element* comparison(LispE* lisp, Element* value);
    
    virtual bool unify(LispE* lisp, Element* value, bool record);
    virtual Element* check_member(LispE*, Element* s) {
        return this;
    }
    
    virtual void setterminal(char v = 1) {}
    /*
     This copy version has two purposes:
     
     a) In the case of a nulemic value or a string, we want to be able to save it as a constant.
     in the appropriate pool. This happens especially when a value is stored in a container after an arithmetic operation.
     
     b) in the case of containers, copy only duplicates the object if it is a constant.
     This is a case that appears mainly for instructions such as push, key and keys that can locally modify an object (side effect).
     but must not modify a value stored in the garbage collector from the compilation.
     */
        
    virtual Element* quoting() {
        return this;
    }
    
    void prettyfying(LispE* lisp, string& code, long mx);
    string prettify(LispE* lisp, long mx);
    
    virtual void reserve(long sz) {}
    
    virtual Element* loop(LispE* lisp, int16_t label,  List* code);

    virtual string stringInList(LispE* lisp) {
        return toString(lisp);
    }

    virtual wstring wstringInList(LispE* lisp) {
        return asString(lisp);
    }

    virtual u_ustring stringInUList(LispE* lisp) {
        return asUString(lisp);
    }

    virtual wstring jsonString(LispE* lisp) {
        return wstringInList(lisp);
    }
    
    virtual void jsonStream(LispE* lisp, std::ostream& os) {
        os << stringInList(lisp);
    }

#ifdef LISPE_WASM
    string jsonify(LispE* lisp) {
        wstring w = jsonString(lisp);
        string s;
        s_unicode_to_utf8(s, w);
        return s;
    }
#endif
    
    virtual string toString(LispE* lisp) {
        string s;
        u_ustring w = asUString(lisp);
        s_unicode_to_utf8(s, w);
        return s;
    }

    virtual u_ustring asUString(LispE* lisp) {
        return w_to_u(asString(lisp));
    }

    virtual wstring asString(LispE* lisp) {
        return L"";
    }
    
    virtual double asNumber() {
        return 0;
    }

    virtual float asFloat() {
        return 0;
    }

    virtual int16_t asShort() {
        return 0;
    }


    virtual li_long asInteger() {
        return 0;
    }
    
    virtual int asInt() {
        return (int)asInteger();
    }
    
    virtual Element* to_strings(LispE* lisp) {
        return this;
    }
    
    virtual double determinant(LispE* lisp) {
        return 0;
    }
    
    virtual void setvalue(double v) {}
    virtual void setvalue(li_long v) {}
    virtual void setvalue(float v) {}
    virtual void setvalue(int16_t v) {}
    virtual void setvalue(u_ustring& v) {}
    virtual void setvalue(string& v) {}
    
    virtual bool Boolean() {
        return true;
    }
    
    Element* Boolean(LispE* lisp);
    
    virtual void append(Element* e) {}
    virtual Element* insert(LispE*, Element* e, long idx);
    virtual Element* insert_with_compare(LispE*, Element* e, List& comparison);
    virtual bool insertion(Element* e, long idx) {
        return true;
    }
    virtual void front(Element* e) {}
    virtual void beforelast(Element* e) {}
    
    virtual void appendraw(Element* e) {}
    virtual Element* replace(LispE* lisp, long i, Element* e);
    virtual Element* replace(LispE* lisp, Element* i, Element* e) {
        return replace(lisp, i->asInteger(), e);
    }
    
    virtual void replacing(long i, Element* e) {}
    virtual void replacingandclean(long i, Element* e) {
        replacing(i, e);
    }
    
    virtual Element* release_but_last() {
        return this;
    }
    
    virtual void change(long i, Element* e) {}
    virtual void changelast(Element* e) {}
    
    virtual Element* reduce(LispE* lisp, Element* l1, long sz) {
        return this;
    }
    virtual Element* backreduce(LispE* lisp, Element* l1, long sz) {
        return this;
    }
    virtual Element* scan(LispE* lisp, Element* l1, long sz) {
        return this;
    }
    virtual Element* backscan(LispE* lisp, Element* l1, long sz) {
        return this;
    }

    //-----------------
    //Composing functions
    virtual Element* compose(LispE*, Element* var, Element* e) {
        return this;
    }
    
    virtual Element* to_code(LispE*, Element* var1, Element* var2) {
        return this;
    }
    
    virtual bool hasAction() {
        return false;
    }
    
    virtual bool isComposable() {
        return false;
    }
    
    virtual bool isUnifiable() {
        return true;
    }
    
    //-----------------
    
    
    virtual Element* eval_lambda_min(LispE*);

    inline Element* eval_terminal(LispE* lisp, char terminal) {
        setterminal(terminal);
        return eval(lisp);
    }

    virtual bool check_nested(int16_t, int) {
        return true;
    }

    virtual Element* eval(LispE*) {
        return this;
    }
    
    virtual bool isContainer() {
        return false;
    }
    
    virtual bool isOperator() {
        return false;
    }
    
    virtual bool isExecutable(LispE*) {
        return false;
    }
    
    virtual bool isInstruction() {
        return false;
    }
    
    virtual bool isFunction() {
        return false;
    }

    virtual bool isPureAtom() {
        return false;
    }

    virtual bool isEmpty() {
        return true;
    }
    
    virtual bool isNonOperatorAtom() {
        return false;
    }
    
    virtual bool isBreak() {
        return false;
    }
    
    virtual bool isAtom() {
        return false;
    }
    
    virtual bool isError() {
        return false;
    }
    
    virtual bool isString() {
        return false;
    }
    
    virtual bool isList() {
        return false;
    }

    virtual bool isScalar() {
        return false;
    }

    virtual bool isSet() {
        return false;
    }

    virtual bool isLambda() {
        return false;
    }
    
    virtual bool isValueList() {
        return false;
    }

    virtual bool isNotEmptyList() {
        return false;
    }
    
    virtual bool isInteger() {
        return false;
    }
    
    virtual bool isNumber() {
        return false;
    }

    virtual bool isFloating() {
        return false;
    }

    virtual double checkNumber(LispE* lisp);
    virtual li_long checkInteger(LispE* lisp);
    virtual int16_t checkShort(LispE* lisp);
    virtual float checkFloat(LispE* lisp);

    virtual bool isDictionary() {
        return false;
    }
    
    virtual Element* extraction(LispE* lisp, List*);
    virtual Element* replace_in(LispE* lisp, List*);
    
    virtual Element* charge(LispE*,string chemin);
    virtual Element* chargebin(LispE*,string chemin);
    
    virtual Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    virtual Element* dictionary(LispE* lisp) {
        return this;
    }
    
    virtual void reversechoice() {}
    
    virtual bool verify() {
        return true;
    }
    
    virtual void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
    }
        
    virtual void release() {
        if (!status)
            delete this;
    }

    virtual void force_release() {
        release();
    }

    virtual bool equalvalue(li_long n) {
        return false;
    }
    
    virtual bool equalvalue(double v) {
        return false;
    }
    
    virtual bool equalvalue(u_ustring& v) {
        return false;
    }

    virtual bool egal(Element* e);
    Element* lessegal(LispE* lisp, Element* e);
    
    virtual Element* equal(LispE* lisp, Element* e);
    virtual Element* less(LispE* lisp, Element* e);
    virtual Element* compare(LispE* lisp, Element* e);
    virtual Element* lessorequal(LispE* lisp, Element* e);
    virtual Element* more(LispE* lisp, Element* e);
    virtual Element* moreorequal(LispE* lisp, Element* e);
    
    virtual bool is_cyclic() {
        return false;
    }
    
    virtual Element* cadr(LispE*,Element*);
    virtual Element* car(LispE*);
    virtual Element* cdr(LispE*);
    virtual Element* cadr(LispE*, u_ustring& actions);
    
    virtual long argumentsize(long sz) {
        return -1;
    }
    
    virtual long default_insertion() {
        return size();
    }
    
    virtual long size() {
        return 0;
    }
    
    virtual long tally() {
        return size();
    }
    
    virtual long shapesize() {
        return 0;
    }
    
    virtual void dimensions(long& v) {
        if (isContainer())
            v += size();
        else
            v++;
    }
    
    virtual int16_t function_label(LispE* lisp);
    
    virtual int16_t label() {
        return type;
    }
    
    virtual int16_t label0() {
        return label();
    }

    virtual int16_t type_element() {
        return type;
    }
    
    virtual int16_t type_atom() {
        return v_null;
    }
    
    virtual Element* thekeys(LispE* lisp);
    virtual Element* thevalues(LispE* lisp);
    
    virtual Element* minimum(LispE*);
    virtual Element* maximum(LispE*);
    virtual Element* minmax(LispE*);

    virtual Element* value_from_index(LispE*, long i);
    
    virtual Element* value_on_index(LispE*, Element* idx);
    virtual Element* value_on_index(LispE*, long i);
    virtual Element* value_on_index(wstring& k, LispE* l);
    virtual Element* value_on_index(u_ustring& k, LispE* l);
    virtual Element* value_on_index(double k, LispE* l);
    
    virtual Element* index(long i) {
        return this;
    }

    virtual Element* index(vecte<long> idx) {
        return this;
    }
    
    virtual Element* protected_index(LispE*, Element* k);
    virtual Element* protected_index(LispE*, double k);
    virtual Element* protected_index(LispE*, li_long i);
    virtual Element* protected_index(LispE*, u_ustring&);


    virtual Element* checkkey(LispE*, Element* e);
    
    virtual void recording(string&, Element*) {}
    virtual void recording(u_ustring&, Element*) {}
    virtual void recording(double, Element*) {}
    virtual void recording(li_long, Element*) {}

    virtual Element* takenb(LispE*, long nb, bool direction) {
        return this;
    }
    
    virtual bool remove(LispE*, Element*) {
        return false;
    }
    
    virtual bool remove(double) {
        return false;
    }
    
    virtual bool remove(li_long) {
        return false;
    }

    virtual bool removefirst() {
        return false;
    }

    virtual bool removelast() {
        return false;
    }

    virtual bool remove(wstring&) {
        return false;
    }
    
    virtual bool remove(u_ustring&) {
        return false;
    }
    
    virtual Element* reverse(LispE*, bool duplique = true);
    
    virtual Element* bit_not(LispE* l);
    virtual Element* bit_and(LispE* l, Element* e);
    virtual Element* bit_and_not(LispE* l, Element* e);
    virtual Element* bit_or(LispE* l, Element* e);
    virtual Element* bit_xor(LispE* l, Element* e);
    virtual Element* plus(LispE* l, Element* e);
    virtual Element* minus(LispE* l, Element* e);
    virtual Element* multiply(LispE* l, Element* e);
    virtual Element* divide(LispE* l, Element* e);
    virtual Element* mod(LispE* l, Element* e);
    virtual Element* power(LispE* l, Element* e);
    virtual Element* leftshift(LispE* l, Element* e);
    virtual Element* rightshift(LispE* l, Element* e);
    
    virtual Element* plus_direct(LispE* lisp, Element* e) {
        return plus(lisp, e);
    }
    virtual Element* minus_direct(LispE* lisp, Element* e) {
        return minus(lisp, e);
    }
    virtual Element* multiply_direct(LispE* lisp, Element* e) {
        return multiply(lisp, e);
    }
    
    virtual Element* divide_direct(LispE* lisp, Element* e) {
        return divide(lisp, e);
    }

    virtual Element* argumentvalue() {
        return NULL;
    }
};

class Callfromlib : public Element {
public:
    static int16_t idval;
    int16_t id;
    
    Callfromlib(int16_t ty) : Element(ty) {
        id = idval++;
    }
    
    void increment() {
        status += not_protected();
        cerr << id << ": Incrément:" << status << endl;
    }

    void incrementstatus(uint16_t nb) {
        status += nb * not_protected();
        cerr << id << ": Incrément Status:" << status << endl;    }
    
    void decrement() {
        status -= not_protected();
        cerr << id << ": Décrément:" << status << endl;
        if (!status) {
            cerr << id << ": Destruction" << endl;
            delete this;
        }
    }

    void decrementstatus(uint16_t nb) {
        status -= nb * not_protected();
        cerr << id << ": Décrément status:" << status << endl;
        if (!status) {
            cerr << id << ": Destruction" << endl;
            delete this;
        }
    }
    
    void release() {
        if (!status) {
            cerr << id << ": Destruction par release" << endl;
            delete this;
        }
    }
    
    int16_t label() {
        return id;
    }

};

class Error : public Element {
public:
    
    wstring message;
    
    Error(string m) : Element(t_error) {
        s_utf8_to_unicode(message, m, m.size());
    }
    
    Error(wstring m) : message(m), Element(t_error) {}
    
    Error(wstring m, uint16_t s) : message(m), Element(t_error,s) {}

    Error(u_ustring m) : Element(t_error) {
        message = _u_to_w(m);
    }
    
    Error(u_ustring m, uint16_t s) : Element(t_error,s) {
        message = _u_to_w(m);
    }

    wstring asString(LispE* lisp);
    
    void setvalue(string m) {
        if (m.size()) {
            wstring mm = L"";
            s_utf8_to_unicode(mm, m, m.size());
            mm += L"\n" + message;
            message = mm;
        }
    }
    
    bool Boolean() {
        return false;
    }
    
    
    bool isError() {
        return true;
    }
};

#ifdef LISPE_WASM
class Errorstack : public Error {
public:
    Errorstack(LispE*, string m);
    Errorstack(LispE*, wstring m);
    Errorstack(LispE*, u_ustring m);

};
#else
#define Errorstack(a,b) Error(b)
#endif

class Force : public Element {
public:
    Element* forced_element;
    
    Force(Element* v) : Element(t_forced) {
        forced_element = v;
    }
    
    Element* duplicate() {
        Element* f = forced_element;
        delete this;
        return f;
    }
};

class Maybe : public Element {
public:
    
    u_ustring message;
    
    Maybe(LispE* lisp, Element* e) : message(e->asUString(lisp)), Element(t_maybe) {}
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value->label() == t_maybe);
    }

    bool isequal(LispE* lisp, Element* value) {
        return (value->label() == t_maybe);
    }

    u_ustring asUString(LispE* lisp) {
        return message;
    }
    
    wstring asString(LispE* lisp) {
        return _u_to_w(message);
    }
    
    Element* equal(LispE* lisp, Element* e);
    bool egal(Element* e);
};

class Quoted : public Element {
public:
    Element* value;
    
    Quoted() : Element(l_quote) {
        value = NULL;
    }
    
    Quoted(Element* v) : Element(l_quote) {
        value = v;
        value->increment();
    }
        
    Element* eval(LispE*) {
        return value;
    }
    
    u_ustring asUString(LispE* lisp) {
        u_ustring v = U"'";
        v += value->asUString(lisp);
        return v;
    }

    wstring asString(LispE* lisp) {
        wstring v = L"'";
        v += value->asString(lisp);
        return v;
    }

    bool is_quote() {
        return true;
    }
    
    void requoting(Element* v) {
        value->decrement();
        value = v;
        value->increment();
    }
    
    virtual void release() {
        if (!status) {
            value->decrement();
            delete this;
        }
    }

    virtual void decrement() {
        status -= not_protected();
        if (!status) {
            value->decrement();
            delete this;
        }
    }

    virtual void decrementstatus(uint16_t nb) {
        status -= nb * not_protected();
        if (!status) {
            value->decrement();
            delete this;
        }
    }
};

class Quotedpool : public Quoted {
public:
    LispE* lisp;
    
    Quotedpool(LispE* l) : lisp(l) {}
    Quotedpool(LispE* l, Element* v) : lisp(l), Quoted(v) {}

    Quoted* set(Element* v) {
        value = v;
        value->increment();
        return this;
    }
    
    void decrement();
    void release();
    void decrementstatus(uint16_t nb);
};

class Atome : public Element {
public:
    u_ustring name;
    int16_t atome;
    
    Atome(int16_t a, u_ustring w) : name(w), atome(a), Element(t_atom) {}
    Atome(int16_t a, uint16_t s, u_ustring w) : name(w), atome(a), Element(t_atom, s) {}

    Element* transformargument(LispE* lisp);

    Element* quoting() {
        return new Quoted(this);
    }
    
    bool garbageable() {
        return false;
    }
    
    u_ustring asUString(LispE* lisp) {
        return name;
    }

    int16_t function_label(LispE* lisp) {
        return atome;
    }
    
    int16_t type_atom() {
        return t_atom;
    }

    //Atoms cannot be present in the garbage
    void protecting(bool protection, LispE* lisp) {}

    wstring asString(LispE* lisp) {
        return _u_to_w(name);
    }
    
    wstring jsonString(LispE* lisp) {
        switch (atome) {
            case v_null:
                return L"null";
            case v_emptylist:
                return L"[]";
            case v_false:
                return L"false";
            case v_true:
                return L"true";
            default:
                return wjsonstring(name);
        }
    }
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        switch (atome) {
            case v_null:
                os << "false";
                break;
            case v_emptylist:
                os << "[]";
                break;
            case v_true:
                os << "true";
                break;
            default:
                os << jsonstring(toString(lisp));
        }
    }
    
    Element* eval(LispE* lisp);
        
    int16_t label() {
        return atome;
    }
    
    bool isPureAtom() {
        return true;
    }
    
    bool isNonOperatorAtom() {
        return true;
    }
    
    bool isAtom() {
        return true;
    }
    
    Element* equal(LispE* lisp, Element* e);
    bool egal(Element* e);
    
    bool isNULL() {
        return (atome == v_null);
    }

    bool Boolean() {
        return (atome != v_null && atome != v_false);
    }
    
    double asNumber() {
        return Boolean();
    }

    float asFloat() {
        return Boolean();
    }

    int16_t asShort() {
        return Boolean();
    }
    
    li_long asInteger() {
        return Boolean();
    }
    
    int asInt() {
        return Boolean();
    }
        
    virtual char check_match(LispE* lisp, Element* value) {
        return check_ok*(atome == value->label());
    }
    
    void release() {}
    void decrementstatus(uint16_t nb) {}
    void decrementkeep() {}
    void incrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

    bool unify(LispE* lisp, Element* value, bool record);
    bool isequal(LispE* lisp, Element* value);
    bool isExecutable(LispE* lisp);
    
};

//all atoms between t_atom to t_error are Atomtype
class Atomtype : public Atome {
public:

    Atomtype(int16_t a, u_ustring w) : Atome(a, w) {}
    Atomtype(int16_t a, uint16_t s, u_ustring w) : Atome(a, s, w) {}

    char check_match(LispE* lisp, Element* value) {
        return check_ok*(atome == value->type_element());
    }
};

class Atomenotunifiable : public Atome {
public:
    
    Atomenotunifiable(int16_t a, u_ustring w) : Atome(a, w) {}
    bool isUnifiable() {
        return false;
    }
};

class Atomekleene : public Atome {
public:
    char action;
    
    Atomekleene(int16_t a, u_ustring w, char act) : Atome(a, w) {
        action = act;
    }
    
    bool unify_kleene(LispE* lisp, Element* value, Element* current, long& i, long& r, bool record);
    
};


class Operator : public Element {
public:
    u_ustring name;
    
    Operator(int16_t c, u_ustring w) : name(w), Element(c) {}

    u_ustring asUString(LispE* lisp) {
        return name;
    }

    bool garbageable() {
        return false;
    }
    
    //Atoms cannot be present in the garbage
    void protecting(bool protection, LispE* lisp) {}

    wstring asString(LispE* lisp) {
        return _u_to_w(name);
    }

    wstring jsonString(LispE* lisp) {
        return wjsonstring(name);
    }

    void jsonStream(LispE* lisp, std::ostream& os) {
        os << jsonstring(toString(lisp));
    }
    
    bool isAtom() {
        return true;
    }
    
    int16_t label() {
        return type;
    }

    
    //Notice that we return t_atom
    //This function is used in Atomtype::check_match
    //so that 'key' for instance is considered as an atom
    int16_t type_element() {
        return t_atom;
    }

    int16_t type_atom() {
        return t_atom;
    }
    
    bool isInstruction() {
        return true;
    }

    bool isOperator() {
        return true;
    }
    
    bool isExecutable(LispE*) {
        return true;
    }

    void release() {}
    void decrementstatus(uint16_t nb) {}
    void decrementkeep() {}
    void incrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

};


class Instruction : public Element {
public:
    u_ustring name;
    
    Instruction(int16_t c, u_ustring w) : name(w), Element(c) {}
    
    u_ustring asUString(LispE* lisp) {
        return name;
    }

    bool garbageable() {
        return false;
    }
    
   //Atoms cannot be present in the garbage
    void protecting(bool protection, LispE* lisp) {}

    wstring asString(LispE* lisp) {
        return _u_to_w(name);
    }

    wstring jsonString(LispE* lisp) {
        return wjsonstring(name);
    }

    void jsonStream(LispE* lisp, std::ostream& os) {
        os << jsonstring(toString(lisp));
    }

    bool isInstruction() {
        return true;
    }
    
    bool isNonOperatorAtom() {
        return true;
    }
    
    bool isAtom() {
        return true;
    }
    
    int16_t type_element() {
        return t_atom;
    }

    int16_t type_atom() {
        return t_atom;
    }

    int16_t label() {
        return type;
    }
    
    bool isExecutable(LispE*) {
        return true;
    }
    
    Element* eval(LispE*);
    
    void release() {}
    void decrementstatus(uint16_t nb) {}
    void decrementkeep() {}
    void incrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

};

class Returnpool : public Element {
public:
    Element* value;
    LispE* lisp;

    Returnpool(LispE* l);
    Returnpool(LispE* l, Element* e) : lisp(l), Element(l_return) {
        value = e ;
    }

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();

    u_ustring asUString(LispE* lisp) {
        return value->asUString(lisp);
    }

    //Atoms cannot be present in the garbage
    void protecting(bool protection, LispE* lisp) {}

    Returnpool* set(Element* e) {
        value = e;
        return this;
    }
    
    wstring asString(LispE* lisp) {
        return value->asString(lisp);
    }
    
    double asNumber() {
        return value->asNumber();
    }
    
    float asFloat() {
        return value->asFloat();
    }

    li_long asInteger() {
        return value->asInteger();
    }
    
    int16_t asShort() {
        return value->asShort();
    }
    
    int asInt() {
        return value->asInt();
    }
    
    Element* eval(LispE* lisp) {
        return value;
    }
    
    bool isInstruction() {
        return true;
    }
    
    bool isExecutable(LispE* lisp) {
        return true;
    }

    Element* duplicate_constant(LispE* lisp) {
        Element* v = value->duplicate_constant(lisp);
        release();
        return v;
    }
};

class Cadr : public Element {
public:
    
    u_ustring action;
    
    Cadr(string c) : Element(l_cadr) {
        c = c.substr(1, c.size()-2);
        for (long i = 0; i < c.size(); i++)
            action += (wchar_t)c[i];
    }
    
    Cadr(u_ustring c) : Element(l_cadr) {
        action = c.substr(1, c.size()-2);
    }

    //Atoms cannot be present in the garbage
    void protecting(bool protection, LispE* lisp) {}

    u_ustring asUString(LispE* lisp) {
        return(U"c" + action + U"r");
    }
    
    wstring asString(LispE* lisp) {
        return(L"c" + _u_to_w(action) + L"r");
    }
    
    Element* cadr(LispE* lisp, Element* e) {
        return e->cadr(lisp, action);
    }
    
    bool isAtom() {
        return true;
    }
    
    int16_t type_element() {
        return t_atom;
    }

    int16_t type_atom() {
        return t_atom;
    }

    bool isExecutable(LispE* lisp) {
        return true;
    }

    bool isInstruction() {
        return true;
    }
};

class Float : public Element {
public:
  
    float content;
    Float(float d) : Element(t_float) {
        content = d;
    }
    
    Float(float d, uint16_t s) : content(d), Element(t_float, s) {}
    
    bool equalvalue(float v) {
        return (v == content);
    }
    
    bool isFloating() {
        return true;
    }

    bool isScalar() {
        return true;
    }

    Element* duplicate_constant(LispE* lisp);

    Element* newTensor(LispE* lisp, List* l);
    
    Element* invert_sign(LispE* lisp);
    Element* reverse(LispE*, bool duplique = true);
    
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        content = e->asFloat();
        return this;
    }
    
    bool isEmpty() {
        return (content == 0);
    }
    
    void setvalue(float v) {content = v;}

    
    char check_match(LispE* lisp, Element* value) {
        return check_ok*(content == value->asFloat());
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || value->asFloat() == content);
    }
    
    bool isequal(LispE* lisp, Element* value) {
        return (value == this || value->asFloat() == content);
    }

    bool isNumber() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    double checkNumber(LispE* lisp) {
        return content;
    }
    
    li_long checkInteger(LispE* lisp) {
        return content;
    }
    
    int16_t checkShort(LispE* lisp) {
        return content;
    }
    
    float checkFloat(LispE* lisp) {
        return content;
    }
    
    wstring asString(LispE* lisp) {
        return convertToWString(content);
    }

    string toString(LispE* lisp) {
        return convertToString(content);
    }

    double asNumber() {
        return content;
    }

    float asFloat() {
        return content;
    }

    int16_t asShort() {
        return (int16_t)content;
    }

    li_long asInteger() {
        return (li_long)content;
    }

    int asInt() {
        return (int)content;
    }

    bool Boolean() {
        return (content);
    }
    
    virtual Element* fullcopy() {
        return new Float(content);
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new Float(content);
    }
    
    Element* bit_not(LispE* l);
    Element* bit_and(LispE* l, Element* e);
    Element* bit_and_not(LispE* l, Element* e);
    Element* bit_or(LispE* l, Element* e);
    Element* bit_xor(LispE* l, Element* e);
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    Element* leftshift(LispE* l, Element* e);
    Element* rightshift(LispE* l, Element* e);
    
    Element* plus_direct(LispE* lisp, Element* e);
    Element* minus_direct(LispE* lisp, Element* e);
    Element* multiply_direct(LispE* lisp, Element* e);
    Element* divide_direct(LispE* lisp, Element* e);
};

class Floatpool : public Float {
public:
    LispE* lisp;
    Floatpool(LispE* l, double d) : lisp(l), Float(d) {}
    Floatpool(float d) : lisp(NULL), Float(d, s_constant) {}
    
    inline Floatpool* set(float d) {
        content = d;
        return this;
    }
    
    virtual void decrementstatus(uint16_t nb);
    virtual void decrement();
    virtual void release();
    
    virtual Element* fullcopy();
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    virtual Element* copying(bool duplicate = true);
};

class Number : public Element {
public:
  
    double content;
    Number(double d) : Element(t_number) {
        content = d;
    }
    
    Number(double d, uint16_t s) : content(d), Element(t_number, s) {}
    
    bool equalvalue(double v) {
        return (v == content);
    }

    bool isFloating() {
        return true;
    }

    bool isScalar() {
        return true;
    }

    bool isEmpty() {
        return (content == 0);
    }

    Element* newTensor(LispE* lisp, List* l);
    Element* replace(LispE* lisp, Element* i, Element* e) {
        content = e->asNumber();
        return this;
    }

    Element* duplicate_constant(LispE* lisp);

    Element* invert_sign(LispE* lisp);
    Element* reverse(LispE*, bool duplique = true);
    
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    void setvalue(double v) {content = v;}

    char check_match(LispE* lisp, Element* value) {
        return check_ok*(content == value->asNumber());
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || value->asNumber() == content);
    }
    
    bool isequal(LispE* lisp, Element* value) {
        return (value == this || value->asNumber() == content);
    }
    
    bool isNumber() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    double checkNumber(LispE* lisp) {
        return content;
    }
    
    li_long checkInteger(LispE* lisp) {
        return content;
    }
    
    int16_t checkShort(LispE* lisp) {
        return content;
    }
    
    wstring asString(LispE* lisp) {
        return convertToWString(content);
    }

    string toString(LispE* lisp) {
        return convertToString(content);
    }

    double asNumber() {
        return content;
    }

    float asFloat() {
        return content;
    }

    int16_t asShort() {
        return (int16_t)content;
    }

    li_long asInteger() {
        return (li_long)content;
    }
    
    int asInt() {
        return (int)content;
    }

    bool Boolean() {
        return (content);
    }
    
    virtual Element* fullcopy() {
        return new Number(content);
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new Number(content);
    }
    
    Element* bit_not(LispE* l);
    Element* bit_and(LispE* l, Element* e);
    Element* bit_and_not(LispE* l, Element* e);
    Element* bit_or(LispE* l, Element* e);
    Element* bit_xor(LispE* l, Element* e);
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    Element* leftshift(LispE* l, Element* e);
    Element* rightshift(LispE* l, Element* e);
    
    Element* plus_direct(LispE* lisp, Element* e);
    Element* minus_direct(LispE* lisp, Element* e);
    Element* multiply_direct(LispE* lisp, Element* e);
    Element* divide_direct(LispE* lisp, Element* e);
};

class Numberpool : public Number {
public:
    LispE* lisp;
    Numberpool(LispE* l, double d) : lisp(l), Number(d) {}
    Numberpool(double d) : lisp(NULL), Number(d, s_constant) {}
    
    inline Numberpool* set(double d) {
        content = d;
        return this;
    }
    
    virtual void decrementstatus(uint16_t nb);
    virtual void decrement();
    virtual void release();
    
    virtual Element* fullcopy();
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    virtual Element* copying(bool duplicate = true);
};

class Constfloat : public Floatpool {
public:
    bool provide;
    
    Constfloat(double d) : Floatpool(d) {
        status = s_constant;
        provide = false;
    }
    
    Constfloat(LispE* lisp, double d) : Floatpool(lisp, d) {
		status = s_constant;
        provide = false;
	}

    bool garbageable() {
        return false;
    }
    
    void incrementstatus(uint16_t nb) {}
    void decrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

    void release() {}
    
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* duplicate_constant(LispE* lisp);
};

class Constnumber : public Numberpool {
public:
    bool provide;
    
    Constnumber(double d) : Numberpool(d) {
        status = s_constant;
        provide = false;
    }
    
    Constnumber(LispE* lisp, double d) : Numberpool(lisp, d) {
        status = s_constant;
        provide = false;
    }

    bool garbageable() {
        return false;
    }
    
    void incrementstatus(uint16_t nb) {}
    void decrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

    void release() {}
    
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* duplicate_constant(LispE* lisp);
};

class Short : public Element {
public:
 
    int16_t content;
    Short(int16_t d) : Element(t_short) {
        content = d;
    }
    
    Short(int16_t d, uint16_t s) : content(d), Element(t_short, s) {}

    bool equalvalue(int16_t n) {
        return (content == n);
    }

    bool isScalar() {
        return true;
    }

    Element* newTensor(LispE* lisp, List* l);
    
    bool isEmpty() {
        return (content == 0);
    }

    Element* duplicate_constant(LispE* lisp);
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        content = e->asShort();
        return this;
    }

    Element* invert_sign(LispE* lisp);
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    void setvalue(int16_t v) { content = v;}

    
    char check_match(LispE* lisp, Element* value) {
        return check_ok*(content == value->asInteger());
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || value->asInteger() == content);
    }

    bool isequal(LispE* lisp, Element* value) {
        return (value == this || (value->isFloating()?asFloat() == value->asFloat():content == value->asShort()));
    }

    Element* reverse(LispE*, bool duplique = true);
    
    u_ustring asUString(LispE* lisp) {
        return convertToUString((long)content);
    }

    wstring asString(LispE* lisp) {
        return convertToWString((long)content);
    }

    string toString(LispE* lisp) {
        return convertToString((long)content);
    }

    bool isInteger() {
        return true;
    }

    bool isNumber() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    double checkNumber(LispE* lisp) {
        return content;
    }
    
    li_long checkInteger(LispE* lisp) {
        return content;
    }
    
    int16_t checkShort(LispE* lisp) {
        return content;
    }

    double asNumber() {
        return content;
    }
    
    float asFloat() {
        return content;
    }

    int16_t asShort() {
        return content;
    }

    li_long asInteger() {
        return content;
    }
    
    int asInt() {
        return (int)content;
    }

    bool Boolean() {
        return (content);
    }
    
    Element* fullcopy() {
        return new Short(content);
    }

    Element* copyatom(LispE* lisp, uint16_t s) {
        if (status < s)
            return this;
        return new Short(content);
    }

    // There is a difference between the two copies
    //The first one makes a final copy
    Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new Short(content);
    }
    
    Element* bit_not(LispE* l);
    Element* bit_and(LispE* l, Element* e);
    Element* bit_and_not(LispE* l, Element* e);
    Element* bit_or(LispE* l, Element* e);
    Element* bit_xor(LispE* l, Element* e);
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    Element* leftshift(LispE* l, Element* e);
    Element* rightshift(LispE* l, Element* e);

    Element* plus_direct(LispE* lisp, Element* e);
    Element* minus_direct(LispE* lisp, Element* e);
    Element* multiply_direct(LispE* lisp, Element* e);
    Element* divide_direct(LispE* lisp, Element* e);

};

class Complexe : public Element {
public:
 
    std::complex<double> content;
    
    Complexe(std::complex<double>& cmp) : Element(t_complex), content(cmp) {}
    Complexe(double d, double imaginary) : Element(t_complex), content(d, imaginary) {}
    Complexe(double d, double imaginary, uint16_t s) : content(d, imaginary), Element(t_short, s) {}

    bool isScalar() {
        return true;
    }

    Element* duplicate_constant(LispE* lisp);
    
    Element* invert_sign(LispE* lisp);
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    void setvalue(int16_t v) { content = v;}

    
    char check_match(LispE* lisp, Element* value) {
        return check_ok*(value->type == t_complex && content == ((Complexe*)value)->content);
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || (value->type == t_complex && content == ((Complexe*)value)->content));
    }

    bool isequal(LispE* lisp, Element* value) {
        return (value == this || (value->type == t_complex && content == ((Complexe*)value)->content));
    }

    Element* reverse(LispE*, bool duplique = true);
    
    bool isEmpty() {
        return (content.imag() == 0 && content.real() == 0);
    }

    u_ustring asUString(LispE* lisp) {
        u_ustring reel = convertToUString((double)content.real());
        reel += U",";
        double i = content.imag();
        if (i == 1)
            reel += U"";
        else {
            if (i == -1)
                reel += U"-";
            else
                reel += convertToUString((double)content.imag());
        }
        reel += U"i";
        return reel;
    }

    wstring asString(LispE* lisp) {
        wstring reel = convertToWString((double)content.real());
        reel += L",";
        double i = content.imag();
        if (i == 1)
            reel += L"";
        else {
            if (i == -1)
                reel += L"-";
            else
                reel += convertToWString((double)content.imag());
        }
        reel += L"i";
        return reel;
    }

    string toString(LispE* lisp) {
        string reel = convertToString((double)content.real());
        reel += ",";
        double i = content.imag();
        if (i == 1)
            reel += "";
        else {
            if (i == -1)
                reel += "-";
            else
                reel += convertToString((double)content.imag());
        }
        reel += "i";
        return reel;
    }

    bool isNumber() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    double checkNumber(LispE* lisp) {
        return content.real();
    }
    
    li_long checkInteger(LispE* lisp) {
        return content.real();
    }
    
    int16_t checkShort(LispE* lisp) {
        return content.real();
    }

    double asNumber() {
        return content.real();
    }
    
    float asFloat() {
        return content.real();
    }

    int16_t asShort() {
        return content.real();
    }

    li_long asInteger() {
        return content.real();
    }
    
    int asInt() {
        return (int)content.real();
    }

    bool Boolean() {
        return (content.real() || content.imag());
    }
    
    virtual Element* fullcopy() {
        return new Complexe(content);
    }

    virtual Element* copyatom(LispE* lisp, uint16_t s) {
        if (status < s)
            return this;
        return new Complexe(content);
    }

    // There is a difference between the two copies
    //The first one makes a final copy
    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new Complexe(content);
    }
    
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);

    Element* plus_direct(LispE* lisp, Element* e);
    Element* minus_direct(LispE* lisp, Element* e);
    Element* multiply_direct(LispE* lisp, Element* e);
    Element* divide_direct(LispE* lisp, Element* e);

};

/*
Complex(std::complex<double>& cmp) : Element(t_complex), content(cmp) {}
Complex(double d, double imaginary) : Element(t_complex), content(d, imaginary) {}
Complex(double d, double imaginary, uint16_t s) : content(d, imaginary), Element(t_short, s) {}
*/
 
class Complexepool : public Complexe {
public:
    LispE* lisp;
    
    Complexepool(LispE* l, std::complex<double>& cmp) : lisp(l), Complexe(cmp) {}
    Complexepool(LispE* l, double d, double imaginary) : lisp(l), Complexe(d, imaginary) {}
    Complexepool(double d, double imaginary) : lisp(NULL), Complexe(d, imaginary, s_constant) {}

    inline Complexepool* set(double d, double imaginary) {
        content = std::complex<double>(d, imaginary);
        return this;
    }

    inline Complexepool* set(std::complex<double>& d) {
        content = d;
        return this;
    }

    virtual void decrementstatus(uint16_t nb);
    virtual void decrement();
    
    virtual void release();
    virtual Element* fullcopy();
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    virtual Element* copying(bool duplicate = true);

};


class Integer : public Element {
public:
 
    li_long content;
    Integer(li_long d) : Element(t_integer) {
        content = d;
    }
    
    Integer(li_long d, uint16_t s) : content(d), Element(t_integer, s) {}

    bool equalvalue(li_long n) {
        return (content == n);
    }
    
    Element* newTensor(LispE* lisp, List* l);
    bool isEmpty() {
        return (content == 0);
    }

    bool isScalar() {
        return true;
    }

    Element* duplicate_constant(LispE* lisp);

    Element* invert_sign(LispE* lisp);
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        content = e->asInteger();
        return this;
    }

    void setvalue(li_long v) { content = v;}

    char check_match(LispE* lisp, Element* value) {
        return check_ok*(content == value->asInteger());
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || value->asInteger() == content);
    }
    
    bool isequal(LispE* lisp, Element* value) {
        return (value == this || (value->type == t_longinteger?value->egal(this):(value->isFloating()?asNumber() == value->asNumber():content == value->asInteger())));
    }
    
    Element* reverse(LispE*, bool duplique = true);
    
    u_ustring asUString(LispE* lisp) {
        return convertToUString(content);
    }

    wstring asString(LispE* lisp) {
        return convertToWString(content);
    }

    string toString(LispE* lisp) {
        return convertToString(content);
    }

    bool isInteger() {
        return true;
    }
    
    bool isNumber() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    double checkNumber(LispE* lisp) {
        return content;
    }
    
    li_long checkInteger(LispE* lisp) {
        return content;
    }

    int16_t checkShort(LispE* lisp) {
        return content;
    }

    double asNumber() {
        return content;
    }
    
    float asFloat() {
        return content;
    }

    int16_t asShort() {
        return content;
    }

    li_long asInteger() {
        return content;
    }
    
    int asInt() {
        return (int)content;
    }

    bool Boolean() {
        return (content);
    }
    
    virtual Element* fullcopy() {
        return new Integer(content);
    }

    virtual Element* copyatom(LispE* lisp, uint16_t s);

    // There is a difference between the two copies
    //The first one makes a final copy
    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new Integer(content);
    }
    
    Element* bit_not(LispE* l);
    Element* bit_and(LispE* l, Element* e);
    Element* bit_and_not(LispE* l, Element* e);
    Element* bit_or(LispE* l, Element* e);
    Element* bit_xor(LispE* l, Element* e);
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    Element* leftshift(LispE* l, Element* e);
    Element* rightshift(LispE* l, Element* e);

    Element* plus_direct(LispE* lisp, Element* e);
    Element* minus_direct(LispE* lisp, Element* e);
    Element* multiply_direct(LispE* lisp, Element* e);
    Element* divide_direct(LispE* lisp, Element* e);

};

class Integerpool : public Integer {
public:
    LispE* lisp;
    Integerpool(LispE* l, li_long d) : lisp(l), Integer(d) {}
    Integerpool(li_long d) : lisp(NULL), Integer(d, s_constant) {}

    inline Integerpool* set(li_long d) {
        content = d;
        return this;
    }

    virtual void decrementstatus(uint16_t nb);
    virtual void decrement();
    
    virtual void release();
    virtual Element* fullcopy();
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    virtual Element* copying(bool duplicate = true);

};

class Constinteger : public Integerpool {
public:
    bool provide;
    
    Constinteger(li_long d) : Integerpool(d) {
        provide = false;
        status = s_constant;
    }
    
    Constinteger(LispE* l, double d) : Integerpool(l, d) {
        status = s_constant;
        provide = false;
    }

    bool garbageable() {
        return false;
    }
    
    void incrementstatus(uint16_t nb) {}
    void decrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

    
    void release() {}
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* duplicate_constant(LispE* lisp);
};

class Constshort : public Short {
public:

    Constshort(int16_t d) : Short(d) {
        status = s_constant;
    }
    
    bool garbageable() {
        return false;
    }
    
    void incrementstatus(uint16_t nb) {}
    void decrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}

    
    void release() {}
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* duplicate_constant(LispE* lisp);
};

//------------------------------------------------------------------------------------------
// Bignum: the value of a longinteger_ (very long integers)
// Sign and magnitude, in base 10^9 (the display is direct), the least significant "digit" first
// Zero has no digit and is never negative
//------------------------------------------------------------------------------------------
class Bignum {
public:
    std::vector<uint32_t> digits;
    bool negative;

    Bignum() : negative(false) {}
    Bignum(li_long v) : negative(false) {
        set(v);
    }

    void set(li_long v);
    bool set(double d);
    //false if the string is not an integer: spaces, an optional sign, digits, spaces
    bool set(std::string s);

    bool isZero() const {
        return digits.empty();
    }
    
    //true if the value fits into a li_long
    bool fits() const;
    li_long toLong() const;
    double toDouble() const;
    std::string toString() const;

    //-1, 0 or 1
    int compare(const Bignum& b) const;
    bool isOdd() const {
        return (!digits.empty() && (digits[0] & 1));
    }
    
    void negate() {
        if (!digits.empty())
            negative = !negative;
    }

    void add(const Bignum& b);
    void subtract(const Bignum& b);
    void multiply(const Bignum& b);
    //Division toward zero, as in C and for integer_: the remainder has the sign of the dividend
    //Returns false if b is zero
    bool divmod(const Bignum& b, Bignum& quotient, Bignum& remainder) const;
    void power(uint64_t exponent);
};

//------------------------------------------------------------------------------------------
// longinteger_: an integer of any size, created with (longinteger v) (v: a number or a string of digits)
// As soon as one operand is a longinteger_, integer_ and short_ operations are done on longinteger_
// (see maths.cxx: the promotion at the beginning of the methods of Integer and Short)
// With a longinteger_, / is the integer division (toward zero) and % its remainder (the sign of the dividend)
//------------------------------------------------------------------------------------------
class LongInteger : public Element {
public:
    
    Bignum content;
    
    LongInteger() : Element(t_longinteger) {}
    LongInteger(li_long v) : content(v), Element(t_longinteger) {}
    LongInteger(const Bignum& v) : content(v), Element(t_longinteger) {}
    
    bool equalvalue(li_long n) {
        return (content.fits() && content.toLong() == n);
    }
    
    bool equalvalue(double v) {
        return (content.toDouble() == v);
    }
    
    bool isEmpty() {
        return content.isZero();
    }
    
    bool isScalar() {
        return true;
    }
    
    bool isInteger() {
        return true;
    }
    
    bool isNumber() {
        return true;
    }
    
    bool Boolean() {
        return !content.isZero();
    }
    
    Element* duplicate_constant(LispE* lisp) {
        return !status?this:new LongInteger(content);
    }
    
    Element* invert_sign(LispE* lisp);
    Element* negate(LispE* lisp);
    
    //-1, 0, 1 for e: an integer_, a short_, a longinteger_ or a floating value; 2 if e is not a number
    int compare_with(Element* e);
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    char check_match(LispE* lisp, Element* value) {
        return check_ok*egal(value);
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || egal(value));
    }
    
    bool isequal(LispE* lisp, Element* value) {
        return (value == this || egal(value));
    }
    
    u_ustring asUString(LispE* lisp) {
        std::string s = content.toString();
        return u_ustring(s.begin(), s.end());
    }
    
    wstring asString(LispE* lisp) {
        std::string s = content.toString();
        return wstring(s.begin(), s.end());
    }
    
    string toString(LispE* lisp) {
        return content.toString();
    }
    
    double asNumber() {
        return content.toDouble();
    }
    
    float asFloat() {
        return (float)content.toDouble();
    }
    
    //Beyond 64 bits, the value is saturated (checkInteger raises an error instead)
    li_long asInteger() {
        if (content.fits())
            return content.toLong();
        return content.negative?(li_long)(-9223372036854775807LL - 1):(li_long)9223372036854775807LL;
    }
    
    int16_t asShort() {
        return (int16_t)asInteger();
    }
    
    int asInt() {
        return (int)asInteger();
    }
    
    double checkNumber(LispE* lisp) {
        return content.toDouble();
    }
    
    li_long checkInteger(LispE* lisp);
    int16_t checkShort(LispE* lisp);
    
    Element* fullcopy() {
        return new LongInteger(content);
    }
    
    Element* copyatom(LispE* lisp, uint16_t s) {
        return (status < s)?this:new LongInteger(content);
    }
    
    Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        return new LongInteger(content);
    }
    
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    
    Element* plus_direct(LispE* lisp, Element* e) {
        return plus(lisp, e);
    }
    Element* minus_direct(LispE* lisp, Element* e) {
        return minus(lisp, e);
    }
    Element* multiply_direct(LispE* lisp, Element* e) {
        return multiply(lisp, e);
    }
    Element* divide_direct(LispE* lisp, Element* e) {
        return divide(lisp, e);
    }
};

//True if the string is only an integer: spaces, an optional sign, digits, spaces.
//Such a string is converted with convertinginteger, which is exact: going through a
//double (convertingfloathexa) loses the digits beyond 2^53
template <class S> bool is_integer_string(S& s) {
    long i = 0, sz = s.size();
    while (i < sz && s[i] <= 32) i++;
    if (i < sz && (s[i] == '-' || s[i] == '+')) i++;
    long first = i;
    while (i < sz && s[i] >= '0' && s[i] <= '9') i++;
    if (i == first)
        return false;
    while (i < sz && s[i] <= 32) i++;
    return (i == sz);
}

class String : public Element {
public:
  
    u_ustring content;
    
    String() : Element(t_string) {}
    
    String(wchar_t c) : Element(t_string) {
        content = (u_uchar)c;
    }
    String(string c) : Element(t_string) {
        s_utf8_to_unicode(content, c, c.size());
    }
    String(wstring c) : Element(t_string) {
        content = _w_to_u(c);
    }
    String(wstring c, uint16_t s) : Element(t_string, s) {
        content = _w_to_u(c);
    }
    String(u_ustring c) : Element(t_string) {
        content = c;
    }
    String(u_ustring c, uint16_t s) : Element(t_string, s) {
        content = c;
    }

    virtual Element* duplicate_constant(LispE* lisp);

    Element* asList(LispE* lisp, List* l);
    
    void setvalue(u_ustring& v) {
        content = v;
    }

    bool isString() {
        return true;
    }
    
    Element* bytes(LispE* lisp);
    void push_element(LispE* lisp, List* l);
    void push_element_true(LispE* lisp, List* l);
    void push_element_front(LispE* lisp, List* l);
    void push_element_back(LispE* lisp, List* l);

    void append(Element* e) {
        content += e->asUString(NULL);
    }
        
    Element* cadr(LispE*, u_ustring& actions);
    Element* rotating(LispE* lisp, bool left);
    Element* rotate(LispE*, long nb);
    
    bool compare_string(LispE*, u_ustring& u) {
        return (content == u);
    }
        
    char check_match(LispE* lisp, Element* value) {
        return check_ok*value->compare_string(lisp, content);
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        return (value == this || value->compare_string(lisp, content));
    }
    
    bool isequal(LispE* lisp, Element* value) {
        return (value == this || value->compare_string(lisp, content));
    }
    
    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    bool isEmpty() {
        return (content == U"");
    }
        
    void* begin_iter() {
        long* n = new long[1];
        n[0] = 0;
        return n;
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (long*)it;
    }

    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* replace(LispE* lisp, Element* i, Element* e);
    Element* replace(LispE* lisp, long i, Element* e);
    
    Element* list_and(LispE*, Element* value);
    Element* list_xor(LispE*, Element* value);
    Element* list_or(LispE*, Element* value);

    Element* insert(LispE* lisp, Element* e, long idx);
    bool insertion(Element* e, long idx) {
        if (idx >= content.size())
            content += e->asUString(NULL);
        else
            content.insert(idx, e->asUString(NULL));
        return true;
    }
            
    Element* insert_with_compare(LispE*, Element* e, List& comparison);
    
    bool equalvalue(u_ustring& v) {
        return (v == content);
    }

    
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    Element* protected_index(LispE*,li_long i);
    
    Element* value_from_index(LispE*, long i);
    
    Element* value_on_index(LispE*, long i);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    Element* reverse(LispE*, bool duplique = true);

    Element* last_element(LispE* lisp);
    
    long size() {
        return content.size();
    }
    
    Element* extraction(LispE* lisp, List*);
    Element* replace_in(LispE* lisp, List*);
    
    Element* car(LispE*);
    Element* cdr(LispE*);
    
    
    wstring jsonString(LispE* lisp) {
        return wjsonstring(content);
    }
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        os << jsonstring(toString(lisp));
    }

    virtual wstring wstringInList(LispE* lisp) {
        return wdoublequoted(content);
    }

    virtual string stringInList(LispE* lisp) {
        return doublequoted(toString(lisp));
    }

    virtual u_ustring stringInUList(LispE* lisp) {
        return udoublequoted(content);
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    
    virtual Element* fullcopy() {
        return new String(content);
    }

    // There is a difference between the two copies
    //The first one makes a final copy
    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new String(content);
    }
    
    virtual wstring asString(LispE* lisp) {
        return _u_to_w(content);
    }

    virtual u_ustring asUString(LispE* lisp) {
        return content;
    }

    Element* charge(LispE* lisp, string chemin);
    Element* chargebin(LispE* lisp, string chemin);
    
    bool Boolean() {
        return (content != U"");
    }
    
    double asNumber() {
        return convertingfloathexa(content);
    }
    
    float asFloat() {
        return convertingfloathexa(content);
    }

    int16_t asShort() {
        return (int16_t)convertingfloathexa(content);
    }
    
    li_long asInteger() {
        if (is_integer_string(content))
            return convertinginteger(content);
        return (li_long)convertingfloathexa(content);
    }
    
    Element* plus(LispE* l, Element* e);
    Element* thekeys(LispE* lisp);
    Element* to_strings(LispE* lisp);
};

class Longstring : public String {
public:
    
    Longstring() : String() {type = t_longstring;}
    Longstring(wstring d) : String(d) {type = t_longstring;}
    Longstring(u_ustring& d) : String(d) {type = t_longstring;}
    Longstring(u_ustring& d, uint16_t s) : String(d, s) {type = t_longstring;}

    wstring wstringInList(LispE* lisp) {
        wstring cnt;
        if (content.find(U"`") == -1) {
            cnt = L"`";
            cnt += _u_to_w(content);
            cnt += L"`";
            return cnt;
        }
        cnt = L"«";
        cnt += _u_to_w(content);
        cnt += L"»";
        return cnt;
    }

    string stringInList(LispE* lisp) {
        string cnt;
        s_unicode_to_utf8(cnt, content);
        if (content.find(U"`") == -1) {
            cnt = "`" + cnt;
            cnt += "`";
            return cnt;
        }
        cnt = "«" + cnt;
        cnt += "»";
        return cnt;
    }

    u_ustring stringInUList(LispE* lisp) {
        u_ustring cnt;
        if (content.find(U"`") == -1) {
            cnt = U"`";
            cnt += content;
            cnt += U"`";
            return cnt;
        }
        cnt = U"«";
        cnt += content;
        cnt += U"»";
        return cnt;
    }

    Element* copyatom(LispE* lisp, uint16_t s) {
        return (status < s)?this:new Longstring(content);
    }
    
    Element* fullcopy() {
        return new Longstring(content);
    }

    Element* duplicate_constant(LispE* lisp);
    
    // There is a difference between the two copies
    //The first one makes a final copy
    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new Longstring(content);
    }

};

class Stringpool : public String {
public:
    LispE* lisp;

    Stringpool(LispE* l) : lisp(l) {}
    Stringpool(LispE* l, u_ustring& d) : lisp(l), String(d) {}
    Stringpool(u_ustring& d) : lisp(NULL), String(d, s_constant) {}
    
    inline Stringpool* set(u_ustring& d) {
        content = d;
        return this;
    }
    
    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    virtual Element* fullcopy();
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    virtual Element* copying(bool duplicate = true);

};

class Conststring : public Stringpool {
public:
    bool provide;
    
    Conststring(u_ustring w) : Stringpool(w) {
        provide = false;
        status = s_constant;
    }
    
	Conststring(LispE* l, u_ustring w) : Stringpool(l, w) {
		status = s_constant;
        provide = false;
	}

    bool garbageable() {
        return false;
    }
    
    void incrementstatus(uint16_t nb) {}
    void decrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}
    void release() {}

    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* duplicate_constant(LispE* lisp);
};

class Stringbyte : public Element {
public:
    string content;
    
    Stringbyte() : Element(t_stringbyte) {}
    
    Stringbyte(unsigned char c) : Element(t_stringbyte) {
        content = c;
    }
    Stringbyte(string c) : Element(t_stringbyte), content(c) {}
    Stringbyte(wstring c) : Element(t_stringbyte) {
        s_unicode_to_utf8(content, c);
    }
    Stringbyte(wstring c, uint16_t s) : Element(t_stringbyte, s) {
        s_unicode_to_utf8(content, c);
    }
    
    Stringbyte(u_ustring c) : Element(t_stringbyte) {
        s_unicode_to_utf8(content, c);
    }
    
    Stringbyte(u_ustring c, uint16_t s) : Element(t_stringbyte, s) {
        s_unicode_to_utf8(content, c);
    }

    Stringbyte(String* c) : Element(t_stringbyte) {
        s_unicode_to_utf8(content, c->content);
    }
    
    Element* duplicate_constant(LispE* lisp);

    Element* charge(LispE* lisp, string chemin);
    
    Element* asList(LispE* lisp, List* l);
    
    void setvalue(string& v) {
        content = v;
    }

    bool isString() {
        return true;
    }
    
    Element* bytes(LispE* lisp);
    void push_element(LispE* lisp, List* l);
    void push_element_true(LispE* lisp, List* l);
    void push_element_front(LispE* lisp, List* l);
    void push_element_back(LispE* lisp, List* l);

    void append(Element* e) {
        content += e->toString(NULL);
    }
        
    Element* cadr(LispE*, u_ustring& actions);
    Element* rotating(LispE* lisp, bool left);
    Element* rotate(LispE*, long nb);
    
    bool compare_string(LispE*, u_ustring& u) {
        string e;
        s_unicode_to_utf8(e, u);
        return (content == e);
    }
        
    char check_match(LispE* lisp, Element* value) {
        u_ustring u = asUString(lisp);
        return check_ok*value->compare_string(lisp, u);
    }
    
    bool unify(LispE* lisp, Element* value, bool record) {
        u_ustring u = asUString(lisp);
        return (value == this || value->compare_string(lisp, u));
    }
    
    bool isequal(LispE* lisp, Element* value) {
        u_ustring u = asUString(lisp);
        return (value == this || value->compare_string(lisp, u));
    }
    
    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    bool isEmpty() {
        return (content == "");
    }
        
    void* begin_iter() {
        long* n = new long[1];
        n[0] = 0;
        return n;
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (long*)it;
    }

    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* replace(LispE* lisp, Element* i, Element* e);
    Element* replace(LispE* lisp, long i, Element* e);

    Element* list_and(LispE*, Element* value);
    Element* list_xor(LispE*, Element* value);
    Element* list_or(LispE*, Element* value);

    Element* insert(LispE* lisp, Element* e, long idx);
    bool insertion(Element* e, long idx) {
        if (idx >= content.size())
            content += e->toString(NULL);
        else
            content.insert(idx, e->toString(NULL));
        return true;
    }
            
    Element* insert_with_compare(LispE*, Element* e, List& comparison);
    
    bool equalvalue(u_ustring& v) {
        return (v == asUString(NULL));
    }
    
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    Element* less(LispE* lisp, Element* e);
    Element* compare(LispE* lisp, Element* e);
    Element* lessorequal(LispE* lisp, Element* e);
    Element* more(LispE* lisp, Element* e);
    Element* moreorequal(LispE* lisp, Element* e);
    
    Element* protected_index(LispE*,li_long i);
    
    Element* value_from_index(LispE*, long i);
    
    Element* value_on_index(LispE*, long i);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    Element* reverse(LispE*, bool duplique = true);

    Element* last_element(LispE* lisp);
    
    long size() {
        return size_c(content);
    }
    
    Element* extraction(LispE* lisp, List*);
    Element* replace_in(LispE* lisp, List*);
    
    Element* car(LispE*);
    Element* cdr(LispE*);
    
    
    wstring jsonString(LispE* lisp) {
        return wjsonstring(asString(lisp));
    }
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        os << jsonstring(toString(lisp));
    }

    wstring wstringInList(LispE* lisp) {
        return wdoublequoted(asString(lisp));
    }

    string stringInList(LispE* lisp) {
        return doublequoted(toString(lisp));
    }

    u_ustring stringInUList(LispE* lisp) {
        return udoublequoted(asUString(lisp));
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    
    virtual Element* fullcopy() {
        return new String(content);
    }

    // There is a difference between the two copies
    //The first one makes a final copy
    virtual Element* copying(bool duplicate = true) {
        if (!status)
            return this;
        
        return new String(content);
    }
    
    string toString(LispE* lisp) {
        return content;
    }
    
    wstring asString(LispE* lisp) {
        wstring w;
        s_utf8_to_unicode(w, content, content.size());
        return w;        
    }

    u_ustring asUString(LispE* lisp) {
        u_ustring c;
        s_utf8_to_unicode(c, content, content.size());
        return c;
    }

    bool Boolean() {
        return (content != "");
    }
    
    double asNumber() {
        return convertingfloathexa(content);
    }
    
    float asFloat() {
        return convertingfloathexa(content);
    }

    int16_t asShort() {
        return (int16_t)convertingfloathexa(content);
    }
    
    li_long asInteger() {
        if (is_integer_string(content))
            return convertinginteger(content);
        return (li_long)convertingfloathexa(content);
    }
    
    Element* plus(LispE* l, Element* e);
    Element* thekeys(LispE* lisp);
    Element* to_strings(LispE* lisp);
};

class Conststringbyte : public Stringbyte {
public:
    bool provide;
    
    Conststringbyte(string w) : Stringbyte(w) {
        provide = false;
        status = s_constant;
    }

    Conststringbyte(u_ustring w) : Stringbyte(w) {
        provide = false;
        status = s_constant;
    }

    bool garbageable() {
        return false;
    }
    
    void incrementstatus(uint16_t nb) {}
    void decrementstatus(uint16_t nb) {}
    void increment() {}
    void decrement() {}
    void release() {}

    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* duplicate_constant(LispE* lisp);
};


class Infiniterangenumber : public Element {
public:
    Constnumber exchange_value;
    LispE* lisp;
    double initial_value;
    double increment;
    double bound;
    bool infinite_loop;

    Infiniterangenumber(LispE* l, double v, double i) : Element(l_list), exchange_value(v) {
        initial_value = v;
        increment = i;
        infinite_loop = true;
        bound = 0;
        lisp = l;
    }
    
    Infiniterangenumber(LispE* l, double v, double i, double b) : Element(l_list), exchange_value(v) {
        initial_value = v;
        increment = i;
        infinite_loop = false;
        bound = b;
        lisp = l;
    }

    Infiniterangenumber* set(double v, double i) {
        initial_value = v;
        increment = i;
        infinite_loop = true;
        bound = 0;
        return this;
    }
    
    Infiniterangenumber* set(double v, double i, double b) {
        initial_value = v;
        increment = i;
        infinite_loop = false;
        bound = b;
        return this;
    }
    
    void* begin_iter() {
        double* iter = new double[1];
        iter[0] = initial_value;
        return iter;
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);
    void clean_iter(void* it) {
        delete[] (double*)it;
    }

    inline bool compare(char check, double value) {
        return (!check || (check == -1 && value > bound) || (check == 1 && value < bound));
    }

    bool isContainer() {
        return true;
    }
    
    bool isList() {
        return true;
    }
    
    long size() {
        if (infinite_loop)
            return (((uint64_t)-1) >> 1);

        long nb = 0;
        double v = initial_value;
        
        if (increment < 0) {
            while (v > bound) {
                nb++;
                v += increment;
            }
        }
        else {
            while (v < bound) {
                nb++;
                v += increment;
            }
        }
        
        return nb;
    }

    wstring asString(LispE* lisp);
    
    Element* index(long i) {
        exchange_value.content = initial_value + increment*i;
        return &exchange_value;
    }
    
    Element* value_on_index(LispE* lisp, long i);
    
    Element* loop(LispE* lisp, int16_t label,  List* code);
    Element* car(LispE*);
    Element* cdr(LispE*);
    
    void release();
    void decrementstatus(uint16_t nb);
    void decrement();

};

class Infiniterangeinteger : public Element {
public:
    Constinteger exchange_value;
    LispE* lisp;
    long initial_value;
    long increment;
    long bound;
    bool infinite_loop;
    
    Infiniterangeinteger(LispE* l, long v, long i) : Element(l_list), exchange_value(v) {
        initial_value = v;
        increment = i;
        infinite_loop = true;
        bound = 0;
        lisp = l;
    }
    
    Infiniterangeinteger(LispE* l, long v, long i, long b) : Element(l_list), exchange_value(v)  {
        initial_value = v;
        increment = i;
        infinite_loop = false;
        bound = b;
        lisp = l;
    }
    
    inline bool compare(char check, long value) {
        return (!check || (check == -1 && value > bound) || (check == 1 && value < bound));
    }
    
    Infiniterangeinteger* set(long v, long i) {
        initial_value = v;
        increment = i;
        infinite_loop = true;
        bound = 0;
        return this;
    }
    
    Infiniterangeinteger* set(long v, long i, long b) {
        initial_value = v;
        increment = i;
        infinite_loop = false;
        bound = b;
        return this;
    }

    void* begin_iter() {
        long* iter = new long[1];
        iter[0] = initial_value;
        return iter;
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);
    void clean_iter(void* it) {
        delete[] (long*)it;
    }

    bool isContainer() {
        return true;
    }
    
    bool isList() {
        return true;
    }
    
    long size() {
        //same stop as next_iter: we stop before bound, in the direction of increment
        if (infinite_loop || !increment)
            return (((uint64_t)-1) >> 1);
        if (increment > 0)
            return (bound <= initial_value)?0:(bound - initial_value + increment - 1)/increment;
        return (bound >= initial_value)?0:(initial_value - bound - increment - 1)/(-increment);
    }

    wstring asString(LispE* lisp);

    Element* index(long i) {
        exchange_value.content = initial_value + increment*i;
        return &exchange_value;
    }

    Element* value_on_index(LispE* lisp, long i);
    
    Element* loop(LispE* lisp, int16_t label,  List* code);
    Element* car(LispE*);
    Element* cdr(LispE*);

    void release();
    void decrementstatus(uint16_t nb);
    void decrement();

};

class Infinitelist : public Element {
public:
    Element* value;
    
    Infinitelist(LispE* lisp);
    
    bool isContainer() {
        return true;
    }
    
    bool isList() {
        return true;
    }
    
    u_ustring asUString(LispE* lisp);
    wstring asString(LispE* lisp);

    void append(Element* e) {
        e->increment();
        value->decrement();
        value = e;
    }
    
    Element* next_element() {
        return value->copying(false);
    }

    Element* loop(LispE* lisp, int16_t label,  List* code);
};

class Cyclelist : public Element {
public:
    Element* value;
    long idx;
    
    Cyclelist(LispE* lisp);
    
    bool isContainer() {
        return true;
    }
    
    bool isList() {
        return true;
    }
    
    void append(Element* e) {
        e->increment();
        value->decrement();
        value = e;
    }
    
    Element* next_element() {
        if (idx == value->size())
            idx = 0;
        Element* v = value->index(idx++);
        return v->copying(false);
    }
    
    u_ustring asUString(LispE* lisp);
    wstring asString(LispE* lisp);

    Element* loop(LispE* lisp, int16_t label,  List* code);
    
};


class Dictionary : public Element {
public:
    
    std::unordered_map<u_ustring, Element*> dictionary;
    Element* object;
    bool marking;
    bool usermarking;
    
    Dictionary() : Element(t_dictionary) {
        object = NULL;
        marking = false;
        usermarking =  false;
    }
    
    Dictionary(uint16_t s) : Element(t_dictionary, s) {
        object = NULL;
        marking = false;
        usermarking =  false;
    }
    
    ~Dictionary() {
        //There might be some left over
        for (const auto& a : dictionary)
            a.second->decrement();
    }
    
    bool isEmpty() {
        return dictionary.empty();
    }

    bool element_container(Element* e) {
        if (!status) {
            e->increment();
            release();
            e->decrementkeep();
        }
        return true;
    }
    
    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    void setmark(bool v) {
        marking = v;
    }
    
    bool mark() {
        return marking;
    }

    virtual Element* newInstance() {
        return new Dictionary;
    }

    virtual void* begin_iter() {
        return new std::unordered_map<u_ustring, Element*>::iterator(dictionary.begin());
    }
    
    virtual Element* next_iter(LispE* lisp, void* it);
    virtual Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::unordered_map<u_ustring, Element*>::iterator*)it;
    }

    void setusermark(bool v) {
        usermarking = v;
    }
    
    bool usermark() {
        return  usermarking;
    }

    void resetusermark() {
        if (marking)
            return;
        marking = true;
        usermarking = false;
        for (const auto& a: dictionary) {
            a.second->resetusermark();
        }
        marking = false;
    }

    void garbaging_values(LispE*);
    
    virtual Element* loop(LispE* lisp, int16_t label,  List* code);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);
    
    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);    
    Element* checkkey(LispE* lisp, Element* e);

    virtual Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Dictionary* d = new Dictionary;
        object = d;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->fullcopy();
            d->dictionary[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }

    virtual Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
            return this;
        
        Dictionary* d = new Dictionary;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->copying(false);
            d->dictionary[a.first] = e;
            e->increment();
        }
        return d;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    virtual Element* duplicate_constant(LispE* lisp);
    
    virtual Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    virtual void release() {
        if (!status && !marking) {
            marking = true;
            marking = false;
            delete this;
        }
    }
    
    virtual void decrement() {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status--;
        if (!status)
            delete this;
        else
            marking = false;
    }
    

    virtual void decrementstatus(uint16_t nb) {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status-=nb;
        if (!status)
            delete this;
        else
            marking = false;
    }
    
    virtual bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (e == object);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionary || e->size() != dictionary.size())
            return false;

        marking = true;
        object = e;

        Dictionary* d = (Dictionary*)e;
        for (const auto& a: dictionary) {
            if (!dictionary.count(a.first) ||
                !d->dictionary[a.first]->unify(lisp, a.second, record)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }

    bool isequal(LispE* lisp, Element* e) {
        if (marking)
            return (e == object);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionary || e->size() != dictionary.size())
            return false;

        marking = true;
        object = e;

        Dictionary* d = (Dictionary*)e;
        for (const auto& a: dictionary) {
            if (!dictionary.count(a.first) ||
                !d->dictionary.at(a.first)->isequal(lisp, a.second)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }
     

    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return dictionary.size();
    }
    
    virtual Element* reverse(LispE*, bool duplique = true);
    
    void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
        
        for (const auto& a: dictionary)
            a.second->protecting(protection, lisp);
    }

    virtual void jsonStream(LispE* lisp, std::ostream& os) {
        if (!dictionary.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        os << "{";
        string s;
        u_ustring u;
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            s = "";
            u = a.first;
            s_unicode_to_utf8(s, u);
            os << jsonstring(s);
            os << ":";
            a.second->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    virtual wstring jsonString(LispE* lisp) {
        if (!dictionary.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;
        wstring tampon(L"{");
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            tampon += wjsonstring(a.first);
            tampon += L":";
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    virtual wstring asString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon(L"{");
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += wdoublequoted(a.first);
            tampon += L":";
            tampon += a.second->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    virtual u_ustring asUString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon(U"{");
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += udoublequoted(a.first);
            tampon += U":";
            tampon += a.second->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    

    bool Boolean() {
        return (dictionary.size());
    }
    
    Element* on_index(u_ustring k) {
        auto it = dictionary.find(k);
        if (it != dictionary.end())
            return it->second;
        return NULL;
    }
    
    Element* protected_index(LispE*, u_ustring&);
    
    
    Element* value_on_index(wstring& k, LispE* l);
    Element* value_on_index(u_ustring& k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    
    virtual void recording(string& c, Element* e) {
        u_ustring k;
        s_utf8_to_unicode(k, c, c.size());
        auto it = dictionary.find(k);
        if (it != dictionary.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            dictionary[k] = e;
        e->increment();
    }
    
    virtual void recording(u_ustring& k, Element* e) {
        auto it = dictionary.find(k);
        if (it != dictionary.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            dictionary[k] = e;
        e->increment();
    }

    void store(u_ustring k, Element* e) {
        dictionary[k] = e;
        e->increment();
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        u_ustring k = i->asUString(lisp);
        recording(k, e);
        return this;
    }

    virtual Element* thekeys(LispE* lisp);
    virtual Element* thevalues(LispE* lisp);

    virtual bool remove(LispE* lisp, Element* e) {
        wstring d =  e->asString(lisp);
        return remove(d);
    }

    virtual bool remove(wstring& w) {
        u_pstring k = _w_to_u(w);
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }

    virtual bool remove(u_ustring& k) {
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }

};

class Dictionary_json : public Dictionary {
public:
    vecte_n<u_ustring> the_keys;
    u_ustring u_key;
    bool choice;
    
    Dictionary_json() : choice(true) {
        type = t_dictionaryjson;
    }

    Dictionary_json(Dictionary* d) : choice(true) {
        type = t_dictionaryjson;
        for (const auto& a : d->dictionary) {
            dictionary[a.first] = a.second->copying(false);
            the_keys.push_back(a.first);
        }
    }

    void reversechoice() {
        choice = 1 - choice;
    }

    bool verify() {
        return choice;
    }
    
    Element* reverse(LispE*, bool duplique = true);
    
    Element* newInstance() {
        return new Dictionary_json;
    }

    Element* thekeys(LispE* lisp);
    Element* thevalues(LispE* lisp);
    void* begin_iter() {
        long* n = new long[1];
        n[0] = 0;
        return n;
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);
    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    void recording(string& c, Element* e) {
        u_ustring k;
        s_utf8_to_unicode(k, c, c.size());
        auto it = dictionary.find(k);
        if (it != dictionary.end()) {
            it->second->decrement();
            it->second = e;
        }
        else {
            dictionary[k] = e;
            the_keys.push_back(k);
        }
        e->increment();
    }
    
    void recording(u_ustring& k, Element* e) {
        auto it = dictionary.find(k);
        if (it != dictionary.end()) {
            it->second->decrement();
            it->second = e;
        }
        else {
            dictionary[k] = e;
            the_keys.push_back(k);
        }
        e->increment();
    }

    void append(Element* e) {
        if (choice) {
            u_key = e->asUString(NULL);
            e->release();
        }
        else {
            the_keys.push_back(u_key);
            dictionary[u_key] = e;
            e->increment();
            reversechoice();
        }
    }

    bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (e == object);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionaryjson || e->size() != the_keys.size())
            return false;

        marking = true;
        object = e;

        Dictionary_json* d = (Dictionary_json*)e;
        u_ustring k;
        for (long i = 0; i < the_keys.size(); i++) {
            k = the_keys[i];
            if ( (d->the_keys[i] == k) ||
                !d->dictionary[k]->unify(lisp, d->dictionary[k], record)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }

    void jsonStream(LispE* lisp, std::ostream& os) {
        if (!the_keys.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        os << "{";
        string s;
        u_ustring u;
        bool premier = true;
        for (long i = 0; i < the_keys.size(); i++) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            s = "";
            u = the_keys[i];
            s_unicode_to_utf8(s, u);
            os << jsonstring(s);
            os << ":";
            dictionary[u]->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    wstring jsonString(LispE* lisp) {
        if (!dictionary.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;
        wstring tampon(L"{");
        
        bool premier = true;
        for (long i = 0; i < the_keys.size(); i++) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            tampon += wjsonstring(the_keys[i]);
            tampon += L":";
            tampon += dictionary[the_keys[i]]->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    wstring asString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon(L"{");
        
        bool premier = true;
        for (long i = 0; i < the_keys.size(); i++) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += wdoublequoted(the_keys[i]);
            tampon += L":";
            tampon += dictionary[the_keys[i]]->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon(U"{");
        
        bool premier = true;
        for (long i = 0; i < the_keys.size(); i++) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += udoublequoted(the_keys[i]);
            tampon += U":";
            tampon += dictionary[the_keys[i]]->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    
    bool remove(LispE* lisp, Element* e) {
        wstring d =  e->asString(lisp);
        return remove(d);
    }

    bool remove(wstring& w) {
        u_pstring k = _w_to_u(w);
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        long i = the_keys.search(k, 0);
        if (i != -1)
            the_keys.erase(i);
        return true;
    }

    bool remove(u_ustring& k) {
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        long i = the_keys.search(k, 0);
        if (i != -1)
            the_keys.erase(i);
        return true;
    }

    Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Dictionary_json* d = new Dictionary_json;
        d->the_keys = the_keys;
        object = d;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->fullcopy();
            d->dictionary[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }

    Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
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
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    virtual Element* duplicate_constant(LispE* lisp);
    
    virtual Element* join_in_list(LispE* lisp, u_ustring& sep);

};

class Dictionarypool : public Dictionary {
public:
    u_ustring u_key;
    LispE* lisp;
    bool choice;
    
    Dictionarypool(LispE* l) : choice(true), lisp(l) {}

    void reversechoice() {
        choice = 1 - choice;
    }

    bool verify() {
        return choice;
    }

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copying(bool duplicate = true);
    Element* newInstance();
    Element* copyatom(LispE* lisp, uint16_t s);
    
    void append(Element* e);
    void append(LispE* lisp, u_ustring& k);
    void append(LispE* lisp, double v);
    void append(LispE* lisp, li_long v);
};


//This version of the dictionary is indexed on a number
class Dictionary_n : public Element {
public:

    unordered_map<double, Element*> dictionary;
    Element* object;
    bool marking;
    bool usermarking;
    

    Dictionary_n() : Element(t_dictionaryn) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    Dictionary_n(uint16_t s) : Element(t_dictionaryn, s) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    ~Dictionary_n() {
        //There might be some left over
        for (const auto& a : dictionary)
            a.second->decrement();
    }

    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }

    bool isEmpty() {
        return dictionary.empty();
    }

    virtual Element* newInstance() {
        return new Dictionary_n;
    }

    bool element_container(Element* e) {
        if (!status) {
            e->increment();
            release();
            e->decrementkeep();
        }
        return true;
    }
    
    void setmark(bool v) {
        marking = v;
    }
    
    bool mark() {
        return marking;
    }

    Element* negate(LispE* lisp);
    
    void setusermark(bool v) {
        usermarking = v;
    }
    
    bool usermark() {
        return  usermarking;
    }

    void resetusermark() {
        if (marking)
            return;
        marking = true;
        usermarking = false;
        for (const auto& a: dictionary) {
            a.second->resetusermark();
        }
        marking = false;
    }

    void* begin_iter() {
        return new std::unordered_map<double, Element*>::iterator(dictionary.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::unordered_map<double, Element*>::iterator*)it;
    }

    void garbaging_values(LispE*);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);

    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* loop(LispE* lisp, int16_t label,  List* code);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);
    Element* reverse(LispE*, bool duplique = true);

    virtual Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Dictionary_n* d = new Dictionary_n;
        object = d;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->fullcopy();
            d->dictionary[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }
    

    virtual Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
            return this;
        
        Dictionary_n* d = new Dictionary_n;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->copying(false);
            d->dictionary[a.first] = e;
            e->increment();
        }
        return d;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    void release() {
        if (!status && !marking) {
            marking = true;
            marking = false;
            delete this;
        }
    }
    
    void decrement() {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status--;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    

    void decrementstatus(uint16_t nb) {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status -= nb;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionaryn || e->size() != dictionary.size())
            return false;
        
        marking =  true;
        object = e;
        
        Dictionary_n* d = (Dictionary_n*)e;
        for (const auto& a: dictionary) {
            if (!dictionary.count(a.first) ||
                !d->dictionary[a.first]->unify(lisp, a.second, record)) {
                marking = false;
                return false;
            }
        }

        marking = false;
        return true;
    }

    bool isequal(LispE* lisp, Element* e) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionaryn || e->size() != dictionary.size())
            return false;
        
        marking =  true;
        object = e;
        
        Dictionary_n* d = (Dictionary_n*)e;
        for (const auto& a: dictionary) {
            if (!dictionary.count(a.first) ||
                !d->dictionary.at(a.first)->isequal(lisp, a.second)) {
                marking = false;
                return false;
            }
        }

        marking = false;
        return true;
    }
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return dictionary.size();
    }
    
    void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
        
        for (const auto& a: dictionary)
            a.second->protecting(protection, lisp);
    }
    
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (!dictionary.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        os << "{";
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            os << a.first;
            os << ":";
            a.second->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    
    wstring jsonString(LispE* lisp) {
        if (!dictionary.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    
    wstring asString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon;
        tampon += U"{";
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += convertToUString(a.first);
            tampon += U":";
            tampon += a.second->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    

    bool Boolean() {
        return (dictionary.size());
    }
    
    Element* on_index(double k) {
        auto it = dictionary.find(k);
        if (it != dictionary.end())
            return it->second;
        return NULL;
    }

    Element* protected_index(LispE*, double k);

    Element* value_on_index(double k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    
    void recording(double  k, Element* e) {
        auto it = dictionary.find(k);
        if (it != dictionary.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            dictionary[k] = e;
        e->increment();
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        recording(i->asNumber(), e);
        return e;
    }
    
    Element* thekeys(LispE* lisp);
    
    Element* thevalues(LispE* lisp);
    
    bool remove(LispE*, Element* e) {
        double d =  e->asNumber();
        return remove(d);
    }

    bool remove(double k) {
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }
    
    //bool traverse(LispE*, Dictionary_as_list*);
};

class Dictionary_npool : public Dictionary_n {
public:
    LispE* lisp;
    
    Dictionary_npool(LispE* l) : lisp(l) {}

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* newInstance();
};

//This version of the dictionary is indexed on a number
class Dictionary_i : public Element {
public:

    unordered_map<li_long, Element*> dictionary;
    Element* object;
    bool marking;
    bool usermarking;
    

    Dictionary_i() : Element(t_dictionaryi) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    Dictionary_i(uint16_t s) : Element(t_dictionaryi, s) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    ~Dictionary_i() {
        //There might be some left over
        for (const auto& a : dictionary)
            a.second->decrement();
    }

    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }

    bool isEmpty() {
        return dictionary.empty();
    }

    void* begin_iter() {
        return new std::unordered_map<li_long, Element*>::iterator(dictionary.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::unordered_map<li_long, Element*>::iterator*)it;
    }

    virtual Element* newInstance() {
        return new Dictionary_i;
    }

    bool element_container(Element* e) {
        if (!status) {
            e->increment();
            release();
            e->decrementkeep();
        }
        return true;
    }
    
    void setmark(bool v) {
        marking = v;
    }
    
    bool mark() {
        return marking;
    }

    Element* negate(LispE* lisp);
    
    void setusermark(bool v) {
        usermarking = v;
    }
    
    bool usermark() {
        return  usermarking;
    }

    void resetusermark() {
        if (marking)
            return;
        marking = true;
        usermarking = false;
        for (const auto& a: dictionary) {
            a.second->resetusermark();
        }
        marking = false;
    }

    void garbaging_values(LispE*);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);

    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* loop(LispE* lisp, int16_t label,  List* code);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);
    Element* reverse(LispE*, bool duplique = true);

    virtual Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Dictionary_i* d = new Dictionary_i;
        object = d;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->fullcopy();
            d->dictionary[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }
    

    virtual Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
            return this;
        
        Dictionary_i* d = new Dictionary_i;
        Element* e;
        for (const auto& a: dictionary) {
            e = a.second->copying(false);
            d->dictionary[a.first] = e;
            e->increment();
        }
        return d;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    void release() {
        if (!status && !marking) {
            marking = true;
            marking = false;
            delete this;
        }
    }
    
    void decrement() {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status--;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    

    void decrementstatus(uint16_t nb) {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status-=nb;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionaryi || e->size() != dictionary.size())
            return false;
        
        marking =  true;
        object = e;
        
        Dictionary_i* d = (Dictionary_i*)e;
        for (const auto& a: dictionary) {
            if (!dictionary.count(a.first) ||
                !d->dictionary.at(a.first)->unify(lisp, a.second, record)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }
    
    bool isequal(LispE* lisp, Element* e) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_dictionaryi || e->size() != dictionary.size())
            return false;
        
        marking =  true;
        object = e;
        
        Dictionary_i* d = (Dictionary_i*)e;
        for (const auto& a: dictionary) {
            if (!dictionary.count(a.first) ||
                !d->dictionary.at(a.first)->isequal(lisp, a.second)) {
                marking = false;
                return false;
            }
        }
        
        marking = false;
        return true;
    }
    
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return dictionary.size();
    }
    
    void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
        
        for (const auto& a: dictionary)
            a.second->protecting(protection, lisp);
    }
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (!dictionary.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        os << "{";
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            os << a.first;
            os << ":";
            a.second->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    wstring jsonString(LispE* lisp) {
        if (!dictionary.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    
    wstring asString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        long taille = dictionary.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon;
        tampon += U"{";
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += convertToUString(a.first);
            tampon += U":";
            tampon += a.second->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    

    bool Boolean() {
        return (dictionary.size());
    }
    
    Element* on_index(li_long k) {
        auto it = dictionary.find(k);
        if (it != dictionary.end())
            return it->second;
        return NULL;
    }

    Element* protected_index(LispE*, li_long k);

    Element* value_on_index(li_long k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    
    void recording(li_long k, Element* e) {
        auto it = dictionary.find(k);
        if (it != dictionary.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            dictionary[k] = e;
        e->increment();
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        recording(i->asInteger(), e);
        return e;
    }
    
    Element* thekeys(LispE* lisp);
    
    Element* thevalues(LispE* lisp);
    
    bool remove(LispE*, Element* e) {
        li_long d =  e->asInteger();
        return remove(d);
    }

    bool remove(li_long k) {
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }
    
    //bool traverse(LispE*, Dictionary_as_list*);
};

class Dictionary_ipool : public Dictionary_i {
public:
    LispE* lisp;
    
    Dictionary_ipool(LispE* l) : lisp(l) {}

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* newInstance();
};


class Set_s : public Element {
public:
    
    std::set<u_ustring> ensemble;
    Conststring exchange_value;

    Set_s() : exchange_value(U""), Element(t_sets) {}
    
    Set_s(std::set<u_ustring>& e) : exchange_value(U""), ensemble(e), Element(t_sets) {}
    
    Set_s(uint16_t s) : exchange_value(U""), Element(t_sets, s) {}
    
    bool isContainer() {
        return true;
    }
    
    bool isSet() {
        return true;
    }
    
    bool isEmpty() {
        return ensemble.empty();
    }
    
    Element* negate(LispE* lisp);
    
    virtual Element* newInstance() {
        return new Set_s();
    }
    
    Element* asList(LispE* lisp, List* l);

    void* begin_iter() {
        return new std::set<u_ustring>::iterator(ensemble.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::set<u_ustring>::iterator*)it;
    }
    
    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);
    
    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);

    Element* list_and(LispE*, Element* value);
    Element* list_xor(LispE*, Element* value);
    Element* list_or(LispE*, Element* value);

    virtual Element* fullcopy();
    virtual Element* copying(bool duplicate = true);
    
    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (e == this)
            return true;
        
        if (e->type != t_sets)
            return false;

        return ensemble == ((Set_s*)e)->ensemble;
    }
     
    bool isequal(LispE* lisp, Element* e) {
        if (e == this)
            return true;
        
        if (e->type != t_sets)
            return false;

        return ensemble == ((Set_s*)e)->ensemble;
    }
     
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return ensemble.size();
    }
            
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (ensemble.empty()) {
            os << "[]";
            return;
        }
                
        u_ustring tampon;
        string s;
        bool premier = true;
        os << "[";
        for (const auto& a: ensemble) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            s = "";
            tampon = a;
            s_unicode_to_utf8(s, tampon);
            os << s;
        }
        os << "]";
    }

    wstring jsonString(LispE* lisp) {
        if (ensemble.empty())
            return L"[]";
                
        wstring tampon(L"[");
        
        bool premier = true;
        for (const auto& a: ensemble) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            tampon += wjsonstring(a);
        }
        tampon += L"]";
        return tampon;
    }
    
    wstring asString(LispE* lisp) {
        if (ensemble.empty())
            return L"{}";
                
        wstring tampon(L"{");
        
        bool premier = true;
        for (const auto& a: ensemble) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += wdoublequoted(a);
        }
        tampon += L"}";
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        if (ensemble.empty())
            return U"{}";
                
        u_ustring tampon(U"{");
        
        bool premier = true;
        for (const auto& a: ensemble) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += udoublequoted(a);
        }
        tampon += U"}";
        return tampon;
    }
    

    bool Boolean() {
        return ensemble.empty();
    }
    
    Element* protected_index(LispE*, u_ustring&);
    
    Element* index(long i) {
        for (const auto& a: ensemble) {
            if (i <= 0) {
                exchange_value.content = a;
                return &exchange_value;
            }
            i--;
        }
        exchange_value.content = U"";
        return &exchange_value;
    }

    Element* value_from_index(LispE*, long i);
    
    Element* value_on_index(LispE*, long i);
    Element* protected_index(LispE*,li_long i);

    Element* value_on_index(wstring& k, LispE* l);
    Element* value_on_index(u_ustring& k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);

    void push_element(LispE* lisp, List* l);
    void push_element_true(LispE* lisp, List* l);
    void push_element_front(LispE* lisp, List* l);
    void push_element_back(LispE* lisp, List* l);

    void append(LispE* lisp, u_ustring& k) {
        ensemble.insert(k);
    }
    
    void add(u_ustring k) {
        ensemble.insert(k);
    }

    void append(u_ustring& k) {
        ensemble.insert(k);
    }

    void storevalue(LispE*, u_ustring& k) {
        ensemble.insert(k);
    }

    void add(wstring k) {
        ensemble.insert(_w_to_u(k));
    }

    void append(wstring& k) {
        ensemble.insert(_w_to_u(k));
    }
    
    void append(string& k) {
        u_ustring w;
        s_utf8_to_unicode(w, k, k.size());
        ensemble.insert(w);
    }
    
    void append(LispE* lisp, double v);
    void append(LispE* lisp, li_long v);

    void append(Element* e) {
        ensemble.insert(e->asUString(NULL));
    }
    
    void appendraw(Element* e) {
        ensemble.insert(e->asUString(NULL));
    }

    Element* insert(LispE* lisp, Element* e, long idx) {
        ensemble.insert(e->asUString(lisp));
        return this;
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        u_ustring k = i->asUString(lisp);
        ensemble.erase(k);
        ensemble.insert(e->asUString(lisp));
        return this;
    }

    Element* thekeys(LispE* lisp);
    Element* thevalues(LispE* lisp);

    bool remove(LispE* lisp, Element* e) {
        u_ustring k =  e->asUString(lisp);
        return ensemble.erase(k);
    }

    bool remove(wstring& w) {
        u_pstring k = _w_to_u(w);
        return ensemble.erase(k);
    }

    bool remove(u_ustring& k) {
        return ensemble.erase(k);
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    Element* plus(LispE* l, Element* e);
};

class Set_spool : public Set_s {
public:
    LispE* lisp;
    
    Set_spool(LispE* l) : lisp(l) {
        exchange_value.lisp = l;
        exchange_value.provide = true;
    }

    Set_spool(LispE* l, Set_s* e) : lisp(l), Set_s(e->ensemble) {
        exchange_value.lisp = l;
        exchange_value.provide = true;
    }

    Set_spool* set(Set_s* s) {
        ensemble = s->ensemble;
        return this;
    }
    
    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copying(bool duplicate = true);
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* newInstance();

};

class Set_n : public Element {
public:
    
    std::set<double> ensemble;
    Constnumber exchange_value;
    
    Set_n() : exchange_value(0), Element(t_setn) {}
    
    Set_n(std::set<double>& e) : exchange_value(0), ensemble(e), Element(t_setn) {}
    
    Set_n(uint16_t s) : exchange_value(0), Element(t_setn, s) {}
    
    bool isContainer() {
        return true;
    }
        
    bool isSet() {
        return true;
    }
    
    bool isEmpty() {
        return ensemble.empty();
    }

    Element* negate(LispE* lisp);
    
    Element* newInstance() {
        return new Set_n();
    }

    Element* asList(LispE* lisp, List* l);
    
    void* begin_iter() {
        return new std::set<double>::iterator(ensemble.begin());
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::set<double>::iterator*)it;
    }

    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);
    
    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);

    Element* list_and(LispE*, Element* value);
    Element* list_xor(LispE*, Element* value);
    Element* list_or(LispE*, Element* value);

    Element* fullcopy();
    Element* copying(bool duplicate = true);
    
    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (e == this)
            return true;
        
        if (e->type != t_sets)
            return false;

        return ensemble == ((Set_n*)e)->ensemble;
    }
     
    bool isequal(LispE* lisp, Element* e) {
        if (e == this)
            return true;
        
        if (e->type != t_sets)
            return false;

        return ensemble == ((Set_n*)e)->ensemble;
    }
     
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return ensemble.size();
    }
            
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (ensemble.empty()) {
            os << "[]";
            return;
        }
                
        bool premier = true;
        os << "[";
        for (const auto& a: ensemble) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            os << a;
        }
        os << "]";
    }

    wstring jsonString(LispE* lisp) {
        if (ensemble.empty())
            return L"[]";
        
        wstring buffer(L"[");
        bool first = true;
        for (const auto& a: ensemble) {
            if (first)
                first = false;
            else
                buffer += L",";
            buffer += convertToWString(a);
        }
        buffer += L"]";
        return buffer;
    }
    
    u_ustring asUString(LispE* lisp) {
        if (ensemble.empty())
            return U"{}";
        
        u_ustring buffer(U"{");
        bool first = true;
        for (const auto& a: ensemble) {
            if (first)
                first = false;
            else
                buffer += U" ";
            buffer += convertToUString(a);
        }
        buffer += U"}";
        return buffer;
    }
    
    wstring asString(LispE* lisp) {
        if (ensemble.empty())
            return L"{}";
        
        wstring buffer(L"{");
        bool first = true;
        for (const auto& a: ensemble) {
            if (first)
                first = false;
            else
                buffer += L" ";
            buffer += convertToWString(a);
        }
        buffer += L"}";
        return buffer;
    }
    
    bool Boolean() {
        return ensemble.empty();
    }
    
    Element* index(long i) {
        for (const auto& a: ensemble) {
            if (i <= 0) {
                exchange_value.content = a;
                return &exchange_value;
            }
            i--;
        }
        exchange_value.content = 0;
        return &exchange_value;
    }

    Element* value_from_index(LispE*, long i);
    
    Element* value_on_index(LispE*, long i);
    Element* protected_index(LispE*,li_long i);
    
    Element* protected_index(LispE*, double&);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    void storevalue(LispE*, double k) {
        ensemble.insert(k);
    }

    
    void add(double k) {
        ensemble.insert(k);
    }

    void push_element(LispE* lisp, List* l);
    void push_element_true(LispE* lisp, List* l);
    void push_element_front(LispE* lisp, List* l);
    void push_element_back(LispE* lisp, List* l);

    void append(LispE* lisp, double v) {
        ensemble.insert(v);
    }
    void append(LispE* lisp, li_long v) {
        ensemble.insert((double)v);
    }

    void append(Element* e) {
        ensemble.insert(e->asNumber());
    }
    
    void appendraw(Element* e) {
        ensemble.insert(e->asNumber());
    }

    Element* insert(LispE* lisp, Element* e, long idx) {
        ensemble.insert(e->asNumber());
        return this;
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        double k = i->asNumber();
        ensemble.erase(k);
        ensemble.insert(e->asNumber());
        return this;
    }

    Element* thekeys(LispE* lisp);
    Element* thevalues(LispE* lisp);

    bool remove(LispE* lisp, Element* e) {
        double k = e->asNumber();
        return ensemble.erase(k);
    }

    bool remove(li_long k) {
        return ensemble.erase(k);
    }
        
    bool remove(double k) {
        return ensemble.erase(k);
    }
        
    Element* bit_not(LispE* l);
    Element* bit_and(LispE* l, Element* e);
    Element* bit_and_not(LispE* l, Element* e);
    Element* bit_or(LispE* l, Element* e);
    Element* bit_xor(LispE* l, Element* e);
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    Element* leftshift(LispE* l, Element* e);
    Element* rightshift(LispE* l, Element* e);

};

class Set_npool : public Set_n {
public:
    LispE* lisp;
    
    Set_npool(LispE* l) : lisp(l) {
        exchange_value.lisp = l;
        exchange_value.provide = true;
    }

    Set_npool(LispE* l, Set_n* e) : lisp(l), Set_n(e->ensemble) {
        exchange_value.lisp = l;
        exchange_value.provide = true;
    }

    Set_npool* set(Set_n* s) {
        ensemble = s->ensemble;
        return this;
    }
    
    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copying(bool duplicate = true);
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* newInstance();

};

class Set_i : public Element {
public:
    
    std::set<li_long> ensemble;
    Constinteger exchange_value;
    
    Set_i() : exchange_value(0), Element(t_seti) {}
    
    Set_i(std::set<li_long>& e) : exchange_value(0), ensemble(e), Element(t_seti) {}
    
    Set_i(uint16_t s) : exchange_value(0), Element(t_seti, s) {}
    
    bool isContainer() {
        return true;
    }
        
    bool isSet() {
        return true;
    }
    
    bool isEmpty() {
        return ensemble.empty();
    }

    Element* negate(LispE* lisp);
    
    Element* asList(LispE* lisp, List* l);
    
    Element* newInstance() {
        return new Set_i();
    }

    void* begin_iter() {
        return new std::set<li_long>::iterator(ensemble.begin());
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::set<li_long>::iterator*)it;
    }

    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);
    
    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);

    Element* list_and(LispE*, Element* value);
    Element* list_xor(LispE*, Element* value);
    Element* list_or(LispE*, Element* value);

    Element* fullcopy();
    Element* copying(bool duplicate = true);
    
    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (e == this)
            return true;
        
        if (e->type != t_sets)
            return false;

        return ensemble == ((Set_i*)e)->ensemble;
    }
     
    bool isequal(LispE* lisp, Element* e) {
        if (e == this)
            return true;
        
        if (e->type != t_sets)
            return false;

        return ensemble == ((Set_i*)e)->ensemble;
    }
     
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return ensemble.size();
    }
            
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (ensemble.empty()) {
            os << "[]";
            return;
        }
                
        bool premier = true;
        os << "[";
        for (const auto& a: ensemble) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            os << a;
        }
        os << "]";
    }

    wstring jsonString(LispE* lisp) {
        if (ensemble.empty())
            return L"[]";
        
        wstring buffer(L"[");
        bool first = true;
        for (const auto& a: ensemble) {
            if (first)
                first = false;
            else
                buffer += L",";
            buffer += convertToWString(a);
        }
        buffer += L"]";
        return buffer;
    }
    
    u_ustring asUString(LispE* lisp) {
        if (ensemble.empty())
            return U"{}";
        
        u_ustring buffer(U"{");
        bool first = true;
        for (const auto& a: ensemble) {
            if (first)
                first = false;
            else
                buffer += U" ";
            buffer += convertToUString(a);
        }
        buffer += U"}";
        return buffer;
    }
    
    wstring asString(LispE* lisp) {
        if (ensemble.empty())
            return L"{}";
        
        wstring buffer(L"{");
        bool first = true;
        for (const auto& a: ensemble) {
            if (first)
                first = false;
            else
                buffer += L" ";
            buffer += convertToWString(a);
        }
        buffer += L"}";
        return buffer;
    }
    
    bool Boolean() {
        return ensemble.empty();
    }
    
    Element* index(long i) {
        for (const auto& a: ensemble) {
            if (i <= 0) {
                exchange_value.content = a;
                return &exchange_value;
            }
            i--;
        }
        exchange_value.content = 0;
        return &exchange_value;
    }

    Element* value_from_index(LispE*, long i);
    
    Element* value_on_index(LispE*, long i);
    Element* protected_index(LispE*,li_long i);
    
    Element* protected_index(LispE*, double&);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    void storevalue(LispE*, double k) {
        ensemble.insert(k);
    }

    
    void add(double k) {
        ensemble.insert(k);
    }

    void push_element(LispE* lisp, List* l);
    void push_element_true(LispE* lisp, List* l);
    void push_element_front(LispE* lisp, List* l);
    void push_element_back(LispE* lisp, List* l);

    void append(LispE* lisp, double v) {
        ensemble.insert(v);
    }
    void append(LispE* lisp, li_long v) {
        ensemble.insert((double)v);
    }

    void append(Element* e) {
        ensemble.insert(e->asInteger());
    }
    
    void appendraw(Element* e) {
        ensemble.insert(e->asInteger());
    }

    Element* insert(LispE* lisp, Element* e, long idx) {
        ensemble.insert(e->asInteger());
        return this;
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        li_long k = i->asInteger();
        ensemble.erase(k);
        ensemble.insert(e->asInteger());
        return this;
    }

    Element* thekeys(LispE* lisp);
    Element* thevalues(LispE* lisp);

    bool remove(LispE* lisp, Element* e) {
        return ensemble.erase(e->asInteger());
    }

    bool remove(li_long k) {
        return ensemble.erase(k);
    }

    bool remove(double k) {
        return ensemble.erase((li_long)k);
    }
        
    Element* bit_not(LispE* l);
    Element* bit_and(LispE* l, Element* e);
    Element* bit_and_not(LispE* l, Element* e);
    Element* bit_or(LispE* l, Element* e);
    Element* bit_xor(LispE* l, Element* e);
    Element* plus(LispE* l, Element* e);
    Element* minus(LispE* l, Element* e);
    Element* multiply(LispE* l, Element* e);
    Element* divide(LispE* l, Element* e);
    Element* mod(LispE* l, Element* e);
    Element* power(LispE* l, Element* e);
    Element* leftshift(LispE* l, Element* e);
    Element* rightshift(LispE* l, Element* e);

};

class Set_ipool : public Set_i {
public:
    LispE* lisp;
    
    Set_ipool(LispE* l) : lisp(l) {
        exchange_value.lisp = l;
        exchange_value.provide = true;
    }

    Set_ipool(LispE* l, Set_i* e) : lisp(l), Set_i(e->ensemble) {
        exchange_value.lisp = l;
        exchange_value.provide = true;
    }

    Set_ipool* set(Set_i* s) {
        ensemble = s->ensemble;
        return this;
    }
    
    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copying(bool duplicate = true);
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* newInstance();

};

class Set : public Element {
public:
    
    std::unordered_map<u_ustring, Element*> dictionary;

    Set() : Element(t_set) {}
    
    Set(std::unordered_map<u_ustring, Element*>& d) : dictionary(d), Element(t_set) {
        for (const auto& a : dictionary)
            a.second->increment();
    }

    Set(std::unordered_map<u_ustring, Element*>& d, bool duplicate) : Element(t_set) {
        Element* v;
        for (const auto& a : d) {
            v = a.second->fullcopy();
            dictionary[a.first] = v;
            v->increment();
        }
    }

    Set(uint16_t s) : Element(t_sets, s) {}
    
    bool isContainer() {
        return true;
    }
    
    bool isSet() {
        return true;
    }
    
    bool isEmpty() {
        return dictionary.empty();
    }
    
    Element* negate(LispE* lisp);
    
    virtual Element* newInstance() {
        return new Set();
    }
    
    Element* asList(LispE* lisp, List* l);

    void* begin_iter() {
        return new std::unordered_map<u_ustring, Element*>::iterator(dictionary.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::unordered_map<u_ustring, Element*>::iterator*)it;
    }

    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);
    
    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);

    Element* list_and(LispE*, Element* value);
    Element* list_xor(LispE*, Element* value);
    Element* list_or(LispE*, Element* value);

    virtual Element* fullcopy();
    virtual Element* copying(bool duplicate = true);
    
    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    void add(LispE* lisp, Element* e) {
        u_ustring k = e->asUString(lisp);
        if (dictionary.count(k))
            dictionary[k]->decrement();
        
        dictionary[k] = e;
        e->increment();
    }

    bool unify(LispE* lisp, Element* e, bool record) {
        if (e == this)
            return true;
        
        if (e->type != t_sets || dictionary.size() != e->size())
            return false;

        for (const auto& a: dictionary) {
            if (((Set*)e)->dictionary.count(a.first))
                return false;
        }
        return true;
    }
     
    bool isequal(LispE* lisp, Element* e) {
        if (e == this)
            return true;
        
        if (e->type != t_sets || dictionary.size() != e->size())
            return false;

        for (const auto& a: dictionary) {
            if (((Set*)e)->dictionary.count(a.first))
                return false;
        }
        return true;
    }
     
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return dictionary.size();
    }
            
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (dictionary.empty()) {
            os << "[]";
            return;
        }
                
        bool premier = true;
        os << "[";
        for (const auto& a: dictionary) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            a.second->jsonStream(lisp, os);
        }
        os << "]";
    }

    wstring jsonString(LispE* lisp) {
        if (dictionary.empty())
            return L"[]";
                
        wstring tampon(L"[");
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"]";
        return tampon;
    }
    
    wstring asString(LispE* lisp) {
        if (dictionary.empty())
            return L"{}";
                
        wstring tampon(L"{");
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += a.second->asString(lisp);
        }
        tampon += L"}";
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        if (dictionary.empty())
            return U"{}";
                
        u_ustring tampon(U"{");
        
        bool premier = true;
        for (const auto& a: dictionary) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += a.second->asUString(lisp);
        }
        tampon += U"}";
        return tampon;
    }
    

    bool Boolean() {
        return dictionary.empty();
    }
    
    Element* protected_index(LispE*, u_ustring&);
    
    Element* index(long i) {
        for (const auto& a: dictionary) {
            if (i <= 0) {
                return a.second;
            }
            i--;
        }
        return NULL;
    }

    Element* value_from_index(LispE*, long i);
    
    Element* value_on_index(LispE*, long i);
    Element* protected_index(LispE*,li_long i);

    Element* value_on_index(wstring& k, LispE* l);
    Element* value_on_index(u_ustring& k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);

    void push_element(LispE* lisp, List* l);
    void push_element_true(LispE* lisp, List* l);
    void push_element_front(LispE* lisp, List* l);
    void push_element_back(LispE* lisp, List* l);

    void append(Element* e) {
        u_ustring k = e->asUString(NULL);
        if (dictionary.count(k))
            dictionary[k]->decrement();
        dictionary[k] = e;
        e->increment();
    }
    
    void appendraw(Element* e) {
        u_ustring k = e->asUString(NULL);
        if (dictionary.count(k))
            dictionary[k]->decrement();
        dictionary[k] = e;
        e->increment();
    }

    Element* insert(LispE* lisp, Element* e, long idx) {
        u_ustring k = e->asUString(NULL);
        if (dictionary.count(k))
            dictionary[k]->decrement();
        dictionary[k] = e;
        e->increment();
        return this;
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        u_ustring k = i->asUString(lisp);
        if (dictionary.count(k)) {
            dictionary[k]->decrement();
            dictionary.erase(k);
        }
        k = e->asUString(lisp);
        dictionary[k] = e;
        e->increment();
        return this;
    }

    Element* thekeys(LispE* lisp);
    Element* thevalues(LispE* lisp);

    bool remove(LispE* lisp, Element* e) {
        u_ustring k =  e->asUString(lisp);
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }

    bool remove(wstring& w) {
        u_pstring k = _w_to_u(w);
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }

    bool remove(u_ustring& k) {
        auto it = dictionary.find(k);
        if (it == dictionary.end())
            return false;
        
        it->second->decrement();
        dictionary.erase(k);
        return true;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);
    
    virtual void release() {
        if (!status) {
            for (const auto& a: dictionary)
                a.second->release();
            delete this;
        }
    }
    
    virtual void decrement() {
        status -= not_protected();
        if (!status) {
            for (const auto& a: dictionary)
                a.second->release();
            delete this;
        }
    }
    

    virtual void decrementstatus(uint16_t nb) {
        if (is_protected())
            return;
        
        
        status-=nb;
        if (!status) {
            for (const auto& a: dictionary)
                a.second->release();
            delete this;
        }
    }

};

class Setpool : public Set {
public:
    LispE* lisp;
    
    Setpool(LispE* l) : lisp(l) {}

    Setpool(LispE* l, Set* e) : lisp(l), Set(e->dictionary) {}

    Setpool* set(Set* s) {
        dictionary = s->dictionary;
        for (const auto& a : dictionary)
            a.second->increment();
        return this;
    }
    
    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copying(bool duplicate = true);
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* newInstance();
    
};


class Tree : public Element {
public:
    
    map<u_ustring, Element*> tree;
    Element* object;
    bool marking;
    bool usermarking;
    
    Tree() : Element(t_tree) {
        object = NULL;
        marking = false;
        usermarking =  false;
    }
    
    Tree(uint16_t s) : Element(t_tree, s) {
        object = NULL;
        marking = false;
        usermarking =  false;
    }
    
    ~Tree() {
        //There might be some left over
        for (const auto& a : tree)
            a.second->decrement();
    }
    
    bool isEmpty() {
        return tree.empty();
    }

    bool element_container(Element* e) {
        if (!status) {
            e->increment();
            release();
            e->decrementkeep();
        }
        return true;
    }

    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }
    
    Element* negate(LispE* lisp);
    
    void setmark(bool v) {
        marking = v;
    }
    
    bool mark() {
        return marking;
    }

    virtual Element* newInstance() {
        return new Tree;
    }

    void* begin_iter() {
        return new std::map<u_ustring, Element*>::iterator(tree.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::map<u_ustring, Element*>::iterator*)it;
    }

    void setusermark(bool v) {
        usermarking = v;
    }
    
    bool usermark() {
        return  usermarking;
    }

    void resetusermark() {
        if (marking)
            return;
        marking = true;
        usermarking = false;
        for (const auto& a: tree) {
            a.second->resetusermark();
        }
        marking = false;
    }

    void garbaging_values(LispE*);
    
    Element* loop(LispE* lisp, int16_t label,  List* code);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);
    
    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);

    virtual Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Tree* d = new Tree;
        object = d;
        Element* e;
        for (const auto& a: tree) {
            e = a.second->fullcopy();
            d->tree[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }

    virtual Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
            return this;
        
        Tree* d = new Tree;
        Element* e;
        for (const auto& a: tree) {
            e = a.second->copying(false);
            d->tree[a.first] = e;
            e->increment();
        }
        return d;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    virtual void release() {
        if (!status && !marking) {
            marking = true;
            marking = false;
            delete this;
        }
    }
    
    virtual void decrement() {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status--;
        if (!status)
            delete this;
        else
            marking = false;
    }
    

    virtual void decrementstatus(uint16_t nb) {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status-=nb;
        if (!status)
            delete this;
        else
            marking = false;
    }
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (e == object);
        
        if (e == this)
            return true;
        
        if (e->type != t_tree || e->size() != tree.size())
            return false;

        marking = true;
        object = e;

        Tree* d = (Tree*)e;
        for (const auto& a: tree) {
            if (!tree.count(a.first) ||
                !d->tree[a.first]->unify(lisp, a.second, record)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }

    bool isequal(LispE* lisp, Element* e) {
        if (marking)
            return (e == object);
        
        if (e == this)
            return true;
        
        if (e->type != t_tree || e->size() != tree.size())
            return false;

        marking = true;
        object = e;

        Tree* d = (Tree*)e;
        for (const auto& a: tree) {
            if (!tree.count(a.first) ||
                !d->tree.at(a.first)->isequal(lisp, a.second)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }
     

    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return tree.size();
    }
    
    Element* reverse(LispE*, bool duplique = true);
    
    void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
        
        for (const auto& a: tree)
            a.second->protecting(protection, lisp);
    }

    void jsonStream(LispE* lisp, std::ostream& os) {
        if (!tree.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        u_ustring tampon;
        string s;
        
        os << "{";
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            tampon = a.first;
            s = "";
            s_unicode_to_utf8(s, tampon);
            os << s;
            os << ":";
            a.second->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    wstring jsonString(LispE* lisp) {
        if (!tree.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;
        wstring tampon(L"{");
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            tampon += wjsonstring(a.first);
            tampon += L":";
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    wstring asString(LispE* lisp) {
        long taille = tree.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon(L"{");
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += wdoublequoted(a.first);
            tampon += L":";
            tampon += a.second->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        long taille = tree.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon(U"{");
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += udoublequoted(a.first);
            tampon += U":";
            tampon += a.second->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    

    bool Boolean() {
        return (tree.size());
    }
    
    Element* protected_index(LispE*, u_ustring&);
    
    Element* value_on_index(wstring& k, LispE* l);
    Element* value_on_index(u_ustring& k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    
    void recording(string& c, Element* e) {
        u_ustring k;
        s_utf8_to_unicode(k, c, c.size());
        auto it = tree.find(k);
        if (it != tree.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            tree[k] = e;
        e->increment();
    }
    
    void recording(u_ustring& k, Element* e) {
        auto it = tree.find(k);
        if (it != tree.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            tree[k] = e;
        e->increment();
    }

    Element* replace(LispE* lisp, Element* i, Element* e) {
        u_ustring k = i->asUString(lisp);
        recording(k, e);
        return this;
    }

    Element* thekeys(LispE* lisp);
    
    Element* thevalues(LispE* lisp);

    bool remove(LispE* lisp, Element* e) {
        wstring d =  e->asString(lisp);
        return remove(d);
    }

    bool remove(wstring& w) {
        u_pstring k = _w_to_u(w);
        auto it = tree.find(k);
        if (it == tree.end())
            return false;
        
        it->second->decrement();
        tree.erase(k);
        return true;
    }

    bool remove(u_ustring& k) {
        auto it = tree.find(k);
        if (it == tree.end())
            return false;
        
        it->second->decrement();
        tree.erase(k);
        return true;
    }

};

class Treepool : public Tree {
public:
    u_ustring u_key;
    LispE* lisp;
    bool choice;
    
    Treepool(LispE* l) : choice(true), lisp(l) {}

    void reversechoice() {
        choice = 1 - choice;
    }

    bool verify() {
        return choice;
    }

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copying(bool duplicate = true);
    Element* newInstance();
    Element* copyatom(LispE* lisp, uint16_t s);
    
    void append(LispE* lisp, u_ustring& k);
    void append(LispE* lisp, double v);
    void append(LispE* lisp, li_long v);
};


//This version of the tree is indexed on a number
class Tree_n : public Element {
public:

    map<double, Element*> tree;
    Element* object;
    bool marking;
    bool usermarking;
    

    Tree_n() : Element(t_treen) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    Tree_n(uint16_t s) : Element(t_treen, s) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    ~Tree_n() {
        //There might be some left over
        for (const auto& a : tree)
            a.second->decrement();
    }

    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }

    bool isEmpty() {
        return tree.empty();
    }

    virtual Element* newInstance() {
        return new Tree_n;
    }

    bool element_container(Element* e) {
        if (!status) {
            e->increment();
            release();
            e->decrementkeep();
        }
        return true;
    }
    
    void setmark(bool v) {
        marking = v;
    }
    
    bool mark() {
        return marking;
    }

    Element* negate(LispE* lisp);
    
    void setusermark(bool v) {
        usermarking = v;
    }
    
    bool usermark() {
        return  usermarking;
    }

    void resetusermark() {
        if (marking)
            return;
        marking = true;
        usermarking = false;
        for (const auto& a: tree) {
            a.second->resetusermark();
        }
        marking = false;
    }

    void* begin_iter() {
        return new std::map<double, Element*>::iterator(tree.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::map<double, Element*>::iterator*)it;
    }

    void garbaging_values(LispE*);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);

    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* loop(LispE* lisp, int16_t label,  List* code);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);
    Element* reverse(LispE*, bool duplique = true);

    virtual Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Tree_n* d = new Tree_n;
        object = d;
        Element* e;
        for (const auto& a: tree) {
            e = a.second->fullcopy();
            d->tree[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }
    

    virtual Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
            return this;
        
        Tree_n* d = new Tree_n;
        Element* e;
        for (const auto& a: tree) {
            e = a.second->copying(false);
            d->tree[a.first] = e;
            e->increment();
        }
        return d;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    void release() {
        if (!status && !marking) {
            marking = true;
            marking = false;
            delete this;
        }
    }
    
    void decrement() {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status--;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    

    void decrementstatus(uint16_t nb) {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status -= nb;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_treen || e->size() != tree.size())
            return false;
        
        marking =  true;
        object = e;
        
        Tree_n* d = (Tree_n*)e;
        for (const auto& a: tree) {
            if (!tree.count(a.first) ||
                !d->tree[a.first]->unify(lisp, a.second, record)) {
                marking = false;
                return false;
            }
        }

        marking = false;
        return true;
    }

    bool isequal(LispE* lisp, Element* e) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_treen || e->size() != tree.size())
            return false;
        
        marking =  true;
        object = e;
        
        Tree_n* d = (Tree_n*)e;
        for (const auto& a: tree) {
            if (!tree.count(a.first) ||
                !d->tree.at(a.first)->isequal(lisp, a.second)) {
                marking = false;
                return false;
            }
        }

        marking = false;
        return true;
    }
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return tree.size();
    }
    
    void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
        
        for (const auto& a: tree)
            a.second->protecting(protection, lisp);
    }
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (!tree.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        os << "{";
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            os << a.first;
            os << ":";
            a.second->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    wstring jsonString(LispE* lisp) {
        if (!tree.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    
    wstring asString(LispE* lisp) {
        long taille = tree.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        long taille = tree.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon;
        tampon += U"{";
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += convertToUString(a.first);
            tampon += U":";
            tampon += a.second->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    

    bool Boolean() {
        return (tree.size());
    }
    
    Element* protected_index(LispE*, double k);

    Element* value_on_index(double k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    
    void recording(double  k, Element* e) {
        auto it = tree.find(k);
        if (it != tree.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            tree[k] = e;
        e->increment();
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        recording(i->asNumber(), e);
        return e;
    }
    
    Element* thekeys(LispE* lisp);
    
    Element* thevalues(LispE* lisp);
    
    bool remove(LispE*, Element* e) {
        double d =  e->asNumber();
        return remove(d);
    }

    bool remove(double k) {
        auto it = tree.find(k);
        if (it == tree.end())
            return false;
        
        it->second->decrement();
        tree.erase(k);
        return true;
    }
    
    //bool traverse(LispE*, Tree_as_list*);
};

class Tree_npool : public Tree_n {
public:
    LispE* lisp;
    
    Tree_npool(LispE* l) : lisp(l) {}

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* newInstance();
};

//This version of the tree is indexed on a number
class Tree_i : public Element {
public:

    map<li_long, Element*> tree;
    Element* object;
    bool marking;
    bool usermarking;
    

    Tree_i() : Element(t_treei) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    Tree_i(uint16_t s) : Element(t_treei, s) {
        object = NULL;
        marking = false;
        usermarking = false;
    }
    
    ~Tree_i() {
        //There might be some left over
        for (const auto& a : tree)
            a.second->decrement();
    }

    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }

    bool isEmpty() {
        return tree.empty();
    }

    void* begin_iter() {
        return new std::map<li_long, Element*>::iterator(tree.begin());
    }
    
    Element* next_iter(LispE* lisp, void* it);
    Element* next_iter_exchange(LispE* lisp, void* it);

    void clean_iter(void* it) {
        delete (std::map<li_long, Element*>::iterator*)it;
    }

    virtual Element* newInstance() {
        return new Tree_i;
    }

    bool element_container(Element* e) {
        if (!status) {
            e->increment();
            release();
            e->decrementkeep();
        }
        return true;
    }
    
    void setmark(bool v) {
        marking = v;
    }
    
    bool mark() {
        return marking;
    }

    Element* negate(LispE* lisp);
    
    void setusermark(bool v) {
        usermarking = v;
    }
    
    bool usermark() {
        return  usermarking;
    }

    void resetusermark() {
        if (marking)
            return;
        marking = true;
        usermarking = false;
        for (const auto& a: tree) {
            a.second->resetusermark();
        }
        marking = false;
    }

    void garbaging_values(LispE*);
    
    Element* minimum(LispE*);
    Element* maximum(LispE*);
    Element* minmax(LispE*);

    void flatten(LispE*, List* l);
    
    bool check_element(LispE* lisp, Element* element_value);
    Element* loop(LispE* lisp, int16_t label,  List* code);
    Element* search_element(LispE*, Element* element_value, long idx);
    Element* search_all_elements(LispE*, Element* element_value, long idx);
    Element* replace_all_elements(LispE*, Element* element_value, Element* remp);
    Element* count_all_elements(LispE*, Element* element_value, long idx);
    Element* search_reverse(LispE*, Element* element_value, long idx);
    Element* checkkey(LispE* lisp, Element* e);
    Element* reverse(LispE*, bool duplique = true);

    virtual Element* fullcopy() {
        if (marking)
            return object;
        
        marking = true;
        Tree_i* d = new Tree_i;
        object = d;
        Element* e;
        for (const auto& a: tree) {
            e = a.second->fullcopy();
            d->tree[a.first] = e;
            e->increment();
        }
        marking = false;
        return d;
    }
    

    virtual Element* copying(bool duplicate = true) {
        if (!is_protected() && !duplicate)
            return this;
        
        Tree_i* d = new Tree_i;
        Element* e;
        for (const auto& a: tree) {
            e = a.second->copying(false);
            d->tree[a.first] = e;
            e->increment();
        }
        return d;
    }
    
    virtual Element* copyatom(LispE* lisp, uint16_t s);

    //In the case of a container for push, key and keyn
    // We must force the copy when it is a constant
    Element* duplicate_constant(LispE* lisp);
    
    Element* join_in_list(LispE* lisp, u_ustring& sep);
    
    void release() {
        if (!status && !marking) {
            marking = true;
            marking = false;
            delete this;
        }
    }
    
    void decrement() {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status--;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    

    void decrementstatus(uint16_t nb) {
        if (is_protected() || marking)
            return;
        
        marking = true;
        
        status-=nb;
        if (!status) {
            delete this;
        }
        else
            marking = false;
    }
    
    bool unify(LispE* lisp, Element* e, bool record) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_treei || e->size() != tree.size())
            return false;
        
        marking =  true;
        object = e;
        
        Tree_i* d = (Tree_i*)e;
        for (const auto& a: tree) {
            if (!tree.count(a.first) ||
                !d->tree.at(a.first)->unify(lisp, a.second, record)) {
                marking = false;
                return false;
            }
        }
        marking = false;
        return true;
    }
    
    bool isequal(LispE* lisp, Element* e) {
        if (marking)
            return (object == e);
        
        if (e == this)
            return true;
        
        if (e->type != t_treei || e->size() != tree.size())
            return false;
        
        marking =  true;
        object = e;
        
        Tree_i* d = (Tree_i*)e;
        for (const auto& a: tree) {
            if (!tree.count(a.first) ||
                !d->tree.at(a.first)->isequal(lisp, a.second)) {
                marking = false;
                return false;
            }
        }
        
        marking = false;
        return true;
    }
    
    bool egal(Element* e);
    Element* equal(LispE* lisp, Element* e);
    
    long size() {
        return tree.size();
    }
    
    void protecting(bool protection, LispE* lisp) {
        if (protection) {
            if (status == s_constant)
                status = s_protect;
        }
        else {
            if (status == s_protect)
                status = s_destructible;
        }
        
        for (const auto& a: tree)
            a.second->protecting(protection, lisp);
    }
    
    void jsonStream(LispE* lisp, std::ostream& os) {
        if (!tree.size()) {
            os << "{}";
            return;
        }
                
        if (marking) {
            os << "#inf";
            return;
        }
        
        marking = true;
        os << "{";
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                os << ",";
            }
            else
                premier = false;
            
            os << a.first;
            os << ":";
            a.second->jsonStream(lisp, os);
        }
        os << "}";
        marking = false;
    }

    wstring jsonString(LispE* lisp) {
        if (!tree.size())
            return L"{}";
                
        if (marking)
            return L"#inf";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += L",";
            }
            else
                premier = false;
            
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->jsonString(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }
    
    
    wstring asString(LispE* lisp) {
        long taille = tree.size();
        if (!taille)
            return L"{}";

        if (marking)
            return L"...";
        
        marking = true;

        wstring tampon;
        tampon += L"{";
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += L" ";
            }
            else
                premier = false;
            tampon += convertToWString(a.first);
            tampon += L":";
            tampon += a.second->wstringInList(lisp);
        }
        tampon += L"}";
        marking = false;
        return tampon;
    }

    u_ustring asUString(LispE* lisp) {
        long taille = tree.size();
        if (!taille)
            return U"{}";

        if (marking)
            return U"...";
        
        marking = true;

        u_ustring tampon;
        tampon += U"{";
        
        bool premier = true;
        for (const auto& a: tree) {
            if (!premier) {
                tampon += U" ";
            }
            else
                premier = false;
            tampon += convertToUString(a.first);
            tampon += U":";
            tampon += a.second->stringInUList(lisp);
        }
        tampon += U"}";
        marking = false;
        return tampon;
    }
    

    bool Boolean() {
        return (tree.size());
    }
    
    Element* protected_index(LispE*, li_long k);

    Element* value_on_index(li_long k, LispE* l);
    Element* value_on_index(LispE*, Element* idx);
    Element* protected_index(LispE*, Element* k);
    
    void recording(li_long k, Element* e) {
        auto it = tree.find(k);
        if (it != tree.end()) {
            it->second->decrement();
            it->second = e;
        }
        else
            tree[k] = e;
        e->increment();
    }
    
    Element* replace(LispE* lisp, Element* i, Element* e) {
        recording(i->asInteger(), e);
        return e;
    }
    
    Element* thekeys(LispE* lisp);
    
    Element* thevalues(LispE* lisp);
    
    bool remove(LispE*, Element* e) {
        li_long d =  e->asInteger();
        return remove(d);
    }

    bool remove(li_long k) {
        auto it = tree.find(k);
        if (it == tree.end())
            return false;
        
        it->second->decrement();
        tree.erase(k);
        return true;
    }
    
    //bool traverse(LispE*, Tree_as_list*);
};

class Tree_ipool : public Tree_i {
public:
    LispE* lisp;
    
    Tree_ipool(LispE* l) : lisp(l) {}

    void decrementstatus(uint16_t nb);
    void decrement();
    
    void release();
    Element* fullcopy();
    Element* copyatom(LispE* lisp, uint16_t s);
    Element* copying(bool duplicate = true);
    Element* newInstance();
};

// A temporary structure to read a dictionary
class Dictionary_as_list : public Element {
public:
    vector<Element*> keyvalues;
    vector<Element*> valuevalues;
    uint64_t keyvalue;
    int16_t mxkeyvalue;
    bool purekeys;
    bool choice;
    bool select;
    
    Dictionary_as_list() : Element(t_dictionary) {
        choice = true;
        purekeys = true;
        select = true;
        
        //To the bits are set to zeo
        keyvalue = 0;
        mxkeyvalue = 0;
    }
    
    Dictionary_as_list(LispE* lisp, List* l);
    
    int16_t label() {
        return t_dictionary;
    }

    u_ustring asUString(LispE* lisp) {
        u_ustring s = U"{";
        for (long i = 0; i < keyvalues.size(); i++) {
            if (i)
                s += U" ";
            if (keyvalues[i]->label() == v_null)
                s += U"_";
            else
                s += keyvalues[i]->asUString(lisp);
            s += U":";
            s += valuevalues[i]->stringInUList(lisp);
        }
        s += U"}";
        return s;
    }

    wstring asString(LispE* lisp) {
        wstring s = L"{";
        for (long i = 0; i < keyvalues.size(); i++) {
            if (i)
                s += L" ";
            if (keyvalues[i]->label() == v_null)
                s += L"_";
            else
                s += keyvalues[i]->asString(lisp);
            s += L":";
            s += valuevalues[i]->wstringInList(lisp);
        }
        s += L"}";
        return s;
    }

    void append(LispE* lisp, u_ustring& k);
    void append(LispE* lisp, double v);
    void append(LispE* lisp, li_long v);

    void append(Element* e) {
        if (choice) {
            keyvalues.push_back(e);
            if (type == t_dictionary) {
                //Initial, type prend le type de 'e'
                if (e->isInteger())
                    type = t_integer;
                else {
                    if (e->isNumber())
                        type = t_number;
                    else
                        type = t_string;
                }
            }
            else {
                //If the elements are mangled, then it is a dictionary indexed on strings
                if (type == t_integer && !e->isInteger() && e->isNumber())
                    type = t_number;
                else {
                    if ( (type == t_integer || type == t_number) && !e->isNumber()) {
                        type = t_string;
                    }
                }
            }
        }
        else {
            valuevalues.push_back(e);
            choice = true;
        }
        select = 1 - select;
    }
    
    void reversechoice() {
        choice = 1 - choice;
    }
    
    void push(Element* e) {
        if (select) {
            if (!e->isString() && !e->isNumber())
                purekeys = false;
            else {
                //We record its position in bit vector
                mxkeyvalue = keyvalues.size();
                keyvalue |= ((uint64_t)1 << mxkeyvalue++);
            }
            keyvalues.push_back(e);
        }
        else
            valuevalues.push_back(e);
        select = 1 - select;
    }
    
    bool verify() {
        if (keyvalue) {
            //Then it should be a sequence of 1 from bit 0
            return ((((uint64_t)1 << mxkeyvalue) - 1) == keyvalue);
        }
        return select;
    }
    
    Element* dictionary(LispE* lisp);
    
    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }

    bool unify(LispE* lisp, Element* e, bool record);
    
    bool traverse(LispE*, Dictionary*, Strings* keys, Integers* consummed, long di, long i, bool record);
    bool traverse(LispE*, Dictionary_n*, Numbers* keys, Integers* consummed, long di, long i, bool record);
    bool traverse(LispE*, Dictionary_i*, Integers* keys, Integers* consummed, long di, long i, bool record);

    bool traverse(LispE*, Tree*, Strings* keys, Integers* consummed, long di, long i, bool record);
    bool traverse(LispE*, Tree_n*, Numbers* keys, Integers* consummed, long di, long i, bool record);
    bool traverse(LispE*, Tree_i*, Integers* keys, Integers* consummed, long di, long i, bool record);

    void release() {
        if (!status) {
            for (long i = 0; i < keyvalues.size(); i++) {
                keyvalues[i]->release();
            }
            for (long i = 0; i < valuevalues.size(); i++) {
                valuevalues[i]->release();
            }
        }
    }
};

class Dictionary_as_buffer : public Element {
public:
    Dictionary* dico;
    u_ustring key;
    bool choice;
    
    Dictionary_as_buffer(LispE* lisp);
    
    void reversechoice() {
        choice = 1 - choice;
    }

    bool verify() {
        return choice;
    }
    
    void append(LispE* lisp, u_ustring& k);
    void append(LispE* lisp, double v);
    void append(LispE* lisp, li_long v);

    bool isDictionary() {
        return true;
    }
    
    bool isContainer() {
        return true;
    }

    Element* dictionary(LispE*) {
        return dico;
    }
    
    void release() {
        dico->release();
    }
    
};


#endif /* elements_h */

