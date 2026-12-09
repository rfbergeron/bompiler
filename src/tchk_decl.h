#ifndef __TCHK_DECL_H__
#define __TCHK_DECL_H__

#include "astree.h"

#define BITS_BYTES(val) (((val) + X64_CHAR_BIT - 1) / X64_CHAR_BIT)
#define BYTES_BITS(val) ((val) * X64_CHAR_BIT)

typedef enum init_kind {
  IK_NONE,
  IK_BITS8,
  IK_BITS16,
  IK_BITS32 = 4,
  IK_BITS64 = 8,
  IK_FIELD,
  IK_ADDR,
  IK_STR,
  IK_ZERO
} InitKind;

typedef union init_val {
  struct {
    InitKind kind;
  } any;
  struct {
    InitKind kind;
    ASTree *expr;
  } auto_;
  struct {
    InitKind kind;
    unsigned long val;
  } bits;
  struct {
    InitKind kind;
    unsigned long val;
    unsigned char bits_used;
    unsigned char bits_skipped;
  } field;
  struct {
    InitKind kind;
    const char *val;
    long size_diff;
  } lit;
  struct {
    InitKind kind;
    const char *label;
    ptrdiff_t disp;
  } addr;
  struct {
    InitKind kind;
    size_t count;
  } zero;
} InitVal;

void tchk_decl_setup(void);
void tchk_decl_cleanup(void);

const InitVal *get_init_vals(void);
size_t get_init_count(void);
Symbol *get_init_symbol(void);

ASTree *validate_decl_spec(ASTree *decl_specs, ASTree *decl_spec);
ASTree *finalize_declaration(ASTree *declaration);
ASTree *validate_array_size(ASTree *array, ASTree *expr);
ASTree *validate_param_list(ASTree *param_list);
ASTree *validate_param(ASTree *param_list, ASTree *declaration,
                       ASTree *declarator);
ASTree *finalize_param_list(ASTree *param_list, ASTree *ellipsis);
ASTree *define_params(ASTree *declarator, ASTree *param_list);
ASTree *define_array(ASTree *declarator, ASTree *array);
ASTree *define_pointer(ASTree *declarator, ASTree *pointer);
ASTree *define_dirdecl(ASTree *declarator, ASTree *dirdecl);
ASTree *define_function(ASTree *declaration, ASTree *declarator, ASTree *body);
ASTree *validate_fnbody_content(ASTree *function, ASTree *fnbody_content);
ASTree *finalize_function(ASTree *function);
ASTree *validate_unique_tag(ASTree *tag_spec, ASTree *left_brace);
ASTree *validate_tag_decl(ASTree *tag_spec, ASTree *ident);
ASTree *validate_tag_def(ASTree *tag_spec, ASTree *ident, ASTree *left_brace);
ASTree *finalize_tag_def(ASTree *tag_spec);
ASTree *define_enumerator(ASTree *enum_spec, ASTree *ident, ASTree *equal_sign,
                          ASTree *expr);
ASTree *declare_member(ASTree *struct_decl, ASTree *declarator);
ASTree *declare_bit_field(ASTree *struct_decl, ASTree *declarator,
                          ASTree *bits);
ASTree *validate_bit_field(ASTree *declarator, ASTree *width_expr);
ASTree *declare_symbol(ASTree *declaration, ASTree *declarator);
ASTree *validate_topdecl(ASTree *root, ASTree *topdecl);

ASTree *prepare_init(ASTree *declaration, ASTree *declarator);
ASTree *begin_init_list(ASTree *left_brace);
ASTree *finalize_init_list(ASTree *init_list);
ASTree *validate_init_member(ASTree *init_list, ASTree *initializer);
ASTree *define_symbol(ASTree *decl_list, ASTree *equal_sign,
                      ASTree *initializer);
#endif
