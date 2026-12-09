#include "tchk_decl.h"

#include "asmgen.h"
#include "assert.h"
#include "bcc_err.h"
#include "conversions.h"
#include "lyutils.h"
#include "state.h"
#include "stdlib.h"

/* TODO(Robert): make naming consistent */

typedef struct aggregator {
  ARR_DECL(Type *, types);
  ARR_DECL(size_t, indices);
  ARR_DECL(int, elided);
  ARR_DECL(ptrdiff_t, offsets);
  ARR_DECL(InitVal, init_vals);
  size_t init_bytes;
  Symbol *base_sym;
} Aggregator;

Aggregator *aggregator;

void tchk_decl_setup(void) {
  aggregator = malloc(sizeof(*aggregator));
  ARR_INIT(aggregator->types, 8);
  ARR_INIT(aggregator->indices, 8);
  ARR_INIT(aggregator->elided, 8);
  ARR_INIT(aggregator->offsets, 8);
  ARR_INIT(aggregator->init_vals, 8);
  aggregator->init_bytes = 0;
  aggregator->base_sym = NULL;
}

void tchk_decl_cleanup(void) {
  ARR_DESTROY(aggregator->types);
  ARR_DESTROY(aggregator->indices);
  ARR_DESTROY(aggregator->elided);
  ARR_DESTROY(aggregator->offsets);
  ARR_DESTROY(aggregator->init_vals);
  free(aggregator);
}

const InitVal *get_init_vals(void) { return aggregator->init_vals; }

size_t get_init_count(void) { return ARR_LEN(aggregator->init_vals); }

Symbol *get_init_symbol(void) { return aggregator->base_sym; }

ASTree *validate_tag_spec(ASTree *decl_specs, ASTree *tag_spec) {
  Type *merged_type = type_merge(tag_spec->type, decl_specs->type);

  if (merged_type == NULL) (void)semerr_incompatible_spec(decl_specs, tag_spec);

  type_destroy(decl_specs->type);
  decl_specs->type = merged_type;
  type_destroy(tag_spec->type);
  tag_spec->type = NULL;

  return astree_adopt(decl_specs, 1, tag_spec);
}

ASTree *validate_typedef_name(ASTree *decl_specs, ASTree *typedef_name) {
  const char *type_name = typedef_name->lexinfo;
  Symbol *symbol = NULL;
  state_get_symbol(state, type_name, &symbol);
  if (!symbol) {
    (void)semerr_symbol_not_found(typedef_name);
  } else if (symbol->linkage != LINK_TYPEDEF) {
    (void)semerr_expected_typedef_name(typedef_name, symbol);
  } else if (!type_is_none(decl_specs->type)) {
    /* declaration specifier list already contains type specifiers */
    (void)semerr_incompatible_spec(decl_specs, typedef_name);
  } else if (type_is_declarator(symbol->type) &&
             !type_is_pointer(symbol->type) &&
             type_is_qualified(decl_specs->type)) {
    /* attempt to qualify a function or array type */
    (void)semerr_incompatible_spec(decl_specs, typedef_name);
  } else {
    Type *merged_type = type_merge(symbol->type, decl_specs->type);
    if (merged_type == NULL) /* declaration specifiers otherwise incompatible */
      (void)semerr_incompatible_spec(decl_specs, typedef_name);
    free(decl_specs->type);
    decl_specs->type = merged_type;
  }

  return astree_adopt(decl_specs, 1, typedef_name);
}

ASTree *validate_decl_spec(ASTree *decl_specs, ASTree *decl_spec) {
  assert(decl_specs->type != NULL);

  if (decl_spec->tok_kind == TOK_STRUCT || decl_spec->tok_kind == TOK_UNION ||
      decl_spec->tok_kind == TOK_ENUM) {
    return validate_tag_spec(decl_specs, decl_spec);
  } else if (decl_spec->tok_kind == TOK_TYPEDEF_NAME) {
    return validate_typedef_name(decl_specs, decl_spec);
  } else if (type_add_decl_spec(decl_specs->type, decl_spec->tok_kind)) {
    (void)semerr_incompatible_spec(decl_specs, decl_spec);
    return astree_adopt(decl_specs, 1, decl_spec);
  } else {
    return astree_adopt(decl_specs, 1, decl_spec);
  }
}

static int location_is_empty(Location *loc) {
  return loc->filenr == 0 && loc->linenr == 0 && loc->offset == 0;
}

static int set_symbol_qualifiers(const char *ident, Symbol *symbol) {
  ScopeKind kind = scope_get_kind(state_peek_scope(state));
  int tok_storage = type_retrieve_storage_specifier(symbol->type);

  if (kind == SCOPE_MEMBER) {
    /* TODO(Robert): separate storage class and linkage for type names? */
    assert(IS_TYPE_NAME(ident));
    assert(!type_is_bit_field(symbol->type));
    symbol->linkage = LINK_NONE;
    symbol->storage = STORE_AUTO;
    return 0;
  } else if (kind == SCOPE_FILE) {
    switch (tok_storage) {
      case TOK_AUTO:
        /* fallthrough */
      case TOK_REGISTER:
        return -1;
      case TOK_EXTERN:
        symbol->linkage = LINK_EXT;
        symbol->storage = STORE_EXT;
        return 0;
      case TOK_NONE:
        symbol->linkage = LINK_EXT;
        if (type_is_function(symbol->type))
          symbol->storage = STORE_EXT;
        else
          symbol->storage = STORE_STAT;
        return 0;
      case TOK_STATIC:
        symbol->linkage = LINK_INT;
        symbol->storage = STORE_STAT;
        return 0;
      case TOK_TYPEDEF:
        symbol->linkage = LINK_TYPEDEF;
        symbol->storage = STORE_TYPEDEF;
        return 0;
      default:
        abort();
    }
  } else {
    switch (tok_storage) {
      int heritable;
      case TOK_AUTO:
        /* fallthrough */
      case TOK_REGISTER: /* TODO(Robert): separate `register` storage class */
        if (type_is_function(symbol->type)) {
          return -1;
        } else {
          symbol->linkage = LINK_NONE;
          symbol->storage = STORE_AUTO;
          return 0;
        }
      case TOK_STATIC:
        if (type_is_function(symbol->type)) {
          return -1;
        } else {
          symbol->linkage = LINK_NONE;
          symbol->storage = STORE_STAT;
          return 0;
        }
      case TOK_NONE:
        if (!type_is_function(symbol->type)) {
          symbol->linkage = LINK_NONE;
          symbol->storage = STORE_AUTO;
          return 0;
        }
        /* fallthrough */
      case TOK_EXTERN:
        heritable = state_inheritance_valid(state, ident, symbol);
        if (heritable) {
          /* call above should set linkage and storage class */
          return 0;
        } else {
          return -1;
        }
      case TOK_TYPEDEF:
        symbol->linkage = LINK_TYPEDEF;
        symbol->storage = STORE_TYPEDEF;
        return 0;
      default:
        abort();
    }
  }
}

static int linkage_valid(const Symbol *existing, Linkage linkage) {
  assert(existing != NULL);
  if (existing->linkage == LINK_TYPEDEF || linkage == LINK_TYPEDEF) {
    /* typedef redefinition */
    return 0;
  } else if (existing->linkage == LINK_ENUM_CONST ||
             linkage == LINK_ENUM_CONST) {
    /* enumeration constant redefinition */
    return 0;
  } else if (existing->linkage == LINK_MEMBER || linkage == LINK_MEMBER) {
    /* record member redeclaration */
    return 0;
  } else if (existing->linkage == LINK_NONE || linkage == LINK_NONE) {
    /* redeclaration of symbol at block scope */
    return 0;
  } else if (existing->linkage == LINK_EXT && linkage == LINK_EXT) {
    /* multiple declarations of a symbol are allowed with the same linkage */
    return 1;
  } else if (existing->linkage != LINK_INT) {
    /* declaration of symbol with internal linkage after previous declaration
     * with external linkage
     */
    return 0;
  } else if (linkage == LINK_INT || linkage == LINK_EXT) {
    /* multiple declarations of a symbol are allowed with the same linkage,
     * and a symbol initially declared with internal linkage may subsequently
     * be declared with external linkage, though the linkage will not change
     */
    return 1;
  } else {
    /* everything else; not sure if this is necessary */
    return 0;
  }
}

/*
 * Combines type specifier and declarator information and inserts symbol value
 * into the table at the current scope. Sets source location of the declaration
 * to the source location of the first declarator, which is convenient when
 * sorting symbol values and block scopes. Returns the declarator node passed in
 * as the second argument, or an error node enclosing this node. Can be safely
 * called with error nodes as arguments.
 */
static Symbol *validate_declaration(ASTree *declaration, ASTree *declarator) {
  PFDBG1('t', "Making object entry for value %s", declarator->lexinfo);
  assert(!location_is_empty(&declaration->loc));
  if (location_is_empty(&declaration->loc)) declaration->loc = declarator->loc;

  ASTree *decl_specs = astree_get(declaration, 0);
  if (declarator->type == NULL) {
    declarator->type = type_copy(decl_specs->type);
  } else if (!type_is_bit_field(declarator->type)) {
    (void)type_append(declarator->type, type_copy(decl_specs->type));
  }

  /* TODO(Robert): find a way to store symbol information for invalid nodes or
   * to detect semantic errors in the middle of a parser action, otherwise we
   * get use-after-free bugs. until then, bad types become an int and we're
   * going to leak memory
   */
  if (!IS_TYPE_NAME(declarator->lexinfo) && type_validate(declarator->type)) {
    (void)semerr_invalid_type(declarator);
    type_destroy(declarator->type);
    declarator->type = type_copy(TYPE_INT);
    return NULL;
  }

  const char *identifier = declarator->lexinfo;
  Symbol *exists = NULL;
  int is_redeclaration = state_get_symbol(state, identifier, &exists);
  Symbol *symbol = symbol_init(&declarator->loc);
  symbol->type = declarator->type;

  if (set_symbol_qualifiers(identifier, symbol)) {
    (void)semerr_invalid_linkage(declarator, symbol);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
    return NULL;
  } else if (symbol->storage != STORE_TYPEDEF &&
             !IS_TYPE_NAME(declarator->lexinfo) && type_is_void(symbol->type)) {
    /* void ok for typedefs and type names casts and abstract declarators */
    (void)semerr_incomplete_type(declarator, symbol->type);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
    return NULL;
  } else if (!is_redeclaration) {
    /* reassign type information in case it was replaced */
    if (symbol->info == SYM_INHERITOR) declarator->type = symbol->type;
    state_insert_symbol(state, identifier, symbol);
    return symbol;
  } else if (!linkage_valid(exists, symbol->linkage)) {
    (void)semerr_incompatible_linkage(declarator, exists, symbol);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
    return NULL;
  } else if (type_compose(exists->type, declarator->type, 1)) {
    (void)semerr_incompatible_types(declarator, exists->type, declarator->type);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
    return NULL;
  } else {
    if (exists->info == SYM_HIDDEN) {
      assert(exists->linkage == LINK_EXT && symbol->linkage == LINK_EXT);
      exists->storage = symbol->storage;
      exists->info = SYM_NONE;
    }
    if (exists->storage == STORE_EXT && symbol->storage == STORE_STAT)
      exists->storage = STORE_STAT;
    symbol_destroy(symbol);
    declarator->type = exists->type;
    return exists;
  }
}

ASTree *finalize_declaration(ASTree *declaration) {
  /* free type specifier info now that declarators no longer need it */
  ASTree *decl_specs = astree_get(declaration, 0);
  type_destroy(decl_specs->type);
  decl_specs->type = NULL;
  return end_translate_declaration(declaration);
}

ASTree *validate_array_size(ASTree *array, ASTree *expr) {
  if (!type_is_integral(expr->type) || expr->cexpr_kind != CEXPR_INT ||
      astree_is_const_zero(expr))
    (void)semerr_invalid_arr_size(array, expr);
  return astree_adopt(array, 1, expr);
}

ASTree *validate_param_list(ASTree *param_list) {
  param_list->scope = scope_init(SCOPE_FUNCTION);
  state_enter_prototype(state, param_list);
  return param_list;
}

static void replace_param_dirdecl(ASTree *declarator) {
  assert(type_is_array(declarator->type) || type_is_function(declarator->type));
  Type *pointer_type = type_init_pointer();
  Type *stripped_type = type_detach(declarator->type);
  type_destroy(declarator->type);
  declarator->type = type_append(pointer_type, stripped_type);
}

ASTree *validate_param(ASTree *param_list, ASTree *declaration,
                       ASTree *declarator) {
  Symbol *param_symbol = validate_declaration(declaration, declarator);
  /* we cannot replace dirdecls until after `validate_declaration`, since that
   * function may introduce a function or array type through a typedef
   */
  if ((type_is_function(declarator->type) || type_is_array(declarator->type)))
    replace_param_dirdecl(declarator);

  if (param_symbol == NULL)
    return astree_adopt(
        param_list, 1,
        finalize_declaration(astree_adopt(declaration, 1, declarator)));

  /* assign in case dirdecl was replaced */
  param_symbol->type = declarator->type;
  param_symbol->info = SYM_DEFINED;

  return astree_adopt(
      param_list, 1,
      finalize_declaration(astree_adopt(declaration, 1, declarator)));
}

ASTree *finalize_param_list(ASTree *param_list, ASTree *optional) {
  state_leave_prototype(state);
  return optional == NULL ? param_list : astree_adopt(param_list, 1, optional);
}

ASTree *define_params(ASTree *declarator, ASTree *param_list) {
  size_t parameters_size = astree_count(param_list);
  int variadic;
  Type **parameters;

  if (parameters_size == 0) {
    variadic = 1;
  } else if (astree_get(param_list, 0)->tok_kind == TOK_VOID) {
    variadic = 0;
    parameters_size = 0;
  } else if (astree_get(param_list, parameters_size - 1)->tok_kind ==
             TOK_ELLIPSIS) {
    variadic = 1;
    --parameters_size;
  } else {
    variadic = 0;
  }

  /* `parameters` must always have at least one element to store return type */
  parameters = malloc((parameters_size + 1) * sizeof(Type *));
  size_t i;
  for (i = 0; i < parameters_size; ++i) {
    ASTree *param_declaration = astree_get(param_list, i);
    ASTree *param_declarator = astree_get(param_declaration, 1);
    parameters[i] = param_declarator->type;
  }

  Type *function_type =
      type_init_function(parameters_size, parameters, variadic);
  if (declarator->type != NULL) {
    (void)type_append(declarator->type, function_type);
  } else {
    declarator->type = function_type;
  }
  return astree_adopt(declarator, 1, param_list);
}

ASTree *define_array(ASTree *declarator, ASTree *array) {
  Type *array_type;
  if (astree_count(array) == 0)
    array_type = type_init_array(0);
  else if (type_is_unsigned(astree_get(array, 0)->type))
    array_type =
        type_init_array(astree_get(array, 0)->constant.integral.unsigned_value);
  else
    array_type =
        type_init_array(astree_get(array, 0)->constant.integral.signed_value);

  if (declarator->type != NULL) {
    (void)type_append(declarator->type, array_type);
  } else {
    declarator->type = array_type;
  }
  return astree_adopt(declarator, 1, array);
}

ASTree *define_pointer(ASTree *declarator, ASTree *pointer) {
  Type *pointer_type = type_init_pointer();
  size_t i;
  for (i = 0; i < astree_count(pointer); ++i) {
    ASTree *qualifier = astree_get(pointer, i);
    if (type_add_decl_spec(pointer_type, qualifier->tok_kind))
      (void)semerr_incompatible_spec(pointer, qualifier);
  }

  if (declarator->type != NULL) {
    (void)type_append(declarator->type, pointer_type);
  } else {
    declarator->type = pointer_type;
  }
  return astree_adopt(declarator, 1, pointer);
}

ASTree *define_dirdecl(ASTree *declarator, ASTree *dirdecl) {
  switch (dirdecl->tok_kind) {
    case TOK_ARRAY:
      return define_array(declarator, dirdecl);
    case TOK_PARAM_LIST:
      return define_params(declarator, dirdecl);
    default:
      abort();
  }
}

ASTree *define_function(ASTree *declaration, ASTree *declarator, ASTree *body) {
  assert(declarator->tok_kind == TOK_IDENT);
  Symbol *symbol = validate_declaration(declaration, declarator);

  if (symbol == NULL) return astree_adopt(declaration, 2, declarator, body);

  assert(type_is_function(symbol->type));
  assert(symbol->type == declarator->type);

  Type *return_type = type_strip_declarator(declarator->type);
  if (type_is_incomplete(return_type) && !type_is_void(return_type)) {
    (void)semerr_incomplete_type(declarator, return_type);
    return astree_adopt(declaration, 2, declarator, body);
  } else if (astree_count(declarator) == 0 ||
             astree_get(declarator, 0)->tok_kind != TOK_PARAM_LIST) {
    /* achieved function type through typedef name; not allowed */
    (void)semerr_fndef_typedef(declarator);
    return astree_adopt(declaration, 2, declarator, body);
  } else if (symbol->info == SYM_DEFINED) {
    (void)semerr_redefine_symbol(declarator, symbol);
    return astree_adopt(declaration, 2, declarator, body);
  }

  symbol->storage = STORE_STAT;
  assert(symbol->info != SYM_INHERITOR);
  symbol->info = SYM_NONE;

  ASTree *param_list = astree_get(declarator, 0);
  size_t i, param_count = type_get_param_count(declarator->type);
  assert(astree_count(param_list) == param_count ||
         (type_is_variadic_function(declarator->type) &&
          astree_count(param_list) - 1 == param_count) ||
         (astree_count(param_list) == 1 &&
          astree_get(param_list, 0)->tok_kind == TOK_VOID && param_count == 0));
  for (i = 0; i < param_count; ++i) {
    ASTree *param_declarator = astree_get(astree_get(param_list, i), 1);
    if (IS_TYPE_NAME(declarator->lexinfo)) {
      (void)semerr_expected_ident(declarator, param_declarator);
      return astree_adopt(declaration, 2, declarator, body);
    } else if (type_is_incomplete(param_declarator->type)) {
      (void)semerr_incomplete_type(declarator, param_declarator->type);
      return astree_adopt(declaration, 2, declarator, body);
    }
  }

  assert(param_list->scope != NULL);
  /* treat body like a normal block statement, but move param table to body node
   * and define function before entering body scope */
  body->scope = param_list->scope;
  param_list->scope = NULL;
  state_enter_function(state, declarator, body);
  return begin_translate_fn(declaration, declarator, body);
}

ASTree *validate_fnbody_content(ASTree *function, ASTree *content) {
  ASTree *body = astree_get(function, 2);
  /* this function perfoms adoption */
  (void)translate_block_content(body, content);
  return function;
}

ASTree *finalize_function(ASTree *function) {
  ASTree *body = astree_get(function, 2);
  assert(body->scope != NULL);
  assert(scope_get_kind(body->scope) == SCOPE_FUNCTION);

  size_t label_index, label_count = scope_label_count(body->scope);
  for (label_index = 0; label_index < label_count; ++label_index) {
    Label *label;
    scope_label_at(body->scope, label_index, NULL, &label);
    if (!label->defined) (void)semerr_label_not_found(label->tree);
  }

  Symbol *symbol = state_get_function(state);
  assert(symbol->info == SYM_NONE);
  symbol->info = SYM_DEFINED;
  state_leave_function(state);
  return end_translate_fn(function);
}

static TagKind tag_from_tok_kind(int tok_kind) {
  switch (tok_kind) {
    case TOK_STRUCT:
      return TAG_STRUCT;
    case TOK_UNION:
      return TAG_UNION;
    case TOK_ENUM:
      return TAG_ENUM;
    default:
      abort();
  }
}

ASTree *validate_tag_decl(ASTree *tag_spec, ASTree *tag_id) {
  const char *id_str = tag_id->lexinfo;
  Tag *exists = NULL;
  int is_redeclaration = state_get_tag(state, id_str, &exists);
  TagKind kind = tag_from_tok_kind(tag_spec->tok_kind);

  if (exists) {
    if (is_redeclaration) {
      if (kind != exists->record.kind) {
        (void)semerr_redefine_tag(tag_spec, tag_id, exists);
        return astree_adopt(tag_spec, 1, tag_id);
      } else {
        tag_spec->type = type_init_tag(exists);
        return astree_adopt(tag_spec, 1, tag_id);
      }
    } else {
      Tag *tag;
      if (kind != exists->record.kind) {
        tag = tag_init(kind, id_str);
        state_insert_tag(state, id_str, tag);
      } else {
        tag = exists;
      }

      tag_spec->type = type_init_tag(tag);
      return astree_adopt(tag_spec, 1, tag_id);
    }
  } else if (kind != TAG_ENUM) {
    Tag *tag = tag_init(kind, id_str);
    state_insert_tag(state, id_str, tag);
    tag_spec->type = type_init_tag(tag);
    return astree_adopt(tag_spec, 1, tag_id);
  } else {
    /* do not insert enum tag; enum must declare their constants */
    (void)semerr_enum_not_found(tag_spec, tag_id);
    return astree_adopt(tag_spec, 1, tag_id);
  }
}

ASTree *validate_tag_def(ASTree *tag_spec, ASTree *tag_id, ASTree *left_brace) {
  const char *id_str = tag_id->lexinfo;
  Tag *exists = NULL;
  int is_redeclaration = state_get_tag(state, id_str, &exists);
  TagKind kind = tag_from_tok_kind(tag_spec->tok_kind);

  if (is_redeclaration && exists->record.defined) {
    (void)semerr_redefine_tag(tag_spec, tag_id, exists);
    return astree_adopt(tag_spec, 2, tag_id, left_brace);
  } else {
    Tag *tag;
    if (exists && is_redeclaration) {
      tag = exists;
    } else {
      tag = tag_init(kind, id_str);
      if (tag == NULL) abort();
      state_insert_tag(state, id_str, tag);
    }

    tag_spec->type = type_init_tag(tag);

    if (kind == TAG_STRUCT || kind == TAG_UNION) state_enter_record(state, tag);
    return astree_adopt(tag_spec, 2, tag_id, left_brace);
  }
}

ASTree *finalize_tag_def(ASTree *tag_spec) {
  Tag *tag = type_get_tag(tag_spec->type);
  tag->record.defined = 1;

  if (tag->record.kind == TAG_STRUCT || tag->record.kind == TAG_UNION) {
    /* pop member scope from stack */
    if (state_peek_scope(state) == tag->record.members)
      state_leave_record(state);
    /* pad aggregate so that it can tile an array */
    if (tag->record.alignment != 0) {
      size_t padding =
          tag->record.alignment - (tag->record.width % tag->record.alignment);
      if (padding != tag->record.alignment) tag->record.width += padding;
    }
  }

  return tag_spec;
}

ASTree *define_enumerator(ASTree *enum_spec, ASTree *enum_id,
                          ASTree *equal_sign, ASTree *expr) {
  ASTree *left_brace = astree_get(enum_spec, 1);
  if (equal_sign == NULL)
    (void)astree_adopt(left_brace, 1, enum_id);
  else
    (void)astree_adopt(left_brace, 1,
                       astree_adopt(equal_sign, 2, enum_id, expr));
  const char *id_str = enum_id->lexinfo;

  Symbol *exists = NULL;
  int is_redefinition = state_get_symbol(state, id_str, &exists);
  if (is_redefinition) {
    (void)semerr_redefine_symbol(enum_id, exists);
    return enum_spec;
  }

  Symbol *symbol = symbol_init(&enum_id->loc);
  /* mark as enumeration consntant */
  symbol->linkage = LINK_ENUM_CONST;
  symbol->storage = STORE_ENUM_CONST;
  symbol->info = SYM_DEFINED;
  /* copy type info from tag node */
  symbol->type = type_copy(enum_spec->type);

  state_insert_symbol(state, id_str, symbol);
  enum_id->type = symbol->type;

  Tag *tag = type_get_tag(symbol->type);
  if (equal_sign == NULL) {
    tag_add_constant(tag, id_str, tag_last_constant(tag) + 1);
  } else if (expr->cexpr_kind != CEXPR_INT) {
    (void)semerr_expected_const(equal_sign, expr);
  } else if (type_is_unsigned(expr->type)) {
    tag_add_constant(tag, id_str, expr->constant.integral.unsigned_value);
  } else {
    tag_add_constant(tag, id_str, expr->constant.integral.unsigned_value);
  }

  return enum_spec;
}

ASTree *declare_member(ASTree *struct_decl, ASTree *declarator) {
  /* TODO(Robert): unnamed members are not allowed in C90? i think? but they
   * are in later standards; also would like to keep their syntax trees around
   * for diagnostic purposes
   */
  /* TODO(Robert): some of this functionality is duplicated in
   * `validate_declaration`, but the two functions are difficult to combine
   * while maintaining correct/ reasonable behavior.
   */
  assert(!location_is_empty(&struct_decl->loc));

  ASTree *decl_specs = astree_get(struct_decl, 0);
  if (declarator->type == NULL) {
    declarator->type = type_copy(decl_specs->type);
  } else if (!type_is_bit_field(declarator->type)) {
    (void)type_append(declarator->type, type_copy(decl_specs->type));
  }

  /* TODO(Robert): find a way to store symbol information for invalid nodes or
   * to detect semantic errors in the middle of a parser action, otherwise we
   * get use-after-free bugs. until then, bad types become an int and we're
   * going to leak memory
   */
  if (type_validate(declarator->type)) {
    (void)semerr_invalid_type(declarator);
    type_destroy(declarator->type);
    declarator->type = type_copy(TYPE_INT);
    return NULL;
  }

  const char *identifier = declarator->lexinfo;
  Symbol *exists = NULL;
  int is_redeclaration = state_get_member(state, identifier, &exists);
  Symbol *symbol = symbol_init(&declarator->loc);
  symbol->type = declarator->type;
  symbol->linkage = LINK_MEMBER;
  symbol->storage = STORE_MEMBER;

  if (is_redeclaration) {
    (void)semerr_redefine_symbol(declarator, exists);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
  } else if (type_retrieve_storage_specifier(declarator->type) != TOK_NONE) {
    (void)semerr_invalid_linkage(declarator, symbol);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
  } else if (type_is_incomplete(symbol->type)) {
    (void)semerr_incomplete_type(declarator, symbol->type);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
  } else if (type_is_function(symbol->type)) {
    (void)semerr_fn_member(struct_decl);
    symbol_destroy(symbol);
    declarator->type = type_copy(TYPE_INT);
  } else {
    state_insert_member(state, identifier, symbol);
  }

  /* TODO(Robert): preserve zero-width and unnamed bit fields for diagnostic
   * purposes. for the time being, this makes handling bit fields simpler
   */
  if (IS_TYPE_NAME(declarator->lexinfo)) {
    astree_destroy(declarator);
    return struct_decl;
  } else {
    return astree_adopt(struct_decl, 1, declarator);
  }
}

ASTree *declare_bit_field(ASTree *struct_decl, ASTree *declarator,
                          ASTree *bits_expr) {
  ASTree *decl_specs = astree_get(struct_decl, 0);
  unsigned char bits = bits_expr->constant.integral.unsigned_value;

  if (bits_expr->cexpr_kind != CEXPR_INT) {
    /* bit width is not an integer constant expression */
    (void)semerr_expected_intconst(declarator, bits_expr);
  } else if (type_is_enum(decl_specs->type) ||
             !type_is_integer(decl_specs->type)) {
    /* invalid type specifiers for bit field */
    (void)semerr_invalid_bit_field_specs(struct_decl);
  } else if (type_get_bits(decl_specs->type) <
             bits_expr->constant.integral.unsigned_value) {
    /* bit width exceeds underlying type */
    (void)semerr_invalid_bit_field_width(declarator, bits_expr);
  } else if (!IS_TYPE_NAME(declarator->lexinfo) &&
             bits_expr->constant.integral.unsigned_value == 0) {
    /* named bit field with width zero; not allowed */
    (void)semerr_invalid_bit_field_width(declarator, bits_expr);
  } else {
    declarator->type = type_init_bit_field(decl_specs->type, bits);
    return declare_member(struct_decl, astree_adopt(declarator, 1, bits_expr));
  }

  return astree_adopt(struct_decl, 1, astree_adopt(declarator, 1, bits_expr));
}

ASTree *declare_symbol(ASTree *declaration, ASTree *declarator) {
  Symbol *symbol = validate_declaration(declaration, declarator);
  if (symbol == NULL) {
    return astree_adopt(declaration, 1, declarator);
  } else if (type_is_incomplete(symbol->type) &&
             !IS_TYPE_NAME(declarator->lexinfo) &&
             symbol->storage != STORE_TYPEDEF && symbol->linkage == LINK_NONE) {
    /* local object declaration with incomplete type */
    (void)semerr_incomplete_type(declarator, symbol->type);
    assert(scope_get_kind(state_peek_scope(state)) != SCOPE_FILE);
    return astree_adopt(declaration, 1, declarator);
  }
  assert(symbol->type == declarator->type);

  if (IS_TYPE_NAME(declarator->lexinfo))
    return astree_adopt(declaration, 1, declarator);
  if (symbol->linkage == LINK_NONE || symbol->info == SYM_INHERITOR)
    return translate_local_decl(declaration, declarator);
  else
    return translate_global_decl(declaration, declarator);
}

ASTree *validate_topdecl(ASTree *unit, ASTree *topdecl) {
  return translate_topdecl(unit, topdecl);
}

/* insert symbol into table in case it appears in its own initializer */
ASTree *prepare_init(ASTree *declaration, ASTree *declarator) {
  Symbol *symbol = validate_declaration(declaration, declarator);

  if (symbol == NULL) {
    return astree_adopt(declaration, 1, declarator);
  } else {
    assert(symbol->type == declarator->type);
    assert(symbol->info == SYM_NONE);
    aggregator->base_sym = symbol;
    aggregator->init_bytes = 0;
    /* assign stack space or generate directives */
    return translate_prepare_init(declaration, declarator);
  }
}

ASTree *begin_init_list(ASTree *left_brace) {
  if (type_is_scalar(aggregator->base_sym->type)) {
    /* brace enclosed initializer for scalar; do nothing */
    return left_brace;
  }

  Type *type;
  ptrdiff_t offset;
  if (ARR_EMPTY(aggregator->types)) {
    type = aggregator->base_sym->type;
    aggregator->init_bytes = offset = 0;
  } else if (type_is_array(ARR_PEEK(aggregator->types))) {
    type = type_strip_declarator(ARR_PEEK(aggregator->types));
    offset = ARR_PEEK(aggregator->indices) * type_get_width(type);
  } else if (type_is_record(ARR_PEEK(aggregator->types))) {
    Symbol *member = type_get_member_index(ARR_PEEK(aggregator->types),
                                           ARR_PEEK(aggregator->indices));
    assert(member != NULL);
    type = member->type;
    offset = member->disp;
  }

  ARR_PUSH(aggregator->types, type);
  ARR_PUSH(aggregator->elided, 0);
  ARR_PUSH(aggregator->indices, 0);
  ARR_PUSH(aggregator->offsets, offset);
  return left_brace;
}

static ptrdiff_t total_offset(void) {
  size_t i;
  ptrdiff_t offset;
  for (offset = 0, i = 0; i < ARR_LEN(aggregator->offsets); ++i)
    offset += ARR_GET(aggregator->offsets, i);
  return offset;
}

static void zero_pad(size_t count) {
  assert(count > 0);
  aggregator->init_bytes += count;
  InitVal padding = {{IK_ZERO}};
  padding.zero.count = count;
  ARR_PUSH(aggregator->init_vals, padding);
}

ASTree *finalize_init_list(ASTree *init_list) {
  if (ARR_EMPTY(aggregator->types)) {
    /* excess braces or excess initializers; do nothing */
    return init_list;
  }

  /* remove brace-initialized types whose braces were elided */
  while (ARR_PEEK(aggregator->elided)) {
    ARR_POP(aggregator->types);
    ARR_POP(aggregator->elided);
    ARR_POP(aggregator->indices);
    ARR_POP(aggregator->offsets);
  }

  /* zero fill any uninitialized members */
  Type *type = ARR_PEEK(aggregator->types);
  size_t expected_bytes = type_get_width(type) + total_offset();
  assert(aggregator->init_bytes <= expected_bytes);
  if (aggregator->init_bytes < expected_bytes)
    zero_pad(expected_bytes - aggregator->init_bytes);

  ARR_POP(aggregator->types);
  ARR_POP(aggregator->elided);
  ARR_POP(aggregator->indices);
  ARR_POP(aggregator->offsets);

  return init_list;
}

static void handle_bit_field(const ASTree *initializer,
                             const Type *current_type) {
  ptrdiff_t byte_offset = total_offset();

  if ((size_t)byte_offset >= aggregator->init_bytes ||
      ARR_PEEK(aggregator->init_vals).any.kind != IK_FIELD) {
    /* create new entry */
    if ((size_t)byte_offset > aggregator->init_bytes)
      zero_pad(byte_offset - aggregator->init_bytes);

    assert(bf_get_offset(current_type) ==
           BYTES_BITS(byte_offset - aggregator->init_bytes));

    InitVal init = {{IK_FIELD}};
    init.field.bits_used = 0;
    init.field.val = 0;
    init.field.bits_skipped = bf_get_offset(current_type);
    ARR_PUSH(aggregator->init_vals, init);
  }

  unsigned long val = initializer->constant.integral.unsigned_value;
  val <<= bf_get_offset(current_type);
  val &= bf_get_mask(current_type);
  ARR_PEEK(aggregator->init_vals).field.bits_used +=
      type_get_bits(current_type);
  assert(ARR_PEEK(aggregator->init_vals).field.bits_used +
             ARR_PEEK(aggregator->init_vals).field.bits_skipped <=
         type_get_width(current_type) * X64_CHAR_BIT);
  assert(!(ARR_PEEK(aggregator->init_vals).field.val & val));
  ARR_PEEK(aggregator->init_vals).field.val |= val;
  aggregator->init_bytes =
      byte_offset +
      BITS_BYTES(ARR_PEEK(aggregator->init_vals).field.bits_skipped +
                 ARR_PEEK(aggregator->init_vals).field.bits_used);
}

static size_t get_max_init(const Type *type) {
  if (type_is_scalar(type) || type_is_union(type)) {
    return 1;
  } else if (type_is_array(type)) {
    return type_get_elem_count(type);
  } else {
    assert(type_is_struct(type));
    return type_get_member_count(type);
  }
}

static ASTree *init_scalar(ASTree *init_list, ASTree *initializer) {
  initializer = TCHK_STD_CONV(initializer, 1);
  Type *current_type = ARR_PEEK(aggregator->types);
  if (!types_assignable(current_type, initializer->type,
                        astree_is_const_zero(initializer))) {
    (void)semerr_compat_init(initializer, current_type);
    return astree_adopt(init_list, 1, initializer);
  }

  initializer = tchk_scal_conv(initializer, current_type);

  if (initializer->cexpr_kind < CEXPR_INIT) {
    /* aggregates and objects with static storage require constants */
    /* we perform this check again because scalar conversions may
     * result in a value that is not a constant expression
     */
    (void)semerr_expected_init(initializer);
    return astree_adopt(init_list, 1, initializer);
  }

  ptrdiff_t offset = total_offset();
  if (initializer->constant.label != NULL) {
    assert(type_get_width(current_type) >= type_get_width(TYPE_POINTER));
    if (aggregator->init_bytes < (size_t)offset)
      zero_pad(offset - aggregator->init_bytes);
    InitVal init_val = {{IK_ADDR}};
    init_val.addr.label = initializer->constant.label;
    init_val.addr.disp = initializer->constant.integral.signed_value;
    ARR_PUSH(aggregator->init_vals, init_val);
    aggregator->init_bytes += type_get_width(current_type);
  } else if (!type_is_bit_field(current_type)) {
    if (aggregator->init_bytes < (size_t)offset)
      zero_pad(offset - aggregator->init_bytes);
    size_t current_width = type_get_width(current_type);
    InitVal init_val;
    init_val.bits.kind = current_width;
    init_val.bits.val = initializer->constant.integral.unsigned_value;
    ARR_PUSH(aggregator->init_vals, init_val);
    aggregator->init_bytes += current_width;
  } else {
    handle_bit_field(initializer, current_type);
  }

  while (++ARR_PEEK(aggregator->indices) >= get_max_init(current_type) &&
         ARR_PEEK(aggregator->elided)) {
    /* type fully initialized and braces elided; ascend */
    ARR_POP(aggregator->types);
    ARR_POP(aggregator->elided);
    ARR_POP(aggregator->indices);
    ARR_POP(aggregator->offsets);
    current_type = ARR_PEEK(aggregator->types);
  }

  return astree_adopt(init_list, 1, initializer);
}

static ASTree *init_literal(ASTree *init_list, ASTree *literal) {
  /* size adjusted in tchk_expr */
  size_t literal_size = type_get_width(literal->type);
  Type *current_type = ARR_PEEK(aggregator->types);
  size_t current_width = type_get_width(current_type);

  if (type_is_deduced_array(current_type))
    type_set_elem_count(current_type, literal_size);

  InitVal init_val;
  init_val.lit.kind = IK_STR;
  init_val.lit.val = literal->lexinfo;
  init_val.lit.size_diff = current_width - literal_size;

  ARR_PUSH(aggregator->init_vals, init_val);
  aggregator->init_bytes += current_width;

  while (++ARR_PEEK(aggregator->indices) >= get_max_init(current_type) &&
         ARR_PEEK(aggregator->elided)) {
    /* type fully initialized and braces elided; ascend */
    ARR_POP(aggregator->types);
    ARR_POP(aggregator->elided);
    ARR_POP(aggregator->indices);
    ARR_POP(aggregator->offsets);
    current_type = ARR_PEEK(aggregator->types);
  }

  return astree_adopt(init_list, 1, literal);
}

static ASTree *init_aggregate(ASTree *init_list, ASTree *initializer) {
  Type *current_type = ARR_PEEK(aggregator->types);
  size_t current_index = ARR_PEEK(aggregator->indices);
  Type *member_type;
  ptrdiff_t member_offset;

  if (type_is_record(current_type)) {
    Symbol *member_symbol = type_get_member_index(current_type, current_index);
    assert(member_symbol != NULL);
    member_type = member_symbol->type;
    member_offset = member_symbol->disp;
  } else {
    assert(type_is_array(current_type));
    member_type = type_strip_declarator(current_type);
    member_offset = type_get_width(member_type) * current_index;
  }

  /* it's simpler to treat every type as though it has elided braces */
  ARR_PUSH(aggregator->types, member_type);
  ARR_PUSH(aggregator->indices, 0);
  ARR_PUSH(aggregator->elided, 1);
  ARR_PUSH(aggregator->offsets, member_offset);
  return validate_init_member(init_list, initializer);
}

/* NOTE: currently `type_is_aggregate` considers unions to be aggregates
 * even though they are not categorized as such by the standard. this
 * behavior may or may not be useful but should be changed at a later date
 * to correspond with the standard.
 */
ASTree *validate_init_member(ASTree *init_list, ASTree *initializer) {
  if (init_list->tok_kind != TOK_INIT_LIST) {
    /* excess brace enclosed initializers for scalar; discard */
    astree_destroy(initializer);
    return init_list;
  } else if (type_is_scalar(aggregator->base_sym->type)) {
    /* brace enclosed scalar initializer; discard braces */
    astree_destroy(init_list);
    return initializer;
  } else if (initializer->tok_kind == TOK_INIT_LIST) {
    /* fully parsed init list */
    return astree_adopt(init_list, 1, initializer);
  } else if (ARR_EMPTY(aggregator->types)) {
    /* type fully initialized; excess initializers; discard */
    /* TODO(Robert): consider diagnostic/error when excess initializers are not
     * constant expressions
     */
    astree_destroy(initializer);
    return init_list;
  } else if (initializer->cexpr_kind < CEXPR_INIT) {
    /* brace-initialized types require constant expressions */
    /* this check must be done again after scalar conversions are applied */
    (void)semerr_expected_init(initializer);
    return astree_adopt(init_list, 1, initializer);
  }

  assert(!ARR_EMPTY(aggregator->types));
  assert(!ARR_EMPTY(aggregator->indices));
  assert(!ARR_EMPTY(aggregator->elided));
  assert(!ARR_EMPTY(aggregator->offsets));
  Type *current_type = ARR_PEEK(aggregator->types);

  if (ARR_PEEK(aggregator->indices) >= get_max_init(current_type)) {
    /* excess initializers; do nothing */
    /* when braces are elided, types on the stack should be popped automatically
     * so if the entry at the top had elided braces its a bug
     */
    assert(!ARR_PEEK(aggregator->elided));
    return astree_adopt(init_list, 1, initializer);
  }

  if (type_is_char_array(current_type) &&
      initializer->tok_kind == TOK_STRINGCON) {
    return init_literal(init_list, initializer);
  } else if (type_is_aggregate(current_type)) {
    return init_aggregate(init_list, initializer);
  } else {
    assert(type_is_scalar(current_type));
    return init_scalar(init_list, initializer);
  }
}

ASTree *define_symbol(ASTree *decl_list, ASTree *equal_sign,
                      ASTree *initializer) {
  ASTree *declarator = astree_disown(decl_list);
  assert(declarator->tok_kind == TOK_IDENT);
  Symbol *symbol;
#ifndef NDEBUG
  /* check that symbol is identical */
  do {
    symbol = NULL;
    (void)state_get_symbol(state, declarator->lexinfo, &symbol);
    assert(symbol != NULL);
    assert(symbol->type == declarator->type);
    assert(symbol->linkage != LINK_MEMBER);
    assert(symbol == aggregator->base_sym);
  } while (0);
#else
  symbol = aggregator->base_sym;
#endif

  equal_sign->type = symbol->type;

  if (symbol->info == SYM_DEFINED) {
    (void)semerr_redefine_symbol(declarator, symbol);
    return astree_adopt(decl_list, 1,
                        astree_adopt(equal_sign, 2, declarator, initializer));
  } else if (symbol->storage == STORE_EXT || symbol->info == SYM_INHERITOR) {
    /* TODO(Robert): explicit error for attempting to define block extern */
    (void)semerr_define_extern(declarator);
    return astree_adopt(decl_list, 1,
                        astree_adopt(equal_sign, 2, declarator, initializer));
  }

  if (type_is_incomplete(symbol->type)) {
    if (!type_is_array(symbol->type)) {
      /* attempt to initialize incomplete type */
      (void)semerr_not_assignable(declarator, symbol->type);
      return astree_adopt(decl_list, 1,
                          astree_adopt(equal_sign, 2, declarator, initializer));
    } else if (initializer->tok_kind == TOK_INIT_LIST) {
      /* complete array type using initializer size */
      size_t elem_width = type_get_elem_width(symbol->type);
      assert(aggregator->init_bytes % elem_width == 0);
      type_set_elem_count(symbol->type, aggregator->init_bytes / elem_width);
    } else if (initializer->tok_kind == TOK_STRINGCON &&
               type_is_char_array(symbol->type)) {
      /* complete array type using string constant size */
      /* subtract 2 for quotes, add 1 for nul terminator */
      type_set_elem_count(symbol->type, strlen(initializer->lexinfo) - 2 + 1);
    } else {
      /* attempt to initialize array with expression */
      (void)semerr_incompatible_types(declarator, symbol->type,
                                      initializer->type);
      return astree_adopt(decl_list, 1,
                          astree_adopt(equal_sign, 2, declarator, initializer));
    }
  }

  symbol->info = SYM_DEFINED;

  /* brace-enclosed initializers should already be fully type checked */
  if (initializer->tok_kind == TOK_INIT_LIST) {
    return translate_init_list(decl_list, declarator, equal_sign, initializer);
  }

  /* TODO(Robert): is this okay? do we need to call `types_assignable`? */
  if (initializer->tok_kind == TOK_STRINGCON &&
      type_is_char_array(declarator->type)) {
    return translate_init_literal(decl_list, declarator, equal_sign,
                                  initializer);
  }

  /* convert literal to char pointer if not initializing a char array */
  initializer = tchk_ptr_conv(initializer, 1);

  if (!types_assignable(declarator->type, initializer->type,
                        astree_is_const_zero(initializer))) {
    (void)semerr_incompatible_types(equal_sign, declarator->type,
                                    initializer->type);
    return astree_adopt(decl_list, 1,
                        astree_adopt(equal_sign, 2, declarator, initializer));
  }

  initializer = tchk_scal_conv(tchk_rval_conv(initializer), declarator->type);

  if (symbol->storage == STORE_STAT && initializer->cexpr_kind < CEXPR_INIT) {
    (void)semerr_expected_init(initializer);
    return astree_adopt(decl_list, 1,
                        astree_adopt(equal_sign, 2, declarator, initializer));
  } else {
    if (symbol->storage != STORE_STAT && initializer->cexpr_kind != CEXPR_FALSE)
      initializer = tchk_cexpr_conv(initializer);
    return translate_init_expr(decl_list, declarator, equal_sign, initializer);
  }
}
