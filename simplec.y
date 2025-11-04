%{
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>

int yylex(void);
void yyerror(const char *msg);
extern int yylineno;
extern FILE *yyin;

#define MAX_SYMBOLS 256
#define MAX_PARAMS 16

typedef enum {
    TYPE_INT,
    TYPE_FLOAT,
    TYPE_VOID,
    TYPE_ERROR
} TypeKind;

typedef struct Symbol {
    char name[64];
    TypeKind type;
    int is_function;
    int param_count;
    TypeKind params[MAX_PARAMS];
    int scope_level;
} Symbol;

typedef struct ParamList {
    int count;
    TypeKind types[MAX_PARAMS];
    char *names[MAX_PARAMS];
    int lines[MAX_PARAMS];
} ParamList;

typedef struct ArgList {
    int count;
    TypeKind types[MAX_PARAMS];
    int lines[MAX_PARAMS];
} ArgList;

typedef struct ExprAttr {
    TypeKind type;
    int is_lvalue;
} ExprAttr;

static Symbol symbol_table[MAX_SYMBOLS];
static int symbol_count = 0;
static int current_scope_level = 0;
static TypeKind current_declaration_type = TYPE_ERROR;
static ParamList *pending_params = NULL;
static TypeKind current_function_return_type = TYPE_VOID;
static char current_function_name[64] = "";
static int semantic_error_count = 0;
static int syntax_error_count = 0;

static void push_scope(void);
static void pop_scope(void);
static int declare_variable(const char *name, TypeKind type, int line);
static int declare_function(const char *name, TypeKind ret, ParamList *params, int line);
static Symbol *lookup_symbol(const char *name);
static Symbol *lookup_symbol_in_scope(const char *name, int scope);
static void report_error(const char *category, int line, const char *fmt, ...);
static ParamList *paramlist_create(void);
static ParamList *paramlist_add(ParamList *list, TypeKind type, char *name, int line);
static ParamList *paramlist_merge(ParamList *a, ParamList *b);
static void paramlist_free(ParamList *list);
static ArgList *arglist_create(void);
static ArgList *arglist_add(ArgList *list, TypeKind type, int line);
static void arglist_free(ArgList *list);
static ExprAttr make_expr(TypeKind type, int is_lvalue);
static TypeKind merge_type(TypeKind left, TypeKind right);
static void install_pending_parameters(void);
static int is_numeric(TypeKind type);

%}

%define api.value.type {union}
%defines
%define parse.error verbose

%union {
    char *str;
    TypeKind type;
    ParamList *params;
    ArgList *args;
    ExprAttr expr;
}

%token INT FLOAT VOID IF ELSE WHILE RETURN
%token IDENT
%token INT_LITERAL FLOAT_LITERAL
%token EQ NEQ LE GE

%type <type> type_specifier
%type <params> parameter_list parameter_list_opt parameter_declaration
%type <args> argument_expression_list argument_expression_list_opt
%type <expr> expression assignment_expression equality_expression relational_expression additive_expression multiplicative_expression unary_expression primary_expression

%right '='
%left EQ NEQ
%left '<' LE '>' GE
%left '+' '-'
%left '*' '/'
%right UMINUS
%nonassoc IFX
%nonassoc ELSE

%start program

%%

program
    : external_declaration_list
    ;

external_declaration_list
    : external_declaration
    | external_declaration_list external_declaration
    ;

external_declaration
    : function_definition
    | declaration
    ;

function_definition
    : type_specifier IDENT '(' parameter_list_opt ')'
      {
          if (!declare_function($2, $1, $4, yylineno)) {
              if ($4 != NULL) {
                  paramlist_free($4);
              }
              $4 = NULL;
          }
      }
      compound_stmt
      {
          if (pending_params != NULL) {
              paramlist_free(pending_params);
              pending_params = NULL;
          }
          current_function_return_type = TYPE_VOID;
          current_function_name[0] = '\0';
          free($2);
      }
    ;

parameter_list_opt
    : parameter_list
    | VOID
      {
          $$ = paramlist_create();
      }
    | /* empty */
      {
          $$ = paramlist_create();
      }
    ;

parameter_list
    : parameter_declaration
    | parameter_list ',' parameter_declaration
      {
          $$ = paramlist_merge($1, $3);
      }
    ;

parameter_declaration
    : type_specifier IDENT
      {
          ParamList *list = paramlist_create();
          if ($1 == TYPE_VOID) {
              report_error("Semantic Error", yylineno, "parameter '%s' cannot have type void", $2);
              free($2);
          } else {
              list = paramlist_add(list, $1, $2, yylineno);
          }
          $$ = list;
      }
    ;

declaration
    : type_specifier
      {
          current_declaration_type = $1;
      }
      init_declarator_list ';'
    ;

init_declarator_list
    : init_declarator
    | init_declarator_list ',' init_declarator
    ;

init_declarator
    : IDENT
      {
          if (current_declaration_type == TYPE_VOID) {
              report_error("Semantic Error", yylineno, "variable '%s' cannot have type void", $1);
          } else {
              declare_variable($1, current_declaration_type, yylineno);
          }
          free($1);
      }
    | IDENT '=' assignment_expression
      {
          if (current_declaration_type == TYPE_VOID) {
              report_error("Semantic Error", yylineno, "variable '%s' cannot have type void", $1);
          } else {
              if (declare_variable($1, current_declaration_type, yylineno)) {
                  if ($3.type != TYPE_ERROR) {
                      if ($3.type == TYPE_FLOAT && current_declaration_type == TYPE_INT) {
                          report_error("Type Error", yylineno, "cannot assign float expression to int variable '%s'", $1);
                      }
                  }
              }
          }
          free($1);
      }
    ;

compound_stmt
    : '{'
      {
          push_scope();
          install_pending_parameters();
      }
      block_item_list_opt
      '}'
      {
          pop_scope();
      }
    ;

block_item_list_opt
    : /* empty */
    | block_item_list
    ;

block_item_list
    : block_item
    | block_item_list block_item
    ;

block_item
    : declaration
    | statement
    ;

statement
    : expression_stmt
    | compound_stmt
    | selection_stmt
    | iteration_stmt
    | return_stmt
    ;

expression_stmt
    : ';'
    | expression ';'
    ;

selection_stmt
    : IF '(' expression ')' statement %prec IFX
      {
          if ($3.type != TYPE_ERROR && !is_numeric($3.type)) {
              report_error("Type Error", yylineno, "condition expression must be numeric");
          }
      }
    | IF '(' expression ')' statement ELSE statement
      {
          if ($3.type != TYPE_ERROR && !is_numeric($3.type)) {
              report_error("Type Error", yylineno, "condition expression must be numeric");
          }
      }
    ;

iteration_stmt
    : WHILE '(' expression ')' statement
      {
          if ($3.type != TYPE_ERROR && !is_numeric($3.type)) {
              report_error("Type Error", yylineno, "while condition must be numeric");
          }
      }
    ;

return_stmt
    : RETURN ';'
      {
          if (current_function_name[0] == '\0') {
              report_error("Semantic Error", yylineno, "return statement not within a function");
          } else if (current_function_return_type != TYPE_VOID) {
              report_error("Type Error", yylineno, "function '%s' must return a value", current_function_name);
          }
      }
    | RETURN expression ';'
      {
          if (current_function_name[0] == '\0') {
              report_error("Semantic Error", yylineno, "return statement not within a function");
          } else {
              if (current_function_return_type == TYPE_VOID) {
                  report_error("Type Error", yylineno, "void function '%s' should not return a value", current_function_name);
              } else if ($2.type != TYPE_ERROR) {
                  if (current_function_return_type == TYPE_INT && $2.type == TYPE_FLOAT) {
                      report_error("Type Error", yylineno, "cannot return float expression from int function '%s'", current_function_name);
                  }
              }
          }
      }
    ;

expression
    : assignment_expression
    ;

assignment_expression
    : IDENT '=' assignment_expression
      {
          Symbol *sym = lookup_symbol($1);
          if (sym == NULL) {
              report_error("Semantic Error", yylineno, "assignment to undefined variable '%s'", $1);
              $$ = make_expr(TYPE_ERROR, 0);
          } else if (sym->is_function) {
              report_error("Semantic Error", yylineno, "'%s' is a function and cannot be assigned", $1);
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              if ($3.type != TYPE_ERROR) {
                  if (sym->type == TYPE_INT && $3.type == TYPE_FLOAT) {
                      report_error("Type Error", yylineno, "cannot assign float expression to int variable '%s'", $1);
                  }
              }
              $$ = make_expr(sym->type, 0);
          }
          free($1);
      }
    | equality_expression
      {
          $$ = $1;
      }
    ;

equality_expression
    : equality_expression EQ relational_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types in equality comparison");
          }
          $$ = make_expr(TYPE_INT, 0);
      }
    | equality_expression NEQ relational_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types in inequality comparison");
          }
          $$ = make_expr(TYPE_INT, 0);
      }
    | relational_expression
      {
          $$ = $1;
      }
    ;

relational_expression
    : relational_expression '<' additive_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types in relational comparison");
          }
          $$ = make_expr(TYPE_INT, 0);
      }
    | relational_expression '>' additive_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types in relational comparison");
          }
          $$ = make_expr(TYPE_INT, 0);
      }
    | relational_expression LE additive_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types in relational comparison");
          }
          $$ = make_expr(TYPE_INT, 0);
      }
    | relational_expression GE additive_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types in relational comparison");
          }
          $$ = make_expr(TYPE_INT, 0);
      }
    | additive_expression
      {
          $$ = $1;
      }
    ;

additive_expression
    : additive_expression '+' multiplicative_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types for addition");
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr(merged, 0);
          }
      }
    | additive_expression '-' multiplicative_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types for subtraction");
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr(merged, 0);
          }
      }
    | multiplicative_expression
      {
          $$ = $1;
      }
    ;

multiplicative_expression
    : multiplicative_expression '*' unary_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types for multiplication");
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr(merged, 0);
          }
      }
    | multiplicative_expression '/' unary_expression
      {
          TypeKind merged = merge_type($1.type, $3.type);
          if (merged == TYPE_ERROR) {
              report_error("Type Error", yylineno, "incompatible types for division");
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr(merged, 0);
          }
      }
    | unary_expression
      {
          $$ = $1;
      }
    ;

unary_expression
    : primary_expression
    | '-' unary_expression %prec UMINUS
      {
          if ($2.type != TYPE_ERROR && !is_numeric($2.type)) {
              report_error("Type Error", yylineno, "unary minus requires numeric operand");
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr($2.type, 0);
          }
      }
    | '+' unary_expression %prec UMINUS
      {
          if ($2.type != TYPE_ERROR && !is_numeric($2.type)) {
              report_error("Type Error", yylineno, "unary plus requires numeric operand");
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr($2.type, 0);
          }
      }
    ;

primary_expression
    : IDENT
      {
          Symbol *sym = lookup_symbol($1);
          if (sym == NULL) {
              report_error("Semantic Error", yylineno, "use of undefined identifier '%s'", $1);
              $$ = make_expr(TYPE_ERROR, 0);
          } else if (sym->is_function) {
              report_error("Semantic Error", yylineno, "function '%s' used without call", $1);
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              $$ = make_expr(sym->type, 1);
          }
          free($1);
      }
    | INT_LITERAL
      {
          $$ = make_expr(TYPE_INT, 0);
      }
    | FLOAT_LITERAL
      {
          $$ = make_expr(TYPE_FLOAT, 0);
      }
    | '(' expression ')'
      {
          $$ = $2;
      }
    | IDENT '(' argument_expression_list_opt ')'
      {
          Symbol *sym = lookup_symbol($1);
          if (sym == NULL) {
              report_error("Semantic Error", yylineno, "call to undefined function '%s'", $1);
              $$ = make_expr(TYPE_ERROR, 0);
          } else if (!sym->is_function) {
              report_error("Semantic Error", yylineno, "identifier '%s' is not a function", $1);
              $$ = make_expr(TYPE_ERROR, 0);
          } else {
              if (sym->param_count != $3->count) {
                  report_error("Semantic Error", yylineno, "function '%s' expects %d argument(s) but %d provided", $1, sym->param_count, $3->count);
              } else {
                  int i;
                  for (i = 0; i < $3->count; ++i) {
                      if (sym->params[i] == TYPE_INT && $3->types[i] == TYPE_FLOAT) {
                          report_error("Type Error", $3->lines[i], "argument %d of function '%s' expects int but got float", i + 1, $1);
                      }
                  }
              }
              $$ = make_expr(sym->type, 0);
          }
          arglist_free($3);
          free($1);
      }
    ;

argument_expression_list_opt
    : argument_expression_list
    | /* empty */
      {
          $$ = arglist_create();
      }
    ;

argument_expression_list
    : assignment_expression
      {
          $$ = arglist_add(arglist_create(), $1.type, yylineno);
      }
    | argument_expression_list ',' assignment_expression
      {
          $$ = arglist_add($1, $3.type, yylineno);
      }
    ;

type_specifier
    : INT
      {
          $$ = TYPE_INT;
      }
    | FLOAT
      {
          $$ = TYPE_FLOAT;
      }
    | VOID
      {
          $$ = TYPE_VOID;
      }
    ;

%%

static void push_scope(void)
{
    if (current_scope_level < 1024) {
        current_scope_level++;
    }
}

static void pop_scope(void)
{
    int i;
    if (current_scope_level <= 0) {
        return;
    }
    for (i = symbol_count - 1; i >= 0; --i) {
        if (symbol_table[i].scope_level == current_scope_level) {
            symbol_count--;
        } else {
            break;
        }
    }
    current_scope_level--;
}

static int declare_variable(const char *name, TypeKind type, int line)
{
    Symbol *existing;
    if (symbol_count >= MAX_SYMBOLS) {
        report_error("Semantic Error", line, "symbol table capacity exceeded");
        return 0;
    }
    existing = lookup_symbol_in_scope(name, current_scope_level);
    if (existing != NULL) {
        report_error("Semantic Error", line, "redeclaration of '%s'", name);
        return 0;
    }
    if (type == TYPE_VOID) {
        report_error("Semantic Error", line, "variable '%s' cannot have type void", name);
        return 0;
    }
    strncpy(symbol_table[symbol_count].name, name, sizeof(symbol_table[symbol_count].name) - 1);
    symbol_table[symbol_count].name[sizeof(symbol_table[symbol_count].name) - 1] = '\0';
    symbol_table[symbol_count].type = type;
    symbol_table[symbol_count].is_function = 0;
    symbol_table[symbol_count].param_count = 0;
    symbol_table[symbol_count].scope_level = current_scope_level;
    symbol_count++;
    return 1;
}

static int declare_function(const char *name, TypeKind ret, ParamList *params, int line)
{
    Symbol *existing = lookup_symbol_in_scope(name, 0);
    int i;
    if (existing != NULL) {
        report_error("Semantic Error", line, "redefinition of function '%s'", name);
        return 0;
    }
    if (symbol_count >= MAX_SYMBOLS) {
        report_error("Semantic Error", line, "symbol table capacity exceeded");
        return 0;
    }
    strncpy(symbol_table[symbol_count].name, name, sizeof(symbol_table[symbol_count].name) - 1);
    symbol_table[symbol_count].name[sizeof(symbol_table[symbol_count].name) - 1] = '\0';
    symbol_table[symbol_count].type = ret;
    symbol_table[symbol_count].is_function = 1;
    symbol_table[symbol_count].param_count = params != NULL ? params->count : 0;
    symbol_table[symbol_count].scope_level = 0;
    if (params != NULL) {
        for (i = 0; i < params->count; ++i) {
            symbol_table[symbol_count].params[i] = params->types[i];
        }
    }
    symbol_count++;
    pending_params = params;
    current_function_return_type = ret;
    strncpy(current_function_name, name, sizeof(current_function_name) - 1);
    current_function_name[sizeof(current_function_name) - 1] = '\0';
    return 1;
}

static Symbol *lookup_symbol(const char *name)
{
    int i;
    for (i = symbol_count - 1; i >= 0; --i) {
        if (strcmp(symbol_table[i].name, name) == 0) {
            return &symbol_table[i];
        }
    }
    return NULL;
}

static Symbol *lookup_symbol_in_scope(const char *name, int scope)
{
    int i;
    for (i = symbol_count - 1; i >= 0; --i) {
        if (symbol_table[i].scope_level < scope) {
            return NULL;
        }
        if (symbol_table[i].scope_level == scope && strcmp(symbol_table[i].name, name) == 0) {
            return &symbol_table[i];
        }
    }
    return NULL;
}

static void report_error(const char *category, int line, const char *fmt, ...)
{
    va_list args;
    fprintf(stderr, "%s at line %d: ", category, line);
    va_start(args, fmt);
    vfprintf(stderr, fmt, args);
    va_end(args);
    fprintf(stderr, "\n");
    if (strcmp(category, "Syntax Error") == 0) {
        syntax_error_count++;
    } else {
        semantic_error_count++;
    }
}

static ParamList *paramlist_create(void)
{
    ParamList *list = (ParamList *)malloc(sizeof(ParamList));
    int i;
    if (list == NULL) {
        fprintf(stderr, "Memory allocation failed.\n");
        exit(EXIT_FAILURE);
    }
    list->count = 0;
    for (i = 0; i < MAX_PARAMS; ++i) {
        list->types[i] = TYPE_ERROR;
        list->names[i] = NULL;
        list->lines[i] = 0;
    }
    return list;
}

static ParamList *paramlist_add(ParamList *list, TypeKind type, char *name, int line)
{
    int i;
    if (list == NULL) {
        list = paramlist_create();
    }
    if (list->count >= MAX_PARAMS) {
        report_error("Semantic Error", line, "parameter list exceeds maximum of %d", MAX_PARAMS);
        if (name != NULL) {
            free(name);
        }
        return list;
    }
    for (i = 0; i < list->count; ++i) {
        if (list->names[i] != NULL && name != NULL && strcmp(list->names[i], name) == 0) {
            report_error("Semantic Error", line, "duplicate parameter name '%s'", name);
            free(name);
            return list;
        }
    }
    list->types[list->count] = type;
    list->names[list->count] = name;
    list->lines[list->count] = line;
    list->count++;
    return list;
}

static ParamList *paramlist_merge(ParamList *a, ParamList *b)
{
    int i;
    if (a == NULL) {
        return b;
    }
    if (b == NULL) {
        return a;
    }
    for (i = 0; i < b->count; ++i) {
        a = paramlist_add(a, b->types[i], b->names[i], b->lines[i]);
        b->names[i] = NULL;
    }
    paramlist_free(b);
    return a;
}

static void paramlist_free(ParamList *list)
{
    int i;
    if (list == NULL) {
        return;
    }
    for (i = 0; i < list->count; ++i) {
        if (list->names[i] != NULL) {
            free(list->names[i]);
            list->names[i] = NULL;
        }
    }
    free(list);
}

static ArgList *arglist_create(void)
{
    ArgList *list = (ArgList *)malloc(sizeof(ArgList));
    int i;
    if (list == NULL) {
        fprintf(stderr, "Memory allocation failed.\n");
        exit(EXIT_FAILURE);
    }
    list->count = 0;
    for (i = 0; i < MAX_PARAMS; ++i) {
        list->types[i] = TYPE_ERROR;
        list->lines[i] = 0;
    }
    return list;
}

static ArgList *arglist_add(ArgList *list, TypeKind type, int line)
{
    if (list == NULL) {
        list = arglist_create();
    }
    if (list->count >= MAX_PARAMS) {
        report_error("Semantic Error", line, "argument list exceeds maximum of %d", MAX_PARAMS);
        return list;
    }
    list->types[list->count] = type;
    list->lines[list->count] = line;
    list->count++;
    return list;
}

static void arglist_free(ArgList *list)
{
    if (list != NULL) {
        free(list);
    }
}

static ExprAttr make_expr(TypeKind type, int is_lvalue)
{
    ExprAttr attr;
    attr.type = type;
    attr.is_lvalue = is_lvalue;
    return attr;
}

static TypeKind merge_type(TypeKind left, TypeKind right)
{
    if (left == TYPE_ERROR || right == TYPE_ERROR) {
        return TYPE_ERROR;
    }
    if (left == TYPE_VOID || right == TYPE_VOID) {
        return TYPE_ERROR;
    }
    if (left == TYPE_FLOAT || right == TYPE_FLOAT) {
        return TYPE_FLOAT;
    }
    if (left == TYPE_INT && right == TYPE_INT) {
        return TYPE_INT;
    }
    return TYPE_ERROR;
}

static int is_numeric(TypeKind type)
{
    return type == TYPE_INT || type == TYPE_FLOAT;
}

static void install_pending_parameters(void)
{
    int i;
    if (pending_params == NULL) {
        return;
    }
    for (i = 0; i < pending_params->count; ++i) {
        if (pending_params->names[i] != NULL) {
            declare_variable(pending_params->names[i], pending_params->types[i], pending_params->lines[i]);
            free(pending_params->names[i]);
            pending_params->names[i] = NULL;
        }
    }
    free(pending_params);
    pending_params = NULL;
}

void yyerror(const char *msg)
{
    report_error("Syntax Error", yylineno, "%s", msg);
}

int main(int argc, char **argv)
{
    if (argc < 2) {
        fprintf(stderr, "Usage: %s <source-file>\n", argv[0]);
        return EXIT_FAILURE;
    }
    yyin = fopen(argv[1], "r");
    if (yyin == NULL) {
        fprintf(stderr, "Cannot open file '%s'.\n", argv[1]);
        return EXIT_FAILURE;
    }
    yylineno = 1;
    if (yyparse() == 0) {
        if (syntax_error_count == 0 && semantic_error_count == 0) {
            printf("Semantic analysis finished: no errors detected.\n");
        } else {
            printf("Semantic analysis finished: %d semantic error(s), %d syntax error(s).\n",
                   semantic_error_count, syntax_error_count);
        }
        fclose(yyin);
        return EXIT_SUCCESS;
    } else {
        printf("Parsing terminated due to errors.\n");
        fclose(yyin);
        return EXIT_FAILURE;
    }
}

