%{
#include "y.tab.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static char *copy_text(void);
static void skip_block_comment(void);
%}

%option noyywrap nodefault yylineno

ws          [ \t\r]+
id          [A-Za-z_][A-Za-z0-9_]*
float_lit   ([0-9]+\.[0-9]*([eE][+-]?[0-9]+)?|[0-9]*\.[0-9]+([eE][+-]?[0-9]+)?|[0-9]+[eE][+-]?[0-9]+)
int_lit     [0-9]+

%%

{ws}                        ;
\n                          ;
"//".*                     ;
"/*"                       { skip_block_comment(); }

"int"                      { return INT; }
"float"                    { return FLOAT; }
"void"                     { return VOID; }
"if"                       { return IF; }
"else"                     { return ELSE; }
"while"                    { return WHILE; }
"return"                   { return RETURN; }

"=="                       { return EQ; }
"!="                       { return NEQ; }
"<="                       { return LE; }
">="                       { return GE; }

{float_lit}                 { yylval.type = TYPE_FLOAT; return FLOAT_LITERAL; }
{int_lit}                   { yylval.type = TYPE_INT; return INT_LITERAL; }

{id}                        { yylval.str = copy_text(); return IDENT; }

';'                         { return ';'; }
','                         { return ','; }
'('                         { return '('; }
')'                         { return ')'; }
'{'                         { return '{'; }
'}'                         { return '}'; }
'+'                         { return '+'; }
'-'                         { return '-'; }
'*'                         { return '*'; }
'/'                         { return '/'; }
'<'                         { return '<'; }
'>'                         { return '>'; }
'='                         { return '='; }

.                           { fprintf(stderr, "Lexical Error at line %d: unexpected character '%s'\n", yylineno, yytext); }

%%

static char *copy_text(void)
{
    size_t len = strlen(yytext);
    char *result = (char *)malloc(len + 1);
    if (result == NULL) {
        fprintf(stderr, "Memory allocation failed.\n");
        exit(EXIT_FAILURE);
    }
    strcpy(result, yytext);
    return result;
}

static void skip_block_comment(void)
{
    int c;
    int prev = 0;
    while (1) {
        c = input();
        if (c == 0) {
            fprintf(stderr, "Lexical Error at line %d: unterminated block comment\n", yylineno);
            exit(EXIT_FAILURE);
        }
        if (c == '\n') {
            yylineno++;
        }
        if (prev == '*' && c == '/') {
            break;
        }
        prev = c;
    }
}

