/// Gabriel José Rivera Amor; Santiago José Díaz Rodríguez - Equipo 114
/// 100477706@alumnos.uc3m.es 100479095@alumnos.uc3m.es

%{                          // SECCION 1 Declaraciones de C-Yacc

#include <stdio.h>
#include <ctype.h>            // declaraciones para tolower
#include <string.h>           // declaraciones para cadenas
#include <stdlib.h>           // declaraciones para exit ()

#define FF fflush(stdout);    // para forzar la impresion inmediata

int yylex () ;
int yyerror () ;
char *mi_malloc (int) ;
char *gen_code (char *) ;
char *int_to_string (int) ;
char *char_to_string (char) ;

char temp [2048] ;
char nombre_funcion_actual [100] ;

// Abstract Syntax Tree (AST) Node Structure

typedef struct ASTnode t_node ;

struct ASTnode {
    char *op ;
    int type ;		// leaf, unary or binary nodes
    t_node *left ;
    t_node *right ;
} ;


// Definitions for explicit attributes

typedef struct s_attr {
    int value ;    // - Numeric value of a NUMBER 
    char *code ;   // - to pass IDENTIFIER names, and other translations 
    t_node *node ; // - for possible future use of AST
} t_attr ;

#define YYSTYPE t_attr

// Definition of local variables fuction 
#define MAX_LOCALES 100
char *tabla_locales[MAX_LOCALES];
int num_locales = 0;

void limpiar_tabla_locales() {
    for (int i=0; i < num_locales; i++){
        free(tabla_locales[i]);
    }
    num_locales = 0;
}

void inserta_local(char *nombre) {
    tabla_locales[num_locales++] = strdup(nombre);
}

int es_local(char *nombre) {
    for (int i = 0; i < num_locales; i++) {
        if (strcmp(tabla_locales[i], nombre) == 0)
            return 1;
    }
    return 0;
}

%}


// Definitions for explicit attributes

%token NUMBER        
%token IDENTIF       // Identificador=variable
%token INTEGER       // identifica el tipo entero
%token STRING
%token MAIN          // identifica el comienzo del proc. main
%token WHILE         // identifica el bucle while
%token IF            // identifica una sentencia if
%token ELSE          // identifica una sentencia else
%token FOR           // identifica el bucle for
%token PUTS          // Imprime un string
%token PRINTF        // Imprime uno o varios elementos
%token AND           // Token del operador and
%token OR            // Token para el operdor or
%token MENOR_IGUAL   // Token para la desigualdad
%token MAYOR_IGUAL   // Token para la desigualdad
%token DISTINTO      // Token para representar una no-igualdad
%token SI_IGUAL      // Token para verificar igualdad
%token RETURN        // Token para el retorno de funciones 



%right '='                                  // es la ultima operacion que se debe realizar
%left OR                                    // orden debil de precedencia
%left AND                                   // orden algo debil de precedencia
%left DISTINTO SI_IGUAL                     // precedencia de operadores de igualdad
%left '<' '>' MENOR_IGUAL MAYOR_IGUAL       // precedencia de operadores relacionales 
%left '+' '-'                               // menor orden de precedencia
%left '*' '/' '%'                           // orden de precedencia intermedio
%left UNARY_SIGN                            // mayor orden de precedencia

%%                            // Seccion 3 Gramatica - Semantico

axioma:       programa               { ; }
            ;

programa:         global cuerpo principal      { ; }
                | global principal             { ; }
                | cuerpo principal             { ; }
                | principal                    { ; }

global:       INTEGER IDENTIF seguir_global ';'                     { printf ("(setq %s 0)%s\n", $2.code, $3.code) ;} 
            r_global                                                {;}
            | INTEGER IDENTIF '=' constante seguir_global ';'       { printf ("(setq %s %s)%s\n", $2.code, $4.code, $5.code) ; }
            r_global                                                {;}
            | INTEGER IDENTIF '[' expresion ']' seguir_global ';'   { printf ("(setq %s (make-array %s))%s;\n", $2.code, $4.code, $6.code) ;}
            r_global                       {;}
            ;

seguir_global:                                                         { $$.code = strdup("") ; }
                |    ',' IDENTIF seguir_global                         { sprintf (temp, " (setq %s 0)%s", $2.code, $3.code) ;
                                                                            $$.code = gen_code (temp) ; } 
                |    ',' IDENTIF '=' constante seguir_global           { sprintf (temp, " (setq %s %s)%s", $2.code, $4.code, $5.code) ;
                                                                            $$.code = gen_code (temp) ;} 
                |    ',' IDENTIF '[' expresion ']' seguir_global          { sprintf (temp, " (setq %s (make-array %s))%s", $2.code, $4.code, $6.code) ;
                                                                            $$.code = gen_code (temp) ; }
                ;


r_global:                                { $$.code = strdup("") ; }
            |   global                   { ; }
            ;

constante:        NUMBER                           { sprintf (temp, "%d", $1.value) ;
                                                     $$.code = gen_code (temp) ; }                          
            |   '+' NUMBER %prec UNARY_SIGN        { sprintf (temp, "+%d", $2.value) ;
                                                     $$.code = gen_code (temp) ; }
            |   '-' NUMBER %prec UNARY_SIGN        { sprintf (temp, "-%d", $2.value) ;
                                                     $$.code = gen_code (temp) ;}
            ;


cuerpo:     funciones '{' locales init_sentencias '}'        { printf ("(defun %s\n%s%s)\n", $1.code, $3.code, $4.code) ;}
            seguir_fun                                       { ; }
            ;

seguir_fun:                                                   { $$.code = strdup("") ;  }
                    | cuerpo                                  { ; }
                    ;


funciones:          IDENTIF '(' parametros ')'                { strcpy(nombre_funcion_actual, $1.code);
                                                                limpiar_tabla_locales();
                                                                sprintf (temp, "%s (%s)", $1.code, $3.code) ;
                                                                $$.code = gen_code (temp) ; }
                    ;

parametros:                                                 { $$.code = strdup("") ;  }
                | INTEGER IDENTIF seguir_param              {sprintf(temp, "%s%s", $2.code, $3.code); 
                                                                $$.code = gen_code (temp) ; }
                ;

seguir_param:                                               { $$.code = strdup("") ;  }
                    | ',' INTEGER IDENTIF seguir_param      {sprintf(temp, " %s%s", $3.code, $4.code); 
                                                                $$.code = gen_code (temp) ; }
                    ;


principal:  funcion_main '{' locales init_sentencias '}'       { printf ("(defun %s\n%s%s)\n", $1.code, $3.code, $4.code) ;}
            ;

funcion_main:       MAIN '(' ')'                              { strcpy(nombre_funcion_actual, "main");
                                                                limpiar_tabla_locales();
                                                                sprintf (temp, "%s ()", $1.code) ;
                                                                $$.code = gen_code (temp) ; }
                    ;


locales:                                { $$.code = strdup("") ;  }
                | var_local             { ; }
                ;

var_local:        INTEGER IDENTIF seguir_local ';' r_var_local                      { if (es_local($2.code) == 0){
                                                                                        inserta_local($2.code);
                                                                                        sprintf(temp, "(setq %s_%s 0)%s\n%s", nombre_funcion_actual, $2.code, $3.code, $5.code); 
                                                                                        $$.code = gen_code (temp) ; }
                                                                                      else{
                                                                                        sprintf(temp, "(setq %s_%s 0)%s\n%s", nombre_funcion_actual, $2.code, $3.code, $5.code); 
                                                                                        $$.code = gen_code (temp) ; 
                                                                                      }}
                | INTEGER IDENTIF '=' constante seguir_local ';' r_var_local        { if (es_local($2.code) == 0){
                                                                                        inserta_local($2.code);
                                                                                        sprintf (temp, "(setq %s_%s %s)%s\n%s", nombre_funcion_actual, $2.code, $4.code, $5.code, $7.code) ;
                                                                                        $$.code = gen_code (temp) ; }
                                                                                      else{
                                                                                        sprintf (temp, "(setq %s_%s %s)%s\n%s", nombre_funcion_actual, $2.code, $4.code, $5.code, $7.code) ;
                                                                                        $$.code = gen_code (temp) ; 
                                                                                        }}
                | INTEGER IDENTIF '[' expresion ']' seguir_local ';' r_var_local       { if (es_local($2.code) == 0){
                                                                                        inserta_local($2.code);
                                                                                        sprintf (temp, "(setq %s_%s (make-array %s))%s\n%s", nombre_funcion_actual, $2.code, $4.code, $6.code, $8.code) ;
                                                                                        $$.code = gen_code (temp) ; }
                                                                                      else{
                                                                                        sprintf (temp, "(setq %s_%s (make-array %s))%s\n%s", nombre_funcion_actual, $2.code, $4.code, $6.code, $8.code) ;
                                                                                        $$.code = gen_code (temp) ; 
                                                                                        }}
                ;

seguir_local:                                                     { $$.code = strdup("") ; }
                |    ',' IDENTIF seguir_local                     { if (es_local($2.code) == 0){
                                                                        inserta_local($2.code);
                                                                        sprintf (temp, " (setq %s_%s 0)%s", nombre_funcion_actual, $2.code, $3.code) ;
                                                                        $$.code = gen_code (temp) ; }
                                                                    else{
                                                                        sprintf (temp, " (setq %s_%s 0)%s", nombre_funcion_actual, $2.code, $3.code) ;
                                                                        $$.code = gen_code (temp) ;
                                                                        }} 
                |    ',' IDENTIF '=' constante seguir_local       { if (es_local($2.code) == 0){
                                                                        inserta_local($2.code);
                                                                        sprintf (temp, " (setq %s_%s %s)%s", nombre_funcion_actual, $2.code, $4.code, $5.code) ;
                                                                        $$.code = gen_code (temp) ;}
                                                                    else{
                                                                        sprintf (temp, " (setq %s_%s %s)%s", nombre_funcion_actual, $2.code, $4.code, $5.code) ;
                                                                        $$.code = gen_code (temp) ;
                                                                    }} 
                |    ',' IDENTIF '[' expresion ']' seguir_local      { if (es_local($2.code) == 0){
                                                                        inserta_local($2.code);
                                                                        sprintf (temp, " (setq %s_%s (make-array %s))%s", nombre_funcion_actual, $2.code, $4.code, $6.code) ;
                                                                        $$.code = gen_code (temp) ; }
                                                                    else{
                                                                        sprintf (temp, " (setq %s_%s (make-array %s))%s", nombre_funcion_actual, $2.code, $4.code, $6.code) ;
                                                                        $$.code = gen_code (temp) ; 
                                                                        }}
                ;


r_var_local:                                    { $$.code = strdup("") ; }
                |   var_local                   { ; }
                ;


init_sentencias:                                        { $$.code = strdup("") ; }
                    |   sentencias                      { ; }
                    ;

sentencias: sentencia ';'  r_sentencias                                                                         { sprintf (temp, "%s%s", $1.code, $3.code ) ;
                                                                                                                $$.code = gen_code (temp) ;}
            |bucle_while '{' r_sentencias '}' r_sentencias                                                     { sprintf (temp, "(%s\n%s)\n%s", $1.code, $3.code , $5.code) ;
                                                                                                                $$.code = gen_code (temp) ;}
            |FOR '(' inicializador ';' condicion ';' modificacion ')' '{' r_sentencias '}' r_sentencias        { sprintf (temp, "%s(loop while %s do\n%s\n(setf %s))\n%s",$3.code, $5.code, $10.code , $7.code, $12.code) ;
                                                                                                                $$.code = gen_code (temp) ;}                                                    
            |IF '(' condicion ')' '{' r_sentencias '}' r_if                                                     {sprintf (temp, "(if %s\n(progn %s)\n%s\n", $3.code, $6.code, $8.code) ;  
                                                                                                                $$.code = gen_code (temp) ;}
            ;

r_sentencias:                                    { $$.code = strdup("") ;  }
                |   sentencias                   { ; }
                ;

r_if:         r_sentencias                            {sprintf (temp, ")%s", $1.code) ;  
                                                        $$.code = gen_code (temp) ; }
            | ELSE '{' r_sentencias '}' r_sentencias  {sprintf (temp, "(progn %s))\n%s", $3.code, $5.code) ;  
                                                        $$.code = gen_code (temp) ; }

sentencia:    IDENTIF '=' expresion                         { if (es_local($1.code) == 1){
                                                                sprintf (temp, "(setf %s_%s %s)\n", nombre_funcion_actual, $1.code, $3.code) ; 
                                                                $$.code = gen_code (temp) ; }
                                                              else{
                                                                sprintf (temp, "(setf %s %s)\n", $1.code, $3.code) ; 
                                                                $$.code = gen_code (temp) ;
                                                            }}
            | IDENTIF '[' expresion ']' '=' expresion          { if (es_local($1.code) == 1){
                                                                sprintf(temp, "(setf (aref %s_%s %s) %s)\n", nombre_funcion_actual, $1.code, $3.code, $6.code);  
                                                                $$.code = gen_code (temp) ; }
                                                              else{
                                                                sprintf(temp, "(setf (aref %s %s) %s)\n", $1.code, $3.code, $6.code); 
                                                                $$.code = gen_code (temp) ;
                                                            }}
            | PUTS '(' STRING ')'                           { sprintf (temp, "(print \"%s\")\n", $3.code) ;  
                                                                $$.code = gen_code (temp) ; }
            | PRINTF '(' STRING ',' elem  seguir_elem')'    { sprintf (temp, "(princ %s)\n%s", $5.code, $6.code) ;  
                                                                $$.code = gen_code (temp) ; }
            | RETURN expresion                              { sprintf (temp, "(return-from %s %s)\n", nombre_funcion_actual, $2.code) ; 
                                                                $$.code = gen_code (temp) ; }
            | llamada_fun                                   { sprintf (temp, "(%s)\n", $1.code) ; 
                                                                $$.code = gen_code (temp) ; }
            ;


llamada_fun:          IDENTIF '(' call_param seguir_call_param')'                       {sprintf (temp, "%s %s%s", $1.code, $3.code, $4.code) ; 
                                                                                            $$.code = gen_code (temp) ; }
                    ;

call_param:                                   { $$.code = strdup("") ;  }
                    | expresion               { sprintf (temp, "%s", $1.code) ;
                                                $$.code = gen_code (temp) ; }
                    ;

seguir_call_param:                                               { $$.code = strdup("") ;  }
                    | ',' call_param seguir_call_param           {sprintf(temp, " %s%s", $2.code, $3.code); 
                                                                    $$.code = gen_code (temp) ; }
                    ;

seguir_elem:                                            {$$.code = strdup("") ; }
                | ',' elem seguir_elem                  {sprintf (temp, "(princ %s)\n%s", $2.code, $3.code) ;  
                                                        $$.code = gen_code (temp) ;}
                ;   

elem:         STRING                    { sprintf (temp, "\"%s\"", $1.code) ;  
                                           $$.code = gen_code (temp) ; }
            | expresion                 { sprintf (temp, "%s", $1.code) ;  
                                           $$.code = gen_code (temp) ; }
            ;

bucle_while:            WHILE '(' condicion ')'                                        { sprintf (temp, "loop while %s do", $3.code) ;  
                                                                                    $$.code = gen_code (temp) ; }
                ;


inicializador:      IDENTIF '=' valor          { if (es_local($1.code) == 1){
                                                 sprintf (temp, "(setq %s_%s %s)\n", nombre_funcion_actual, $1.code, $3.code) ; 
                                                $$.code = gen_code (temp) ; }
                                                else{
                                                sprintf (temp, "(setq %s %s)\n", $1.code, $3.code) ; 
                                                $$.code = gen_code (temp) ;
                                               }}
                ;

valor:              NUMBER                           { sprintf (temp, "%d", $1.value) ;  
                                                        $$.code = gen_code (temp) ; }                         
            |   '+' NUMBER %prec UNARY_SIGN          { sprintf (temp, "+%d", $1.value) ;  
                                                        $$.code = gen_code (temp) ; }
            |   '-' NUMBER %prec UNARY_SIGN          { sprintf (temp, "-%d", $1.value) ;  
                                                        $$.code = gen_code (temp) ; }
            ;

modificacion:        IDENTIF '=' IDENTIF modificador        { if (es_local($1.code) == 1){
                                                                sprintf (temp, "%s_%s (%s %s_%s)\n",nombre_funcion_actual, $1.code, $4.code, nombre_funcion_actual, $1.code) ; 
                                                                $$.code = gen_code (temp) ; }
                                                                else{
                                                                sprintf (temp, "%s (%s %s)", $1.code, $4.code, $1.code) ; 
                                                                $$.code = gen_code (temp) ;
                                                            }}

modificador:          '+' NUMBER                            { sprintf (temp, "+ %d", $2.value) ;  
                                                                $$.code = gen_code (temp) ; }
                    | '-' NUMBER                            { sprintf (temp, "- %d", $2.value) ;  
                                                                $$.code = gen_code (temp) ;}
                    | '*' NUMBER                            { sprintf (temp, "* %d", $2.value) ;  
                                                                $$.code = gen_code (temp) ;}
                    | '/' NUMBER                            { sprintf (temp, "/ %d", $2.value) ;  
                                                                $$.code = gen_code (temp) ;}
                    | '%' NUMBER                            { sprintf (temp, "mod %d", $2.value) ;  
                                                                $$.code = gen_code (temp) ; }


condicion:            expresion MENOR_IGUAL expresion                       { sprintf (temp, "(<= %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | expresion MAYOR_IGUAL expresion                       { sprintf (temp, "(>= %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | expresion DISTINTO expresion                          { sprintf (temp, "(/= %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | expresion SI_IGUAL expresion                          { sprintf (temp, "(= %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | expresion '<' expresion                               { sprintf (temp, "(< %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | expresion '>' expresion                               { sprintf (temp, "(> %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | condicion AND condicion                               { sprintf (temp, "(and %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | condicion OR condicion                                { sprintf (temp, "(or %s %s)", $1.code, $3.code) ;  
                                                                            $$.code = gen_code (temp) ; }
                    | '(' condicion ')'                                     { sprintf (temp, "%s", $2.code) ;
                                                                            $$.code = gen_code (temp) ; }         
                    | '!' condicion %prec UNARY_SIGN                        { sprintf (temp, "(not %s)", $2.code) ;
                                                                            $$.code = gen_code (temp) ; }
                    ;

          
expresion:      termino                  { $$ = $1 ; }
            |   expresion '+' expresion  { sprintf (temp, "(+ %s %s)", $1.code, $3.code) ;
                                           $$.code = gen_code (temp) ; }
            |   expresion '-' expresion  { sprintf (temp, "(- %s %s)", $1.code, $3.code) ;
                                           $$.code = gen_code (temp) ; }
            |   expresion '*' expresion  { sprintf (temp, "(* %s %s)", $1.code, $3.code) ;
                                           $$.code = gen_code (temp) ; }
            |   expresion '/' expresion  { sprintf (temp, "(/ %s %s)", $1.code, $3.code) ;
                                           $$.code = gen_code (temp) ; }
            |   expresion '%' expresion  { sprintf (temp, "(mod %s %s)", $1.code, $3.code) ;
                                           $$.code = gen_code (temp) ; }
            ;

termino:        operando                           { $$ = $1 ; }                          
            |   '+' operando %prec UNARY_SIGN      { $$ = $1 ; }
            |   '-' operando %prec UNARY_SIGN      { sprintf (temp, "(- %s)", $2.code) ;
                                                     $$.code = gen_code (temp) ; }    
            ;

operando:       vector                  {sprintf (temp, "%s", $1.code) ;
                                            $$.code = gen_code (temp) ;}
            | variable                  {sprintf (temp, "%s", $1.code) ;
                                            $$.code = gen_code (temp) ; }
            | NUMBER                   { sprintf (temp, "%d", $1.value) ;
                                           $$.code = gen_code (temp) ; }
            | llamada_fun              { sprintf (temp, "(%s)", $1.code) ;  
                                           $$.code = gen_code (temp) ; }
            | '(' expresion ')'        { $$ = $2 ; }
            
            ;

variable: IDENTIF                 { if (es_local($1.code) == 1){
                                                sprintf (temp, "%s_%s", nombre_funcion_actual, $1.code) ;
                                                $$.code = gen_code (temp) ; }
                                           else{
                                                sprintf (temp, "%s", $1.code) ;
                                                $$.code = gen_code (temp) ; 
                                           }}
        ;

vector:  IDENTIF '[' expresion ']'    { if (es_local($1.code) == 1){
                                            sprintf(temp, "(aref %s_%s %s)", nombre_funcion_actual, $1.code, $3.code);
                                            $$.code = gen_code (temp) ; }
                                          else{
                                            sprintf(temp, "(aref %s %s)", $1.code, $3.code);
                                            $$.code = gen_code (temp) ; 
                                           }}
        ;

%%                            // SECCION 4    Codigo en C

int n_line = 1 ;

int yyerror (mensaje)
char *mensaje ;
{
    fprintf (stderr, "%s en la linea %d\n", mensaje, n_line) ;
    printf ( "\n") ;	// bye
}

char *int_to_string (int n)
{
    sprintf (temp, "%d", n) ;
    return gen_code (temp) ;
}

char *char_to_string (char c)
{
    sprintf (temp, "%c", c) ;
    return gen_code (temp) ;
}

char *my_malloc (int nbytes)       // reserva n bytes de memoria dinamica
{
    char *p ;
    static long int nb = 0;        // sirven para contabilizar la memoria
    static int nv = 0 ;            // solicitada en total

    p = malloc (nbytes) ;
    if (p == NULL) {
        fprintf (stderr, "No queda memoria para %d bytes mas\n", nbytes) ;
        fprintf (stderr, "Reservados %ld bytes en %d llamadas\n", nb, nv) ;
        exit (0) ;
    }
    nb += (long) nbytes ;
    nv++ ;

    return p ;
}


/***************************************************************************/
/********************** Seccion de Palabras Reservadas *********************/
/***************************************************************************/

typedef struct s_keyword { // para las palabras reservadas de C
    char *name ;
    int token ;
} t_keyword ;

t_keyword keywords [] = { // define las palabras reservadas y los
    "main",        MAIN,           // y los token asociados
    "int",         INTEGER,
    "puts",        PUTS,
    "printf",      PRINTF,
    "while",       WHILE,
    "for",         FOR,
    "if",          IF,
    "else",        ELSE,
    "for",         FOR,
    "&&" ,         AND,
    "||",          OR,
    "<=",          MENOR_IGUAL,
    ">=",          MAYOR_IGUAL,
    "!=",          DISTINTO,
    "==",          SI_IGUAL,
    "return",      RETURN,
    NULL,          0               // para marcar el fin de la tabla
} ;

t_keyword *search_keyword (char *symbol_name)
{                                  // Busca n_s en la tabla de pal. res.
                                   // y devuelve puntero a registro (simbolo)
    int i ;
    t_keyword *sim ;

    i = 0 ;
    sim = keywords ;
    while (sim [i].name != NULL) {
	    if (strcmp (sim [i].name, symbol_name) == 0) {
		                             // strcmp(a, b) devuelve == 0 si a==b
            return &(sim [i]) ;
        }
        i++ ;
    }

    return NULL ;
}

 
/***************************************************************************/
/******************* Seccion del Analizador Lexicografico ******************/
/***************************************************************************/

char *gen_code (char *name)     // copia el argumento a un
{                                      // string en memoria dinamica
    char *p ;
    int l ;
	
    l = strlen (name)+1 ;
    p = (char *) my_malloc (l) ;
    strcpy (p, name) ;
	
    return p ;
}


int yylex ()
{
// NO MODIFICAR ESTA FUNCION SIN PERMISO
    int i ;
    unsigned char c ;
    unsigned char cc ;
    char ops_expandibles [] = "!<=|>%&/+-*" ;
    char temp_str [256] ;
    t_keyword *symbol ;

    do {
        c = getchar () ;

        if (c == '#') {	// Ignora las lineas que empiezan por #  (#define, #include)
            do {		//	OJO que puede funcionar mal si una linea contiene #
                c = getchar () ;
            } while (c != '\n') ;
        }

        if (c == '/') {	// Si la linea contiene un / puede ser inicio de comentario
            cc = getchar () ;
            if (cc != '/') {   // Si el siguiente char es /  es un comentario, pero...
                ungetc (cc, stdin) ;
            } else {
                c = getchar () ;	// ...
                if (c == '@') {	// Si es la secuencia //@  ==> transcribimos la linea
                    do {		// Se trata de codigo inline (Codigo embebido en C)
                        c = getchar () ;
                        putchar (c) ;
                    } while (c != '\n') ;
                } else {		// ==> comentario, ignorar la linea
                    while (c != '\n') {
                        c = getchar () ;
                    }
                }
            }
        } else if (c == '\\') c = getchar () ;
		
        if (c == '\n')
            n_line++ ;

    } while (c == ' ' || c == '\n' || c == 10 || c == 13 || c == '\t') ;

    if (c == '\"') {
        i = 0 ;
        do {
            c = getchar () ;
            temp_str [i++] = c ;
        } while (c != '\"' && i < 255) ;
        if (i == 256) {
            printf ("AVISO: string con mas de 255 caracteres en linea %d\n", n_line) ;
        }		 	// habria que leer hasta el siguiente " , pero, y si falta?
        temp_str [--i] = '\0' ;
        yylval.code = gen_code (temp_str) ;
        return (STRING) ;
    }

    if (c == '.' || (c >= '0' && c <= '9')) {
        ungetc (c, stdin) ;
        scanf ("%d", &yylval.value) ;
//         printf ("\nDEV: NUMBER %d\n", yylval.value) ;        // PARA DEPURAR
        return NUMBER ;
    }

    if ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')) {
        i = 0 ;
        while (((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
            (c >= '0' && c <= '9') || c == '_') && i < 255) {
            temp_str [i++] = tolower (c) ;
            c = getchar () ;
        }
        temp_str [i] = '\0' ;
        ungetc (c, stdin) ;

        yylval.code = gen_code (temp_str) ;
        symbol = search_keyword (yylval.code) ;
        if (symbol == NULL) {    // no es palabra reservada -> identificador antes vrariabre
//               printf ("\nDEV: IDENTIF %s\n", yylval.code) ;    // PARA DEPURAR
            return (IDENTIF) ;
        } else {
//               printf ("\nDEV: OTRO %s\n", yylval.code) ;       // PARA DEPURAR
            return (symbol->token) ;
        }
    }

    if (strchr (ops_expandibles, c) != NULL) { // busca c en ops_expandibles
        cc = getchar () ;
        sprintf (temp_str, "%c%c", (char) c, (char) cc) ;
        symbol = search_keyword (temp_str) ;
        if (symbol == NULL) {
            ungetc (cc, stdin) ;
            yylval.code = NULL ;
            return (c) ;
        } else {
            yylval.code = gen_code (temp_str) ; // aunque no se use
            return (symbol->token) ;
        }
    }

//    printf ("\nDEV: LITERAL %d #%c#\n", (int) c, c) ;      // PARA DEPURAR
    if (c == EOF || c == 255 || c == 26) {
//         printf ("tEOF ") ;                                // PARA DEPURAR
        return (0) ;
    }

    return c ;
}


int main ()
{
    yyparse () ;
}
