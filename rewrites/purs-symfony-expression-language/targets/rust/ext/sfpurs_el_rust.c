#include <php.h>
#include <stddef.h>
#include <stdint.h>

extern zend_string *sfpurs_rust_ping(const char *in_ptr, size_t in_len);
extern zend_string *sfpurs_rust_compile(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len);
extern zend_string *sfpurs_rust_compile_cfg(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len, const char *funcs_ptr, size_t funcs_len, int64_t flags);
extern zend_string *sfpurs_rust_lint(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len, int64_t flags);
extern zend_string *sfpurs_rust_lint_cfg(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len, const char *funcs_ptr, size_t funcs_len, int64_t flags);
extern zend_string *sfpurs_rust_dump(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len, int64_t flags);
extern zend_string *sfpurs_rust_dump_cfg(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len, const char *funcs_ptr, size_t funcs_len, int64_t flags);
extern zend_string *sfpurs_rust_tokenize(const char *expr_ptr, size_t expr_len);
extern zend_string *sfpurs_rust_parse_ast(const char *expr_ptr, size_t expr_len, const char *names_ptr, size_t names_len, const char *funcs_ptr, size_t funcs_len, int64_t flags);

zend_string *sfpurs_php_make_string(const char *ptr, size_t len) {
    return zend_string_init(ptr, len, 0);
}

ZEND_BEGIN_ARG_WITH_RETURN_TYPE_INFO_EX(arginfo_sfpurs_el_rust_1s, 0, 1, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, input, IS_STRING, 0)
ZEND_END_ARG_INFO()

ZEND_BEGIN_ARG_WITH_RETURN_TYPE_INFO_EX(arginfo_sfpurs_el_rust_2s, 0, 2, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, expr, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, names, IS_STRING, 0)
ZEND_END_ARG_INFO()

ZEND_BEGIN_ARG_WITH_RETURN_TYPE_INFO_EX(arginfo_sfpurs_el_rust_2s1i, 0, 3, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, expr, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, names, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, flags, IS_LONG, 0)
ZEND_END_ARG_INFO()

ZEND_BEGIN_ARG_WITH_RETURN_TYPE_INFO_EX(arginfo_sfpurs_el_rust_3s1i, 0, 4, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, expr, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, names, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, funcs, IS_STRING, 0)
    ZEND_ARG_TYPE_INFO(0, flags, IS_LONG, 0)
ZEND_END_ARG_INFO()

PHP_FUNCTION(sfpurs_el_rust_ping) {
    zend_string *input = NULL;
    ZEND_PARSE_PARAMETERS_START(1, 1)
        Z_PARAM_STR(input)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_ping(ZSTR_VAL(input), ZSTR_LEN(input)));
}

PHP_FUNCTION(sfpurs_el_rust_compile) {
    zend_string *expr = NULL, *names = NULL;
    ZEND_PARSE_PARAMETERS_START(2, 2)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_compile(ZSTR_VAL(expr), ZSTR_LEN(expr), ZSTR_VAL(names), ZSTR_LEN(names)));
}

PHP_FUNCTION(sfpurs_el_rust_compile_cfg) {
    zend_string *expr = NULL, *names = NULL, *funcs = NULL;
    zend_long flags = 0;
    ZEND_PARSE_PARAMETERS_START(4, 4)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
        Z_PARAM_STR(funcs)
        Z_PARAM_LONG(flags)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_compile_cfg(
        ZSTR_VAL(expr), ZSTR_LEN(expr),
        ZSTR_VAL(names), ZSTR_LEN(names),
        ZSTR_VAL(funcs), ZSTR_LEN(funcs),
        (int64_t)flags));
}

PHP_FUNCTION(sfpurs_el_rust_lint) {
    zend_string *expr = NULL, *names = NULL;
    zend_long flags = 0;
    ZEND_PARSE_PARAMETERS_START(3, 3)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
        Z_PARAM_LONG(flags)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_lint(
        ZSTR_VAL(expr), ZSTR_LEN(expr),
        ZSTR_VAL(names), ZSTR_LEN(names),
        (int64_t)flags));
}

PHP_FUNCTION(sfpurs_el_rust_lint_cfg) {
    zend_string *expr = NULL, *names = NULL, *funcs = NULL;
    zend_long flags = 0;
    ZEND_PARSE_PARAMETERS_START(4, 4)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
        Z_PARAM_STR(funcs)
        Z_PARAM_LONG(flags)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_lint_cfg(
        ZSTR_VAL(expr), ZSTR_LEN(expr),
        ZSTR_VAL(names), ZSTR_LEN(names),
        ZSTR_VAL(funcs), ZSTR_LEN(funcs),
        (int64_t)flags));
}

PHP_FUNCTION(sfpurs_el_rust_dump) {
    zend_string *expr = NULL, *names = NULL;
    zend_long flags = 0;
    ZEND_PARSE_PARAMETERS_START(3, 3)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
        Z_PARAM_LONG(flags)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_dump(
        ZSTR_VAL(expr), ZSTR_LEN(expr),
        ZSTR_VAL(names), ZSTR_LEN(names),
        (int64_t)flags));
}

PHP_FUNCTION(sfpurs_el_rust_dump_cfg) {
    zend_string *expr = NULL, *names = NULL, *funcs = NULL;
    zend_long flags = 0;
    ZEND_PARSE_PARAMETERS_START(4, 4)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
        Z_PARAM_STR(funcs)
        Z_PARAM_LONG(flags)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_dump_cfg(
        ZSTR_VAL(expr), ZSTR_LEN(expr),
        ZSTR_VAL(names), ZSTR_LEN(names),
        ZSTR_VAL(funcs), ZSTR_LEN(funcs),
        (int64_t)flags));
}

PHP_FUNCTION(sfpurs_el_rust_tokenize) {
    zend_string *expr = NULL;
    ZEND_PARSE_PARAMETERS_START(1, 1)
        Z_PARAM_STR(expr)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_tokenize(ZSTR_VAL(expr), ZSTR_LEN(expr)));
}

PHP_FUNCTION(sfpurs_el_rust_parse_ast) {
    zend_string *expr = NULL, *names = NULL, *funcs = NULL;
    zend_long flags = 0;
    ZEND_PARSE_PARAMETERS_START(4, 4)
        Z_PARAM_STR(expr)
        Z_PARAM_STR(names)
        Z_PARAM_STR(funcs)
        Z_PARAM_LONG(flags)
    ZEND_PARSE_PARAMETERS_END();
    RETURN_STR(sfpurs_rust_parse_ast(
        ZSTR_VAL(expr), ZSTR_LEN(expr),
        ZSTR_VAL(names), ZSTR_LEN(names),
        ZSTR_VAL(funcs), ZSTR_LEN(funcs),
        (int64_t)flags));
}

static const zend_function_entry sfpurs_el_rust_functions[] = {
    PHP_FE(sfpurs_el_rust_ping, arginfo_sfpurs_el_rust_1s)
    PHP_FE(sfpurs_el_rust_compile, arginfo_sfpurs_el_rust_2s)
    PHP_FE(sfpurs_el_rust_compile_cfg, arginfo_sfpurs_el_rust_3s1i)
    PHP_FE(sfpurs_el_rust_lint, arginfo_sfpurs_el_rust_2s1i)
    PHP_FE(sfpurs_el_rust_lint_cfg, arginfo_sfpurs_el_rust_3s1i)
    PHP_FE(sfpurs_el_rust_dump, arginfo_sfpurs_el_rust_2s1i)
    PHP_FE(sfpurs_el_rust_dump_cfg, arginfo_sfpurs_el_rust_3s1i)
    PHP_FE(sfpurs_el_rust_tokenize, arginfo_sfpurs_el_rust_1s)
    PHP_FE(sfpurs_el_rust_parse_ast, arginfo_sfpurs_el_rust_3s1i)
    PHP_FE_END
};

zend_module_entry sfpurs_el_rust_module_entry = {
    STANDARD_MODULE_HEADER,
    "sfpurs_el_rust",
    sfpurs_el_rust_functions,
    NULL,
    NULL,
    NULL,
    NULL,
    NULL,
    "0.1.0",
    STANDARD_MODULE_PROPERTIES
};

ZEND_GET_MODULE(sfpurs_el_rust)
