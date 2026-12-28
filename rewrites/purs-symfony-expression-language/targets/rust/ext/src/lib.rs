use std::ffi::c_void;

extern "C" {
    fn sfpurs_php_make_string(ptr: *const u8, len: usize) -> *mut c_void;
}

#[inline]
unsafe fn slice_to_purs(ptr: *const u8, len: usize) -> purust_core::PursString {
    if len == 0 || ptr.is_null() {
        return purust_core::PursString::EMPTY;
    }
    let bytes = std::slice::from_raw_parts(ptr, len);
    match std::str::from_utf8(bytes) {
        Ok(s) => {
            if len <= 15 && s.is_ascii() {
                purust_core::PursString::from_str_slice(s)
            } else {
                purust_core::PursString::from_utf8_owned(s.to_owned())
            }
        }
        Err(_) => purust_core::PursString::from_utf8_owned(
            String::from_utf8_lossy(bytes).into_owned(),
        ),
    }
}

#[inline]
unsafe fn purs_to_php(s: purust_core::PursString) -> *mut c_void {
    let cow = s.to_utf8_cow();
    let bytes = cow.as_bytes();
    sfpurs_php_make_string(bytes.as_ptr(), bytes.len())
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_ping(in_ptr: *const u8, in_len: usize) -> *mut c_void {
    let input = slice_to_purs(in_ptr, in_len);
    purs_to_php(Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_ping(input))
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_compile(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_compileSimple(expr, names),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_compile_cfg(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
    funcs_ptr: *const u8,
    funcs_len: usize,
    flags: i64,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    let funcs = slice_to_purs(funcs_ptr, funcs_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_compileWithConfig(
            expr, names, funcs, flags,
        ),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_lint(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
    flags: i64,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_lintSimple(
            expr, names, flags,
        ),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_lint_cfg(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
    funcs_ptr: *const u8,
    funcs_len: usize,
    flags: i64,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    let funcs = slice_to_purs(funcs_ptr, funcs_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_lintWithConfig(
            expr, names, funcs, flags,
        ),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_dump(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
    flags: i64,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_dumpSimple(
            expr, names, flags,
        ),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_dump_cfg(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
    funcs_ptr: *const u8,
    funcs_len: usize,
    flags: i64,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    let funcs = slice_to_purs(funcs_ptr, funcs_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_dumpWithConfig(
            expr, names, funcs, flags,
        ),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_tokenize(expr_ptr: *const u8, expr_len: usize) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_tokenizeWire(expr),
    )
}

#[no_mangle]
pub unsafe extern "C" fn sfpurs_rust_parse_ast(
    expr_ptr: *const u8,
    expr_len: usize,
    names_ptr: *const u8,
    names_len: usize,
    funcs_ptr: *const u8,
    funcs_len: usize,
    flags: i64,
) -> *mut c_void {
    let expr = slice_to_purs(expr_ptr, expr_len);
    let names = slice_to_purs(names_ptr, names_len);
    let funcs = slice_to_purs(funcs_ptr, funcs_len);
    purs_to_php(
        Purs_Sfpurs_ExpressionLanguage_Api::Sfpurs_ExpressionLanguage_Api_parseAstWire(
            expr, names, funcs, flags,
        ),
    )
}
